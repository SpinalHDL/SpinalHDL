package spinal.tester.scalatest

import spinal.core._
import spinal.core.sim._
import spinal.lib._
import spinal.lib.bus.amba4.axilite._
import spinal.lib.bus.amba4.axilite.sim.AxiLite4Master
import spinal.lib.com.i2c._
import org.scalatest.funsuite.AnyFunSuite

/**
  * SpinalSim testbench for the AXI4-Lite I2C master front-end
  * (`spinal.lib.com.i2c.demo.I2cAutoAxiLiteMaster` topology).
  *
  * DUT = [[I2cAutoMaster]] behind `AxiLite4SlaveFactory`. An [[I2cAutoSlave]]
  * is instantiated purely as bus STIMULUS (an I2C peer to talk to); it is not
  * part of the deliverable. Its own register port exists only so the testbench
  * can configure that peer.
  *
  * Purpose: prove the register map (`driveFrom`, which is bus-agnostic) keeps
  * its documented semantics when driven by `AxiLite4SlaveFactory` instead of
  * Bmb — in particular the write-handshake pulses (CMD trigger, TX push, W1C
  * clear), the pop-on-read RX_DATA contract, and `nonStopWrite` (CTRL abort).
  * All master-side firmware traffic goes through AXI4-Lite transactions; only
  * the open-drain wire probes and the peer RAM use white-box access.
  */
class I2cAutoAxiLiteSim extends AnyFunSuite {

  class Top extends Component {
    val axilConfig = AxiLite4Config(addressWidth = 8, dataWidth = 32)

    val master = new I2cAutoMaster(I2cAutoMaster.Config(fifoDepth = 64, timerWidth = 12))
    val slave  = new I2cAutoSlave(I2cAutoSlave.Config(validAddrs = (0 until 64).toSeq))

    // Open-drain wire: SCL/SDA are ANDs of every driver (nobody can force High).
    val sclWire = master.io.i2c.scl.write && slave.io.i2c.scl.read
    sclWire.simPublic()
    master.io.i2c.scl.read := sclWire
    slave.io.i2c.scl.write := sclWire

    val sdaWire = master.io.i2c.sda.write && slave.io.i2c.sda.read
    sdaWire.simPublic()
    master.io.i2c.sda.read := sdaWire
    slave.io.i2c.sda.write := sdaWire

    // Wire-level golden-frame sniffer + UM10204 sec. 3.1.3/3.1.4 conformance
    // guards, shared with I2cAutoSim (pure-wire oracle, no DUT internals).
    // Aliased so the assertion sites keep their `dut.<tap>` names.
    val wireProbe = new I2cWireProbe(sclWire, sdaWire)
    val snifByte0  = wireProbe.snifByte0
    val snifByte1  = wireProbe.snifByte1
    val snifAck0   = wireProbe.snifAck0
    val snifAck1   = wireProbe.snifAck1
    val startCnt   = wireProbe.startCnt
    val stopCnt    = wireProbe.stopCnt
    val sdaViolCnt = wireProbe.sdaViolCnt

    // White-box taps (published from test sources, not from the library RTL).
    master.status.busy.simPublic()
    master.rxFifo.io.pop.valid.simPublic()
    slave.ram.simPublic()
    slave.intr.flags.simPublic()

    val io = new Bundle {
      // `slave` is the I2cAutoSlave val above, so the bundle helper is qualified.
      val axilMaster = spinal.lib.slave(AxiLite4(axilConfig))
      val axilSlave  = spinal.lib.slave(AxiLite4(axilConfig))
      val irqMaster  = out Bool()
      val irqSlave   = out Bool()
    }
    io.irqMaster := master.io.irq
    io.irqSlave  := slave.io.irq

    // The point of this testbench: the very same driveFrom(), on AXI4-Lite.
    master.io.driveFrom(AxiLite4SlaveFactory(io.axilMaster), 0)
    slave.io.driveFrom(AxiLite4SlaveFactory(io.axilSlave), 0)
  }

  // ---- AXI4-Lite register access helpers (32-bit words, little-endian) ----
  def wordBytes(data: Int): List[Byte] = (0 until 4).map(i => ((data >> (8 * i)) & 0xFF).toByte).toList

  def axiWrite(m: AxiLite4Master, addr: Int, data: Int): Unit = m.write(addr, wordBytes(data))

  def axiRead(m: AxiLite4Master, addr: Int): Int = {
    val b = m.read(addr, 4)
    (b(0) & 0xFF) | ((b(1) & 0xFF) << 8) | ((b(2) & 0xFF) << 16) | ((b(3) & 0xFF) << 24)
  }

  // Pinned SpinalSim seed: event scheduling is seed-dependent; a fixed seed
  // makes every failure replayable (skill: doSim(name, seed)).
  val SIM_SEED = 10101010

  def runSim(body: (Top, AxiLite4Master, AxiLite4Master) => Unit): Unit = {
    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new Top).doSim("I2cAutoAxiLiteSim", SIM_SEED) { dut =>
        val cd = dut.clockDomain
        cd.forkStimulus(10 ns)
        body(dut, AxiLite4Master(dut.io.axilMaster, cd), AxiLite4Master(dut.io.axilSlave, cd))
      }
  }

  def cfgTiming(m: AxiLite4Master): Unit = {
    I2cRegMap.master(0x28)
    axiWrite(m, 0x28, 1)    // CFG_SAMPDIV
    axiWrite(m, 0x30, 20)   // CFG_TLOW
    axiWrite(m, 0x34, 20)   // CFG_THIGH
    axiWrite(m, 0x38, 20)   // CFG_TBUF
  }

  def cfgSlave(s: AxiLite4Master, addr: Int, matchEn: Boolean = true): Unit = {
    I2cRegMap.slave(0x1C)
    axiWrite(s, 0x1C, 1)                    // CFG_SAMPDIV
    axiWrite(s, 0x00, (if (matchEn) 1 else 0) << 7 | addr)  // ADDR + matchEn
    axiWrite(s, 0x04, 0)                    // PTR = 0
  }

  /** Pack and write CMD: {nackLast(reserved), phase2, rw, addr}. */
  def issueCmd(m: AxiLite4Master, addr: Int, rw: Boolean, byteCount: Int): Unit = {
    I2cRegMap.master(0x04)
    axiWrite(m, 0x04, byteCount)            // BYTE_COUNT
    axiWrite(m, 0x0C, 0)                    // P2_BYTE_COUNT
    axiWrite(m, 0x00, (if (rw) 1 else 0) << 7 | addr)  // CMD write strobe = trigger
  }

  def pushTx(m: AxiLite4Master, data: Int): Unit = { I2cRegMap.master(0x10); axiWrite(m, 0x10, data) }

  def waitForIdle(dut: Top, maxCycles: Int = 200000): Unit = {
    val cd = dut.clockDomain
    var cycles = 0
    // busy rises 1-2 cycles AFTER the CMD write handshake: wait for it to
    // start before waiting for it to end.
    while (!dut.master.status.busy.toBoolean && cycles < maxCycles) { cd.waitActiveEdge(); cycles += 1 }
    while (dut.master.status.busy.toBoolean && cycles < maxCycles) { cd.waitActiveEdge(); cycles += 1 }
    assert(cycles < maxCycles, s"transfer never became idle (timeout after $maxCycles cycles)")
  }

  def assertWireClean(dut: Top, starts: Int, stops: Int): Unit = {
    assert(dut.sdaViolCnt.toInt == 0,
      s"sdaViolCnt=${dut.sdaViolCnt.toInt}: SDA moved while SCL High outside START/STOP (UM10204 sec. 3.1.3)")
    assert(dut.startCnt.toInt == starts, s"startCnt=${dut.startCnt.toInt}, expected $starts")
    assert(dut.stopCnt.toInt == stops, s"stopCnt=${dut.stopCnt.toInt}, expected $stops")
  }

  // -------------------------------------------------------------------------
  test("AXI4-Lite: write 3 bytes — CMD trigger and TX push from AXI write handshakes") {
    runSim { (dut, m, s) =>
      val cd = dut.clockDomain
      cd.waitActiveEdge(5)

      cfgTiming(m)
      cfgSlave(s, 0x28)
      cd.waitActiveEdge(10)

      pushTx(m, 0xDE)
      pushTx(m, 0xAD)
      pushTx(m, 0xBE)
      issueCmd(m, addr = 0x28, rw = false, byteCount = 3)

      waitForIdle(dut)
      cd.waitActiveEdge(5)

      // STATUS over AXI: idle, no error.
      val st = axiRead(m, 0x18)
      assert((st & 0x1) == 0, f"STATUS=0x$st%02X still busy")
      assert(((st >> 3) & 0x7) == 0, f"STATUS=0x$st%02X, expected errCode=NONE")

      // Slave RAM received the payload (white-box).
      assert(dut.slave.ram.getBigInt(0).toInt == 0xDE, "RAM[0] != 0xDE")
      assert(dut.slave.ram.getBigInt(1).toInt == 0xAD, "RAM[1] != 0xAD")
      assert(dut.slave.ram.getBigInt(2).toInt == 0xBE, "RAM[2] != 0xBE")

      // Live PTR readback over AXI: auto-incremented to 3 by the transfer.
      assert(axiRead(s, 0x04) == 3, s"slave PTR readback = ${axiRead(s, 0x04)}, expected 3")

      // Wire golden vectors: canonical header for addr 0x28 write.
      assert(dut.snifByte0.toInt == 0x50, f"snifByte0=0x${dut.snifByte0.toInt}%02X, expected 0x50")
      assert(!dut.snifAck0.toBoolean, "slave must ACK the address byte")
      assert(dut.snifByte1.toInt == 0xDE, f"snifByte1=0x${dut.snifByte1.toInt}%02X, expected 0xDE")
      assertWireClean(dut, starts = 1, stops = 1)
    }
  }

  // -------------------------------------------------------------------------
  test("AXI4-Lite: RX_DATA pop-on-read — one byte per accepted AXI read, empty read is a no-op") {
    runSim { (dut, m, s) =>
      val cd = dut.clockDomain
      cd.waitActiveEdge(5)

      cfgTiming(m)
      cfgSlave(s, 0x28)
      dut.slave.ram.setBigInt(0, 0x11)
      dut.slave.ram.setBigInt(1, 0x22)
      dut.slave.ram.setBigInt(2, 0x33)
      cd.waitActiveEdge(10)

      issueCmd(m, addr = 0x28, rw = true, byteCount = 3)
      waitForIdle(dut)
      cd.waitActiveEdge(5)

      // Drain via RX_DATA (0x14 = {notEmpty[8], data[7:0]}). STATUS.rxAvail
      // (bit 2) gates the pop, so a firmware-style poll precedes each read.
      var rx = List.empty[Int]
      while (rx.size < 3) {
        val st = axiRead(m, 0x18)
        if (((st >> 2) & 0x1) == 1) rx ::= (axiRead(m, 0x14) & 0xFF)
      }
      assert(rx.reverse == List(0x11, 0x22, 0x33),
        s"RX=${rx.reverse.map(v => f"0x$v%02X")}, expected List(0x11, 0x22, 0x33)")

      // FIFO drained: an extra read must report notEmpty=0 and consume nothing.
      val empty = axiRead(m, 0x14)
      assert(((empty >> 8) & 0x1) == 0, f"RX_DATA reported notEmpty on an empty FIFO (0x$empty%02X)")

      // The extra reads must not have swallowed the next transfer's byte.
      dut.slave.ram.setBigInt(3, 0x44)
      axiWrite(s, 0x04, 3)                 // PTR = 3
      issueCmd(m, addr = 0x28, rw = true, byteCount = 1)
      waitForIdle(dut)
      cd.waitActiveEdge(5)
      val next = axiRead(m, 0x14)
      assert((next & 0xFF) == 0x44, f"RX=0x${next.toInt & 0xFF}%02X after the empty reads, expected 0x44")

      assert(dut.snifByte0.toInt == 0x51, f"snifByte0=0x${dut.snifByte0.toInt}%02X, expected 0x51 (R/W=1)")
      assert(!dut.snifAck0.toBoolean, "slave must ACK the read header")
      assertWireClean(dut, starts = 2, stops = 2)
    }
  }

  // -------------------------------------------------------------------------
  test("AXI4-Lite: INT_EN readback, ADDR_NACK flag over IRQ, W1C clear is a pulse not a latch") {
    runSim { (dut, m, s) =>
      val cd = dut.clockDomain
      cd.waitActiveEdge(5)

      cfgTiming(m)
      axiWrite(m, 0x1C, 0x3)               // INT_EN = COMPLETE | ERROR
      assert(axiRead(m, 0x1C) == 0x3, s"INT_EN readback = ${axiRead(m, 0x1C)}, expected 0x3 (RW register)")

      // Slave disabled: the address byte must be NACKed.
      cfgSlave(s, 0x28, matchEn = false)
      cd.waitActiveEdge(10)

      // Address-only probe: on an address NACK the master aborts before the
      // data phase, so no TX byte is consumed (and none needs preloading).
      issueCmd(m, addr = 0x28, rw = false, byteCount = 0)
      waitForIdle(dut)
      cd.waitActiveEdge(5)

      val st = axiRead(m, 0x18)
      assert(((st >> 3) & 0x7) == 1, f"STATUS=0x$st%02X, expected errCode=1 (address NACK)")
      assert(dut.snifAck0.toBoolean, "a disabled slave must NACK the address byte (SDA High)")
      assert((axiRead(m, 0x20) & 0x2) == 0x2, "INT_FLAG ERROR bit not set")
      assert(dut.io.irqMaster.toBoolean, "io.irqMaster must be active with INT_EN|flag")

      // W1C over AXI: clearing must drop the flags AND the IRQ line.
      axiWrite(m, 0x24, 0x7)               // clear all three flag bits
      cd.waitActiveEdge(3)
      assert((axiRead(m, 0x20) & 0x7) == 0, f"INT_FLAG=0x${axiRead(m, 0x20) & 0x7}%X survived W1C")
      assert(!dut.io.irqMaster.toBoolean, "io.irqMaster must drop once the flag is cleared")

      // A later transfer must still raise a flag: proof the clear pulse did
      // not stick and silently swallow every later event.
      cfgSlave(s, 0x28)                     // re-enable the slave (also resets PTR)
      cd.waitActiveEdge(10)
      pushTx(m, 0xA5)
      issueCmd(m, addr = 0x28, rw = false, byteCount = 1)
      waitForIdle(dut)
      var c = 0
      while ((axiRead(m, 0x20) & 0x1) == 0 && c < 500) { cd.waitActiveEdge(); c += 1 }
      assert(c < 500, "COMPLETE flag never raised after a successful transfer")
      assert(dut.slave.ram.getBigInt(0).toInt == 0xA5, "second transfer payload lost")
      assertWireClean(dut, starts = 2, stops = 2)

      // Slave side: rxComplete flag + IRQ, cleared by W1C.
      axiWrite(s, 0x10, 0x1)               // slave INT_EN = rxComplete
      cd.waitActiveEdge(3)
      var sc = 0
      while ((axiRead(s, 0x14) & 0x1) == 0 && sc < 500) { cd.waitActiveEdge(); sc += 1 }
      assert(sc < 500, "slave rxComplete flag not set after an addressed write")
      assert(dut.io.irqSlave.toBoolean, "io.irqSlave must be active")
      axiWrite(s, 0x18, 0x1)               // INT_CLR bit0
      cd.waitActiveEdge(3)
      assert((axiRead(s, 0x14) & 0x1) == 0, "slave flag survived W1C")
      assert(!dut.io.irqSlave.toBoolean, "io.irqSlave must drop after W1C")
    }
  }

  // -------------------------------------------------------------------------
  test("AXI4-Lite: CTRL abort uses the write data (nonStopWrite) — bit0=0 is RMW-safe, bit0=1 aborts") {
    runSim { (dut, m, s) =>
      val cd = dut.clockDomain
      cd.waitActiveEdge(5)

      // Long bit phases so a transfer is provably mid-flight when CTRL is written.
      axiWrite(m, 0x28, 1)
      axiWrite(m, 0x30, 200)
      axiWrite(m, 0x34, 200)
      axiWrite(m, 0x38, 200)
      cfgSlave(s, 0x28)
      cd.waitActiveEdge(10)

      pushTx(m, 0x10); pushTx(m, 0x11); pushTx(m, 0x12)
      issueCmd(m, addr = 0x28, rw = false, byteCount = 3)

      // Mid-transfer write with bit0 CLEAR: must not abort (RMW safety).
      var startWait = 0
      while (!dut.master.status.busy.toBoolean && startWait < 5000) { cd.waitActiveEdge(); startWait += 1 }
      assert(startWait < 5000, "transfer never started")
      axiWrite(m, 0x3C, 0x0)
      cd.waitActiveEdge(20)
      assert(((axiRead(m, 0x18) & 0x1) == 1) && ((axiRead(m, 0x18) >> 6 & 0x1) == 0),
        "transfer must still be running (not aborted) after a CTRL write with bit0=0")

      waitForIdle(dut)
      cd.waitActiveEdge(5)
      val st = axiRead(m, 0x18)
      assert(((st >> 6) & 0x1) == 0, f"CTRL write with bit0=0 aborted the transfer (STATUS=0x$st%02X)")
      assert(dut.slave.ram.getBigInt(0).toInt == 0x10, "unaborted payload lost")
      assertWireClean(dut, starts = 1, stops = 1)

      // Now the same register with bit0 SET: the abort path is live over AXI.
      cfgSlave(s, 0x28)
      cd.waitActiveEdge(10)
      pushTx(m, 0x20); pushTx(m, 0x21); pushTx(m, 0x22)
      issueCmd(m, addr = 0x28, rw = false, byteCount = 3)
      startWait = 0
      while (!dut.master.status.busy.toBoolean && startWait < 5000) { cd.waitActiveEdge(); startWait += 1 }
      assert(startWait < 5000, "second transfer never started")
      axiWrite(m, 0x3C, 0x1)

      var c = 0
      while (dut.master.status.busy.toBoolean && c < 200000) { cd.waitActiveEdge(); c += 1 }
      assert(c < 200000, "abort did not release the bus")
      cd.waitActiveEdge(5)
      val stA = axiRead(m, 0x18)
      assert(((stA >> 6) & 0x1) == 1, f"CTRL write with bit0=1 must abort (STATUS=0x$stA%02X)")
      assert((axiRead(m, 0x20) & 0x2) == 0x2, "abort must raise the ERROR interrupt flag")
    }
  }

  // -------------------------------------------------------------------------
  test("AXI4-Lite: CTRL.TX_FLUSH (bit1) discards bytes stranded by an address NACK") {
    runSim { (dut, m, s) =>
      val cd = dut.clockDomain
      cd.waitActiveEdge(5)

      cfgTiming(m)
      axiWrite(m, 0x1C, 0x3)                 // INT_EN = COMPLETE | ERROR
      cfgSlave(s, 0x28, matchEn = false)     // slave disabled -> address NACK
      cd.waitActiveEdge(10)

      pushTx(m, 0xA5); pushTx(m, 0x5A)       // payload for a transfer that will not happen
      issueCmd(m, addr = 0x28, rw = false, byteCount = 2)
      waitForIdle(dut)
      cd.waitActiveEdge(5)

      val st = axiRead(m, 0x18)
      assert(((st >> 3) & 0x7) == 1, f"STATUS=0x$st%02X, expected errCode=1 (address NACK)")
      assert((st & 0x2) == 0x2, f"txAvail must stay High after an address NACK (STATUS=0x$st%02X): the preloaded bytes were never consumed")

      // RMW safety of bit1: a CTRL write with both bits clear must flush nothing.
      axiWrite(m, 0x3C, 0x0)
      cd.waitActiveEdge(3)
      assert((axiRead(m, 0x18) & 0x2) == 0x2, "CTRL write with bit1=0 must not flush the TX FIFO")

      // Flush: bit1 set, bit0 clear -> TX emptied, no abort asserted.
      axiWrite(m, 0x3C, 0x2)
      cd.waitActiveEdge(3)
      assert((axiRead(m, 0x18) & 0x2) == 0, "TX_FLUSH left bytes in the TX FIFO (txAvail still High)")
      assert(((axiRead(m, 0x18) >> 6) & 0x1) == 0, "a CTRL write with bit0=0 must not abort")

      // Recovery: slave back online, fresh payload, same command. Without the
      // flush this transfer would send the stranded 0xA5/0x5A.
      cfgSlave(s, 0x28)                       // re-enable (also resets PTR)
      cd.waitActiveEdge(10)
      pushTx(m, 0xB1); pushTx(m, 0xB2)
      issueCmd(m, addr = 0x28, rw = false, byteCount = 2)
      waitForIdle(dut)
      var c = 0
      while ((axiRead(m, 0x20) & 0x1) == 0 && c < 500) { cd.waitActiveEdge(); c += 1 }
      assert(c < 500, "COMPLETE flag never raised after the recovered transfer")
      val b0 = dut.slave.ram.getBigInt(0).toInt
      val b1 = dut.slave.ram.getBigInt(1).toInt
      assert(b0 == 0xB1, f"first data byte on the wire was 0x$b0%02X: a stale pre-NACK byte was re-sent")
      assert(b1 == 0xB2, f"second data byte on the wire was 0x$b1%02X, expected 0xB2")
      assertWireClean(dut, starts = 2, stops = 2)
    }
  }

  // -------------------------------------------------------------------------
  test("AXI4-Lite: CTRL.TX_FLUSH is gated on idle — a mid-transfer flush is ignored") {
    runSim { (dut, m, s) =>
      val cd = dut.clockDomain
      cd.waitActiveEdge(5)

      // Long bit phases so the transfer is provably mid-flight when CTRL is written.
      axiWrite(m, 0x28, 1)
      axiWrite(m, 0x30, 200)
      axiWrite(m, 0x34, 200)
      axiWrite(m, 0x38, 200)
      cfgSlave(s, 0x28)
      cd.waitActiveEdge(10)

      pushTx(m, 0x30); pushTx(m, 0x31); pushTx(m, 0x32)
      issueCmd(m, addr = 0x28, rw = false, byteCount = 3)

      var startWait = 0
      while (!dut.master.status.busy.toBoolean && startWait < 5000) { cd.waitActiveEdge(); startWait += 1 }
      assert(startWait < 5000, "transfer never started")

      // Flush attempt mid-flight: the TX FIFO is this transfer's supply, so the
      // hardware must ignore it — no starvation, and no abort (bit0 is clear).
      axiWrite(m, 0x3C, 0x2)
      cd.waitActiveEdge(20)
      val mid = axiRead(m, 0x18)
      assert((mid & 0x1) == 1 && ((mid >> 6) & 0x1) == 0,
        f"a busy-time TX_FLUSH disturbed the transfer (STATUS=0x$mid%02X)")

      waitForIdle(dut)
      cd.waitActiveEdge(5)
      val b0 = dut.slave.ram.getBigInt(0).toInt
      val b1 = dut.slave.ram.getBigInt(1).toInt
      val b2 = dut.slave.ram.getBigInt(2).toInt
      assert(b0 == 0x30 && b1 == 0x31 && b2 == 0x32,
        f"a mid-transfer flush starved the transfer: wire bytes were 0x$b0%02X 0x$b1%02X 0x$b2%02X")

      // Once idle, the very same write does discard staged bytes.
      pushTx(m, 0xAA)
      cd.waitActiveEdge(3)
      assert((axiRead(m, 0x18) & 0x2) == 0x2, "txAvail must be High after preloading while idle")
      axiWrite(m, 0x3C, 0x2)
      cd.waitActiveEdge(3)
      assert((axiRead(m, 0x18) & 0x2) == 0, "an idle TX_FLUSH must empty the TX FIFO")
      assertWireClean(dut, starts = 1, stops = 1)
    }
  }

  // -------------------------------------------------------------------------
  test("AXI4-Lite: STATUS_FIFO (0x40) watermarks — txSpace sizes preloading, rxLevel tracks pops") {
    runSim { (dut, m, s) =>
      val cd = dut.clockDomain
      cd.waitActiveEdge(5)

      // Top uses fifoDepth = 64 -> W = log2Up(65) = 7: rxLevel = bits[6:0], txSpace = bits[13:7].
      def wm(a: Int): (Int, Int) = (a & 0x7F, (a >> 7) & 0x7F)   // (rxLevel, txSpace)
      def wmHex: String = f"${axiRead(m, 0x40)}%02X"

      cfgTiming(m)
      cfgSlave(s, 0x28)
      cd.waitActiveEdge(10)

      // Idle baseline: both FIFOs empty.
      assert(wm(axiRead(m, 0x40)) == (0, 64), s"baseline STATUS_FIFO=0x$wmHex, expected rxLevel=0 txSpace=64")

      // Preload per-byte accounting (not just the txFull boolean).
      pushTx(m, 0xDE); pushTx(m, 0xAD); pushTx(m, 0xBE)
      cd.waitActiveEdge(3)
      assert(wm(axiRead(m, 0x40)) == (0, 61), s"txSpace must drop by one per preloaded byte (STATUS_FIFO=0x$wmHex)")

      issueCmd(m, addr = 0x28, rw = false, byteCount = 3)
      waitForIdle(dut)
      cd.waitActiveEdge(5)
      assert(wm(axiRead(m, 0x40)) == (0, 64), s"txSpace must return to depth once the transfer consumed the preload (STATUS_FIFO=0x$wmHex)")
      assert(dut.slave.ram.getBigInt(2).toInt == 0xBE, "preloaded payload lost")

      // Read path: rxLevel counts bytes not yet popped and steps down per RX_DATA pop.
      dut.slave.ram.setBigInt(0, 0x11); dut.slave.ram.setBigInt(1, 0x22); dut.slave.ram.setBigInt(2, 0x33)
      axiWrite(s, 0x04, 0)                 // slave PTR = 0
      cd.waitActiveEdge(10)
      issueCmd(m, addr = 0x28, rw = true, byteCount = 3)
      waitForIdle(dut)
      cd.waitActiveEdge(5)
      assert(wm(axiRead(m, 0x40)) == (3, 64), s"rxLevel must report the 3 unread bytes (STATUS_FIFO=0x$wmHex)")

      // A watermark read is side-effect free: it must not pop RX data.
      for (_ <- 0 until 5) axiRead(m, 0x40)
      assert(wm(axiRead(m, 0x40))._1 == 3, s"reading STATUS_FIFO consumed an RX byte (STATUS_FIFO=0x$wmHex)")

      var rx = List.empty[Int]
      while (rx.size < 3) {
        val level = wm(axiRead(m, 0x40))._1     // firmware polls the watermark, then pops
        if (level > 0) {
          rx ::= (axiRead(m, 0x14) & 0xFF)
          val after = wm(axiRead(m, 0x40))._1
          assert(after == level - 1, s"rxLevel did not step down per pop ($level -> $after)")
        }
      }
      assert(rx.reverse == List(0x11, 0x22, 0x33), s"RX=${rx.reverse.map(v => f"0x$v%02X")}, expected List(0x11, 0x22, 0x33)")
      assert(wm(axiRead(m, 0x40)) == (0, 64), s"watermarks must be back to idle after draining (STATUS_FIFO=0x$wmHex)")

      assertWireClean(dut, starts = 2, stops = 2)
    }
  }
}
