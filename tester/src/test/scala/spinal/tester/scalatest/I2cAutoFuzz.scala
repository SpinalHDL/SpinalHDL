package spinal.tester.scalatest

import spinal.core._
import spinal.core.sim._
import spinal.sim._
import spinal.lib._
import spinal.lib.bus.bmb.{Bmb, BmbAccessParameter, BmbSourceParameter, BmbSlaveFactory}
import spinal.lib.com.i2c._
import org.scalatest.funsuite.AnyFunSuite
import scala.util.Random

/**
  * Randomized stress test for I2cAutoMaster + I2cAutoSlave.
  *
  * Register maps are instantiated at the TOP level: each core's io is bound
  * to a top-level Bmb slave port via driveFrom(BmbSlaveFactory). All firmware
  * interaction goes through those register buses (bmbWrite), mirroring real
  * software access.
  */
class I2cAutoFuzz extends AnyFunSuite {
  // Pinned SpinalSim seed: event scheduling is seed-dependent; a fixed seed
  // makes every failure replayable (skill: doSim(name, seed)).
  val SIM_SEED = 42424242

  class FuzzTop(support10bit: Boolean = false) extends Component {
    // Master CMD register layout is {nackLast, phase2, rw, addr[addrW-1:0]};
    // issueCmd needs the address width to pack it.
    val addrW: Int = if (support10bit) 10 else 7
    val master = new I2cAutoMaster(I2cAutoMaster.Config(fifoDepth = 64, support10bit = support10bit, timerWidth = 12))
    val slave  = new I2cAutoSlave(I2cAutoSlave.Config(validAddrs = (0 until 64).toSeq, support10bit = support10bit))

    val sclWire = master.io.i2c.scl.write && slave.io.i2c.scl.read
    master.io.i2c.scl.read := sclWire
    slave.io.i2c.scl.write := sclWire

    val sdaAnd = master.io.i2c.sda.write && slave.io.i2c.sda.read
    master.io.i2c.sda.read := sdaAnd
    slave.io.i2c.sda.write := sdaAnd

    // Publish internals for white-box probes (kept out of the library RTL)
    pubMaster(master); pubSlave(slave)

    // Register maps: top-level Bmb slave ports + factories bound to the cores
    val regBusParam = BmbAccessParameter(8, 32).addSources(1, BmbSourceParameter(contextWidth = 0, lengthWidth = 2)).toBmbParameter()
    val masterRegBus = spinal.lib.slave(Bmb(regBusParam))
    val slaveRegBus  = spinal.lib.slave(Bmb(regBusParam))
    val masterRegMap = BmbSlaveFactory(masterRegBus)
    val slaveRegMap  = BmbSlaveFactory(slaveRegBus)
    master.io.driveFrom(masterRegMap, 0)
    slave.io.driveFrom(slaveRegMap, 0)

    // Bmb register buses are top-level inputs: left undriven at elaboration;
    // tests drive them via bmbWrite.
    bmbMark(masterRegBus)
    bmbMark(slaveRegBus)
  }

  // Push a byte via the TX_DATA register (real firmware path)
  def pushTx(cd: ClockDomain, dut: FuzzTop, data: Int): Unit = {
    bmbWrite(dut.masterRegBus, 0x10, data, cd)
  }

  // Issue a command via the BYTE_COUNT/P2_BYTE_COUNT/CMD registers (atomic trigger)
  def issueCmd(cd: ClockDomain, dut: FuzzTop, addr: Int, rw: Boolean,
               phase2: Boolean = false, nackLast: Boolean = false,
               byteCount: Int, p2ByteCount: Int = 0): Unit = {
    bmbWrite(dut.masterRegBus, 0x04, byteCount, cd)
    bmbWrite(dut.masterRegBus, 0x0C, p2ByteCount, cd)
    val aW = dut.addrW
    val data = (if (nackLast) 1 else 0) << (aW + 2) |
               (if (phase2)   1 else 0) << (aW + 1) |
               (if (rw)       1 else 0) << aW |
               addr
    bmbWrite(dut.masterRegBus, 0x00, data, cd)
  }

  def waitForIdle(cd: ClockDomain, dut: FuzzTop, maxCycles: Int = 500000): Boolean = {
    var cycles = 0
    // A CMD write produces a 1-cycle trigger pulse; busy rises 1-2 cycles AFTER the
    // write handshake. Wait for the transfer to START before waiting for it to END.
    while (!dut.master.status.busy.toBoolean && cycles < maxCycles) {
      cd.waitActiveEdge()
      cycles += 1
    }
    while (dut.master.status.busy.toBoolean && cycles < maxCycles) {
      cd.waitActiveEdge()
      cycles += 1
    }
    // Extended settle: wait for STOP sequence + slave to exit frame
    cd.waitActiveEdge(50)
    cycles < maxCycles
  }

  def resetBetweenIter(cd: ClockDomain, dut: FuzzTop): Unit = {
    // Drain RX FIFO
    while (dut.master.rxFifo.io.pop.valid.toBoolean) {
      bmbRead(dut.masterRegBus, 0x14, cd)
    }
    // Wait for TX FIFO to drain (master should have consumed all)
    var waitTx = 0
    while (dut.master.txFifo.io.occupancy.toInt > 0 && waitTx < 2000) {
      cd.waitActiveEdge()
      waitTx += 1
    }
    // Extra settle for slave to fully exit frame
    cd.waitActiveEdge(30)
  }

  def drainRx(cd: ClockDomain, dut: FuzzTop): List[Int] = {
    var result = List.empty[Int]
    while (dut.master.rxFifo.io.pop.valid.toBoolean) {
      result ::= bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
    }
    result.reverse
  }

  // Helper: mark Bmb register-bus signals for simulation access
  def bmbMark(bus: Bmb): Unit = {
    bus.cmd.valid.simPublic(); bus.cmd.opcode.simPublic(); bus.cmd.address.simPublic()
    bus.cmd.length.simPublic(); bus.cmd.data.simPublic(); bus.cmd.mask.simPublic()
    bus.cmd.ready.simPublic()
    bus.rsp.valid.simPublic(); bus.rsp.ready.simPublic()
    bus.rsp.opcode.simPublic(); bus.rsp.data.simPublic()
  }

  // Helper: drive every Bmb pin Low once at sim start. Verilator (x-assign
  // unique) does not guarantee undriven top-level input pins start Low; a
  // born-High cmd.valid fires phantom writes with X-pattern data every edge
  // until first driven (root cause of the GAP6 flake, seed 1881676121).
  def initBmb(bus: Bmb): Unit = {
    bus.cmd.valid #= false
    bus.cmd.opcode #= 0
    bus.cmd.address #= 0
    bus.cmd.length #= 0
    bus.cmd.data #= 0
    bus.cmd.mask #= 0
    bus.rsp.ready #= false
  }

  def initBmbAll(dut: FuzzTop): Unit = {
    initBmb(dut.masterRegBus); initBmb(dut.slaveRegBus)
  }

  // Helper: full Bmb register read (handshake-complete), returns rsp.data.
  // Pops the master RX FIFO through its FUNCTIONAL interface (RX_DATA 0x14,
  // pop-on-read) instead of forcing internal nodes: the returned word is the
  // pre-pop head {valid[8], data[7:0]}, registered one cycle after the read
  // fires, while the pop itself happens on the accepted-read cycle.
  def bmbRead(bus: Bmb, addr: Int, cd: ClockDomain): Int = {
    // cmd.valid driven LAST: the sim thread drains the per-pin command buffer
    // on its own schedule; with valid first, an edge could fire the command
    // while other fields are still X (GAP6 flake root cause).
    bus.cmd.opcode  #= 0   // Bmb READ
    bus.cmd.address #= addr
    bus.cmd.length  #= 0
    bus.rsp.ready   #= true
    bus.cmd.valid   #= true
    cd.waitActiveEdge()
    var c = 0
    while (!bus.cmd.ready.toBoolean && c < 100) { cd.waitActiveEdge(); c += 1 }
    assert(c < 100, s"bmbRead: cmd not ready (addr=0x${addr.toHexString})")
    bus.cmd.valid   #= false
    cd.waitActiveEdge()
    val data = bus.rsp.data.toInt
    bus.rsp.ready   #= false
    cd.waitActiveEdge()
    data
  }

  // Helper: full Bmb register write (handshake-complete)
  def bmbWrite(bus: Bmb, addr: Int, data: Int, cd: ClockDomain): Unit = {
    // cmd.valid driven LAST, same race as bmbRead (see there).
    bus.cmd.opcode  #= 1   // Bmb WRITE
    bus.cmd.address #= addr
    bus.cmd.length  #= 0
    bus.cmd.data    #= data
    bus.cmd.mask    #= 0xF
    bus.rsp.ready   #= true
    bus.cmd.valid   #= true
    cd.waitActiveEdge()
    var c = 0
    while (!bus.cmd.ready.toBoolean && c < 100) { cd.waitActiveEdge(); c += 1 }
    assert(c < 100, s"bmbWrite: cmd not ready (addr=0x${addr.toHexString})")
    bus.cmd.valid   #= false
    c = 0
    while (!bus.rsp.valid.toBoolean && c < 100) { cd.waitActiveEdge(); c += 1 }
    assert(c < 100, s"bmbWrite: no rsp (addr=0x${addr.toHexString})")
    assert(bus.rsp.opcode.toInt === 0, s"bmbWrite: rsp error (addr=0x${addr.toHexString})")
    bus.rsp.ready   #= false
  }

  // Helper: write a register via the Bmb register bus
  def regWrite(dut: FuzzTop, isMaster: Boolean, addr: Int, data: Int): Unit = {
    val cd = dut.clockDomain
    // Offset whitelist per bus (see I2cRegMap in I2cAutoSim.scala): an unmapped Bmb
    // write is a silent no-op in RTL, which reads as a hung transfer.
    if (isMaster) I2cRegMap.master(addr) else I2cRegMap.slave(addr)
    bmbWrite(if (isMaster) dut.masterRegBus else dut.slaveRegBus, addr, data, cd)
  }

  // Configure master + slave timing via the register buses
  def cfgTiming(cd: ClockDomain, dut: FuzzTop): Unit = {
    regWrite(dut, isMaster = true,  addr = 0x28, data = 1)   // CFG_SAMPDIV
    regWrite(dut, isMaster = true,  addr = 0x30, data = 20)  // CFG_TLOW
    regWrite(dut, isMaster = true,  addr = 0x34, data = 20)  // CFG_THIGH
    regWrite(dut, isMaster = true,  addr = 0x38, data = 20)  // CFG_TBUF
    regWrite(dut, isMaster = false, addr = 0x1C, data = 1)   // CFG_SAMPDIV
  }

  // ---- simPublic taps -------------------------------------------------------
  // Published HERE (test sources) instead of in the RTL, so the library
  // files stay free of spinal.core.sim. Called from the test-top class
  // bodies (elaboration phase). Mirrors the set the RTL used to publish;
  private def pubMaster(m: I2cAutoMaster): Unit = {
    m.status.busy.simPublic(); m.status.errCode.simPublic(); m.status.aborted.simPublic()
    m.txFifo.io.pop.valid.simPublic(); m.txFifo.io.pop.payload.simPublic(); m.txFifo.io.occupancy.simPublic()
    m.rxFifo.io.pop.valid.simPublic(); m.rxFifo.io.pop.payload.simPublic(); m.rxFifo.io.occupancy.simPublic()
    m.fsm.bitPos.simPublic(); m.fsm.byteNum.simPublic(); m.fsm.rxStretch.simPublic()
  }

  private def pubSlave(s: I2cAutoSlave): Unit = {
    s.stretchActive.simPublic()
    s.intr.flags.simPublic()
    s.dataPtr.simPublic(); s.ram.simPublic()
    s.tenBitUpper.simPublic(); s.addrByteIdx.simPublic()
    s.hasStarted.simPublic(); s.inFrame.simPublic()
    s.sdaOut.simPublic(); s.bitPos.simPublic(); s.inAck.simPublic()
    s.rxAccum.simPublic(); s.wasAddressed.simPublic(); s.isRead.simPublic()
  }

  test("I2cAuto fuzz: 100 random writes") {
    val rng = new Random(42L)
    var failures = 0

    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new FuzzTop()).doSim("I2cAutoFuzz", SIM_SEED) { dut =>
      val cd = dut.clockDomain
      cd.forkStimulus(10 ns)
      initBmbAll(dut)

      cfgTiming(cd, dut)
      regWrite(dut, isMaster = false, addr = 0x00, data = ((1 << 7) | 0x28))
      cd.waitActiveEdge(10)

      for (iter <- 1 to 100) {
        val len = 1 + rng.nextInt(32)  // 1..32 for speed
        val firstByte = rng.nextInt(256)

        // Reset slave pointer
        regWrite(dut, isMaster = false, addr = 0x04, data = 0)
        cd.waitActiveEdge(5)

        // Push data: first byte is known, rest are random
        pushTx(cd, dut, firstByte)
        for (_ <- 1 until len) {
          pushTx(cd, dut, rng.nextInt(256))
        }

        // Trigger write
        issueCmd(cd, dut, addr = 0x28, rw = false, byteCount = len)

        // Wait
        val ok = waitForIdle(cd, dut)
        if (!ok) {
          failures += 1
          if (failures <= 3) println(s"  iter=$iter len=$len TIMEOUT")
        }

        val err = dut.master.status.errCode.toInt
        if (err != 0) {
          failures += 1
          if (failures <= 3) println(s"  iter=$iter len=$len ERR=$err")
        }

        // Spot-check: first byte in slave RAM[0]
        val r0 = dut.slave.ram.getBigInt(0).toInt
        if (r0 != firstByte) {
          failures += 1
          if (failures <= 5) println(s"  iter=$iter len=$len r0=0x${r0.toHexString} exp=0x${firstByte.toHexString}")
        }

        // Cleanup between iterations
        resetBetweenIter(cd, dut)
      }

      assert(failures == 0, s"$failures/100 write iterations failed")
    }
  }

  test("I2cAuto fuzz: 50 random reads") {
    val rng = new Random(777L)
    var failures = 0

    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new FuzzTop()).doSim("I2cAutoFuzz", SIM_SEED) { dut =>
      val cd = dut.clockDomain
      cd.forkStimulus(10 ns)
      initBmbAll(dut)

      cfgTiming(cd, dut)
      regWrite(dut, isMaster = false, addr = 0x00, data = ((1 << 7) | 0x28))
      cd.waitActiveEdge(10)

      for (iter <- 1 to 50) {
        val len = 1 + rng.nextInt(16)  // 1..16 for speed
        val expectedFirst = rng.nextInt(256)
        // Reserved bit (F-M7): both values must behave identically - the
        // master always NACKs the last read byte before STOP.
        val nackLast = rng.nextBoolean()

        // Pre-load slave RAM with identifiable pattern
        for (i <- 0 until 64) {
          dut.slave.ram.setBigInt(i, if (i == 0) expectedFirst else 0xFF)
        }
        regWrite(dut, isMaster = false, addr = 0x04, data = 0)
        cd.waitActiveEdge(5)

        // Trigger read
        issueCmd(cd, dut, addr = 0x28, rw = true, nackLast = nackLast, byteCount = len)

        // Per-iteration failure tracking: one bad iteration counts as 1,
        // regardless of how many sub-checks (timeout/err/rx) it trips.
        var bad = false
        val ok = waitForIdle(cd, dut)
        if (!ok) { bad = true; if (failures <= 3) println(s"  iter=$iter len=$len nl=$nackLast TIMEOUT") }

        val err = dut.master.status.errCode.toInt
        if (err != 0) { bad = true; if (failures <= 3) println(s"  iter=$iter len=$len nl=$nackLast ERR=$err") }

        val rx = drainRx(cd, dut)
        // Full-payload check (#23): exact length, first byte = pattern seed,
        // every remaining byte = 0xFF (the RAM fill for slots 1..63).
        if (rx.size != len || rx.head != expectedFirst || rx.drop(1).exists(_ != 0xFF)) {
          bad = true
          if (failures <= 5) println(s"  iter=$iter len=$len nl=$nackLast got=${rx.take(8).map(b => f"0x$b%02X").mkString(",")}... count=${rx.size} expHead=0x${expectedFirst.toHexString}")
        }

        if (bad) failures += 1

        // Cleanup between iterations
        resetBetweenIter(cd, dut)
      }

      // Root cause of the former ~1/50 flake was a slave-side STOP-mask bug
      // (slave re-armed next data bit after master NACK, holding SDA Low
      // through the STOP edge). Fixed via masterNack flag -> zero tolerance.
      assert(failures == 0, s"$failures/50 read iterations failed")
    }
  }

  // Previously ignored due to dataPtr inter-iteration state leak from
  // #=-poking an active register. Now the dataPtr reset goes through the
  // register bus (proper PTR load pulse), so the test is re-enabled.
  test("I2cAuto fuzz: 20 random composite (write+read RESTART)") {
    val rng = new Random(31415L)
    var failures = 0

    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new FuzzTop()).doSim("I2cAutoFuzz", SIM_SEED) { dut =>
      val cd = dut.clockDomain
      cd.forkStimulus(10 ns)
      initBmbAll(dut)

      cfgTiming(cd, dut)
      regWrite(dut, isMaster = false, addr = 0x00, data = ((1 << 7) | 0x28))
      cd.waitActiveEdge(10)

      for (iter <- 1 to 20) {
        val wLen = 1 + rng.nextInt(8)   // write 1-8 bytes
        val rLen = 1 + rng.nextInt(8)   // read 1-8 bytes
        val writeData = (0 until wLen).map(_ => rng.nextInt(256))
        val readExpect = (0 until rLen).map(_ => rng.nextInt(256))

        // Pre-load slave RAM:
        // Positions 0..wLen-1: will be overwritten by write phase
        // Positions wLen..wLen+rLen-1: read source (pre-loaded)
        for (i <- 0 until 64) {
          val v = if (i >= wLen && i < wLen + rLen) readExpect(i - wLen) else 0x00
          dut.slave.ram.setBigInt(i, v)
        }
        regWrite(dut, isMaster = false, addr = 0x04, data = 0)
        cd.waitActiveEdge(5)

        // Push write data
        for (d <- writeData) {
          pushTx(cd, dut, d)
        }

        // Trigger composite
        issueCmd(cd, dut, addr = 0x28, rw = false, phase2 = true, nackLast = true,
                 byteCount = wLen, p2ByteCount = rLen)

        val ok = waitForIdle(cd, dut)
        if (!ok) {
          failures += 1
          if (failures <= 3) println(s"  iter=$iter w=$wLen r=$rLen TIMEOUT")
        }

        val err = dut.master.status.errCode.toInt
        if (err != 0) {
          failures += 1
          if (failures <= 3) println(s"  iter=$iter w=$wLen r=$rLen ERR=$err")
        }

        // Verify read data
        val rx = drainRx(cd, dut)
        if (rx.size != rLen) {
          failures += 1
          if (failures <= 5) println(s"  iter=$iter w=$wLen r=$rLen rxCount=${rx.size} exp=$rLen")
        } else {
          val mismatches = rx.zip(readExpect).count { case (a, b) => a != b }
          if (mismatches > 0) {
            failures += 1
            if (failures <= 5) println(s"  iter=$iter w=$wLen r=$rLen mismatches=$mismatches rx=${rx.take(3)} exp=${readExpect.take(3)}")
          }
        }

        // Verify write phase landed in RAM[0..wLen-1] (pins F-T4: a master
        // that silently drops the write phase would otherwise pass this test)
        for (i <- 0 until wLen) {
          val got = dut.slave.ram.getBigInt(i).toInt
          if (got != writeData(i)) {
            failures += 1
            if (failures <= 5) println(s"  iter=$iter w=$wLen r=$rLen RAM[$i]=0x${got.toHexString} exp=0x${writeData(i).toHexString}")
          }
        }

        // Cleanup between iterations
        resetBetweenIter(cd, dut)
      }

      assert(failures == 0, s"$failures/20 composite iterations failed")
    }
  }

  // Reverse-direction composite: READ first (byteCount), then RESTART, then WRITE (p2ByteCount).
  // Slave model: dataPtr starts at 0; the read phase streams RAM[0..rLen-1] and
  // advances dataPtr; the write phase stores into RAM[rLen..rLen+wLen-1].
  // Pins the phantom-pop / dataPtr-desync class in the read->write direction
  // (the write->read direction is covered above).
  test("I2cAuto fuzz: 20 random reverse composite (read+write RESTART)") {
    val rng = new Random(2718L)
    var failures = 0

    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new FuzzTop()).doSim("I2cAutoFuzz", SIM_SEED) { dut =>
      val cd = dut.clockDomain
      cd.forkStimulus(10 ns)
      initBmbAll(dut)

      cfgTiming(cd, dut)
      regWrite(dut, isMaster = false, addr = 0x00, data = ((1 << 7) | 0x28))
      cd.waitActiveEdge(10)

      for (iter <- 1 to 20) {
        val rLen = 1 + rng.nextInt(8)   // read 1-8 bytes (phase 1)
        val wLen = 1 + rng.nextInt(8)   // write 1-8 bytes (phase 2)
        val readExpect = (0 until rLen).map(_ => rng.nextInt(256))
        val writeData  = (0 until wLen).map(_ => rng.nextInt(256))

        // Pre-load read source at RAM[0..rLen-1]; poison the rest so a
        // mis-framed read cannot accidentally match.
        for (i <- 0 until 64) {
          val v = if (i < rLen) readExpect(i) else 0xEE
          dut.slave.ram.setBigInt(i, v)
        }
        regWrite(dut, isMaster = false, addr = 0x04, data = 0)
        cd.waitActiveEdge(5)

        // Push the write-phase data (consumed after the RESTART)
        for (d <- writeData) {
          pushTx(cd, dut, d)
        }

        // Trigger reverse composite: rw=true selects the read phase first
        issueCmd(cd, dut, addr = 0x28, rw = true, phase2 = true, nackLast = true,
                 byteCount = rLen, p2ByteCount = wLen)

        var bad = false
        val ok = waitForIdle(cd, dut)
        if (!ok) { bad = true; if (failures <= 3) println(s"  iter=$iter r=$rLen w=$wLen TIMEOUT") }

        val err = dut.master.status.errCode.toInt
        if (err != 0) { bad = true; if (failures <= 3) println(s"  iter=$iter r=$rLen w=$wLen ERR=$err") }

        // Verify phase-1 read data
        val rx = drainRx(cd, dut)
        if (rx.size != rLen) {
          bad = true
          if (failures <= 5) println(s"  iter=$iter r=$rLen w=$wLen rxCount=${rx.size} exp=$rLen")
        } else {
          val mm = rx.zip(readExpect).count { case (a, b) => a != b }
          if (mm > 0) {
            bad = true
            if (failures <= 5) println(s"  iter=$iter r=$rLen w=$wLen rxMM=$mm rx=${rx.take(3)} exp=${readExpect.take(3)}")
          }
        }

        // Verify phase-2 write landed at RAM[rLen..rLen+wLen-1] (dataPtr continued)
        for (i <- 0 until wLen) {
          val got = dut.slave.ram.getBigInt(rLen + i).toInt
          if (got != writeData(i)) {
            bad = true
            if (failures <= 5) println(s"  iter=$iter r=$rLen w=$wLen RAM[${rLen + i}]=0x${got.toHexString} exp=0x${writeData(i).toHexString}")
          }
        }

        if (bad) failures += 1
        resetBetweenIter(cd, dut)
      }

      assert(failures == 0, s"$failures/20 reverse-composite iterations failed")
    }
  }

  // Pure write transfers with the nackLast flag randomly toggled. In write mode
  // the master receives no data bytes, so nackLast must be strictly inert -
  // this pins that property and verifies the FULL payload (not just RAM[0]).
  test("I2cAuto fuzz: 50 random writes, nackLast toggled") {
    val rng = new Random(9973L)
    var failures = 0

    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new FuzzTop()).doSim("I2cAutoFuzz", SIM_SEED) { dut =>
      val cd = dut.clockDomain
      cd.forkStimulus(10 ns)
      initBmbAll(dut)

      cfgTiming(cd, dut)
      regWrite(dut, isMaster = false, addr = 0x00, data = ((1 << 7) | 0x28))
      cd.waitActiveEdge(10)

      for (iter <- 1 to 50) {
        val len = 1 + rng.nextInt(16)
        val nackLast = rng.nextBoolean()
        val writeData = (0 until len).map(_ => rng.nextInt(256))

        regWrite(dut, isMaster = false, addr = 0x04, data = 0)
        cd.waitActiveEdge(5)

        for (d <- writeData) {
          pushTx(cd, dut, d)
        }

        issueCmd(cd, dut, addr = 0x28, rw = false, nackLast = nackLast, byteCount = len)

        var bad = false
        val ok = waitForIdle(cd, dut)
        if (!ok) { bad = true; if (failures <= 3) println(s"  iter=$iter len=$len nl=$nackLast TIMEOUT") }

        val err = dut.master.status.errCode.toInt
        if (err != 0) { bad = true; if (failures <= 3) println(s"  iter=$iter len=$len nl=$nackLast ERR=$err") }

        // Full-payload verification
        for (i <- 0 until len) {
          val got = dut.slave.ram.getBigInt(i).toInt
          if (got != writeData(i)) {
            bad = true
            if (failures <= 5) println(s"  iter=$iter len=$len nl=$nackLast RAM[$i]=0x${got.toHexString} exp=0x${writeData(i).toHexString}")
          }
        }

        if (bad) failures += 1
        resetBetweenIter(cd, dut)
      }

      assert(failures == 0, s"$failures/50 nackLast-toggled write iterations failed")
    }
  }

  // 10-bit traffic (conformance map F-T5): the fuzz suite was 7-bit-only,
  // so the 10-bit read chain (master Fig 15 frame, slave A3 state) was
  // invisible to randomization. Random write+read composites through a
  // 10-bit master+slave; verifies BOTH phases (write RAM readback included).
  test("I2cAuto fuzz: 20 random 10-bit composite (write+read RESTART)") {
    val rng = new Random(10204L)
    var failures = 0

    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new FuzzTop(support10bit = true)).doSim("I2cAutoFuzz", SIM_SEED) { dut =>
      val cd = dut.clockDomain
      cd.forkStimulus(10 ns)
      initBmbAll(dut)

      cfgTiming(cd, dut)
      // 10-bit address 0x1BC: ADDR register is {matchEn[10], addr[9:0]}
      regWrite(dut, isMaster = false, addr = 0x00, data = ((1 << 10) | 0x1BC))
      cd.waitActiveEdge(10)

      for (iter <- 1 to 20) {
        val wLen = 1 + rng.nextInt(8)   // write 1-8 bytes
        val rLen = 1 + rng.nextInt(8)   // read 1-8 bytes
        val writeData = (0 until wLen).map(_ => rng.nextInt(256))
        val readExpect = (0 until rLen).map(_ => rng.nextInt(256))

        for (i <- 0 until 64) {
          val v = if (i >= wLen && i < wLen + rLen) readExpect(i - wLen) else 0x00
          dut.slave.ram.setBigInt(i, v)
        }
        regWrite(dut, isMaster = false, addr = 0x04, data = 0)
        cd.waitActiveEdge(5)

        for (d <- writeData) { pushTx(cd, dut, d) }

        issueCmd(cd, dut, addr = 0x1BC, rw = false, phase2 = true, nackLast = true,
                 byteCount = wLen, p2ByteCount = rLen)

        var bad = false
        val ok = waitForIdle(cd, dut)
        if (!ok) { bad = true; if (failures <= 3) println(s"  iter=$iter w=$wLen r=$rLen TIMEOUT") }

        val err = dut.master.status.errCode.toInt
        if (err != 0) { bad = true; if (failures <= 3) println(s"  iter=$iter w=$wLen r=$rLen ERR=$err") }

        // Read phase: exact payload
        val rx = drainRx(cd, dut)
        if (rx.size != rLen || rx.zip(readExpect).exists { case (a, b) => a != b }) {
          bad = true
          if (failures <= 5) println(s"  iter=$iter w=$wLen r=$rLen rx=${rx.take(4)} exp=${readExpect.take(4)}")
        }
        // Write phase: RAM readback (pins F-T4 for the new 10-bit test)
        for (i <- 0 until wLen) {
          val got = dut.slave.ram.getBigInt(i).toInt
          if (got != writeData(i)) {
            bad = true
            if (failures <= 5) println(s"  iter=$iter w=$wLen r=$rLen RAM[$i]=0x${got.toHexString} exp=0x${writeData(i).toHexString}")
          }
        }

        if (bad) failures += 1
        resetBetweenIter(cd, dut)
      }

      assert(failures == 0, s"$failures/20 10-bit composite iterations failed")
    }
  }
}
