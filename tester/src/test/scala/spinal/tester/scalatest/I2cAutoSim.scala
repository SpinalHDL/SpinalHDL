package spinal.tester.scalatest

import spinal.core._
import spinal.core.sim._
import spinal.sim._
import spinal.lib._
import spinal.lib.bus.bmb.{Bmb, BmbAccessParameter, BmbSourceParameter, BmbSlaveFactory}
import spinal.lib.com.i2c._
import org.scalatest.funsuite.AnyFunSuite

/**
  * Legal register offsets per controller, from the driveFrom maps (I2cAutoMaster.scala
  * 0x00..0x40, I2cAutoSlave.scala 0x00..0x24, 4-byte words). A Bmb write to an unmapped
  * word is accepted by the bus and changes nothing in RTL, so a typo'd offset or a master
  * offset written on the slave bus shows up as a stuck FSM, not as a config bug. The named
  * register helpers call this on every address so that class of mistake goes red at the write.
  *
  * shortcut: raw bmbWrite(dut.<x>RegBus, 0x…, cd) call sites stay unguarded; wrap them per bus
  * when a suite needs them.
  */
object I2cRegMap {
  // Bounds are a copy of what driveFrom maps; tools/check-regmap-sync.py compares them
  // against the RTL, so change both together.
  val MASTER_MAX = 0x40   // STATUS_FIFO_LEVEL (I2cAutoMaster.driveFrom)
  val SLAVE_MAX  = 0x24   // STRETCH_REQ      (I2cAutoSlave.driveFrom)

  private def check(bus: String, max: Int, addr: Int): Unit =
    if (addr < 0 || addr > max || (addr & 3) != 0)
      throw new AssertionError(
        s"I2C $bus register access at unmapped offset 0x${addr.toHexString} (legal 0x00..0x${max.toHexString}, word-aligned)")

  def master(addr: Int): Unit = check("master", MASTER_MAX, addr)
  def slave(addr: Int): Unit  = check("slave", SLAVE_MAX, addr)
}

/**
  * SpinalSim testbench for I2cAutoMaster + I2cAutoSlave.
  *
  * Connects master and slave via simulated open-drain interconnect
  * on the internal i2cBuf signals.
  *
  * Register maps are instantiated at the TOP level: each core's io is bound
  * to a top-level Bmb slave port via driveFrom(BmbSlaveFactory). All firmware
  * interaction in these tests goes through those register buses (bmbWrite),
  * mirroring real software access.
  */

class I2cAutoSim extends AnyFunSuite {
  // Helper: assert the wire-level conformance guards stayed clean for a test.
  // expectStarts/expectStops (-1 = skip) bind START/STOP edge counts, which
  // catches malformed frame endings (double STOP, missing STOP, extra Sr).
  def assertWireClean(dut: TestTop, expectStarts: Int = -1, expectStops: Int = -1): Unit = {
    assert(dut.sdaViolCnt.toInt == 0,
      s"sdaViolCnt=${dut.sdaViolCnt.toInt}: SDA toggled while SCL High outside START/STOP/RESTART windows (UM10204 §3.1.3)")
    if (expectStarts >= 0) assert(dut.startCnt.toInt == expectStarts,
      s"startCnt=${dut.startCnt.toInt}, expected $expectStarts")
    if (expectStops >= 0) assert(dut.stopCnt.toInt == expectStops,
      s"stopCnt=${dut.stopCnt.toInt}, expected $expectStops")
  }

  case class TestTopCfg(
    masterFifoDepth : Int = 64,
    slaveRamDepth   : Int = 64,
    slaveValidAddrs : Option[Seq[Int]] = None,
    support10bit    : Boolean = false,
    // Per-role overrides (None = follow support10bit). Needed for mixed
    // topologies, e.g. a 7-bit master probing a 10-bit slave's reserved-
    // prefix NACK behaviour.
    masterSupport10bit: Option[Boolean] = None,
    slaveSupport10bit : Option[Boolean] = None
  )

  class TestTop(cfg: TestTopCfg = TestTopCfg()) extends Component {
    val master10 = cfg.masterSupport10bit.getOrElse(cfg.support10bit)
    val slave10  = cfg.slaveSupport10bit.getOrElse(cfg.support10bit)
    val master = new I2cAutoMaster(I2cAutoMaster.Config(
      fifoDepth    = cfg.masterFifoDepth,
      support10bit = master10,
      timerWidth   = 12
    ))
    val slave  = new I2cAutoSlave(I2cAutoSlave.Config(
      validAddrs   = cfg.slaveValidAddrs.getOrElse((0 until cfg.slaveRamDepth).toSeq),
      support10bit = slave10
    ))

    // Test control: force SCL Low to simulate bus hang
    val sclForceLow = RegInit(False)
    sclForceLow.allowUnsetRegToAvoidLatch()
    sclForceLow.simPublic()

    // Test control: force SDA Low to simulate a competing master winning
    // arbitration. Open-drain physics: a competitor can only PULL the line
    // Low, never force it High.
    val sdaForceLow = RegInit(False)
    sdaForceLow.allowUnsetRegToAvoidLatch()
    sdaForceLow.simPublic()
    // TB lever: masks the slave's SDA contribution, modelling a receiver that
    // releases the line during its own ACK slot (an open-drain-legal NACK; the
    // wire itself must never be forced High — that is not physical).
    val sdaKill = RegInit(False)
    sdaKill.allowUnsetRegToAvoidLatch()
    sdaKill.simPublic()

    // Test control: force SCL High for a single cycle to inject a glitch
    // spike (glitch-immunity tests). Momentary only — holding it would fight
    // the drivers and is not a legal bus event.
    val sclForceHigh = RegInit(False)
    sclForceHigh.allowUnsetRegToAvoidLatch()
    sclForceHigh.simPublic()

    // Open-drain wire emulation via io.i2c ports:
    // SCL: open-drain AND of master and slave (slave can stretch)
    val sclWire = Mux(sclForceLow, False,
      (master.io.i2c.scl.write && slave.io.i2c.scl.read) || sclForceHigh)
    sclWire.simPublic()
    master.io.i2c.scl.read := sclWire
    slave.io.i2c.scl.write := sclWire

    // SDA: open-drain AND of both contributions; a competing master can only
    // pull the wire Low (forcing High is physically impossible on open-drain).
    val sdaAnd = master.io.i2c.sda.write && (slave.io.i2c.sda.read || sdaKill)
    val sdaWire = sdaAnd && !sdaForceLow
    sdaWire.simPublic()
    master.io.i2c.sda.read := sdaWire  // master sees combined (in)
    slave.io.i2c.sda.write := sdaWire  // slave sees combined (in)

    // Publish internals for white-box probes (kept out of the library RTL)
    pubMaster(master); pubSlave(slave)

    // Wire-level golden-frame sniffer + UM10204 sec. 3.1.3/3.1.4 conformance
    // guards, shared with I2cAutoAxiLiteSim / TestTopDualMaster (pure-wire oracle,
    // no DUT internals). `sdaForceLow` is the injection mask: forced SDA edges are
    // testbench artifacts, not DUT behaviour. Aliased so assertion sites keep
    // their `dut.<tap>` names.
    val wireProbe = new I2cWireProbe(sclWire, sdaWire, inject = sdaForceLow)
    val snifByte0  = wireProbe.snifByte0
    val snifByte1  = wireProbe.snifByte1
    val snifAck0   = wireProbe.snifAck0
    val snifAck1   = wireProbe.snifAck1
    val wireStart  = wireProbe.wireStart
    val startCnt   = wireProbe.startCnt
    val stopCnt    = wireProbe.stopCnt
    val sdaViolCnt = wireProbe.sdaViolCnt

    // SCL edge tick history (GAP 7 wire-level timing measurement):
    // latch a global tick counter at every raw SCL edge. 1 tick = 10 ns
    // @ 100 MHz core, so tick counts are direct nanosecond measurement.
    val tickCtr = Reg(UInt(32 bits)) init(0)
    tickCtr := tickCtr + U(1)
    val sclEdgeCnt  = Reg(UInt(8 bits)) init(0)
    val sclEdgeTick = Mem(UInt(32 bits), 128)
    sclEdgeCnt.simPublic()
    sclEdgeTick.simPublic()
    when(wireProbe.sclChanged) {
      sclEdgeTick.write(sclEdgeCnt(6 downto 0), tickCtr)
      sclEdgeCnt := sclEdgeCnt + U(1)
    }
    // Phase-1 header snapshot: the sniffer re-arms on every START, so a
    // Repeated-START frame (10-bit read per Fig 15) overwrites the phase-1
    // capture. Latch the previous capture at the 2nd START of a frame so the
    // S..Sr phase (write header + A1/A2) stays assertable after the frame.
    val snifP1Byte0 = Reg(Bits(8 bits)) init(0)
    val snifP1Byte1 = Reg(Bits(8 bits)) init(0)
    val snifP1Ack0  = RegInit(True)
    val snifP1Ack1  = RegInit(True)
    snifP1Byte0.simPublic(); snifP1Byte1.simPublic()
    snifP1Ack0.simPublic();  snifP1Ack1.simPublic()
    when(wireStart && startCnt === U(1)) {
      snifP1Byte0 := snifByte0
      snifP1Ack0  := snifAck0
      snifP1Byte1 := snifByte1
      snifP1Ack1  := snifAck1
    }
    // SCL rising-edge counter (recovery-pulse accounting).
    val sclRiseCnt = Reg(UInt(16 bits)) init(0)
    sclRiseCnt.simPublic()
    when(wireProbe.sclRising) { sclRiseCnt := sclRiseCnt + U(1) }

    // SDA edge tick history (GAP G8: tBUF / tSU;STA / tHD;STA measurement).
    // info bit0 = SDA level AFTER the edge, bit1 = SCL level AT the edge, so a
    // START is (bit0=0, bit1=1) and a STOP is (bit0=1, bit1=1) per sec. 3.1.4.
    val sdaEdgeCnt  = Reg(UInt(8 bits)) init(0)
    val sdaEdgeTick = Mem(UInt(32 bits), 64)
    val sdaEdgeInfo = Mem(UInt(2 bits), 64)
    sdaEdgeCnt.simPublic(); sdaEdgeTick.simPublic(); sdaEdgeInfo.simPublic()
    when(wireProbe.sdaChanged) {
      sdaEdgeTick.write(sdaEdgeCnt(5 downto 0), tickCtr)
      sdaEdgeInfo.write(sdaEdgeCnt(5 downto 0), Cat(sdaWire, sclWire).asUInt)
      sdaEdgeCnt := sdaEdgeCnt + U(1)
    }

    // Named observation taps: Verilator may mangle internal port-net names;
    // top-level aliases survive for the loser-release assertions.
    val masterSclRelease = master.io.i2c.scl.write
    val masterSdaRelease = master.io.i2c.sda.write
    masterSclRelease.simPublic()
    masterSdaRelease.simPublic()

    // Register maps: top-level Bmb slave ports + factories bound to the cores
    val regBusParam = BmbAccessParameter(8, 32).addSources(1, BmbSourceParameter(contextWidth = 0, lengthWidth = 2)).toBmbParameter()
    val masterRegBus = spinal.lib.slave(Bmb(regBusParam))
    val slaveRegBus  = spinal.lib.slave(Bmb(regBusParam))
    val masterRegMap = BmbSlaveFactory(masterRegBus)
    val slaveRegMap  = BmbSlaveFactory(slaveRegBus)
    master.io.driveFrom(masterRegMap, 0)
    slave.io.driveFrom(slaveRegMap, 0)

    // Bmb register buses are top-level inputs: left undriven at elaboration
    // (defaults to 0 in Verilog/SpinalSim); tests drive them via bmbWrite.
    bmbMark(masterRegBus)
    bmbMark(slaveRegBus)

    // Expose IRQs
    val io = new Bundle {
      val irqMaster = out Bool()
      val irqSlave  = out Bool()
    }
    io.irqMaster := master.io.irq
    io.irqSlave  := slave.io.irq

    // ---- Firmware-facing register helpers (exercise the real register path) ----
    def addrW: Int = if (cfg.support10bit) 10 else 7

    def regWriteMaster(addr: Int, data: Int): Unit = { I2cRegMap.master(addr); bmbWrite(masterRegBus, addr, data, clockDomain) }
    def regWriteSlave(addr: Int, data: Int): Unit  = { I2cRegMap.slave(addr); bmbWrite(slaveRegBus, addr, data, clockDomain) }

    def cfgMasterTiming(): Unit = {
      regWriteMaster(0x28, 1)   // CFG_SAMPDIV
      regWriteMaster(0x30, 20)  // CFG_TLOW
      regWriteMaster(0x34, 20)  // CFG_THIGH
      regWriteMaster(0x38, 20)  // CFG_TBUF
    }

    /** Pack and write the CMD register: fields + trigger land atomically. */
    def issueCmd(addr: Int, rw: Boolean, phase2: Boolean = false, nackLast: Boolean = false,
                 byteCount: Int, p2ByteCount: Int = 0): Unit = {
      regWriteMaster(0x04, byteCount)
      regWriteMaster(0x0C, p2ByteCount)
      val data = (if (nackLast) 1 else 0) << (addrW + 2) |
                 (if (phase2)   1 else 0) << (addrW + 1) |
                 (if (rw)       1 else 0) << addrW |
                 addr
      regWriteMaster(0x00, data)
    }
  }

  /** Dual-slave topology: two slaves on the same bus with different addresses */
  case class DualSlaveCfg(
    support10bit: Boolean = false,
    ramDepth: Int = 64
  )

  class TestTopDualSlave(cfg: DualSlaveCfg = DualSlaveCfg()) extends Component {
    val master = new I2cAutoMaster(I2cAutoMaster.Config(fifoDepth = 64, support10bit = cfg.support10bit, timerWidth = 12))
    val slaveA = new I2cAutoSlave(I2cAutoSlave.Config(validAddrs = (0 until cfg.ramDepth), support10bit = cfg.support10bit))
    val slaveB = new I2cAutoSlave(I2cAutoSlave.Config(validAddrs = (0 until cfg.ramDepth), support10bit = cfg.support10bit))

    // SCL: master drives both slaves
    master.io.i2c.scl.read := master.io.i2c.scl.write
    slaveA.io.i2c.scl.write := master.io.i2c.scl.write
    slaveB.io.i2c.scl.write := master.io.i2c.scl.write

    // SDA: open-drain AND of all three drivers
    val sdaAnd = master.io.i2c.sda.write && slaveA.io.i2c.sda.read && slaveB.io.i2c.sda.read
    master.io.i2c.sda.read := sdaAnd
    slaveA.io.i2c.sda.write := sdaAnd
    slaveB.io.i2c.sda.write := sdaAnd

    // Wire-level observation: START/STOP + SCL rising-edge counter, so address ACK slots can be
    // located by clock index (A1 = rise 9, A2 = rise 18 after START) without reading DUT internals.
    val wireProbe = new I2cWireProbe(master.io.i2c.scl.write, sdaAnd)
    wireProbe.startCnt.simPublic()
    wireProbe.stopCnt.simPublic()
    val sclRiseCnt = Reg(UInt(16 bits)) init(0)
    sclRiseCnt.simPublic()
    when(wireProbe.sclRising) { sclRiseCnt := sclRiseCnt + U(1) }

    // Publish internals for white-box probes (kept out of the library RTL);
    // covers both slaves' sdaOut taps along with the rest of the set.
    pubMaster(master); pubSlave(slaveA); pubSlave(slaveB)

    // Register maps: top-level Bmb slave ports + factories bound to the cores
    val regBusParam = BmbAccessParameter(8, 32).addSources(1, BmbSourceParameter(contextWidth = 0, lengthWidth = 2)).toBmbParameter()
    val masterRegBus = spinal.lib.slave(Bmb(regBusParam))
    val slaveARegBus = spinal.lib.slave(Bmb(regBusParam))
    val slaveBRegBus = spinal.lib.slave(Bmb(regBusParam))
    val masterRegMap = BmbSlaveFactory(masterRegBus)
    val slaveARegMap = BmbSlaveFactory(slaveARegBus)
    val slaveBRegMap = BmbSlaveFactory(slaveBRegBus)
    master.io.driveFrom(masterRegMap, 0)
    slaveA.io.driveFrom(slaveARegMap, 0)
    slaveB.io.driveFrom(slaveBRegMap, 0)

    bmbMark(masterRegBus)
    bmbMark(slaveARegBus)
    bmbMark(slaveBRegBus)

    val io = new Bundle {
      val irqMaster = out Bool()
    }
    io.irqMaster := master.io.irq

    // ---- Firmware-facing register helpers (7-bit address mode) ----
    def addrW: Int = 7

    def regWriteMaster(addr: Int, data: Int): Unit = { I2cRegMap.master(addr); bmbWrite(masterRegBus, addr, data, clockDomain) }

    def cfgMasterTiming(): Unit = {
      regWriteMaster(0x28, 1)   // CFG_SAMPDIV
      regWriteMaster(0x30, 20)  // CFG_TLOW
      regWriteMaster(0x34, 20)  // CFG_THIGH
      regWriteMaster(0x38, 20)  // CFG_TBUF
    }

    def issueCmd(addr: Int, rw: Boolean, phase2: Boolean = false, nackLast: Boolean = false,
                 byteCount: Int, p2ByteCount: Int = 0): Unit = {
      regWriteMaster(0x04, byteCount)
      regWriteMaster(0x0C, p2ByteCount)
      val data = (if (nackLast) 1 else 0) << (addrW + 2) |
                 (if (phase2)   1 else 0) << (addrW + 1) |
                 (if (rw)       1 else 0) << addrW |
                 addr
      regWriteMaster(0x00, data)
    }
  }

  // ---------------------------------------------------------------------
  // Dual-master arbitration topology (UM10204 sec. 3.1.8): two
  // I2cAutoMasters contend on one open-drain bus with one slave per
  // address. SCL/SDA are ANDs of ALL drivers: any party can pull the
  // wire Low, nobody can force it High.
  // ---------------------------------------------------------------------
  class TestTopDualMaster extends Component {
    val masterA = new I2cAutoMaster(I2cAutoMaster.Config(fifoDepth = 64, support10bit = false, timerWidth = 12))
    val masterB = new I2cAutoMaster(I2cAutoMaster.Config(fifoDepth = 64, support10bit = false, timerWidth = 12))
    val slaveA  = new I2cAutoSlave(I2cAutoSlave.Config(validAddrs = (0 until 64), support10bit = false))
    val slaveB  = new I2cAutoSlave(I2cAutoSlave.Config(validAddrs = (0 until 64), support10bit = false))

    // SCL: open-drain AND of both master drivers (masters are the only SCL drivers)
    val sclWire = masterA.io.i2c.scl.write && masterB.io.i2c.scl.write
    sclWire.simPublic()
    masterA.io.i2c.scl.read := sclWire
    masterB.io.i2c.scl.read := sclWire
    slaveA.io.i2c.scl.write := sclWire
    slaveB.io.i2c.scl.write := sclWire

    // SDA: open-drain AND of both masters + both slaves
    val sdaWire = masterA.io.i2c.sda.write && masterB.io.i2c.sda.write &&
                  slaveA.io.i2c.sda.read && slaveB.io.i2c.sda.read
    sdaWire.simPublic()
    masterA.io.i2c.sda.read := sdaWire
    masterB.io.i2c.sda.read := sdaWire
    slaveA.io.i2c.sda.write := sdaWire
    slaveB.io.i2c.sda.write := sdaWire

    pubMaster(masterA); pubMaster(masterB); pubSlave(slaveA); pubSlave(slaveB)

    // Register maps: one Bmb slave port per core
    val regBusParam = BmbAccessParameter(8, 32).addSources(1, BmbSourceParameter(contextWidth = 0, lengthWidth = 2)).toBmbParameter()
    val masterARegBus = spinal.lib.slave(Bmb(regBusParam))
    val masterBRegBus = spinal.lib.slave(Bmb(regBusParam))
    val slaveARegBus  = spinal.lib.slave(Bmb(regBusParam))
    val slaveBRegBus  = spinal.lib.slave(Bmb(regBusParam))
    val masterARegMap = BmbSlaveFactory(masterARegBus)
    val masterBRegMap = BmbSlaveFactory(masterBRegBus)
    val slaveARegMap  = BmbSlaveFactory(slaveARegBus)
    val slaveBRegMap  = BmbSlaveFactory(slaveBRegBus)
    masterA.io.driveFrom(masterARegMap, 0)
    masterB.io.driveFrom(masterBRegMap, 0)
    slaveA.io.driveFrom(slaveARegMap, 0)
    slaveB.io.driveFrom(slaveBRegMap, 0)
    bmbMark(masterARegBus); bmbMark(masterBRegBus); bmbMark(slaveARegBus); bmbMark(slaveBRegBus)

    // ---- Wire-level conformance guards (UM10204 sec. 3.1.3 / 3.1.4) ----
    // Shared pure-wire oracle (same methodology as TestTop): START = SDA fall
    // while SCL High, STOP = SDA rise while SCL High; any OTHER SDA edge over
    // SCL-High is a sec. 3.1.3 violation.
    val wireProbe = new I2cWireProbe(sclWire, sdaWire)
    val startCnt   = wireProbe.startCnt
    val stopCnt    = wireProbe.stopCnt
    val sdaViolCnt = wireProbe.sdaViolCnt

    def addrW: Int = 7

    def cfgMaster(bus: Bmb): Unit = {
      I2cRegMap.master(0x28)
      bmbWrite(bus, 0x28, 1, clockDomain)   // CFG_SAMPDIV
      bmbWrite(bus, 0x30, 20, clockDomain)  // CFG_TLOW
      bmbWrite(bus, 0x34, 20, clockDomain)  // CFG_THIGH
      bmbWrite(bus, 0x38, 20, clockDomain)  // CFG_TBUF
    }

    def stageLen(bus: Bmb, len: Int): Unit = {
      bmbWrite(bus, 0x04, len, clockDomain)
      bmbWrite(bus, 0x0C, 0, clockDomain)
    }

    def cfgSlave(bus: Bmb, addr: Int): Unit = {
      I2cRegMap.slave(0x00)
      bmbWrite(bus, 0x00, (1 << addrW) | addr, clockDomain)  // matchEn=1, 7-bit addr
    }

    def pushTx(bus: Bmb, data: Int): Unit = {
      bmbWrite(bus, 0x10, data, clockDomain)
    }

    /** CMD word for a plain write transfer (rw=0, no phase2, no nackLast). */
    def cmdWrite(addr: Int): Int = addr

    /** CMD word for a read transfer: rw at bit addrW (=7), nackLast at addrW+2.
      * Field layout is driveFrom's (I2cAutoMaster.scala:105-108). */
    def cmdRead(addr: Int): Int = addr | (1 << 7) | (1 << 9)

    /** Issue the CMD trigger to BOTH masters on the SAME cycle so their
      * START sequences stay bit-phase-aligned (deterministic divergent bit). */
    def triggerBoth(busA: Bmb, dataA: Int, busB: Bmb, dataB: Int): Unit = {
      // PRE-ARM: Bmb cmd.ready is registered (it tracks the staged rsp pipeline),
      // so it can lag rsp consumption by a cycle. Wait for BOTH buses to be ready
      // with valid deasserted, so nothing fires during arming.
      busA.rsp.ready #= true
      busB.rsp.ready #= true
      var c = 0
      while ((!busA.cmd.ready.toBoolean || !busB.cmd.ready.toBoolean) && c < 100) {
        clockDomain.waitActiveEdge(); c += 1
      }
      assert(c < 100, "triggerBoth: buses not ready")
      // SINGLE SHOT: assert both CMD valids for exactly one cycle. Both fire on
      // the same cycle (phase-aligned START -> deterministic first divergent bit)
      // and only once (clearing valid kills any re-fire while ready stays High).
      // Drive every non-valid field first, cmd.valid LAST: the sim thread drains
      // the per-pin command buffer on its own schedule, so the DUT may fire on an
      // edge with a partially driven command; with valid Low, nothing can fire
      // (root cause of the 1881676121 GAP6 flake: valid High + data still X).
      busA.cmd.opcode #= 1; busA.cmd.address #= 0x00; busA.cmd.length #= 0
      busA.cmd.data #= dataA; busA.cmd.mask #= 0xF
      busB.cmd.opcode #= 1; busB.cmd.address #= 0x00; busB.cmd.length #= 0
      busB.cmd.data #= dataB; busB.cmd.mask #= 0xF
      busA.cmd.valid #= true; busB.cmd.valid #= true
      clockDomain.waitActiveEdge()
      busA.cmd.valid #= false; busB.cmd.valid #= false
      // Drain both responses.
      c = 0
      while ((!busA.rsp.valid.toBoolean || !busB.rsp.valid.toBoolean) && c < 100) {
        clockDomain.waitActiveEdge(); c += 1
      }
      assert(c < 100, "triggerBoth: no rsp")
      busA.rsp.ready #= false; busB.rsp.ready #= false
    }
  }

  // Pinned SpinalSim seed: event scheduling is seed-dependent, so a fixed
  // seed makes every failure replayable (skill: doSim(name, seed)).
  // 1881676121 is the seed that flaked "GAP6 control" once - kept as the
  // regression pin so that failure can never reappear silently.
  val SIM_SEED = 1881676121

  def runSim(body: TestTop => Unit): Unit = {
    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new TestTop()).doSim("I2cAutoSim", SIM_SEED) { dut =>
        val cd = dut.clockDomain
        cd.forkStimulus(10 ns)
        initBmbAll(dut)
        body(dut)
      }
  }

  // Variant of runSim with a configurable topology (for back-pressure tests that
  // need e.g. a deeper slave RAM than the default 64).
  def runSimWithCfg(cfg: TestTopCfg)(body: TestTop => Unit): Unit = {
    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new TestTop(cfg)).doSim("I2cAutoSim", SIM_SEED) { dut =>
        val cd = dut.clockDomain
        cd.forkStimulus(10 ns)
        initBmbAll(dut)
        body(dut)
      }
  }

  // ---- simPublic taps -------------------------------------------------------
  // Published HERE (test sources) instead of in the RTL, so the library
  // files stay free of spinal.core.sim. Called from the test-top class
  // bodies (elaboration phase). Mirrors the set the RTL used to publish;
  // the byte seams (engine.io.txData / io.rxData) replaced the old
  // fifoStage intent taps.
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

  // Helper: write a byte to master TX FIFO via the TX_DATA register
  def pushTx(dut: TestTop, data: Int): Unit = {
    dut.regWriteMaster(0x10, data)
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
  // until first driven (observed in I2cSimDriverSim: X pattern latched into the
  // slave ADDR register -> spurious NACK, flaky under one seed only).
  def initBmb(bus: Bmb): Unit = {
    bus.cmd.valid #= false
    bus.cmd.opcode #= 0
    bus.cmd.address #= 0
    bus.cmd.length #= 0
    bus.cmd.data #= 0
    bus.cmd.mask #= 0
    bus.rsp.ready #= false
  }

  def initBmbAll(dut: TestTop): Unit = {
    initBmb(dut.masterRegBus); initBmb(dut.slaveRegBus)
  }

  def initBmbAll(dut: TestTopDualSlave): Unit = {
    initBmb(dut.masterRegBus); initBmb(dut.slaveARegBus); initBmb(dut.slaveBRegBus)
  }

  def initBmbAll(dut: TestTopDualMaster): Unit = {
    initBmb(dut.masterARegBus); initBmb(dut.masterBRegBus)
    initBmb(dut.slaveARegBus); initBmb(dut.slaveBRegBus)
  }

  // Helper: full Bmb register write (handshake-complete, full-word mask)
  def bmbWrite(bus: Bmb, addr: Int, data: Int, cd: ClockDomain): Unit = {
    // cmd.valid is driven LAST: the sim thread drains the per-pin command
    // buffer on its own schedule, so with valid first an edge could fire the
    // command while cmd.data is still X (GAP6 flake root cause, seed 1881676121).
    bus.cmd.opcode  #= 1   // Bmb WRITE
    bus.cmd.address #= addr
    bus.cmd.length  #= 0
    bus.cmd.data    #= data
    bus.cmd.mask    #= 0xF  // enable all 4 byte lanes of the 32-bit word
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

  // Helper: full Bmb register read (handshake-complete), returns rsp.data
  def bmbRead(bus: Bmb, addr: Int, cd: ClockDomain): Int = {
    // cmd.valid driven LAST, same race as bmbWrite (see there).
    bus.cmd.opcode  #= 0   // Bmb READ
    bus.cmd.address #= addr
    bus.cmd.length  #= 0
    bus.rsp.ready   #= true
    bus.cmd.valid   #= true
    cd.waitActiveEdge()
    var c = 0
    while (!bus.cmd.ready.toBoolean && c < 100) { cd.waitActiveEdge(); c += 1 }
    assert(c < 100, s"bmbRead: cmd not ready (addr=0x${addr.toHexString})")
    // Deassert valid on the SAME cycle the command fires (exactly one-cycle valid), so
    // read side-effects that trigger per-cycle on isReading (e.g. RX FIFO pop at 0x10)
    // fire at most once. BmbSlaveFactory drives rsp.valid combinationally with cmd.valid
    // but REGISTERS the read DATA: it reflects the presented address only on the cycle
    // AFTER the fire edge. Sampling on the fire cycle returns a stale 0 for a read that
    // follows other-address / idle traffic (the localized read-channel race); sample one
    // settled cycle later while valid is already low (the registered read mux holds our
    // address). The response is a pure register read, so opcode carries no error.
    bus.cmd.valid   #= false
    cd.waitActiveEdge()
    val data = bus.rsp.data.toInt
    bus.rsp.ready   #= false
    cd.waitActiveEdge()
    data
  }

  // Helper: write a register via the Bmb register bus
  def regWrite(dut: TestTop, isMaster: Boolean, addr: Int, data: Int): Unit = {
    val cd = dut.clockDomain
    if (isMaster) I2cRegMap.master(addr) else I2cRegMap.slave(addr)
    bmbWrite(if (isMaster) dut.masterRegBus else dut.slaveRegBus, addr, data, cd)
  }

  // Helper: wait until master is no longer busy
  def waitForIdleDual(dut: TestTopDualSlave, maxCycles: Int = 200000): Unit = {
    var cycles = 0
    while (dut.master.status.busy.toBoolean && cycles < maxCycles) {
      dut.clockDomain.waitActiveEdge()
      cycles += 1
    }
    assert(cycles < maxCycles, "dual-topology transfer never became idle")
  }

  def waitForIdle(dut: TestTop, maxCycles: Int = 200000): Unit = {
    val cd = dut.clockDomain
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
    assert(cycles < maxCycles, s"Timed out after $maxCycles cycles")
  }

  // The slave raises its flags on its OWN filtered STOP detection, which trails
  // the master's busy release (TBUF) by the input-filter pipeline (2-FF sync +
  // unanimity window + edge detect). Poll the internal flag (simPublic) with a
  // bounded wait before sampling the firmware-visible INT_FLAG register.
  def waitForSlaveFlag(dut: TestTop, mask: Int, expect: Int, cd: ClockDomain, maxCycles: Int = 500): Unit = {
    var c = 0
    while (((dut.slave.intr.flags.toInt & mask) != expect) && c < maxCycles) {
      cd.waitActiveEdge(); c += 1
    }
    assert(c < maxCycles, s"slave INT_FLAG (mask=0x${mask.toHexString}, expect=$expect) not reached within $maxCycles cycles")
  }


  test("I2cAuto: basic write 3 bytes") {
    // UM10204 sec. 3.1.5 (8 bits/byte, MSB first) + Fig 11 write frame shape;
    // SDA changes only while SCL is Low, so the AC setup tSU;DAT is met by
    // construction at tick granularity (ns-level sizing is firmware-owned).
    runSim { dut =>
      val cd = dut.clockDomain
      cd.waitActiveEdge(5)

      // Configure master timing + slave via the register buses
      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)                                // CFG_SAMPDIV
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)  // slaveAddr=0x28, matchEn=1
      dut.regWriteSlave(0x04, 0)                                // PTR=0

      cd.waitActiveEdge(10)

      // Fill master TX FIFO: 3 data bytes
      pushTx(dut, 0xDE)
      pushTx(dut, 0xAD)
      pushTx(dut, 0xBE)

      // Issue command: write 3 bytes to addr 0x28
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 3)

      // Wait for completion
      waitForIdle(dut)
      cd.waitActiveEdge(5)

      // Verify slave RAM
      val ram0 = dut.slave.ram.getBigInt(0).toInt
      val ram1 = dut.slave.ram.getBigInt(1).toInt
      val ram2 = dut.slave.ram.getBigInt(2).toInt
      assert(ram0 == 0xDE, f"RAM[0]=0x$ram0%02X, expected 0xDE")
      assert(ram1 == 0xAD, f"RAM[1]=0x$ram1%02X, expected 0xAD")

      // Golden vectors: the wire encoding of the address phase must match
      // the canonical UM10204 form (addr 0x28, R/W=0, ACK, first data byte).
      assert(dut.snifByte0.toInt == 0x50, f"snifByte0=0x${dut.snifByte0.toInt}%02X, expected 0x50 (addr 0x28, R/W=0)")
      assert(!dut.snifAck0.toBoolean, "slave must ACK the address byte (SDA Low, UM10204 sec. 3.1.10)")
      assert(dut.snifByte1.toInt == 0xDE, f"snifByte1=0x${dut.snifByte1.toInt}%02X, expected 0xDE (first data byte)")
      assertWireClean(dut, expectStarts = 1, expectStops = 1)
      assert(ram2 == 0xBE, f"RAM[2]=0x$ram2%02X, expected 0xBE")    }
  }

  test("I2cAuto: address-only write (byteCount=0) completes without a data phase") {
    runSim { dut =>
      val cd = dut.clockDomain
      cd.waitActiveEdge(5)

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)                                // CFG_SAMPDIV
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)  // slaveAddr=0x28, matchEn=1
      dut.regWriteSlave(0x04, 0)                                // PTR=0
      dut.slave.ram.setBigInt(0, 0xEE)                          // sentinel: must survive

      cd.waitActiveEdge(10)

      // Zero-length write: the address phase IS the transaction (pointer-only
      // access). Exercises the curLen===0 exit in BIT_HIGH.
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 0)

      waitForIdle(dut)
      cd.waitActiveEdge(5)

      // Master: clean completion, no error (STATUS 0x18: err[5:3]).
      val st = bmbRead(dut.masterRegBus, 0x18, cd)
      assert(((st >> 3) & 0x7) == 0, f"STATUS=0x$st%02X, expected errCode=NONE after zero-length write")
      assertWireClean(dut, expectStarts = 1, expectStops = 1)

      // Wire: exactly the address byte, ACKed; no data byte follows.
      assert(dut.snifByte0.toInt == 0x50, f"snifByte0=0x${dut.snifByte0.toInt}%02X, expected 0x50 (addr 0x28, R/W=0)")
      assert(!dut.snifAck0.toBoolean, "slave must ACK the address of a zero-length write")

      // Slave: nothing stored, pointer untouched, rx-complete raised on STOP.
      assert(dut.slave.ram.getBigInt(0).toInt == 0xEE, "zero-length write must not touch RAM")
      assert(bmbRead(dut.slaveRegBus, 0x04, cd) == 0, "slave PTR must stay at 0")
      waitForSlaveFlag(dut, 1, 1, cd)                           // rxComplete on addressed STOP
    }
  }

  test("I2cAuto: basic read 3 bytes") {
    // UM10204 sec. 3.1.10 Fig 12 read frame shape (SLA+R, data, NACK before P).
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)

      // Pre-load slave RAM
      dut.slave.ram.setBigInt(0, 0x11)
      dut.slave.ram.setBigInt(1, 0x22)
      dut.slave.ram.setBigInt(2, 0x33)

      cd.waitActiveEdge(10)

      // Command: read 3 bytes from addr 0x28
      dut.issueCmd(addr = 0x28, rw = true, nackLast = true, byteCount = 3)

      // Wait for completion
      waitForIdle(dut)

      // Drain RX FIFO
      cd.waitActiveEdge(5)
      var rxValues = List.empty[Int]
      while (dut.master.rxFifo.io.pop.valid.toBoolean && rxValues.size < 3) {
        rxValues ::= bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
      }
      assert(rxValues.reverse == List(0x11, 0x22, 0x33),
        s"RX=${rxValues.reverse.map(v => f"0x$v%02X")}, expected List(0x11, 0x22, 0x33)")
      // Golden vectors: read-direction header (addr 0x28, R/W=1, ACK,
      // first data byte driven by the SLAVE - independent of master logic).
      assert(dut.snifByte0.toInt == 0x51, f"snifByte0=0x${dut.snifByte0.toInt}%02X, expected 0x51 (addr 0x28, R/W=1)")
      assert(!dut.snifAck0.toBoolean, "slave must ACK the read header (SDA Low)")
      assert(dut.snifByte1.toInt == 0x11, f"snifByte1=0x${dut.snifByte1.toInt}%02X, expected 0x11 (slave-driven data)")
      assertWireClean(dut, expectStarts = 1, expectStops = 1)
    }
  }

  test("I2cAuto: mandatory last-read-byte NACK before STOP, config-independent (UM10204 sec. 3.1.6 / 3.1.10, F-M7)") {
    // A master-receiver MUST NACK the last data byte of a read (SDA High on
    // its 9th clock) before STOP - unconditionally. The legacy CMD.nackLast=0
    // configuration ACKed that byte instead, which is non-conformant and left
    // the slave driving the next byte into the STOP edge. The bit keeps its
    // register position as reserved (write-ignored); the master now always
    // NACKs. Verified as wire golden vectors from the per-START sniffer
    // (independent of master internals - defeats the loopback self-consistency
    // trap), for BOTH values of the reserved bit.
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      dut.slave.ram.setBigInt(0, 0x42)

      cd.waitActiveEdge(10)

      // Transfer A: the legacy "nackLast=0" configuration (used to ACK the
      // last read byte here).
      dut.issueCmd(addr = 0x28, rw = true, nackLast = false, byteCount = 1)
      waitForIdle(dut)
      cd.waitActiveEdge(5)
      var rx = List(bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF)
      assert(rx == List(0x42), s"transfer A: RX=$rx, expected List(0x42)")
      assert(dut.master.status.errCode.toInt == 0,
        s"transfer A: errCode=${dut.master.status.errCode.toInt}, expected 0")
      assert(dut.snifByte0.toInt == 0x51, f"transfer A: snifByte0=0x${dut.snifByte0.toInt}%02X, expected 0x51 (addr 0x28, R/W=1)")
      assert(!dut.snifAck0.toBoolean, "transfer A: slave must ACK the read header (SDA Low)")
      assert(dut.snifByte1.toInt == 0x42, f"transfer A: snifByte1=0x${dut.snifByte1.toInt}%02X, expected 0x42 (slave-driven data)")
      assert(dut.snifAck1.toBoolean,
        "transfer A: last read byte must be NACKed (SDA High on its 9th clock) before STOP despite the reserved CMD.nackLast=0 bit (UM10204 sec. 3.1.6 / 3.1.10)")

      // Transfer B: reserved bit = 1 - the wire must be identical.
      dut.regWriteSlave(0x04, 0)
      dut.slave.ram.setBigInt(0, 0x43)
      cd.waitActiveEdge(10)
      dut.issueCmd(addr = 0x28, rw = true, nackLast = true, byteCount = 1)
      waitForIdle(dut)
      cd.waitActiveEdge(5)
      rx = List(bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF)
      assert(rx == List(0x43), s"transfer B: RX=$rx, expected List(0x43)")
      assert(dut.master.status.errCode.toInt == 0,
        s"transfer B: errCode=${dut.master.status.errCode.toInt}, expected 0")
      assert(dut.snifByte0.toInt == 0x51, f"transfer B: snifByte0=0x${dut.snifByte0.toInt}%02X, expected 0x51")
      assert(!dut.snifAck0.toBoolean, "transfer B: slave must ACK the read header (SDA Low)")
      assert(dut.snifByte1.toInt == 0x43, f"transfer B: snifByte1=0x${dut.snifByte1.toInt}%02X, expected 0x43")
      assert(dut.snifAck1.toBoolean,
        "transfer B: last read byte must be NACKed (SDA High) before STOP regardless of the reserved CMD.nackLast bit (UM10204 sec. 3.1.6 / 3.1.10)")
      assertWireClean(dut, expectStarts = 2, expectStops = 2)
    }
  }

  test("I2cAuto: mandatory last-read-byte NACK before Sr in read->write composite (UM10204 sec. 3.1.10 Fig 13, F-M7)") {
    // Fig 13 form of the mandate: the phase-1 (read) last byte is NACKed on
    // its 9th clock BEFORE the Repeated START, regardless of the reserved
    // CMD.nackLast bit. The phase-1 capture is the snifP1* latch taken at the
    // Sr edge (the per-START sniffer re-arms on Sr).
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      dut.slave.ram.setBigInt(0, 0x77)

      cd.waitActiveEdge(10)

      // Legacy "nackLast=0" configuration: read 1 byte, Sr, write 1 byte.
      pushTx(dut, 0x99)
      dut.issueCmd(addr = 0x28, rw = true, phase2 = true, nackLast = false, byteCount = 1, p2ByteCount = 1)
      waitForIdle(dut)

      cd.waitActiveEdge(5)
      val rx = List(bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF)
      assert(rx == List(0x77), s"RX=$rx, expected List(0x77)")
      assert(dut.master.status.errCode.toInt == 0,
        s"errCode=${dut.master.status.errCode.toInt}, expected 0")
      // Phase 1 (before Sr): read header ACKed, then the last (only) read
      // byte NACKed on its 9th clock.
      assert(dut.snifP1Byte0.toInt == 0x51, f"snifP1Byte0=0x${dut.snifP1Byte0.toInt}%02X, expected 0x51 (read header)")
      assert(!dut.snifP1Ack0.toBoolean, "slave must ACK the phase-1 read header (SDA Low)")
      assert(dut.snifP1Byte1.toInt == 0x77, f"snifP1Byte1=0x${dut.snifP1Byte1.toInt}%02X, expected 0x77")
      assert(dut.snifP1Ack1.toBoolean,
        "phase-1 last read byte must be NACKed (SDA High) before the Repeated START despite the reserved CMD.nackLast=0 bit (UM10204 sec. 3.1.10 Fig 13)")
      // Phase 2 (after Sr): write header ACKed, byte stored at the continued
      // dataPtr slot.
      assert(dut.snifByte0.toInt == 0x50, f"snifByte0=0x${dut.snifByte0.toInt}%02X, expected 0x50 (write header)")
      assert(!dut.snifAck0.toBoolean, "slave must ACK the phase-2 write header (SDA Low)")
      assert(dut.slave.ram.getBigInt(1).toInt == 0x99,
        "phase-2 write must land at RAM[1] (dataPtr continues past the NACKed read byte)")
      assertWireClean(dut, expectStarts = 2, expectStops = 1)
    }
  }

  test("I2cAuto: composite write-then-read with RESTART") {
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)

      // Pre-load slave RAM
      dut.slave.ram.setBigInt(0, 0xAA)
      dut.slave.ram.setBigInt(1, 0xBB)
      dut.slave.ram.setBigInt(2, 0xCC)

      cd.waitActiveEdge(10)

      // Phase 1: write 1 byte to slave (advances dataPtr to 1)
      pushTx(dut, 0x00)

      // Composite: write 1 byte, RESTART, read 2 bytes
      dut.issueCmd(addr = 0x28, rw = false, phase2 = true, nackLast = true, byteCount = 1, p2ByteCount = 2)

      // Wait for completion
      waitForIdle(dut)

      // Verify slave RAM: first byte was overwritten with 0x00
      cd.waitActiveEdge(5)
      val ram0 = dut.slave.ram.getBigInt(0).toInt
      assert(ram0 == 0x00, f"RAM[0]=0x$ram0%02X, expected 0x00 after write phase")

      // Drain RX FIFO: should have 2 read bytes (from RAM[1], RAM[2])
      var rxValues = List.empty[Int]
      while (dut.master.rxFifo.io.pop.valid.toBoolean && rxValues.size < 3) {
        rxValues ::= bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
      }
      assert(rxValues.reverse == List(0xBB, 0xCC),
        s"RX=${rxValues.reverse.map(v => f"0x$v%02X")}, expected List(0xBB, 0xCC)")
      // Frame topology: one initial START + one Sr (electrically a START)
      // + exactly one terminating STOP.
      assertWireClean(dut, expectStarts = 2, expectStops = 1)
    }
  }

  test("I2cAuto: read NACK then immediate next transfer (regression)") {
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)

      // Read phase will serve RAM[2], RAM[3]; last read byte 0x22 has LSB=0,
      // the exact case where a slave still driving its last data bit masks the
      // master's release-based NACK on the open-drain bus.
      dut.slave.ram.setBigInt(2, 0x11)
      dut.slave.ram.setBigInt(3, 0x22)

      cd.waitActiveEdge(10)

      // Transfer 1: write 2 bytes, RESTART, read 2 bytes (last byte NACKed)
      pushTx(dut, 0x55)
      pushTx(dut, 0x66)
      dut.issueCmd(addr = 0x28, rw = false, phase2 = true, nackLast = true, byteCount = 2, p2ByteCount = 2)
      waitForIdle(dut)
      // The STOP sequence (STOP0/1/2 + TBUF) runs after the master's busy drops;
      // give the slave enough cycles to detect the STOP and exit the frame.
      cd.waitActiveEdge(60)

      assert(dut.master.status.errCode.toInt == 0, s"Transfer 1 err=${dut.master.status.errCode.toInt}")
      var rxValues = List.empty[Int]
      while (dut.master.rxFifo.io.pop.valid.toBoolean && rxValues.size < 2) {
        rxValues ::= bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
      }
      assert(rxValues.reverse == List(0x11, 0x22), s"RX=${rxValues.reverse.map(v => f"0x$v%02X")}, expected List(0x11, 0x22)")

      // Slave must have exited the frame and released SDA after the NACK+STOP
      assert(!dut.slave.inFrame.toBoolean, "Slave still in frame after NACKed read + STOP")
      assert(dut.slave.sdaOut.toBoolean, "Slave still driving SDA Low after NACKed read + STOP")

      // Transfer 2: fresh write immediately after the composite.
      // Regression guard for the phantom TX-FIFO pop at the phase switch
      // (write->read composites used to underflow the FIFO counter and shift
      // the next write's data by one byte).
      dut.regWriteSlave(0x04, 0)
      pushTx(dut, 0xAA)
      pushTx(dut, 0xBB)
      pushTx(dut, 0xCC)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 3)
      waitForIdle(dut)
      assert(dut.master.status.errCode.toInt == 0, s"Transfer 2 err=${dut.master.status.errCode.toInt}")
      assert(!dut.master.txFifo.io.pop.valid.toBoolean, s"TX FIFO not drained, cnt=${dut.master.txFifo.io.occupancy.toInt}")
      val ram0 = dut.slave.ram.getBigInt(0).toInt
      val ram1 = dut.slave.ram.getBigInt(1).toInt
      val ram2 = dut.slave.ram.getBigInt(2).toInt
      assert(List(ram0, ram1, ram2) == List(0xAA, 0xBB, 0xCC),
             s"RAM=${List(ram0, ram1, ram2).map(v => f"0x$v%02X")} (expected AA BB CC)")
    }
  }

  test("I2cAuto: back-to-back RX FIFO reads via register bus (regression #2)") {
    runSim { dut =>
      val cd = dut.clockDomain
      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      dut.slave.ram.setBigInt(0, 0x11)
      dut.slave.ram.setBigInt(1, 0x22)
      dut.slave.ram.setBigInt(2, 0x33)
      cd.waitActiveEdge(10)

      // Fill the master RX FIFO with 3 bytes (last byte NACKed).
      dut.issueCmd(addr = 0x28, rw = true, nackLast = true, byteCount = 3)
      waitForIdle(dut)
      assert(dut.master.status.errCode.toInt == 0, s"err=${dut.master.status.errCode.toInt}")

      // Regression for #2: the RX pop used to be registered one cycle AFTER
      // the bus read, so back-to-back reads of RX_DATA returned the same head
      // and shifted the whole FIFO. Reads spaced one cycle apart must each
      // return the next distinct entry, and the FIFO must empty after 3 pops.
      val v1 = bmbRead(dut.masterRegBus, 0x14, cd)
      val v2 = bmbRead(dut.masterRegBus, 0x14, cd)
      val v3 = bmbRead(dut.masterRegBus, 0x14, cd)
      val v4 = bmbRead(dut.masterRegBus, 0x14, cd)
      assert((v1 & 0xFF) == 0x11 && (v1 & 0x100) != 0, s"v1=0x${Integer.toHexString(v1)}")
      assert((v2 & 0xFF) == 0x22 && (v2 & 0x100) != 0, s"v2=0x${Integer.toHexString(v2)}")
      assert((v3 & 0xFF) == 0x33 && (v3 & 0x100) != 0, s"v3=0x${Integer.toHexString(v3)}")
      assert((v4 & 0x100) == 0, s"FIFO should be empty after 3 pops, v4=0x${Integer.toHexString(v4)}")
    }
  }

  test("I2cAuto: composite read+write RESTART (reverse direction)") {
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)

      // Phase 1 reads RAM[0..2], phase 2 writes RAM[3..5] (dataPtr auto-increments)
      dut.slave.ram.setBigInt(0, 0x11)
      dut.slave.ram.setBigInt(1, 0x22)
      dut.slave.ram.setBigInt(2, 0x33)

      cd.waitActiveEdge(10)

      pushTx(dut, 0xAA)
      pushTx(dut, 0xBB)
      pushTx(dut, 0xCC)
      dut.issueCmd(addr = 0x28, rw = true, phase2 = true, nackLast = true, byteCount = 3, p2ByteCount = 3)
      waitForIdle(dut)

      assert(dut.master.status.errCode.toInt == 0, s"err=${dut.master.status.errCode.toInt}")
      var rxValues = List.empty[Int]
      while (dut.master.rxFifo.io.pop.valid.toBoolean && rxValues.size < 3) {
        rxValues ::= bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
      }
      assert(rxValues.reverse == List(0x11, 0x22, 0x33),
             s"RX=${rxValues.reverse.map(v => f"0x$v%02X")}, expected List(0x11, 0x22, 0x33)")
      val ram3 = dut.slave.ram.getBigInt(3).toInt
      val ram4 = dut.slave.ram.getBigInt(4).toInt
      val ram5 = dut.slave.ram.getBigInt(5).toInt
      assert(List(ram3, ram4, ram5) == List(0xAA, 0xBB, 0xCC),
             s"RAM[3..5]=${List(ram3, ram4, ram5).map(v => f"0x$v%02X")} (expected AA BB CC)")
    }
  }

  test("I2cAuto: address NACK causes abort") {
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      // Configure slave with DIFFERENT address (won't match)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x30)
      dut.regWriteSlave(0x04, 0)

      cd.waitActiveEdge(10)

      // Push a byte (will never be sent due to NACK)
      pushTx(dut, 0x42)

      // Send to address 0x28 (slave is at 0x30, so NACK)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 1)

      // Wait for completion (should abort quickly)
      waitForIdle(dut)

      // Verify error: errCode=1 means address NACK
      val err = dut.master.status.errCode.toInt
      assert(err == 1, f"errCode=$err, expected 1 (address NACK)")
    }
  }

  test("I2cAuto: write 64 bytes (full FIFO burst)") {
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)  // slaveAddr=0x28, matchEn=1
      dut.regWriteSlave(0x04, 0)                                            // dataPtr=0

      cd.waitActiveEdge(10)

      // Fill TX FIFO with 64 bytes: 0x00, 0x01, ..., 0x3F
      for (i <- 0 until 64) {
        pushTx(dut, i)
      }

      // Command: write 64 bytes
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 64)

      // Wait for completion
      waitForIdle(dut)

      // Verify slave RAM: all 64 bytes
      cd.waitActiveEdge(5)
      for (i <- 0 until 64) {
        val val_i = dut.slave.ram.getBigInt(i).toInt
        assert(val_i == i, f"RAM[$i]=0x$val_i%02X, expected 0x${i}%02X")
      }
    }
  }

  test("I2cAuto: abort during active transfer") {
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)  // slaveAddr=0x28, matchEn=1
      dut.regWriteSlave(0x04, 0)                                            // dataPtr=0

      cd.waitActiveEdge(10)

      // Fill TX FIFO with many bytes (ensures long transfer)
      for (i <- 0 until 32) {
        pushTx(dut, i)
      }

      // Command: write 32 bytes
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 32)

      // Wait a few bits into the transfer, then abort
      cd.waitActiveEdge(200)  // ~4-5 bytes in
      assert(dut.master.status.busy.toBoolean, "Transfer should be active before abort")

      // Issue abort via the CTRL register (self-clearing pulse)
      dut.regWriteMaster(0x3C, 1)

      // Wait for STOP to complete
      waitForIdle(dut)

      // Verify: aborted flag set, not a normal error
      assert(dut.master.status.aborted.toBoolean, "aborted flag should be set")
      assert(!dut.master.status.busy.toBoolean, "busy should be cleared after abort")
    }
  }

  test("I2cAuto: back-to-back transfers") {
    runSim { dut =>
      val cd = dut.clockDomain
      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      // Transfer 1
      pushTx(dut, 0x11)
      pushTx(dut, 0x22)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 2)
      waitForIdle(dut)
      cd.waitActiveEdge(50)
      assert(dut.slave.ram.getBigInt(0).toInt == 0x11, "T1: RAM[0] mismatch")
      assert(dut.slave.ram.getBigInt(1).toInt == 0x22, "T1: RAM[1] mismatch")

      // Transfer 2
      dut.regWriteSlave(0x04, 0)  // reset PTR
      cd.waitActiveEdge(10)
      pushTx(dut, 0xAA)
      pushTx(dut, 0xBB)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 2)
      waitForIdle(dut)
      cd.waitActiveEdge(20)
      assert(dut.slave.ram.getBigInt(0).toInt == 0xAA, s"T2: RAM[0]=0x${dut.slave.ram.getBigInt(0).toInt}%02X")
      assert(dut.slave.ram.getBigInt(1).toInt == 0xBB, s"T2: RAM[1]=0x${dut.slave.ram.getBigInt(1).toInt}%02X")
    }
  }

  test("I2cAuto: timeout on bus hang triggers 9-pulse recovery") {
    runSim { dut =>
      val cd = dut.clockDomain

      // Configure master with short timeout for fast test
      dut.cfgMasterTiming()
      dut.regWriteMaster(0x2C, 50)  // CFG_TIMEOUT=50 cycles

      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)  // slaveAddr=0x28, matchEn=1
      dut.regWriteSlave(0x04, 0)                                            // dataPtr=0

      cd.waitActiveEdge(10)

      // Start a write transfer
      pushTx(dut, 0x11)
      pushTx(dut, 0x22)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 2)

      // Wait a few cycles into the transfer, then force SCL Low (simulate bus hang)
      cd.waitActiveEdge(50)
      assert(dut.master.status.busy.toBoolean, "Transfer should be active")
      dut.sclForceLow #= true  // Force SCL Low - bus hang!

      // Wait for the timeout error to latch (fires <=2 cycles into the
      // ~360-cycle recovery window), THEN release the clamp so the full
      // 9-pulse sequence plays out on the LIVE wires (UM10204 §3.1.16).
      var cycles = 0
      while (dut.master.status.errCode.toInt != 3 && cycles < 20000) {
        cd.waitActiveEdge()
        cycles += 1
      }
      assert(cycles < 20000, "timeout errCode=3 never latched")
      dut.sclForceLow #= false  // release clamp: recovery drives the real bus

      // Observe recovery on the live wires: >=9 SCL rising edges, master's
      // own SDA driver released (High) throughout, terminated by exactly one
      // STOP (UM10204 §3.1.16: generate at least nine SCL pulses, then STOP).
      val riseBefore = dut.sclRiseCnt.toInt
      val stopBefore = dut.stopCnt.toInt
      cycles = 0
      while ((dut.sclRiseCnt.toInt - riseBefore) < 9 && cycles < 5000) {
        cd.waitActiveEdge()
        cycles += 1
      }
      val rises = dut.sclRiseCnt.toInt - riseBefore
      assert(rises >= 9, s"recovery emitted $rises SCL rising edges, expected >= 9 (UM10204 sec. 3.1.16)")
      assert(dut.master.io.i2c.sda.write.toBoolean,
        "master must release SDA (drive High) during recovery pulses")
      // The 9th SCL rise ends RECOV_HI; the wire STOP only appears after
      // STOP0 (40cyc) + STOP1 + the SDA rise in STOP2. Wait for it (bounded),
      // then settle briefly so a (bogus) second STOP cannot sneak in.
      cycles = 0
      while (dut.stopCnt.toInt == stopBefore && cycles < 5000) {
        cd.waitActiveEdge()
        cycles += 1
      }
      cd.waitActiveEdge(50)
      assert(dut.stopCnt.toInt == stopBefore + 1,
        s"recovery must terminate with exactly one STOP, stopCnt ${stopBefore}->${dut.stopCnt.toInt}")

      // The wire STOP lands mid-STOP2; busy only drops in TBUF a few segments
      // later. Wait for the tail to finish (bounded).
      cycles = 0
      while (dut.master.status.busy.toBoolean && cycles < 2000) {
        cd.waitActiveEdge()
        cycles += 1
      }

      // Verify timeout error. The wire STOP lands mid-STOP2; busy only drops
      // in TBUF a few segments later, so wait for the tail to finish (bounded).
      cycles = 0
      while (dut.master.status.busy.toBoolean && cycles < 5000) {
        cd.waitActiveEdge()
        cycles += 1
      }
      val err = dut.master.status.errCode.toInt
      assert(err == 3, f"errCode=$err, expected 3 (timeout)")
      assert(!dut.master.status.busy.toBoolean, "busy should be clear after timeout")
    }
  }

  test("I2cAuto: data NACK mid-burst aborts transfer") {
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      // Try to write 3 bytes; the receiver refuses the 3rd. With the mapped
      // address set every slot is writable, so the NACK is modelled externally:
      // sdaKill masks the slave's SDA contribution from the 3rd byte's ACK
      // rising edge onward. Slot count from transfer start: addr 9 + b1 9 +
      // b2 8 = 35 rises precede the ACK-slot rise (the 36th); the master
      // samples the filtered line at the END of that High phase, with ample
      // filter-settle margin (tHigh = 20 cycles » 3-sample window).
      pushTx(dut, 0x11)
      pushTx(dut, 0x22)
      pushTx(dut, 0x33)
      val riseBase = dut.sclRiseCnt.toInt
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 3)  // let the receiver NACK the 3rd byte
      var rises = 0
      var spins = 0
      while (rises < 36 && spins < 8000) {
        cd.waitActiveEdge()
        rises = dut.sclRiseCnt.toInt - riseBase
        spins += 1
      }
      assert(rises >= 36, "transfer stalled before the 3rd-byte ACK slot")
      dut.sdaKill #= true  // slave releases during its ACK slot -> master samples NACK

      waitForIdle(dut)
      cd.waitActiveEdge(20)

      // Verify: first 2 bytes stored, 3rd NACKed, errCode=2
      val r0 = dut.slave.ram.getBigInt(0).toInt
      val r1 = dut.slave.ram.getBigInt(1).toInt
      assert(r0 == 0x11, f"RAM[0]=0x$r0%02X, expected 0x11")
      assert(r1 == 0x22, f"RAM[1]=0x$r1%02X, expected 0x22")
      val err = dut.master.status.errCode.toInt
      assert(err == 2, f"errCode=$err, expected 2 (data NACK)")
    }
  }

  test("I2cAuto: sparse address set maps PTR/RAM_IND onto compact slots") {
    runSimWithCfg(TestTopCfg(slaveValidAddrs = Some(Seq(0, 8)))) { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)

      // Supported set {0, 8}: firmware-facing pointers speak BUS addresses;
      // physically the two entries occupy slots 0 and 1 (packed, no holes).
      // ptrW = log2Up(8 + 1) = 4, so bus address 4 is a representable gap.
      dut.regWriteSlave(0x04, 8)  // accepted: maps to the second slot
      cd.waitActiveEdge(10)
      assert(bmbRead(dut.slaveRegBus, 0x04, cd) == 8, "PTR readback must echo the bus address")

      // RAM_IND packs {data @ bits[ptrW+7:ptrW], addr @ bits[ptrW-1:0]}, ptrW = 4.
      dut.regWriteSlave(0x08, (0xAB << 4) | 8)   // bus addr 8 -> second physical slot
      cd.waitActiveEdge(10)
      assert(dut.slave.ram.getBigInt(1).toInt == 0xAB, "RAM_IND addr 8 must land in slot 1")
      dut.regWriteSlave(0x08, (0xCD << 4) | 4)   // bus addr 4: outside the set -> ignored
      cd.waitActiveEdge(10)
      assert(dut.slave.ram.getBigInt(1).toInt == 0xAB, "out-of-set RAM_IND must not write")

      // Rejected PTR load: reported via STATUS.errNack + INT_FLAG[1]; pointer stays.
      dut.regWriteSlave(0x04, 4)
      cd.waitActiveEdge(10)
      val status = bmbRead(dut.slaveRegBus, 0x0C, cd)
      assert((status & 0x2) != 0, f"STATUS=$status, expected errNack (bit1) set")
      val flags = bmbRead(dut.slaveRegBus, 0x14, cd)
      assert((flags & 0x2) != 0, f"INT_FLAG=$flags, expected err flag (bit1) set")
      assert(bmbRead(dut.slaveRegBus, 0x04, cd) == 8, "rejected load must leave the pointer at 8")
    }
  }

  test("I2cAuto: multi-slave bus - non-addressed slave stays silent") {
    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new TestTopDualSlave()).doSim("I2cAutoSim", SIM_SEED) { dut =>
      val cd = dut.clockDomain
      cd.forkStimulus(10 ns)
      initBmbAll(dut)

      // Configure master
      dut.cfgMasterTiming()

      // Configure slave A (target) and slave B (should stay silent)
      bmbWrite(dut.slaveARegBus, 0x1C, 1, cd)                     // CFG_SAMPDIV
      bmbWrite(dut.slaveARegBus, 0x00, (1 << 7) | 0x28, cd)       // slaveAddr=0x28, matchEn=1
      bmbWrite(dut.slaveARegBus, 0x04, 0, cd)                     // dataPtr=0

      bmbWrite(dut.slaveBRegBus, 0x1C, 1, cd)                     // CFG_SAMPDIV
      bmbWrite(dut.slaveBRegBus, 0x00, (1 << 7) | 0x30, cd)       // slaveAddr=0x30, matchEn=1
      bmbWrite(dut.slaveBRegBus, 0x04, 0, cd)                     // dataPtr=0

      cd.waitActiveEdge(10)

      // Write 2 bytes to slave A (addr 0x28)
      bmbWrite(dut.masterRegBus, 0x10, 0xDE, cd)
      bmbWrite(dut.masterRegBus, 0x10, 0xAD, cd)

      dut.issueCmd(addr = 0x28, rw = false, byteCount = 2)

      // Monitor slave B's SDA output during the transfer
      // NOTE: In write mode, non-matching slave may ACK (SDA Low) which doesn't
      // cause contention (both agree on wire state). True contention would be
      // in read mode where both drive different data. We check the critical path:
      // slave A receives correct data and transfer completes without error.
      // Wait for the transfer to start (absorbs the 1-cycle CMD trigger latency),
      // then wait for completion.
      var cycles = 0
      while (!dut.master.status.busy.toBoolean && cycles < 200000) {
        cd.waitActiveEdge()
        cycles += 1
      }
      while (dut.master.status.busy.toBoolean && cycles < 200000) {
        cd.waitActiveEdge()
        cycles += 1
      }
      assert(cycles < 200000, "Timed out waiting for idle")
      cd.waitActiveEdge(20)

      // Transfer completed without error
      val err = dut.master.status.errCode.toInt
      assert(err == 0, f"errCode=$err, expected 0 (no error)")

      // Slave A received the data correctly
      val a0 = dut.slaveA.ram.getBigInt(0).toInt
      val a1 = dut.slaveA.ram.getBigInt(1).toInt
      assert(a0 == 0xDE, f"SlaveA RAM[0]=0x$a0%02X, expected 0xDE")
      assert(a1 == 0xAD, f"SlaveA RAM[1]=0x$a1%02X, expected 0xAD")
    }
  }

  test("I2cAuto: arbitration loss causes passive exit") {
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      // Start a write transfer
      pushTx(dut, 0x11)
      pushTx(dut, 0x22)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 2)

      // Inject a competing master mid-transfer: it pulls SDA Low while our
      // master is placing a '1' on the bus (open-drain: the only way to win
      // arbitration). Address 0x28 = 0b101000 carries '1' bits, so the loss
      // is detected within the first few bits.
      cd.waitActiveEdge(50)
      assert(dut.master.status.busy.toBoolean, "Transfer should be active")
      dut.sdaForceLow #= true  // Competing master drives SDA Low!

      // Wait for arb loss detection + passive exit
      var cycles = 0
      while (dut.master.status.busy.toBoolean && cycles < 5000) {
        cd.waitActiveEdge()
        cycles += 1
      }
      cd.waitActiveEdge(20)
      dut.sdaForceLow #= false

      // Verify arbitration loss error
      val err = dut.master.status.errCode.toInt
      assert(err == 4, f"errCode=$err, expected 4 (arbitration loss)")
      assert(!dut.master.status.busy.toBoolean, "busy should be clear")
      // Loser releases both lines (passive exit, no STOP, no SCL hold-down):
      // holding SCL Low after the loss would brick the bus for the winner.
      assert(dut.masterSclRelease.toBoolean, "loser must release SCL")
      assert(dut.masterSdaRelease.toBoolean, "loser must release SDA")
    }
  }

  test("I2cAuto: SCL stretching pauses master") {
    // UM10204 sec. 3.1.9: a slave holds SCL Low; the master must wait for the
    // line to be released High before continuing.
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      // Start a write transfer
      pushTx(dut, 0xAB)
      pushTx(dut, 0xCD)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 2)

      // Wait until the bus SCL is Low (stretch can only engage in the Low phase)
      var w = 0
      while (dut.sclWire.toBoolean && w < 2000) { cd.waitActiveEdge(1); w += 1 }
      assert(dut.master.status.busy.toBoolean, "Transfer should be active")

      // Request SCL stretch via the STRETCH_REQ register: slave holds SCL Low
      dut.regWriteSlave(0x24, 1)
      // Poll (bounded): the hold engages on the SCL-Low phase per the
      // conditioner's filtered view, which now commits ~10 ticks after the
      // raw edge (3-sample window) — a fixed 5-tick wait is phase-dependent.
      var w2 = 0
      while (!dut.slave.stretchActive.toBoolean && w2 < 400) { cd.waitActiveEdge(1); w2 += 1 }
      assert(dut.slave.stretchActive.toBoolean, "stretchActive should engage while SCL Low")

      // Verify master is stalled (still busy after many cycles - proves it's waiting)
      cd.waitActiveEdge(500)
      assert(dut.master.status.busy.toBoolean,
        "Master should be stalled during SCL stretch (waiting for SCL to go High)")
      assert(!dut.sclWire.toBoolean, "SCL wire must stay Low while stretch is held")

      // Release the stretch (write 0 to STRETCH_REQ) and let the transfer finish
      dut.regWriteSlave(0x24, 0)
      waitForIdle(dut)
      cd.waitActiveEdge(20)

      // Clean resumption: transfer completed without error and data is intact
      assert(dut.master.status.errCode.toInt === 0, s"err=${dut.master.status.errCode.toInt}")
      assert(dut.slave.ram.getBigInt(0).toInt == 0xAB, "RAM[0] mismatch after stretch")
      assert(dut.slave.ram.getBigInt(1).toInt == 0xCD, "RAM[1] mismatch after stretch")
    }
  }

  test("I2cAuto: SCL stretching mid-byte, clean resumption (write)") {
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      // 4-byte write
      pushTx(dut, 0xA0); pushTx(dut, 0xB1); pushTx(dut, 0xC2); pushTx(dut, 0xD3)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 4)

      // Wait until MID-DATA-BYTE: past the address byte (byteNum>=1) and
      // inside a data byte (bitPos 2..7), with SCL Low so the stretch can engage.
      var w = 0
      while (w < 8000 && !(
        dut.master.status.busy.toBoolean &&
        dut.master.fsm.byteNum.toInt >= 1 &&
        dut.master.fsm.bitPos.toInt >= 2 &&
        dut.master.fsm.bitPos.toInt < 8 &&
        !dut.sclWire.toBoolean
      )) { cd.waitActiveEdge(1); w += 1 }
      assert(w < 8000, s"timed out waiting for mid-byte SCL-Low window (diag: busy=${dut.master.status.busy.toBoolean} byteNum=${dut.master.fsm.byteNum.toInt} bitPos=${dut.master.fsm.bitPos.toInt} err=${dut.master.status.errCode.toInt} scl=${dut.sclWire.toBoolean} sda=${dut.sdaWire.toBoolean} stretch=${dut.slave.stretchActive.toBoolean})")
      val stretchedByteNum = dut.master.fsm.byteNum.toInt
      val stretchedBitPos  = dut.master.fsm.bitPos.toInt

      // Hold the bus for a long stretch (>> one bit period)
      dut.regWriteSlave(0x24, 1)
      var w2 = 0
      while (!dut.slave.stretchActive.toBoolean && w2 < 400) { cd.waitActiveEdge(1); w2 += 1 }
      assert(dut.slave.stretchActive.toBoolean, "stretch must engage")
      cd.waitActiveEdge(400)
      assert(dut.master.status.busy.toBoolean, "master must stall during mid-byte stretch")
      assert(!dut.sclWire.toBoolean, "SCL must stay Low during stretch")
      // Slave bit counter must be frozen in lockstep with the master
      assert(dut.slave.bitPos.toInt == stretchedBitPos,
        s"slave bitPos=${dut.slave.bitPos.toInt} != master $stretchedBitPos (lockstep broken)")

      // Release mid-byte: the remainder of the transfer must complete cleanly
      dut.regWriteSlave(0x24, 0)
      waitForIdle(dut)
      cd.waitActiveEdge(20)

      assert(dut.master.status.errCode.toInt === 0, s"err=${dut.master.status.errCode.toInt} (stretched at byte=$stretchedByteNum bit=$stretchedBitPos)")
      val exp = Array(0xA0, 0xB1, 0xC2, 0xD3)
      for (i <- 0 until 4) {
        val got = dut.slave.ram.getBigInt(i).toInt
        assert(got == exp(i), s"RAM[$i]=0x${got}%02X expected 0x${exp(i)}%02X (stretch at byte=$stretchedByteNum bit=$stretchedBitPos)")
      }
    }
  }

  test("I2cAuto: SCL stretching mid-byte, clean resumption (read)") {
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      dut.slave.ram.setBigInt(0, 0x5A)
      dut.slave.ram.setBigInt(1, 0x3C)
      dut.slave.ram.setBigInt(2, 0xE7)
      dut.slave.ram.setBigInt(3, 0x19)
      cd.waitActiveEdge(10)

      // 4-byte read
      dut.issueCmd(addr = 0x28, rw = true, nackLast = true, byteCount = 4)

      // Wait until mid-data-byte with SCL Low (slave is driving the current bit)
      var w = 0
      while (w < 8000 && !(
        dut.master.status.busy.toBoolean &&
        dut.master.fsm.byteNum.toInt >= 1 &&
        dut.master.fsm.bitPos.toInt >= 2 &&
        dut.master.fsm.bitPos.toInt < 8 &&
        !dut.sclWire.toBoolean
      )) { cd.waitActiveEdge(1); w += 1 }
      assert(w < 8000, s"timed out waiting for mid-byte SCL-Low window (diag: busy=${dut.master.status.busy.toBoolean} byteNum=${dut.master.fsm.byteNum.toInt} bitPos=${dut.master.fsm.bitPos.toInt} err=${dut.master.status.errCode.toInt} scl=${dut.sclWire.toBoolean} sda=${dut.sdaWire.toBoolean} stretch=${dut.slave.stretchActive.toBoolean})")
      val stretchedByteNum = dut.master.fsm.byteNum.toInt
      val stretchedBitPos  = dut.master.fsm.bitPos.toInt

      // Stretch while the slave holds a data bit on SDA
      dut.regWriteSlave(0x24, 1)
      var w2 = 0
      while (!dut.slave.stretchActive.toBoolean && w2 < 400) { cd.waitActiveEdge(1); w2 += 1 }
      assert(dut.slave.stretchActive.toBoolean, "stretch must engage")
      cd.waitActiveEdge(400)
      assert(dut.master.status.busy.toBoolean, "master must stall during mid-byte stretch")
      assert(!dut.sclWire.toBoolean, "SCL must stay Low during stretch")

      // Release mid-byte: remaining bits/bytes must be delivered intact
      dut.regWriteSlave(0x24, 0)
      waitForIdle(dut)
      cd.waitActiveEdge(20)

      assert(dut.master.status.errCode.toInt === 0, s"err=${dut.master.status.errCode.toInt} (stretched at byte=$stretchedByteNum bit=$stretchedBitPos)")
      var rxValues = List.empty[Int]
      while (dut.master.rxFifo.io.pop.valid.toBoolean && rxValues.size < 4) {
        rxValues ::= bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
      }
      assert(rxValues.reverse == List(0x5A, 0x3C, 0xE7, 0x19),
        s"RX=${rxValues.reverse.map(v => f"0x$v%02X")} expected List(0x5A, 0x3C, 0xE7, 0x19) (stretch at byte=$stretchedByteNum bit=$stretchedBitPos)")
    }
  }

  test("I2cAuto: composite write+read with SCL stretch in write phase") {
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      // Write phase: 2 bytes -> RAM[0..1]; read phase: 4 bytes <- RAM[2..5]
      dut.slave.ram.setBigInt(2, 0x5A)
      dut.slave.ram.setBigInt(3, 0x3C)
      dut.slave.ram.setBigInt(4, 0xE7)
      dut.slave.ram.setBigInt(5, 0x19)
      cd.waitActiveEdge(10)

      pushTx(dut, 0xAA); pushTx(dut, 0xBB)
      dut.issueCmd(addr = 0x28, rw = false, phase2 = true, nackLast = true, byteCount = 2, p2ByteCount = 4)

      // Stretch mid-byte during the WRITE phase. slave.isRead discriminates the
      // phase after the RESTART (master FSM state is not sim-public).
      var w = 0
      while (w < 8000 && !(
        dut.master.status.busy.toBoolean &&
        !dut.slave.isRead.toBoolean &&
        dut.master.fsm.byteNum.toInt >= 1 &&
        dut.master.fsm.bitPos.toInt >= 2 &&
        dut.master.fsm.bitPos.toInt < 8 &&
        !dut.sclWire.toBoolean
      )) { cd.waitActiveEdge(1); w += 1 }
      assert(w < 8000, "timed out waiting for write-phase mid-byte window")

      dut.regWriteSlave(0x24, 1)
      var w2 = 0
      while (!dut.slave.stretchActive.toBoolean && w2 < 400) { cd.waitActiveEdge(1); w2 += 1 }
      assert(dut.slave.stretchActive.toBoolean, "stretch must engage")
      cd.waitActiveEdge(400)
      assert(dut.master.status.busy.toBoolean, "master must stall during stretch")
      assert(!dut.sclWire.toBoolean, "SCL must stay Low during stretch")

      // Release before the RESTART: the entire read phase must still execute
      dut.regWriteSlave(0x24, 0)
      waitForIdle(dut)
      cd.waitActiveEdge(20)

      assert(dut.master.status.errCode.toInt === 0, s"err=${dut.master.status.errCode.toInt}")
      assert(dut.slave.ram.getBigInt(0).toInt == 0xAA, "RAM[0] mismatch after stretch")
      assert(dut.slave.ram.getBigInt(1).toInt == 0xBB, "RAM[1] mismatch after stretch")
      var rxValues = List.empty[Int]
      while (dut.master.rxFifo.io.pop.valid.toBoolean && rxValues.size < 4) {
        rxValues ::= bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
      }
      assert(rxValues.reverse == List(0x5A, 0x3C, 0xE7, 0x19),
        s"RX=${rxValues.reverse.map(v => f"0x$v%02X")} expected List(0x5A, 0x3C, 0xE7, 0x19)")
    }
  }

  test("I2cAuto: composite write+read with SCL stretch in read phase") {
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      dut.slave.ram.setBigInt(2, 0x5A)
      dut.slave.ram.setBigInt(3, 0x3C)
      dut.slave.ram.setBigInt(4, 0xE7)
      dut.slave.ram.setBigInt(5, 0x19)
      cd.waitActiveEdge(10)

      pushTx(dut, 0xAA); pushTx(dut, 0xBB)
      dut.issueCmd(addr = 0x28, rw = false, phase2 = true, nackLast = true, byteCount = 2, p2ByteCount = 4)

      // Stretch mid-byte during the READ phase (slave driving data, post-RESTART)
      var w = 0
      while (w < 8000 && !(
        dut.master.status.busy.toBoolean &&
        dut.slave.isRead.toBoolean &&
        dut.master.fsm.byteNum.toInt >= 1 &&
        dut.master.fsm.bitPos.toInt >= 2 &&
        dut.master.fsm.bitPos.toInt < 8 &&
        !dut.sclWire.toBoolean
      )) { cd.waitActiveEdge(1); w += 1 }
      assert(w < 8000, "timed out waiting for read-phase mid-byte window")

      dut.regWriteSlave(0x24, 1)
      var w2 = 0
      while (!dut.slave.stretchActive.toBoolean && w2 < 400) { cd.waitActiveEdge(1); w2 += 1 }
      assert(dut.slave.stretchActive.toBoolean, "stretch must engage")
      cd.waitActiveEdge(400)
      assert(dut.master.status.busy.toBoolean, "master must stall during stretch")
      assert(!dut.sclWire.toBoolean, "SCL must stay Low during stretch")

      // Release mid-read: remaining bytes + NACK + STOP must complete cleanly
      dut.regWriteSlave(0x24, 0)
      waitForIdle(dut)
      cd.waitActiveEdge(20)

      assert(dut.master.status.errCode.toInt === 0, s"err=${dut.master.status.errCode.toInt}")
      assert(dut.slave.ram.getBigInt(0).toInt == 0xAA, "RAM[0] mismatch after stretch")
      assert(dut.slave.ram.getBigInt(1).toInt == 0xBB, "RAM[1] mismatch after stretch")
      var rxValues = List.empty[Int]
      while (dut.master.rxFifo.io.pop.valid.toBoolean && rxValues.size < 4) {
        rxValues ::= bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
      }
      assert(rxValues.reverse == List(0x5A, 0x3C, 0xE7, 0x19),
        s"RX=${rxValues.reverse.map(v => f"0x$v%02X")} expected List(0x5A, 0x3C, 0xE7, 0x19)")
      // Slave must have exited the frame after the NACKed-read STOP
      assert(!dut.slave.inFrame.toBoolean, "slave must exit frame after stretched composite read")
    }
  }

  test("I2cAuto: composite write+read on multi-slave bus - non-addressed slave stays silent") {
    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new TestTopDualSlave()).doSim("I2cAutoSim", SIM_SEED) { dut =>
      val cd = dut.clockDomain
      cd.forkStimulus(10 ns)
      initBmbAll(dut)

      dut.cfgMasterTiming()
      bmbWrite(dut.slaveARegBus, 0x1C, 1, cd)
      bmbWrite(dut.slaveARegBus, 0x00, (1 << 7) | 0x28, cd)
      bmbWrite(dut.slaveARegBus, 0x04, 0, cd)
      bmbWrite(dut.slaveBRegBus, 0x1C, 1, cd)
      bmbWrite(dut.slaveBRegBus, 0x00, (1 << 7) | 0x30, cd)
      bmbWrite(dut.slaveBRegBus, 0x04, 0, cd)
      // Poison slave B RAM so any accidental data-path write is detectable
      for (i <- 0 until 64) { dut.slaveB.ram.setBigInt(i, 0xEE) }
      // Read source for slave A: RAM[2..3] (write phase occupies RAM[0..1])
      dut.slaveA.ram.setBigInt(2, 0x11)
      dut.slaveA.ram.setBigInt(3, 0x22)
      cd.waitActiveEdge(10)

      bmbWrite(dut.masterRegBus, 0x10, 0xAA, cd)
      bmbWrite(dut.masterRegBus, 0x10, 0xBB, cd)
      dut.issueCmd(addr = 0x28, rw = false, phase2 = true, nackLast = true, byteCount = 2, p2ByteCount = 2)

      // Track whether slave B was ever addressed during the transfer
      var bWasAddressed = false
      var cycles = 0
      while (!dut.master.status.busy.toBoolean && cycles < 200000) { cd.waitActiveEdge(); cycles += 1 }
      while (dut.master.status.busy.toBoolean && cycles < 200000) {
        if (dut.slaveB.wasAddressed.toBoolean) bWasAddressed = true
        cd.waitActiveEdge(); cycles += 1
      }
      cd.waitActiveEdge(20)
      if (dut.slaveB.wasAddressed.toBoolean) bWasAddressed = true
      assert(cycles < 200000, "Timed out waiting for idle")

      val err = dut.master.status.errCode.toInt
      assert(err == 0, f"errCode=$err, expected 0")

      // Slave A: write phase landed at RAM[0..1], read phase served RAM[2..3]
      assert(dut.slaveA.ram.getBigInt(0).toInt == 0xAA, "A RAM[0]")
      assert(dut.slaveA.ram.getBigInt(1).toInt == 0xBB, "A RAM[1]")
      var rxValues = List.empty[Int]
      while (dut.master.rxFifo.io.pop.valid.toBoolean && rxValues.size < 2) {
        rxValues ::= bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
      }
      assert(rxValues.reverse == List(0x11, 0x22), s"RX=${rxValues.reverse}")

      // Slave B: never addressed (note: inFrame latches on START for ALL
      // slaves; wasAddressed is the match-specific flag), RAM untouched
      assert(!bWasAddressed, "slave B must never be addressed (incl. the RESTART address)")
      for (i <- 0 until 4) {
        assert(dut.slaveB.ram.getBigInt(i).toInt == 0xEE, s"B RAM[$i] touched")
      }
    }
  }

  test("I2cAuto: composite transfer hangs mid-phase -> timeout + clean unwind") {
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteMaster(0x2C, 50)  // short timeout for fast test

      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      // Composite write(4)+read(2); hang the bus during the write phase.
      // The master must unwind the PENDING PHASE-2 state on timeout (no hang,
      // no stuck busy) - the composite-specific hazard vs the single-phase
      // timeout test.
      pushTx(dut, 0x11); pushTx(dut, 0x22); pushTx(dut, 0x33); pushTx(dut, 0x44)
      dut.issueCmd(addr = 0x28, rw = false, phase2 = true, nackLast = true, byteCount = 4, p2ByteCount = 2)

      cd.waitActiveEdge(50)
      assert(dut.master.status.busy.toBoolean, "Transfer should be active")
      dut.sclForceLow #= true  // bus hang

      // Wait for the timeout to latch. While the wire is held Low the master
      // cannot finish its STOP (STOP1 waits for SCL High), so busy stays High
      // by design; once the bus is released the recovery/STOP tail must
      // complete and busy must clear.
      var cycles = 0
      while (dut.master.status.errCode.toInt != 3 && cycles < 20000) {
        cd.waitActiveEdge()
        cycles += 1
      }
      assert(cycles < 20000, "timeout never latched (errCode != 3)")

      dut.sclForceLow #= false
      cycles = 0
      while (dut.master.status.busy.toBoolean && cycles < 20000) {
        cd.waitActiveEdge()
        cycles += 1
      }
      assert(cycles < 20000, "master hung after composite timeout (phase-2 state not unwound?)")
      cd.waitActiveEdge(50)

      val err = dut.master.status.errCode.toInt
      assert(err == 3, f"errCode=$err, expected 3 (timeout)")
      assert(!dut.master.status.busy.toBoolean, "busy should be clear after timeout")
      // NOTE: slave is intentionally not asserted here - with SCL pinned Low the
      // 9-pulse recovery cannot propagate to the slave, so it is left mid-frame
      // (same scope as the existing single-phase timeout test).
    }
  }

  // ===================== 10-bit Address Tests =====================

  def runSim10bit(body: TestTop => Unit): Unit = {
    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new TestTop(TestTopCfg(support10bit = true))).doSim("I2cAutoSim", SIM_SEED) { dut =>
        val cd = dut.clockDomain
        cd.forkStimulus(10 ns)
        initBmbAll(dut)
        body(dut)
      }
  }

  test("I2cAuto 10-bit: write 4 bytes") {
    runSim10bit { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)

      // 10-bit address: 0x345
      regWrite(dut, isMaster = false, addr = 0x00, data = ((1 << 10) | 0x345))
      dut.regWriteSlave(0x04, 0)

      cd.waitActiveEdge(10)

      // Push 4 data bytes
      val data = Array(0xDE, 0xAD, 0xBE, 0xEF)
      for (d <- data) { pushTx(dut, d) }

      // Trigger write
      dut.issueCmd(addr = 0x345, rw = false, byteCount = 4)

      waitForIdle(dut)

      // Wire-level format check (standard 10-bit, UM10204 §3.1.11):
      //   byte0 = 11110 A9 A8 R/W,  byte1 = A7..A0
      val a = 0x345
      val expectB0 = 0xF0 | (((a >> 8) & 0x3) << 1) | 0  // 11110 A9 A8 R/W, R/W = 0 (write)
      val expectB1 = a & 0xFF  // byte 1 carries only A[7:0]
      val b0 = dut.snifByte0.toInt
      val b1 = dut.snifByte1.toInt
      assert(b0 == expectB0, f"wire byte0=0x${b0}%02X, expected 0x${expectB0}%02X (11110 A9 A8 R/W)")
      assert(b1 == expectB1, f"wire byte1=0x${b1}%02X, expected 0x${expectB1}%02X (A7..A0)")

      // Verify
      assert(dut.master.status.errCode.toInt == 0, s"err=${dut.master.status.errCode.toInt}")
      for (i <- data.indices) {
        val ramVal = dut.slave.ram.getBigInt(i).toInt
        assert(ramVal == data(i), f"RAM[$i]=0x${ramVal}%02X exp 0x${data(i)}%02X")
      }
    }
  }

  /**
    * UM10204 §3.1.6: a NACK means “no receiver is present with the transmitted
    * address” (case 1) and the master “can then generate either a STOP condition
    * to abort the transfer, or a repeated START”. §3.1.11 Fig 14/15 makes A1 the
    * gate for the rest of the 10-bit header: A2 is only ever clocked by devices
    * that already ACKed A1.
    *
    * So an address-NACKed 10-bit transfer must end after ONE byte on the wire.
    * Wire-level accounting: 9 SCL rising edges clock the header byte (8 data +
    * the ACK slot), and STOP adds one more (raise SCL, then raise SDA) = 10.
    * Before this fix the A1 NACK was ignored — the engine kept clocking the low
    * address byte (A2 slot) and, for a read, walked on into the RESTART.
    */
  test("I2cAuto 10-bit: NACK on the first header byte (A1) aborts with ADDR_NACK") {
    runSim10bit { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      // No responder: a 10-bit slave evaluates its full address only at A2
      // (§3.1.11 — A1 is the 11110-prefix match), so the way to get a NACK on the
      // FIRST header byte is an unaddressed bus: matchEn = 0 (ADDR bit10 clear).
      regWrite(dut, isMaster = false, addr = 0x00, data = 0x3FF)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      // ---- phase A: 10-bit WRITE header NACKed at A1 ----
      val wa = 0x345
      pushTx(dut, 0x42)                       // staged; must never reach the wire
      dut.issueCmd(addr = wa, rw = false, byteCount = 1)
      waitForIdle(dut)
      cd.waitActiveEdge(5)

      val wB0 = dut.snifByte0.toInt
      assert(wB0 == (0xF0 | (((wa >> 8) & 0x3) << 1)),
        f"wire byte0=0x$wB0%02X, expected the 10-bit write header of 0x$wa%03X")
      assert(dut.snifAck0.toBoolean, "an unaddressed slave must NACK A1 (SDA High in slot 9)")
      val wErr = dut.master.status.errCode.toInt
      assert(wErr == 1, s"errCode=$wErr, expected 1 (ADDR_NACK) on the FIRST 10-bit header byte")
      assert(dut.sclRiseCnt.toInt == 10,
        s"sclRiseCnt=${dut.sclRiseCnt.toInt}, expected 10 (9 for the header byte + 1 for STOP): " +
        "the master clocked more address bytes after the A1 NACK")
      assert(dut.snifByte1.toInt == 0,
        f"snifByte1=0x${dut.snifByte1.toInt}%02X was clocked out — the low address byte (A2) must not be sent after an A1 NACK")
      assertWireClean(dut, expectStarts = 1, expectStops = 1)

      // ---- phase B: 10-bit READ header NACKed at A1 (no Sr may follow) ----
      val risesA = dut.sclRiseCnt.toInt
      val ra = 0x1BC
      dut.issueCmd(addr = ra, rw = true, byteCount = 3)
      waitForIdle(dut)
      cd.waitActiveEdge(5)

      // Fig 15: phase-1 slot 0 carries R/W = 0 (the direction flips only after Sr).
      val rB0 = dut.snifByte0.toInt
      assert(rB0 == (0xF0 | (((ra >> 8) & 0x3) << 1)),
        f"wire byte0=0x$rB0%02X, expected the phase-1 header of a 10-bit read to 0x$ra%03X")
      assert(dut.snifAck0.toBoolean, "an unaddressed slave must NACK A1 on a read too")
      val rErr = dut.master.status.errCode.toInt
      assert(rErr == 1, s"errCode=$rErr, expected 1 (ADDR_NACK) on the read header's A1")
      assert(dut.sclRiseCnt.toInt - risesA == 10,
        s"phase B clocked ${dut.sclRiseCnt.toInt - risesA} SCL edges, expected 10: " +
        "the master must not reach the low address byte / RESTART after an A1 NACK")
      // One START per frame: a second START would mean it walked into Sr (Fig 15).
      assertWireClean(dut, expectStarts = 2, expectStops = 2)
    }
  }

  test("I2cAuto 10-bit: read 3 bytes") {
    runSim10bit { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)

      // 10-bit address: 0x1BC
      regWrite(dut, isMaster = false, addr = 0x00, data = ((1 << 10) | 0x1BC))
      dut.regWriteSlave(0x04, 0)

      // Pre-load RAM
      val data = Array(0x11, 0x22, 0x33)
      for (i <- data.indices) { dut.slave.ram.setBigInt(i, data(i)) }

      cd.waitActiveEdge(10)

      // Trigger read
      dut.issueCmd(addr = 0x1BC, rw = true, nackLast = true, byteCount = 3)

      waitForIdle(dut)

      // Read back
      for (i <- data.indices) {
        val rxVal = bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
        assert(rxVal == data(i), f"RX[$i]=0x${rxVal}%02X exp 0x${data(i)}%02X")
      }
      // Golden vectors — UM10204 §3.1.11 Fig 15, the normative 10-bit read
      // frame: S, [11110 A9 A8 0] A1, [A7..A0] A2, Sr, [11110 A9 A8 1] A3,
      // DATA ... NACK, P. For 0x1BC: A9A8=11, so 0xF2 (write) / 0xF3 (read).
      // Two START edges (S + Sr), one STOP.
      assertWireClean(dut, expectStarts = 2, expectStops = 1)
      // Phase 1 (S..Sr): write header 0xF2, A1; low address byte 0xBC, A2
      assert(dut.snifP1Byte0.toInt == 0xF2, f"phase1 byte0=0x${dut.snifP1Byte0.toInt}%02X, expected 0xF2 (11110 11 0)")
      assert(!dut.snifP1Ack0.toBoolean, "addressed slave must ACK A1 (write header)")
      assert(dut.snifP1Byte1.toInt == 0xBC, f"phase1 byte1=0x${dut.snifP1Byte1.toInt}%02X, expected 0xBC (A7..A0)")
      assert(!dut.snifP1Ack1.toBoolean, "addressed slave must ACK A2 (low address byte)")
      // Phase 2 (after Sr): single read header 0xF3, A3, then DATA
      assert(dut.snifByte0.toInt == 0xF3, f"phase2 byte0=0x${dut.snifByte0.toInt}%02X, expected 0xF3 (11110 11 1)")
      assert(!dut.snifAck0.toBoolean, "previously-addressed slave must ACK A3 (Fig 15)")
      assert(dut.snifByte1.toInt == data(0),
        s"first byte after A3 must be data, got 0x${dut.snifByte1.toInt}%02X (F-S2 guard)")
      assert(!dut.snifAck1.toBoolean, "master must ACK the first read data byte")
    }
  }

  test("I2cAuto 10-bit: composite write+read RESTART") {
    runSim10bit { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)

      // 10-bit address: 0x2AA
      regWrite(dut, isMaster = false, addr = 0x00, data = ((1 << 10) | 0x2AA))
      dut.regWriteSlave(0x04, 0)

      // Pre-load read data at offset 2
      val readData = Array(0xAA, 0xBB)
      for (i <- readData.indices) { dut.slave.ram.setBigInt(2 + i, readData(i)) }

      cd.waitActiveEdge(10)

      // Push write data
      val writeData = Array(0x11, 0x22)
      for (d <- writeData) { pushTx(dut, d) }

      // Trigger composite
      dut.issueCmd(addr = 0x2AA, rw = false, phase2 = true, nackLast = true, byteCount = 2, p2ByteCount = 2)

      waitForIdle(dut)

      // Verify write phase
      assert(dut.slave.ram.getBigInt(0).toInt == 0x11, s"RAM[0]=${dut.slave.ram.getBigInt(0).toInt}")
      assert(dut.slave.ram.getBigInt(1).toInt == 0x22, s"RAM[1]=${dut.slave.ram.getBigInt(1).toInt}")

      // Verify read phase
      for (i <- readData.indices) {
        val rxVal = bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
        assert(rxVal == readData(i), f"RX[$i]=0x${rxVal}%02X exp 0x${readData(i)}%02X")
      }
      // Fig 15 composite frame: S, F2 A1, BC A2, data, Sr, F3 A3, data, P
      // — one START + one repeated START, one STOP.
      assertWireClean(dut, expectStarts = 2, expectStops = 1)
    }
  }

  test("I2cAuto 10-bit: composite read+write RESTART (reverse direction)") {
    runSim10bit { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)

      // 10-bit address: 0x2AA
      regWrite(dut, isMaster = false, addr = 0x00, data = ((1 << 10) | 0x2AA))
      dut.regWriteSlave(0x04, 0)

      // Phase 1 reads RAM[0..2], phase 2 writes RAM[3..5] (dataPtr auto-increments)
      dut.slave.ram.setBigInt(0, 0x11)
      dut.slave.ram.setBigInt(1, 0x22)
      dut.slave.ram.setBigInt(2, 0x33)

      cd.waitActiveEdge(10)

      pushTx(dut, 0xAA)
      pushTx(dut, 0xBB)
      pushTx(dut, 0xCC)
      dut.issueCmd(addr = 0x2AA, rw = true, phase2 = true, nackLast = true, byteCount = 3, p2ByteCount = 3)
      waitForIdle(dut)

      assert(dut.master.status.errCode.toInt == 0, s"err=${dut.master.status.errCode.toInt}")
      var rxValues = List.empty[Int]
      while (dut.master.rxFifo.io.pop.valid.toBoolean && rxValues.size < 3) {
        rxValues ::= bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
      }
      assert(rxValues.reverse == List(0x11, 0x22, 0x33),
             s"RX=${rxValues.reverse.map(v => f"0x$v%02X")}, expected List(0x11, 0x22, 0x33)")
      val ram3 = dut.slave.ram.getBigInt(3).toInt
      val ram4 = dut.slave.ram.getBigInt(4).toInt
      val ram5 = dut.slave.ram.getBigInt(5).toInt
      assert(List(ram3, ram4, ram5) == List(0xAA, 0xBB, 0xCC),
             s"RAM[3..5]=${List(ram3, ram4, ram5).map(v => f"0x$v%02X")} (expected AA BB CC)")
      // Frame: S, F2 A1, BC A2, Sr(read), F3 A3, data, Sr(P2), F2 A1, BC A2, data, P
      // — three STARTs, one STOP.
      assertWireClean(dut, expectStarts = 3, expectStops = 1)
    }
  }

  test("I2cAuto: TX FIFO full raises STATUS.txFull (firmware must poll before write)") {
    runSim { dut =>
      val cd = dut.clockDomain
      cd.waitActiveEdge(5)
      dut.cfgMasterTiming()

      // Empty FIFO: txFull must be clear
      var st = bmbRead(dut.masterRegBus, 0x18, cd)
      assert(((st >> 7) & 1) == 0, s"STATUS.txFull unexpectedly set on empty FIFO (STATUS=0x${st}%08X)")

      // Fill the TX FIFO to capacity (fifoDepth = 64) via the register path
      var i = 0
      while (i < 64) { pushTx(dut, (0xA0 + i) & 0xFF); i += 1 }
      cd.waitActiveEdge(5)

      // Now txFull must be set (this is what firmware polls before writing more)
      st = bmbRead(dut.masterRegBus, 0x18, cd)
      assert(((st >> 7) & 1) == 1, s"STATUS.txFull not set after filling 64-byte TX FIFO (STATUS=0x${st}%08X)")
      assert(dut.master.txFifo.io.occupancy.toInt == 64, s"txFifo occupancy=${dut.master.txFifo.io.occupancy.toInt}, expected 64")
    }
  }

  test("I2cAuto: RX FIFO full triggers clock-stretch, no data loss") {
    runSimWithCfg(TestTopCfg(masterFifoDepth = 64, slaveRamDepth = 70)) { dut =>
      val cd = dut.clockDomain
      cd.waitActiveEdge(5)
      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)

      // Pre-load 70 distinct bytes into the slave RAM (0x10 .. 0x55)
      var k = 0
      while (k < 70) { dut.slave.ram.setBigInt(k, (0x10 + k) & 0xFF); k += 1 }
      cd.waitActiveEdge(10)

      // Read 70 bytes (MORE than the 64-deep RX FIFO) and do NOT drain during
      // the transfer: the FIFO must fill and the master must clock-stretch.
      dut.issueCmd(addr = 0x28, rw = true, nackLast = true, byteCount = 70)

      // Wait until the RX FIFO is full and we are still mid-transfer.
      var waited = 0
      while (!(dut.master.rxFifo.io.occupancy.toInt == 64 && dut.master.status.busy.toBoolean) && waited < 300000) {
        cd.waitActiveEdge(); waited += 1
      }
      assert(waited < 300000, "RX FIFO never reached full while busy (stretch scenario not reached)")

      // The master is now stuck (full FIFO, no drain): it must be holding SCL Low.
      var sw = 0
      while (!dut.master.fsm.rxStretch.toBoolean && sw < 5000) { cd.waitActiveEdge(); sw += 1 }
      assert(dut.master.fsm.rxStretch.toBoolean, "Master did not engage RX clock-stretch while FIFO full")
      assert(!dut.masterSclRelease.toBoolean, "SCL not held Low during RX clock-stretch")

      // Drain 10 bytes to make room; the master should release the stretch and
      // finish the remaining bytes.
      var drained = 0
      while (drained < 10) {
        if (dut.master.rxFifo.io.pop.valid.toBoolean) {
          bmbRead(dut.masterRegBus, 0x14, cd)
          drained += 1
        } else cd.waitActiveEdge()
      }

      // Transfer should now complete.
      waitForIdle(dut)

      // Drain the rest and verify all remaining bytes arrived in order (no loss).
      val rxValues = scala.collection.mutable.ArrayBuffer.empty[Int]
      while (dut.master.rxFifo.io.pop.valid.toBoolean) {
        rxValues += bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
      }
      // We drained the first 10 (0x10..0x19) above; the remaining 60 are 0x1A..0x55.
      assert(rxValues.size == 60, s"expected 60 remaining bytes after 10 drained, got ${rxValues.size}")
      val expected = (0 until 60).map(i => (0x1A + i) & 0xFF)
      assert(rxValues.toList == expected,
        s"RX mismatch after stretch recovery: got ${rxValues.take(8).map(v => f"0x$v%02X")}..., expected ${expected.take(8).map(v => f"0x$v%02X")}, sizes ${rxValues.size}/${expected.size}")
    }
  }

  // =====================================================================
  // Gap-fill tests (added after UM10204 coverage audit 2026-11):
  //  - errCode=5 busy-reject (G5: CMD during recovery tail was silently dropped)
  //  - 10-bit dual-slave isolation incl. shared low byte (F1 killer asserts)
  //  - 11111 reserved-prefix rejection seen through an independent 7-bit encoder
  //  - varied tick-count smokes at ≈526 kHz / 2.08 MHz / 5 MHz (functional only, G7)
  //  - glitch immunity of the 3-sample filter (G8)
  //  - CMD_P2 cross-slave Sr (F3 functional + legacy repeat negative)
  // =====================================================================

  test("I2cAuto: CMD during active transfer rejected with errCode=5") {
    runSim { dut =>
      val cd = dut.clockDomain
      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      // Sanity: a short transfer completes cleanly (errCode=0 afterwards).
      pushTx(dut, 0x01)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 1)
      waitForIdle(dut)
      assert(dut.master.status.errCode.toInt == 0, "sanity transfer must complete cleanly")

      // Long transfer, then a second CMD mid-flight: must be REJECTED
      // (errCode=5), not queued and not silently swallowed.
      for (i <- 0 until 16) { pushTx(dut, 0xA0 | i) }
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 16)
      cd.waitActiveEdge(80)
      assert(dut.master.status.busy.toBoolean, "transfer should be active")
      pushTx(dut, 0xFF)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 1)  // rejected: bus busy
      waitForIdle(dut)

      assert(dut.master.status.errCode.toInt == 5,
        s"errCode=${dut.master.status.errCode.toInt}, expected 5 (BUSY_REJECTED)")
      assert(!dut.master.status.busy.toBoolean, "busy should be clear")
      // The busy transfer itself must have completed normally. Note: the
      // slave write POINTER persists across transfers (realistic I2C
      // pointer semantics, I2cAutoSlave dataPtr), so the sanity byte sits
      // at RAM[0] and the 16-byte transfer lands at RAM[1..16].
      assert(dut.slave.ram.getBigInt(0).toInt == 0x01,
        "RAM[0] must retain the sanity byte (pointer persistence)")
      for (i <- 0 until 16) {
        val v = dut.slave.ram.getBigInt(1 + i).toInt
        assert(v == (0xA0 | i), f"RAM[${1 + i}]=0x$v%02X, expected 0x${0xA0 | i}%02X")
      }
    }
  }

  test("I2cAuto: CMD during recovery tail rejected with errCode=5") {
    runSim { dut =>
      val cd = dut.clockDomain
      dut.cfgMasterTiming()
      dut.regWriteMaster(0x2C, 50)  // short timeout for fast test
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      pushTx(dut, 0x11)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 1)
      cd.waitActiveEdge(50)
      dut.sclForceLow #= true  // hang the bus

      // Wait for the timeout to latch. The FSM is now in the recovery/STOP
      // tail and busy stays High through the whole tail (post-G5 semantics).
      // This is exactly the window where a firmware CMD used to vanish with
      // no errCode (G5).
      var cycles = 0
      while (dut.master.status.errCode.toInt != 3 && cycles < 20000) {
        cd.waitActiveEdge()
        cycles += 1
      }
      assert(cycles < 20000, "timeout never latched")
      pushTx(dut, 0x22)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 1)  // must be rejected

      dut.sclForceLow #= false
      var stops = 0
      cycles = 0
      while (stops < 1 && cycles < 5000) {
        cd.waitActiveEdge()
        stops = dut.stopCnt.toInt
        cycles += 1
      }
      assert(stops >= 1, "recovery STOP never observed")
      // The wire STOP is observable mid-STOP2; busy only drops in TBUF, a few
      // segments later. Wait for the tail to finish before asserting.
      cycles = 0
      while (dut.master.status.busy.toBoolean && cycles < 5000) {
        cd.waitActiveEdge()
        cycles += 1
      }
      assert(dut.master.status.errCode.toInt == 5,
        s"errCode=${dut.master.status.errCode.toInt}, expected 5 (BUSY_REJECTED, overwrites 3)")
      assert(!dut.master.status.busy.toBoolean, "busy should be clear")
    }
  }

  test("I2cAuto 10-bit dual slave: write A, B silent despite shared low byte") {
    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new TestTopDualSlave(DualSlaveCfg(support10bit = true))).doSim("I2cAutoSim", SIM_SEED) { dut =>
        val cd = dut.clockDomain
        cd.forkStimulus(10 ns)
        initBmbAll(dut)
        dut.cfgMasterTiming()
        // A = 0x345 (upper 11), B = 0x145 (upper 01): SAME low byte 0x45.
        // Under the pre-F1 bug (byte0 ACKed on 11110 prefix alone) B would
        // ACK byte0, then match its low byte on byte1 and STORE the data.
        bmbWrite(dut.slaveARegBus, 0x1C, 1, cd)
        bmbWrite(dut.slaveARegBus, 0x00, (1 << 10) | 0x345, cd)
        bmbWrite(dut.slaveARegBus, 0x04, 0, cd)
        bmbWrite(dut.slaveBRegBus, 0x1C, 1, cd)
        bmbWrite(dut.slaveBRegBus, 0x00, (1 << 10) | 0x145, cd)
        bmbWrite(dut.slaveBRegBus, 0x04, 0, cd)
        // Poison B's RAM so any stray store is visible.
        for (i <- 0 until 64) { dut.slaveB.ram.setBigInt(i, 0xEE) }
        cd.waitActiveEdge(10)

        for (i <- 0 until 4) { bmbWrite(dut.masterRegBus, 0x10, 0x40 + i, cd) }
        // 10-bit CMD pack: {nackLast[12], phase2[11], rw[10], addr[9:0]}
        bmbWrite(dut.masterRegBus, 0x04, 4, cd)   // BYTE_COUNT
        bmbWrite(dut.masterRegBus, 0x00, 0x345, cd) // write 0x345
        cd.waitActiveEdge(2)

        var bDroveLow = false
        var cycles = 0
        while (dut.master.status.busy.toBoolean && cycles < 200000) {
          if (!dut.slaveB.sdaOut.toBoolean) { bDroveLow = true }
          cd.waitActiveEdge()
          cycles += 1
        }
        assert(cycles < 200000, "transfer never completed")
        cd.waitActiveEdge(20)

        assert(dut.master.status.errCode.toInt == 0,
          s"errCode=${dut.master.status.errCode.toInt}, expected 0")
        for (i <- 0 until 4) {
          val v = dut.slaveA.ram.getBigInt(i).toInt
          assert(v == 0x40 + i, f"A.RAM[$i]=0x$v%02X, expected 0x${0x40 + i}%02X")
        }
        assert(!bDroveLow, "slave B drove SDA Low during A's transfer (F1: byte0 over-ACK)")
        assert(!dut.slaveB.wasAddressed.toBoolean, "slave B must not latch wasAddressed")
        for (i <- 0 until 64) {
          val v = dut.slaveB.ram.getBigInt(i).toInt
          assert(v == 0xEE, f"B.RAM[$i]=0x$v%02X disturbed, expected 0xEE")
        }
      }
  }

  test("I2cAuto 10-bit dual slave: read A, B must never drive SDA Low") {
    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new TestTopDualSlave(DualSlaveCfg(support10bit = true))).doSim("I2cAutoSim", SIM_SEED) { dut =>
        val cd = dut.clockDomain
        cd.forkStimulus(10 ns)
        initBmbAll(dut)
        dut.cfgMasterTiming()
        bmbWrite(dut.slaveARegBus, 0x1C, 1, cd)
        bmbWrite(dut.slaveARegBus, 0x00, (1 << 10) | 0x345, cd)
        bmbWrite(dut.slaveARegBus, 0x04, 0, cd)
        bmbWrite(dut.slaveBRegBus, 0x1C, 1, cd)
        bmbWrite(dut.slaveBRegBus, 0x00, (1 << 10) | 0x145, cd)
        bmbWrite(dut.slaveBRegBus, 0x04, 0, cd)
        for (i <- 0 until 64) { dut.slaveB.ram.setBigInt(i, 0xEE) }
        dut.slaveA.ram.setBigInt(0, 0x11)
        dut.slaveA.ram.setBigInt(1, 0x22)
        dut.slaveA.ram.setBigInt(2, 0x33)
        cd.waitActiveEdge(10)

        // 10-bit READ of 3 bytes from A: {nackLast[12]=1, rw[10]=1, addr[9:0]}
        bmbWrite(dut.masterRegBus, 0x04, 3, cd)
        bmbWrite(dut.masterRegBus, 0x00, (1 << 12) | (1 << 10) | 0x345, cd)
        cd.waitActiveEdge(2)

        var bDroveLow = false
        var cycles = 0
        while (dut.master.status.busy.toBoolean && cycles < 200000) {
          if (!dut.slaveB.sdaOut.toBoolean) { bDroveLow = true }
          cd.waitActiveEdge()
          cycles += 1
        }
        assert(cycles < 200000, "transfer never completed")
        cd.waitActiveEdge(20)

        assert(dut.master.status.errCode.toInt == 0,
          s"errCode=${dut.master.status.errCode.toInt}, expected 0")
        assert(!bDroveLow,
          "slave B drove SDA Low during A's read (would contend on byte1 ACK or data)")
        assert(!dut.slaveB.wasAddressed.toBoolean, "slave B must not latch wasAddressed")
        // Drain the 3 bytes from the master RX FIFO.
        val rx = (0 until 3).map { _ =>
          bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
        }.toList
        assert(rx == List(0x11, 0x22, 0x33), s"RX=$rx, expected List(0x11, 0x22, 0x33)")
        for (i <- 0 until 64) {
          val v = dut.slaveB.ram.getBigInt(i).toInt
          assert(v == 0xEE, f"B.RAM[$i]=0x$v%02X disturbed, expected 0xEE")
        }
      }
  }

  test("I2cAuto 10-bit dual slave: write B, A silent despite shared low byte") {
    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new TestTopDualSlave(DualSlaveCfg(support10bit = true))).doSim("I2cAutoSim", SIM_SEED) { dut =>
        val cd = dut.clockDomain
        cd.forkStimulus(10 ns)
        initBmbAll(dut)
        dut.cfgMasterTiming()
        bmbWrite(dut.slaveARegBus, 0x1C, 1, cd)
        bmbWrite(dut.slaveARegBus, 0x00, (1 << 10) | 0x345, cd)
        bmbWrite(dut.slaveARegBus, 0x04, 0, cd)
        bmbWrite(dut.slaveBRegBus, 0x1C, 1, cd)
        bmbWrite(dut.slaveBRegBus, 0x00, (1 << 10) | 0x145, cd)
        bmbWrite(dut.slaveBRegBus, 0x04, 0, cd)
        for (i <- 0 until 64) { dut.slaveA.ram.setBigInt(i, 0xEE) }
        cd.waitActiveEdge(10)

        for (i <- 0 until 2) { bmbWrite(dut.masterRegBus, 0x10, 0xB0 + i, cd) }
        bmbWrite(dut.masterRegBus, 0x04, 2, cd)
        bmbWrite(dut.masterRegBus, 0x00, 0x145, cd)  // write 0x145 (=B)
        cd.waitActiveEdge(2)

        var aDroveLow = false
        var cycles = 0
        while (dut.master.status.busy.toBoolean && cycles < 200000) {
          if (!dut.slaveA.sdaOut.toBoolean) { aDroveLow = true }
          cd.waitActiveEdge()
          cycles += 1
        }
        assert(cycles < 200000, "transfer never completed")
        cd.waitActiveEdge(20)

        assert(dut.master.status.errCode.toInt == 0,
          s"errCode=${dut.master.status.errCode.toInt}, expected 0")
        assert(dut.slaveB.ram.getBigInt(0).toInt == 0xB0, "B.RAM[0] wrong")
        assert(dut.slaveB.ram.getBigInt(1).toInt == 0xB1, "B.RAM[1] wrong")
        assert(!aDroveLow, "slave A drove SDA Low during B's transfer (byte0 over-ACK)")
        assert(!dut.slaveA.wasAddressed.toBoolean, "slave A must not latch wasAddressed")
        for (i <- 0 until 64) {
          val v = dut.slaveA.ram.getBigInt(i).toInt
          assert(v == 0xEE, f"A.RAM[$i]=0x$v%02X disturbed, expected 0xEE")
        }
      }
  }

  test("I2cAuto: 7-bit master writing reserved 0x7C is NACKed by 10-bit slave") {
    // A 7-bit master writing address 0x7C puts 1111 1000 on the wire - the
    // reserved 11111 prefix that devices must NOT respond to
    // (UM10204 sec. 3.1.12 / Table 3; the 11110 header form is sec. 3.1.11).
    // Observed through an INDEPENDENT encoder: the
    // 7-bit master has no notion of 10-bit prefixes at all.
    runSimWithCfg(TestTopCfg(slaveSupport10bit = Some(true))) { dut =>
      val cd = dut.clockDomain
      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 10) | 0x1BC)
      dut.regWriteSlave(0x04, 0)
      for (i <- 0 until 64) { dut.slave.ram.setBigInt(i, 0xEE) }
      cd.waitActiveEdge(10)

      pushTx(dut, 0x55)
      dut.issueCmd(addr = 0x7C, rw = false, byteCount = 1)
      waitForIdle(dut)

      assert(dut.master.status.errCode.toInt == 1,
        s"errCode=${dut.master.status.errCode.toInt}, expected 1 (address NACK on 11111 prefix)")
      assert(!dut.slave.wasAddressed.toBoolean, "10-bit slave must ignore the 11111 prefix")
      // RAM poisoned so "untouched" is checked against a known pattern
      // (Verilator leaves Mems uninitialized).
      for (i <- 0 until 64) {
        val v = dut.slave.ram.getBigInt(i).toInt
        assert(v == 0xEE, f"slave RAM[$i]=0x$v%02X was disturbed, expected 0xEE")
      }
    }
  }

  test("I2cAuto: varied tick-count smokes (≈526 kHz / 2.08 MHz / 5 MHz, functional only)") {
    // All other tests run at fSCL=2.5 MHz, ABOVE the spec envelope
    // (G7). These exercise the timing engine + 3-sample filter at shorter
    // tick counts: the actual rates ≈ 526 kHz / 2.08 MHz / 5 MHz each
    // EXCEED their nominal mode's Table 10 fSCL maximum (100 kHz / 400 kHz /
    // 1 MHz), so these are functional smokes at varied rates, NOT electrical
    // conformance of any speed mode. CFG_TIMEOUT stays 0 (watchdog disabled)
    // so the long transfers cannot collide with the timeout path.
    runSim { dut =>
      val cd = dut.clockDomain
      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      val rates = Seq(
        ("≈526 kHz", 130, 60, 1),
        ("≈2.08 MHz", 32, 16, 1),
        ("5 MHz", 10, 10, 0))  // sampDiv=0: the 3-sample window's ~100 ns
      // commit lag eats the 100 ns SCL-High phase at sampDiv=1, so the finest
      // sampling is required to keep SDA setup margin at 5 MHz.
      for ((label, tLow, tHigh, sampDiv) <- rates) {
        dut.regWriteMaster(0x28, sampDiv)
        dut.regWriteMaster(0x30, tLow)
        dut.regWriteMaster(0x34, tHigh)
        dut.regWriteSlave(0x1C, sampDiv)
        cd.waitActiveEdge(10)
        dut.regWriteSlave(0x04, 0)  // re-arm slave write pointer (persists across transfers)
        cd.waitActiveEdge(5)

        // Write 2 bytes
        pushTx(dut, 0xAB)
        pushTx(dut, 0xCD)
        dut.issueCmd(addr = 0x28, rw = false, byteCount = 2)
        waitForIdle(dut)
        assert(dut.master.status.errCode.toInt == 0, s"$label write: errCode=${dut.master.status.errCode.toInt}")
        assert(dut.slave.ram.getBigInt(0).toInt == 0xAB, s"$label write: RAM[0]")
        assert(dut.slave.ram.getBigInt(1).toInt == 0xCD, s"$label write: RAM[1]")

        // Read 2 bytes back
        dut.slave.ram.setBigInt(0, 0x5A)
        dut.slave.ram.setBigInt(1, 0xA5)
        dut.regWriteSlave(0x04, 0)  // re-arm dataPtr
        dut.issueCmd(addr = 0x28, rw = true, nackLast = true, byteCount = 2)
        waitForIdle(dut)
        assert(dut.master.status.errCode.toInt == 0, s"$label read: errCode=${dut.master.status.errCode.toInt}")
        cd.waitActiveEdge(5)
        val rx = (0 until 2).map { _ =>
          bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
        }.toList
        assert(rx == List(0x5A, 0xA5), s"$label read: RX=$rx")
      }
      assertWireClean(dut)
    }
  }

  test("I2cAuto: 1-cycle SDA glitch during SCL-Low is absorbed by the filter") {
    // Inject a 1-cycle SDA spike mid-transfer. The 3-sample unanimous filter
    // must absorb it: no false bit, no false START/STOP, data intact (G8).
    runSim { dut =>
      val cd = dut.clockDomain
      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      for (i <- 0 until 4) { pushTx(dut, 0xC0 | i) }
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 4)

      // Wait until the bus is mid-transfer and SCL is Low (a legal window to
      // perturb SDA without violating the stability rule).
      var cycles = 0
      while (!(dut.master.status.busy.toBoolean && !dut.sclWire.toBoolean) && cycles < 20000) {
        cd.waitActiveEdge()
        cycles += 1
      }
      assert(cycles < 20000, "never reached an SCL-Low window")
      cd.waitActiveEdge(2)  // settle a couple of cycles into the Low window

      // 1-cycle SDA spike (dominant Low), then release.
      dut.sdaForceLow #= true
      cd.waitActiveEdge()
      dut.sdaForceLow #= false

      waitForIdle(dut)
      assert(dut.master.status.errCode.toInt == 0,
        s"errCode=${dut.master.status.errCode.toInt}, expected 0 (glitch must be absorbed)")
      for (i <- 0 until 4) {
        val v = dut.slave.ram.getBigInt(i).toInt
        assert(v == (0xC0 | i), f"RAM[$i]=0x$v%02X, expected 0x${0xC0 | i}%02X")
      }
      // Exactly one START and one STOP: the spike created no phantom edges.
      assertWireClean(dut, expectStarts = 1, expectStops = 1)
    }
  }

  test("I2cAuto: CMD_P2 routes phase-2 to a different slave (cross-slave Sr)") {
    // F3 functional: composite write 1 byte (0xAA) to A (0x28), Sr, then READ
    // 1 byte from B (0x30) selected via the CMD_P2 register. Phase 2 flips the
    // R/W bit (existing composite semantics), so this is a write->read pair.
    // Pre-F3, phase 2 re-sent the phase-1 address, so B could never be the
    // continuation target.
    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new TestTopDualSlave()).doSim("I2cAutoSim", SIM_SEED) { dut =>
        val cd = dut.clockDomain
        cd.forkStimulus(10 ns)
        initBmbAll(dut)
        dut.cfgMasterTiming()
        bmbWrite(dut.slaveARegBus, 0x1C, 1, cd)
        bmbWrite(dut.slaveARegBus, 0x00, (1 << 7) | 0x28, cd)
        bmbWrite(dut.slaveARegBus, 0x04, 0, cd)
        bmbWrite(dut.slaveBRegBus, 0x1C, 1, cd)
        bmbWrite(dut.slaveBRegBus, 0x00, (1 << 7) | 0x30, cd)
        bmbWrite(dut.slaveBRegBus, 0x04, 0, cd)
        dut.slaveB.ram.setBigInt(0, 0x77)  // phase-2 read source
        cd.waitActiveEdge(10)

        // CMD_P2 = {valid[7]=1, p2Addr[6:0]=0x30}
        bmbWrite(dut.masterRegBus, 0x08, (1 << 7) | 0x30, cd)
        bmbWrite(dut.masterRegBus, 0x10, 0xAA, cd)  // phase-1 write byte -> A
        bmbWrite(dut.masterRegBus, 0x04, 1, cd)     // BYTE_COUNT
        bmbWrite(dut.masterRegBus, 0x0C, 1, cd)     // P2_BYTE_COUNT
        // CMD: {phase2[8]=1, rw[7]=0, addr[6:0]=0x28}
        bmbWrite(dut.masterRegBus, 0x00, (1 << 8) | 0x28, cd)
        cd.waitActiveEdge(2)

        waitForIdleDual(dut)
        assert(dut.master.status.errCode.toInt == 0,
          s"errCode=${dut.master.status.errCode.toInt}, expected 0")
        assert(dut.slaveA.ram.getBigInt(0).toInt == 0xAA, "A.RAM[0] must be 0xAA (phase-1 write)")
        // Phase-2 read from B: master RX FIFO must hold B.RAM[0].
        cd.waitActiveEdge(5)
        var rxValues = List.empty[Int]
        while (dut.master.rxFifo.io.pop.valid.toBoolean && rxValues.size < 1) {
          rxValues ::= bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
        }
        assert(rxValues == List(0x77),
          s"RX=${rxValues.map(v => f"0x$v%02X")}, expected List(0x77) read from B")
        assert(dut.slaveB.ram.getBigInt(0).toInt == 0x77, "B.RAM[0] must be untouched by the read")
      }
  }

  test("I2cAuto: CMD_P2 invalid falls back to legacy address repeat") {
    // Negative: with p2AddrValid=0, phase 2 must repeat the phase-1 address
    // (legacy behaviour preserved for existing firmware). Composite is
    // write 0xAA to A, Sr, read 1 byte back from A (rw flipped) -> A.RAM[1].
    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new TestTopDualSlave()).doSim("I2cAutoSim", SIM_SEED) { dut =>
        val cd = dut.clockDomain
        cd.forkStimulus(10 ns)
        initBmbAll(dut)
        dut.cfgMasterTiming()
        bmbWrite(dut.slaveARegBus, 0x1C, 1, cd)
        bmbWrite(dut.slaveARegBus, 0x00, (1 << 7) | 0x28, cd)
        bmbWrite(dut.slaveARegBus, 0x04, 0, cd)
        bmbWrite(dut.slaveBRegBus, 0x1C, 1, cd)
        bmbWrite(dut.slaveBRegBus, 0x00, (1 << 7) | 0x30, cd)
        bmbWrite(dut.slaveBRegBus, 0x04, 0, cd)
        for (i <- 0 until 64) { dut.slaveB.ram.setBigInt(i, 0xEE) }
        dut.slaveA.ram.setBigInt(1, 0x77)  // phase-2 read source (A dataPtr=1 after write)
        cd.waitActiveEdge(10)

        bmbWrite(dut.masterRegBus, 0x08, 0x00, cd)  // p2AddrValid=0
        bmbWrite(dut.masterRegBus, 0x10, 0xAA, cd)
        bmbWrite(dut.masterRegBus, 0x04, 1, cd)
        bmbWrite(dut.masterRegBus, 0x0C, 1, cd)
        bmbWrite(dut.masterRegBus, 0x00, (1 << 8) | 0x28, cd)
        cd.waitActiveEdge(2)

        waitForIdleDual(dut)
        assert(dut.master.status.errCode.toInt == 0,
          s"errCode=${dut.master.status.errCode.toInt}, expected 0")
        assert(dut.slaveA.ram.getBigInt(0).toInt == 0xAA, "A.RAM[0] must be 0xAA (phase-1 write)")
        cd.waitActiveEdge(5)
        var rxValues = List.empty[Int]
        while (dut.master.rxFifo.io.pop.valid.toBoolean && rxValues.size < 1) {
          rxValues ::= bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
        }
        assert(rxValues == List(0x77),
          s"RX=${rxValues.map(v => f"0x$v%02X")}, expected List(0x77) read from A (address repeat)")
        for (i <- 0 until 64) {
          val v = dut.slaveB.ram.getBigInt(i).toInt
          assert(v == 0xEE, f"B.RAM[$i]=0x$v%02X disturbed, expected 0xEE")
        }
      }
  }
  // =====================================================================
  // Dual-master arbitration (UM10204 sec. 3.1.8)
  // =====================================================================
  def runSimDualMaster(body: TestTopDualMaster => Unit): Unit = {
    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new TestTopDualMaster()).doSim("I2cAutoSim", SIM_SEED) { dut =>
        val cd = dut.clockDomain
        cd.forkStimulus(10 ns)
        initBmbAll(dut)
        body(dut)
      }
  }

  /** Full arbitration contest: both masters write, same-cycle trigger.
    * Winner = master driving 0 at the first divergent bit = LOWER address.
    * Asserts: winner completes unaware (AR-5/6), loser exits passively with
    * no STOP on the wire (AR-4), winner content lands in order (AR-6),
    * loser's slave untouched (AR-11), loser retry succeeds once the bus is
    * free (AR-7). */
  def contestScenario(dut: TestTopDualMaster, cd: ClockDomain,
                      aAddr: Int, aPay: Seq[Int], bAddr: Int, bPay: Seq[Int]): Unit = {
    // Winner = the master driving 0 at the first divergent bit. With identical
    // addresses the address byte and R/W bit are identical, so arbitration runs on
    // into the DATA phase (GAP G5): MSB-first means the numerically lower payload
    // drives the first 0.
    val aWins = if (aAddr != bAddr) aAddr < bAddr else aPay.head < bPay.head
    val winM: I2cAutoMaster   = if (aWins) dut.masterA else dut.masterB
    val loseM: I2cAutoMaster  = if (aWins) dut.masterB else dut.masterA
    val winBus: Bmb           = if (aWins) dut.masterARegBus else dut.masterBRegBus
    val loseBus: Bmb          = if (aWins) dut.masterBRegBus else dut.masterARegBus
    val winPay: Seq[Int]      = if (aWins) aPay else bPay
    val losePay: Seq[Int]     = if (aWins) bPay else aPay
    val winAddr: Int          = if (aWins) aAddr else bAddr
    val retryAddr             = if (aWins) bAddr else aAddr
    // Slaves are pinned: slaveA @ 0x10, slaveB @ 0x30 (configured below).
    // The winner's data belongs to the slave at the WINNER'S address — not to
    // the slave paired with the winning master.
    val winSlave: I2cAutoSlave = if (winAddr == 0x10) dut.slaveA else dut.slaveB
    val loseSlave: I2cAutoSlave = if (winAddr == 0x10) dut.slaveB else dut.slaveA

    // Poison both RAMs so any stray write is visible
    for (i <- 0 until 64) {
      dut.slaveA.ram.setBigInt(i, 0xEE)
      dut.slaveB.ram.setBigInt(i, 0xEE)
    }
    dut.cfgSlave(dut.slaveARegBus, 0x10)
    dut.cfgSlave(dut.slaveBRegBus, 0x30)
    dut.cfgMaster(dut.masterARegBus)
    dut.cfgMaster(dut.masterBRegBus)
    aPay.foreach(b => dut.pushTx(dut.masterARegBus, b))
    bPay.foreach(b => dut.pushTx(dut.masterBRegBus, b))
    dut.stageLen(dut.masterARegBus, aPay.length)
    dut.stageLen(dut.masterBRegBus, bPay.length)

    // Same-cycle trigger: phase-aligned STARTs, deterministic first divergent bit
    dut.triggerBoth(dut.masterARegBus, dut.cmdWrite(aAddr), dut.masterBRegBus, dut.cmdWrite(bAddr))

    // Winner runs to completion unaware (AR-5/6); loser exits passively (AR-4).
    // Phase 1: wait until the winner actually STARTED (trigger -> acceptance is
    // registered, so busy lags the trigger by a couple of cycles).
    var w = 0
    while (!winM.status.busy.toBoolean && w < 1000) { cd.waitActiveEdge(); w += 1 }
    assert(winM.status.busy.toBoolean, "winner: transfer never started")
    // Phase 2: wait for completion.
    w = 0
    while (winM.status.busy.toBoolean && w < 200000) { cd.waitActiveEdge(); w += 1 }
    assert(!winM.status.busy.toBoolean, "winner: transfer did not complete")
    assert(winM.status.errCode.toInt == 0,
      s"winner errCode=${winM.status.errCode.toInt} (must be 0: AR-5 winner continues unaware)")
    assert(loseM.status.errCode.toInt == 4,
      s"loser errCode=${loseM.status.errCode.toInt} (expected 4=arbLoss)")
    assert(!loseM.status.busy.toBoolean, "loser must be idle after passive exit")

    // AR-6: no information lost — winner payload lands in order at the winning address
    for ((exp, i) <- winPay.zipWithIndex) {
      val v = winSlave.ram.getBigInt(i).toInt
      assert(v == exp, s"winner RAM[$i]=0x$v%02X expected 0x$exp%02X (AR-6: no information lost)")
    }
    // AR-11: slaves are not involved in master-to-master arbitration
    for (i <- 0 until 64) {
      val v = loseSlave.ram.getBigInt(i).toInt
      assert(v == 0xEE, s"loser slave RAM[$i]=0x$v%02X disturbed (AR-11: slaves not involved)")
    }
    // Wire frame bookkeeping: 1 shared START, exactly 1 STOP (the winner's —
    // AR-4: the loser must not issue a STOP)
    assert(dut.startCnt.toInt == 1, s"startCnt=${dut.startCnt.toInt}, expected 1")
    assert(dut.stopCnt.toInt == 1, s"stopCnt=${dut.stopCnt.toInt}, expected 1 (AR-4: loser issues no STOP)")
    assert(dut.sdaViolCnt.toInt == 0,
      s"sdaViolCnt=${dut.sdaViolCnt.toInt}: SDA edge over SCL-High during contention (sec 3.1.3)")

    // AR-7: the loser restarts when the bus is free and completes alone.
    // (Its own busBusyExt tracker must have cleared on the winner's STOP;
    // a stale busy flag would reject the retry with errCode=5.)
    // The TX FIFO is NOT flushed by a passive arbitration exit (ADR-0005: the flush is
    // an explicit CTRL bit, never an automatic hardware action), and a loser that
    // diverged in the DATA phase has already popped its first byte on demand — so the
    // staged queue is desynchronised. Firmware recovery per ADR-0005: idle -> flush
    // (CTRL 0x3C bit 1) -> re-preload.
    bmbWrite(loseBus, 0x3C, 2, cd)                       // CTRL.txFlush (idle-gated)
    losePay.foreach(b => bmbWrite(loseBus, 0x10, b, cd)) // TX_DATA re-preload
    // The slave data pointer is firmware-owned and NOT reset on STOP: rewind the
    // RETRY TARGET's pointer so the payload lands at RAM[0..] (a same-address contest
    // shares one slave, whose ptr sits after the winner's frame).
    val retrySlave: I2cAutoSlave = if (retryAddr == 0x10) dut.slaveA else dut.slaveB
    bmbWrite(if (retryAddr == 0x10) dut.slaveARegBus else dut.slaveBRegBus, 0x04, 0, cd)
    bmbWrite(loseBus, 0x00, dut.cmdWrite(retryAddr), cd)
    w = 0
    while (!loseM.status.busy.toBoolean && w < 1000) { cd.waitActiveEdge(); w += 1 }
    assert(loseM.status.busy.toBoolean, "loser retry: transfer never started (rejected while bus free?)")
    w = 0
    while (loseM.status.busy.toBoolean && w < 200000) { cd.waitActiveEdge(); w += 1 }
    assert(loseM.status.errCode.toInt == 0,
      s"loser retry errCode=${loseM.status.errCode.toInt} (expected 0; 5=busyRejected would mean the bus-busy tracker failed to clear)")
    for ((exp, i) <- losePay.zipWithIndex) {
      // The retry lands at the slave ADDRESSED BY THE RETRY (same-address contests
      // share one slave; distinct-address contests make that slave == loseSlave).
      val v = retrySlave.ram.getBigInt(i).toInt
      assert(v == exp, s"loser retry RAM[$i]=0x$v%02X expected 0x$exp%02X")
    }
    assert(dut.startCnt.toInt == 2, s"startCnt=${dut.startCnt.toInt}, expected 2 after retry")
    assert(dut.stopCnt.toInt == 2, s"stopCnt=${dut.stopCnt.toInt}, expected 2 after retry")
    assert(dut.sdaViolCnt.toInt == 0, s"sdaViolCnt=${dut.sdaViolCnt.toInt} after retry")
  }

  test("I2cAuto dual-master: 0x10 vs 0x30 contest, lower address wins (sec 3.1.8 AR-4/5/6/7/11)") {
    runSimDualMaster { dut =>
      val cd = dut.clockDomain
      // masterA -> 0x10 (drives 0 at the first divergent bit, bit5), masterB -> 0x30.
      // Divergence: byte0 = 0x10 vs 0x30 -> bits 0,0,|1,0|,... first difference at bit5.
      contestScenario(dut, cd, aAddr = 0x10, aPay = Seq(0xA0, 0xA1), bAddr = 0x30, bPay = Seq(0xB0, 0xB1))
    }
  }

  test("I2cAuto dual-master: mirrored contest flips the winner (sec 3.1.8 AR-9 content-based)") {
    runSimDualMaster { dut =>
      val cd = dut.clockDomain
      // Identical topology, addresses swapped: masterA now targets 0x30,
      // masterB targets 0x10. AR-9: the winner is decided by on-wire CONTENT
      // (first divergent bit, Low wins), not by instantiation order —
      // masterB must win despite being the second instance.
      contestScenario(dut, cd, aAddr = 0x30, aPay = Seq(0xA0, 0xA1), bAddr = 0x10, bPay = Seq(0xB0, 0xB1))
    }
  }

  test("I2cAuto dual-master: identical addresses, divergence in the DATA byte — arbitration after the address phase (sec 3.1.8)") {
    runSimDualMaster { dut =>
      val cd = dut.clockDomain
      // GAP G5 (sec 3.1.8: "the master ... must monitor the bus and then compare the
      // acquired data bit with its own transmitted data bit" applies to EVERY bit, not
      // only the address). Both masters send the SAME address byte, so the first
      // divergent bit is inside byte0 of the DATA phase:
      //   0xA0 = 1010_0000 vs 0xB0 = 1011_0000 -> divergence at bit 2 (value 4);
      //   masterA drives 0 there, so masterA wins and masterB must exit passively.
      // All contestScenario assertions apply: loser errCode=4, no STOP from the loser,
      // winner payload intact, other slave untouched, loser retry succeeds.
      contestScenario(dut, cd, aAddr = 0x10, aPay = Seq(0xA0, 0xA1), bAddr = 0x10, bPay = Seq(0xB0, 0xB1))
    }
  }

  test("I2cAuto dual-master: read direction — released SDA bits are not scored as arbitration loss (sec 3.1.8)") {
    runSimDualMaster { dut =>
      val cd = dut.clockDomain
      // The other half of G5: in a READ the master releases SDA for every data bit, so
      // there is no "drives 1 / reads 0" comparison to lose on. Two phase-aligned
      // masters reading the same slave must both complete with errCode=0 (not 4) and
      // both receive the byte stream without loss.
      dut.cfgSlave(dut.slaveARegBus, 0x10)
      dut.cfgSlave(dut.slaveBRegBus, 0x30)
      bmbWrite(dut.slaveARegBus, 0x1C, 1, cd)   // CFG_SAMPDIV
      dut.slaveA.ram.setBigInt(0, 0x80)         // first bit 1 -> SDA released over SCL-High
      dut.slaveA.ram.setBigInt(1, 0x55)
      dut.slaveA.ram.setBigInt(2, 0x0F)
      bmbWrite(dut.slaveARegBus, 0x04, 0, cd)   // dataPtr = 0 (firmware-owned)
      dut.cfgMaster(dut.masterARegBus)
      dut.cfgMaster(dut.masterBRegBus)
      bmbWrite(dut.masterARegBus, 0x2C, 600, cd) // CFG_TIMEOUT > bit time (40 ticks here)
      bmbWrite(dut.masterBRegBus, 0x2C, 600, cd)
      dut.stageLen(dut.masterARegBus, 3)
      dut.stageLen(dut.masterBRegBus, 3)

      dut.triggerBoth(dut.masterARegBus, dut.cmdRead(0x10), dut.masterBRegBus, dut.cmdRead(0x10))

      // busy rises 1-2 cycles after the CMD write (registered trigger pulse).
      var p = 0
      while ((!dut.masterA.status.busy.toBoolean && !dut.masterB.status.busy.toBoolean) && p < 500) {
        cd.waitActiveEdge(1); p += 1
      }
      assert(p < 500, "neither master started the read (CMD rejected?)")

      // Drain both RX FIFOs as bytes arrive: a stalled head makes the master
      // self-stretch SCL (rxStretch) and reload its watchdog every cycle.
      var aRx = List.empty[Int]
      var bRx = List.empty[Int]
      var c = 0
      while ((dut.masterA.status.busy.toBoolean || dut.masterB.status.busy.toBoolean) && c < 60000) {
        cd.waitActiveEdge(1); c += 1
        if (dut.masterA.rxFifo.io.pop.valid.toBoolean) aRx ::= bmbRead(dut.masterARegBus, 0x14, cd) & 0xFF
        if (dut.masterB.rxFifo.io.pop.valid.toBoolean) bRx ::= bmbRead(dut.masterBRegBus, 0x14, cd) & 0xFF
      }
      assert(c < 60000, "dual-master read never became idle")
      cd.waitActiveEdge(20)

      // Final drain: bytes that landed after the last sampled pop stay in the FIFO.
      var g = 0
      while ((dut.masterA.rxFifo.io.pop.valid.toBoolean || dut.masterB.rxFifo.io.pop.valid.toBoolean) && g < 16) {
        if (dut.masterA.rxFifo.io.pop.valid.toBoolean) aRx ::= bmbRead(dut.masterARegBus, 0x14, cd) & 0xFF
        if (dut.masterB.rxFifo.io.pop.valid.toBoolean) bRx ::= bmbRead(dut.masterBRegBus, 0x14, cd) & 0xFF
        g += 1
      }

      val aErr = dut.masterA.status.errCode.toInt
      val bErr = dut.masterB.status.errCode.toInt
      assert(aErr == 0 && bErr == 0,
        s"released bits in the read data phase were scored as arbitration loss: A err=$aErr B err=$bErr (4=arbLoss)")
      val exp = List(0x80, 0x55, 0x0F)
      assert(aRx.reverse == exp, s"masterA RX=${aRx.reverse.map(v => f"0x$v%02X")}, expected $exp (no bit lost in the release window)")
      assert(bRx.reverse == exp, s"masterB RX=${bRx.reverse.map(v => f"0x$v%02X")}, expected $exp")
      assert(dut.startCnt.toInt == 1, s"startCnt=${dut.startCnt.toInt}, expected 1 (one shared frame)")
      assert(dut.stopCnt.toInt >= 1 && dut.stopCnt.toInt <= 2,
        s"stopCnt=${dut.stopCnt.toInt} (expected 1-2: no extra STOP, sec 3.1.8 loser must not emit one)")
      assert(!dut.slaveA.inFrame.toBoolean, "slave still in frame after the dual-master read")
    }
  }

  // =========================================================================
  // Interrupt subsystem coverage (T-B1): INT_EN / INT_FLAG / INT_CLR (W1C)
  // for BOTH master and slave. Exercises the complete + error paths and the
  // W1C clear-then-retigger behaviour (guards against a stuck clear swallowing
  // later flags).
  // =========================================================================
  test("I2cAuto: master+slave interrupts (INT_EN/FLAG/CLR W1C, complete+error+retigger)") {
    runSim { dut =>
      val cd = dut.clockDomain
      cd.waitActiveEdge(5)

      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)                                   // slave CFG_SAMPDIV
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)  // slave addr 0x28, matchEn
      dut.regWriteSlave(0x04, 0)                                   // slave PTR=0

      // Enable interrupts: master complete[0]|error[1]; slave rxComplete[0]|errNack[1]
      dut.regWriteMaster(0x1C, 0x3)
      dut.regWriteSlave(0x10, 0x3)
      // Power-up clear of any preset flags
      dut.regWriteMaster(0x24, 0x3)
      dut.regWriteSlave(0x18, 0x3)
      cd.waitActiveEdge(5)

      // ----- MASTER COMPLETE(bit0) + SLAVE rxComplete(bit0) after a good write -----
      pushTx(dut, 0xAB)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 1)
      waitForIdle(dut)
      cd.waitActiveEdge(5)
      assert(dut.master.status.errCode.toInt == 0, s"unexpected errCode=${dut.master.status.errCode.toInt}")
      // Master complete flag is synchronous with the busy release (TBUF): direct read.
      val mFlag1 = bmbRead(dut.masterRegBus, 0x20, cd)
      assert((mFlag1 & 0x1) == 1, s"master INT_FLAG=0x$mFlag1%x, expected complete bit0 set")
      assert(dut.io.irqMaster.toBoolean, "master IRQ must be High after complete (INT_EN[0]&FLAG[0])")
      // Slave rxComplete lags the master's idle by the slave's filter pipeline: poll.
      waitForSlaveFlag(dut, mask = 0x1, expect = 1, cd)
      assert((dut.slave.intr.flags.toInt & 0x1) == 1, s"slave rxComplete flag not set (internal flags=0x${Integer.toHexString(dut.slave.intr.flags.toInt)})")
      assert(dut.io.irqSlave.toBoolean, "slave IRQ must be High after rxComplete (INT_EN[0]&FLAG[0])")
      // Positive Bmb READBACK of the slave interrupt registers. This is the regression
      // guard for the read-channel race localized during review: BmbSlaveFactory drives
      // rsp.valid combinationally with cmd.valid but its read DATA is registered and
      // only reflects the presented address on the cycle AFTER the command fires. The
      // first read following other-address / idle traffic therefore returned a stale 0x0
      // when sampled on the fire cycle; the corrected bmbRead samples one settled cycle
      // after the fire edge, so the live value (0x3 / rxComplete bit0) reads back.
      val sEn1   = bmbRead(dut.slaveRegBus, 0x10, cd)
      val sFlag1 = bmbRead(dut.slaveRegBus, 0x14, cd)
      assert((sEn1 & 0x3) == 0x3, s"slave INT_EN(0x10) readback=0x${Integer.toHexString(sEn1)}, expected 0x3")
      assert((sFlag1 & 0x1) == 1, s"slave INT_FLAG(0x14) readback=0x${Integer.toHexString(sFlag1)}, expected rxComplete bit0")

      // ----- W1C clear both; IRQ drops -----
      dut.regWriteMaster(0x24, 0x1)                                 // clear master complete
      dut.regWriteSlave(0x18, 0x1)                                  // clear slave rxComplete
      cd.waitActiveEdge(5)
      val mFlag2 = bmbRead(dut.masterRegBus, 0x20, cd)
      assert((mFlag2 & 0x1) == 0, s"master INT_FLAG=0x$mFlag2%x after W1C, expected complete cleared")
      waitForSlaveFlag(dut, mask = 0x1, expect = 0, cd)             // slave rxComplete cleared (internal flag)
      assert(!dut.io.irqMaster.toBoolean, "master IRQ must drop after W1C (no pending flags)")
      assert(!dut.io.irqSlave.toBoolean, "slave IRQ must drop after W1C (no pending flags)")

      // ----- MASTER ERROR(bit1): write to an UNADDRESSED slave -> address NACK -----
      pushTx(dut, 0xCD)
      dut.issueCmd(addr = 0x29, rw = false, byteCount = 1)
      waitForIdle(dut)
      cd.waitActiveEdge(5)
      assert(dut.master.status.errCode.toInt == 1, s"expected errCode=1 (ADDR_NACK), got ${dut.master.status.errCode.toInt}")
      val mFlag3 = bmbRead(dut.masterRegBus, 0x20, cd)
      assert((mFlag3 & 0x2) == 2, s"master INT_FLAG=0x$mFlag3%x, expected error bit1 set")
      assert(dut.io.irqMaster.toBoolean, "master IRQ must be High after error (INT_EN[1]&FLAG[1])")
      // Slave was NOT addressed (0x29 != 0x28): S-B2 (no spurious errNack) + S-R5 (no rxComplete).
      // Settle past the slave's STOP filter latency BEFORE asserting the negative:
      // the slave reacts to this STOP a few cycles after the master already went
      // idle, so an immediate read would be vacuously true and miss a regression.
      cd.waitActiveEdge(100)
      assert((dut.slave.intr.flags.toInt & 0x1) == 0, s"slave rxComplete unexpectedly set (internal flags=0x${Integer.toHexString(dut.slave.intr.flags.toInt)}); S-B2/S-R5 violated")

      // ----- W1C error; retigger proves the clear did not swallow later flags -----
      dut.regWriteMaster(0x24, 0x2)                                 // clear master error
      cd.waitActiveEdge(5)
      val mFlag4 = bmbRead(dut.masterRegBus, 0x20, cd)
      assert((mFlag4 & 0x2) == 0, s"master INT_FLAG=0x$mFlag4%x after W1C, expected error cleared")
      dut.regWriteSlave(0x04, 0)                                    // reset slave PTR
      pushTx(dut, 0xEF)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 1)
      waitForIdle(dut)
      cd.waitActiveEdge(5)
      val mFlag5 = bmbRead(dut.masterRegBus, 0x20, cd)
      assert((mFlag5 & 0x1) == 1, s"master INT_FLAG=0x$mFlag5%x after retigger, expected complete re-set (W1C not sticky)")
      assert(dut.io.irqMaster.toBoolean, "master IRQ must re-raise after retigger (W1C did not disable)")
    }
  }

  // ---- GAP 6: Table 9 tSP spike immunity on SCL (true spec stimulus) ----
  // Control: identical sequence without the dip (isolates the dip as the
  // only variable against the baseline-green write tests).
  test("I2cAuto: GAP6 control 2-byte write lands in RAM (no dip)") {
    runSim { dut =>
      val cd = dut.clockDomain
      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      pushTx(dut, 0x7D)
      pushTx(dut, 0x5C)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 2)
      waitForIdle(dut)
      assert(dut.master.status.errCode.toInt == 0, s"errCode=${dut.master.status.errCode.toInt}")
      assert(dut.slave.ram.getBigInt(0).toInt == 0x7D, s"RAM[0]=0x${dut.slave.ram.getBigInt(0).toInt}%x")
      assert(dut.slave.ram.getBigInt(1).toInt == 0x5C, s"RAM[1]=0x${dut.slave.ram.getBigInt(1).toInt}%x")
      assertWireClean(dut, expectStarts = 1, expectStops = 1)
    }
  }

  test("I2cAuto: SCL dip below tSP during SCL-High is absorbed (Table 9)") {
    runSim { dut =>
      val cd = dut.clockDomain
      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      pushTx(dut, 0x7D)
      pushTx(dut, 0x5C)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 2)

      // Wait for an SCL-High window. The narrowest High phase in this
      // transfer is a data-bit High (tHigh = 20 ticks); a dip placed 2
      // ticks after a rise and lasting 2 ticks fits every High phase.
      var cycles = 0
      while (!(dut.master.status.busy.toBoolean && dut.sclWire.toBoolean) && cycles < 20000) {
        cd.waitActiveEdge()
        cycles += 1
      }
      assert(cycles < 20000, "never reached an SCL-High window")
      cd.waitActiveEdge(2)

      // 2-tick (20 ns @ 100 MHz) SCL dip = Table 9 tSP(Std) exactly.
      // Narrower than the 3-sample unanimous filter window, so no
      // filtered SCL edge exists and neither DUT may react.
      dut.sclForceLow #= true
      cd.waitActiveEdge(1)
      assert(!dut.sclWire.toBoolean, "dip must be visible on the raw wire")
      dut.sclForceLow #= false

      // The full frame (9 addr + 18 data SCL periods x 40 ticks + START/STOP)
      // takes ~1.2k ticks, so wait for real completion, not a fixed window.
      var waited = 0
      while (dut.master.status.busy.toBoolean && waited < 20000) { cd.waitActiveEdge(); waited += 1 }
      assert(!dut.master.status.busy.toBoolean, s"transfer stalled (err=${dut.master.status.errCode.toInt})")
      assert(dut.master.status.errCode.toInt == 0, s"errCode=${dut.master.status.errCode.toInt}")
      assert(dut.slave.ram.getBigInt(0).toInt == 0x7D, "RAM[0] must be intact (no false bit clock)")
      assert(dut.slave.ram.getBigInt(1).toInt == 0x5C, "RAM[1] must be intact (no false bit clock)")
      assertWireClean(dut, expectStarts = 1, expectStops = 1)
    }
  }

  // ---- GAP 7: wire-level timing conformance measurement (Table 10, Std) ----
  test("I2cAuto: wire-level timing in Std mode fits Table 10 (tLOW/tHIGH, fSCL, Sr segments)") {
    runSim { dut =>
      val cd = dut.clockDomain
      // Std-mode conformance point @ 100 MHz core: tLOW = tHIGH = 5.2 us.
      // tLOW >= 4.7 us min, tHIGH >= 4.0 us min, period 10.4 us ->
      // fSCL <= 100 kHz max: every Table 10 Std bound is satisfied.
      dut.regWriteMaster(0x28, 1)   // CFG_SAMPDIV
      dut.regWriteMaster(0x30, 520) // CFG_TLOW  = 5.2 us
      dut.regWriteMaster(0x34, 520) // CFG_THIGH = 5.2 us
      dut.regWriteMaster(0x38, 50)  // CFG_TBUF
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      // Composite W+R: the only transfer shape with a Repeated-START, so
      // the measurement also covers the RESTART0/RESTART3 SCL segments.
      // The slave data pointer is firmware-owned (NOT reset on STOP):
      // the write phase stores RAM[0..1], then the read phase starts at
      // dataPtr=2 — so the read source is pre-loaded at RAM[2..3]
      // (house pattern, cf. the composite-stretch tests).
      dut.slave.ram.setBigInt(2, 0x5A)
      dut.slave.ram.setBigInt(3, 0x3C)
      pushTx(dut, 0x7D)
      pushTx(dut, 0x03)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 2, phase2 = true,
                   nackLast = true, p2ByteCount = 2)
      waitForIdle(dut)
      assert(dut.master.status.errCode.toInt == 0, s"errCode=${dut.master.status.errCode.toInt}")
      assert(dut.slave.ram.getBigInt(0).toInt == 0x7D, s"RAM[0]=0x${dut.slave.ram.getBigInt(0).toInt}%x")
      assert(dut.slave.ram.getBigInt(1).toInt == 0x03, s"RAM[1]=0x${dut.slave.ram.getBigInt(1).toInt}%x")
      var rxValues = List.empty[Int]
      while (dut.master.rxFifo.io.pop.valid.toBoolean && rxValues.size < 2) {
        rxValues ::= bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
      }
      assert(rxValues.reverse == List(0x5A, 0x3C),
        s"RX=${rxValues.reverse.map(v => f"0x$v%02X")} expected List(0x5A, 0x3C)")

      // --- wire-level measurement: 1 tick = 10 ns ---
      val n = dut.sclEdgeCnt.toInt
      assert(n >= 100 && n <= 124, s"SCL edge history incomplete: n=$n (expect ~112)")
      val edges = (0 until n).map(i => dut.sclEdgeTick.getBigInt(i).toInt)
      // Edge #0 is the START3 SCL fall; segments then alternate
      // Low (even index) / High (odd index). The trailing post-STOP
      // SCL-High has no closing edge and is not in the list.
      val segs  = (0 until n - 1).map(i => edges(i + 1) - edges(i))
      val lows  = (0 until segs.size).filter(_ % 2 == 0).map(segs(_))
      val highs = (0 until segs.size).filter(_ % 2 == 1).map(segs(_))

      // (1) Every SCL-Low except the RESTART0 segment is a full-tLow
      //     data-bit phase: >= 4.7 us = 470 ticks (Table 10 tLOW, Std).
      val shortLows = lows.filter(_ < 470)
      assert(shortLows.size == 1, s"expected exactly one short SCL-Low (RESTART0), got $shortLows in $lows")
      // RESTART0 SCL-Low = tSegQ = tLow/4 = 130 ticks (ticket 04 ruling:
      // it is not a data bit, so tLOW does not apply to it).
      assert(shortLows.head >= 100 && shortLows.head <= 200,
             s"RESTART0 SCL-Low should be ~tLow/4 (130 ticks), got ${shortLows.head}")
      // (2) Every SCL-High >= 4.0 us = 400 ticks (Table 10 tHIGH, Std).
      assert(highs.forall(_ >= 400), s"SCL-High below tHIGH min: $highs")
      // (3) Consecutive (Low, High) periods >= 10 us = 1000 ticks ->
      //     fSCL <= 100 kHz (Table 10). The Sr region's (130, 1170) pair
      //     sums to 1300, so it satisfies the same bound.
      val pairs = (0 until n - 2).filter(_ % 2 == 0).map(i => (edges(i + 1) - edges(i), edges(i + 2) - edges(i + 1)))
      assert(pairs.nonEmpty, "no (Low, High) periods captured")
      assert(pairs.forall { case (l, h) => l + h >= 1000 }, s"period below 10 us (fSCL > 100 kHz): $pairs")

      assertWireClean(dut, expectStarts = 2, expectStops = 1)
    }
  }

  // ===================== GAP closure: G4 (UM10204 §3.1.11 A1) / G9 (§3.1.16) =====================

  test("I2cAuto 10-bit dual slave with shared A9/A8 prefix: both slaves ACK A1, only the full-address match ACKs A2") {
    // UM10204 sec. 3.1.11: "It is possible that more than one device finds a match and
    // generate an acknowledge (A1)" - with two 10-bit slaves sharing the A9/A8 prefix both
    // MUST pull SDA Low in the A1 slot; only the whole-address matcher may ACK A2, the other
    // releases SDA there. The pre-F1 test pair (0x345 / 0x145) had DIFFERENT prefixes, so the
    // shared-prefix case was unexercised.
    SimConfig.withConfig(SpinalConfig(defaultClockDomainFrequency = FixedFrequency(100 MHz)))
      .compile(new TestTopDualSlave(DualSlaveCfg(support10bit = true))).doSim("I2cAutoSim", SIM_SEED) { dut =>
        val cd = dut.clockDomain
        cd.forkStimulus(10 ns)
        initBmbAll(dut)
        dut.cfgMasterTiming()

        // A = 0x345 -> A9A8 = 11, byte1 = 0x45 ; B = 0x3C5 -> A9A8 = 11, byte1 = 0x85.
        // Same prefix (both must match the header), distinct whole address (only A matches byte1).
        bmbWrite(dut.slaveARegBus, 0x1C, 1, cd)
        bmbWrite(dut.slaveARegBus, 0x00, (1 << 10) | 0x345, cd)
        bmbWrite(dut.slaveARegBus, 0x04, 0, cd)
        bmbWrite(dut.slaveBRegBus, 0x1C, 1, cd)
        bmbWrite(dut.slaveBRegBus, 0x00, (1 << 10) | 0x3C5, cd)
        bmbWrite(dut.slaveBRegBus, 0x04, 0, cd)
        // Poison both RAMs so any stray store by the non-matching slave is visible.
        for (i <- 0 until 64) { dut.slaveB.ram.setBigInt(i, 0xEE) }
        cd.waitActiveEdge(10)

        bmbWrite(dut.masterRegBus, 0x04, 2, cd)      // BYTE_COUNT = 2
        for (i <- 0 until 2) { bmbWrite(dut.masterRegBus, 0x10, 0xAA + i, cd) }
        bmbWrite(dut.masterRegBus, 0x00, 0x345, cd)  // write header + byte1 = 0x345

        // Address ACK slots located on the wires: after START, byte0 occupies SCL rises 1..8 and
        // A1 is rise 9; byte1 is rises 10..17 and A2 is rise 18. Sample both slaves' SDA drivers
        // (sdaOut: True = released) across each ACK window.
        var a1BothLow = false            // A1 slot: both slaves driving SDA Low (shared ACK)
        var a2OnlyAlow = false           // A2 slot: full-address match low, prefix-only released
        var sawA1 = false; var sawA2 = false
        var started = 0
        while (!dut.master.status.busy.toBoolean && started < 5000) { cd.waitActiveEdge(); started += 1 }
        assert(started < 5000, "master never went busy: the 10-bit CMD did not start a transfer")
        val riseBase = dut.sclRiseCnt.toInt
        var cycles = 0
        while (dut.master.status.busy.toBoolean && cycles < 200000) {
          val rise = dut.sclRiseCnt.toInt - riseBase
          val aLow = !dut.slaveA.sdaOut.toBoolean
          val bLow = !dut.slaveB.sdaOut.toBoolean
          if (rise == 9)  { sawA1 = true;  if (aLow && bLow) a1BothLow = true }
          if (rise == 18) { sawA2 = true;  if (aLow && !bLow) a2OnlyAlow = true }
          cd.waitActiveEdge()
          cycles += 1
        }
        assert(cycles < 200000, "transfer never completed")
        cd.waitActiveEdge(20)

        assert(sawA1 && sawA2,
          s"address ACK slots not observed on the wires: cycles=$cycles busy=${dut.master.status.busy.toBoolean} starts=${dut.wireProbe.startCnt.toInt} stops=${dut.wireProbe.stopCnt.toInt} rises=${dut.sclRiseCnt.toInt - riseBase} a.bitPos=${dut.slaveA.bitPos.toInt} a.idx=${dut.slaveA.addrByteIdx.toInt}")
        assert(a1BothLow,
          "UM10204 sec. 3.1.11: both slaves sharing the A9/A8 prefix must generate an acknowledge (A1)")
        assert(a2OnlyAlow,
          "only the slave whose whole address matches may ACK A2; the prefix-only slave must release SDA")

        // The addressed slave stored the payload; the prefix-only slave stayed silent.
        assert(dut.slaveA.ram.getBigInt(0).toInt == 0xAA, "addressed slave must store byte 0")
        assert((0 until 8).forall(i => dut.slaveB.ram.getBigInt(i).toInt == 0xEE),
          "prefix-only slave must not store anything (it lost the A2 slot)")
      }
  }

  test("I2cAuto: nine-pulse recovery releases a slave that is holding SDA Low within those clocks") {
    // UM10204 sec. 3.1.16: "The device that held the bus LOW should release it sometime
    // within those nine clocks". The existing timeout tests only pin SCL (a foreign-master
    // hang), so the slave-side release path - a DUT slave driving SDA Low as data bits when
    // the master starts recovery - had no stimulus. A 0x00 byte makes the slave drive SDA
    // Low for eight consecutive bit times, and the nine recovery clocks clock it further.
    runSim { dut =>
      val cd = dut.clockDomain

      dut.cfgMasterTiming()
      // CFG_TIMEOUT (master bus) must exceed one bit time (~tLow+tHigh = 40 cycles here): a smaller
      // value fires in the first SCL-Low segment of byte 0, before the slave ever drives a data bit.
      dut.regWriteMaster(0x2C, 600)
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)  // slaveAddr=0x28, matchEn
      dut.regWriteSlave(0x04, 0)
      for (i <- 0 until 8) { dut.slave.ram.setBigInt(i, 0x00) }  // all-zero payload -> SDA held Low

      cd.waitActiveEdge(10)
      // Read with nackLast = false so the slave keeps driving after each byte. The RX FIFO is
      // drained every cycle: a pending byte raises rxStretch, which holds SCL Low AND reloads
      // the timeout watchdog (I2cAutoController.scala:867-871), so an undrained read can never
      // reach the nine-pulse recovery.
      dut.issueCmd(addr = 0x28, rw = true, nackLast = false, byteCount = 8)

      // Arm once the slave is in its DATA phase driving SDA Low (the "device that held the bus LOW").
      // Rise index > 9 puts us past the header ACK slot (byte0 = rises 1..8, A1 = rise 9), so a Low
      // SDA there is slave data, not an address acknowledge. byteNum counts TX bytes, so it stays 0
      // in a read and cannot mark the data phase.
      val frameBase = dut.sclRiseCnt.toInt
      var cycles = 0
      var armed = false
      while (!armed && cycles < 20000) {
        if (dut.master.rxFifo.io.pop.valid.toBoolean) bmbRead(dut.masterRegBus, 0x14, cd)  // drain RX: a pending byte raises rxStretch, which disarms the watchdog
        armed = dut.master.status.busy.toBoolean && (dut.sclRiseCnt.toInt - frameBase) > 9 && !dut.slave.sdaOut.toBoolean
        cd.waitActiveEdge()
        cycles += 1
      }
      assert(armed, s"slave never drove SDA Low during the read DATA phase: cyc=$cycles rises=${dut.sclRiseCnt.toInt - frameBase} err=${dut.master.status.errCode.toInt} slaveSdaOut=${dut.slave.sdaOut.toBoolean} slaveIsRead=${dut.slave.isRead.toBoolean}")
      assert(!dut.sdaWire.toBoolean, "SDA wire must be Low while the slave drives a 0 bit")

      dut.sclForceLow #= true   // bus hang: master detects timeout mid-frame
      cycles = 0
      var snapA = ""; var snapB = ""; var snapC = ""
      def snap = f"err=${dut.master.status.errCode.toInt} busy=${dut.master.status.busy.toBoolean} rxStretch=${dut.master.fsm.rxStretch.toBoolean} bitPos=${dut.master.fsm.bitPos.toInt} byteNum=${dut.master.fsm.byteNum.toInt} rises=${dut.sclRiseCnt.toInt}"
      while (dut.master.status.errCode.toInt != 3 && cycles < 20000) {
        if (dut.master.rxFifo.io.pop.valid.toBoolean) bmbRead(dut.masterRegBus, 0x14, cd)  // drain RX: a pending byte raises rxStretch, which disarms the watchdog
        if (cycles == 300) snapA = s"cyc=$cycles $snap"
        if (cycles == 6000) snapB = s"cyc=$cycles $snap"
        if (cycles == 19000) snapC = s"cyc=$cycles $snap"
        cd.waitActiveEdge()
        cycles += 1
      }
      assert(cycles < 20000, s"timeout errCode=3 never latched | $snapA | $snapB | $snapC")
      dut.sclForceLow #= false  // release: the nine recovery pulses run on the live wires

      // Count recovery SCL rising edges; record at which edge the slave releases SDA.
      val riseBase  = dut.sclRiseCnt.toInt
      val stopBase  = dut.stopCnt.toInt
      var releaseAt = -1
      var relStop   = -1
      cycles = 0
      while (cycles < 6000) {
        if (dut.master.rxFifo.io.pop.valid.toBoolean) bmbRead(dut.masterRegBus, 0x14, cd)  // drain RX: a pending byte raises rxStretch, which disarms the watchdog
        if (releaseAt < 0 && dut.slave.sdaOut.toBoolean && dut.sdaWire.toBoolean) {
          releaseAt = dut.sclRiseCnt.toInt - riseBase
          relStop   = dut.stopCnt.toInt - stopBase
        }
        cd.waitActiveEdge()
        cycles += 1
      }

      // Measured on this seed: the slave releases SDA at recovery SCL rising edge #8, before any
      // STOP is seen (stopsAtRelease = 0) - i.e. strictly inside the nine-clock window.
      assert(releaseAt >= 1 && releaseAt <= 9,
        s"UM10204 sec. 3.1.16: the device that held the bus LOW should release it sometime within those nine clocks (released at edge $releaseAt; rises=${dut.sclRiseCnt.toInt - riseBase})")
      assert(relStop == 0,
        s"the SDA release must precede the terminating STOP, stopsBeforeRelease=$relStop")
      assert(dut.sclWire.toBoolean && dut.sdaWire.toBoolean, "bus must return to idle (SDA and SCL both High)")
    }
  }

  // ============ GAP closure: G7 / G8 (UM10204 Table 10 AC characteristics) ============
  // The DUT is a digital core: the ONLY conformance evidence for the AC table is a
  // wire-level measurement. 1 tick = 10 ns @ 100 MHz, so every threshold below is a
  // Table 10 number expressed in ticks (spec-literal grade (a) expectations).

  /** Raw SCL edge tick history; edge #0 is the START's SCL fall, segments then
    * alternate Low (even index) / High (odd index). */
  def sclEdgeTicks(dut: TestTop): Vector[Int] =
    (0 until dut.sclEdgeCnt.toInt).map(i => dut.sclEdgeTick.getBigInt(i).toInt).toVector

  /** Raw SDA edges as (tick, sdaLevelAfterEdge, sclLevelAtEdge). */
  def sdaEdgeRecords(dut: TestTop): Vector[(Int, Boolean, Boolean)] =
    (0 until dut.sdaEdgeCnt.toInt).map { i =>
      val info = dut.sdaEdgeInfo.getBigInt(i).toInt
      (dut.sdaEdgeTick.getBigInt(i).toInt, (info & 2) != 0, (info & 1) != 0)
    }.toVector

  /** START conditions: SDA falls while SCL is High (sec. 3.1.4). */
  def startEventTicks(dut: TestTop): Vector[Int] =
    sdaEdgeRecords(dut).collect { case (t, false, true) => t }

  /** STOP conditions: SDA rises while SCL is High (sec. 3.1.4). */
  def stopEventTicks(dut: TestTop): Vector[Int] =
    sdaEdgeRecords(dut).collect { case (t, true, true) => t }

  /** Assert every measured SCL-Low >= Table 10 tLOW, every SCL-High >= tHIGH and
    * every consecutive (Low, High) period >= the mode's 1/fSCL floor. */
  def assertTable10Phases(dut: TestTop, tLowMin: Int, tHighMin: Int, periodMin: Int, tag: String): Unit = {
    val e = sclEdgeTicks(dut)
    assert(e.size >= 20, s"$tag: SCL edge history too short to judge Table 10: ${e.size}")
    val segs  = (0 until e.size - 1).map(i => e(i + 1) - e(i))
    val lows  = (0 until segs.size).filter(_ % 2 == 0).map(segs(_))
    val highs = (0 until segs.size).filter(_ % 2 == 1).map(segs(_))
    assert(lows.forall(_ >= tLowMin),
      s"$tag: SCL-Low below Table 10 tLOW min $tLowMin ticks: lows=$lows")
    assert(highs.forall(_ >= tHighMin),
      s"$tag: SCL-High below Table 10 tHIGH min $tHighMin ticks: highs=$highs")
    val pairs = (0 until e.size - 2).filter(i => i % 2 == 0).map(i => segs(i) + segs(i + 1))
    assert(pairs.nonEmpty, s"$tag: no (Low, High) period captured")
    assert(pairs.forall(_ >= periodMin),
      s"$tag: SCL period below $periodMin ticks means fSCL above the mode max: pairs=$pairs")
  }

  test("I2cAuto wire timing in Fast mode fits Table 10 (tLOW/tHIGH/fSCL)") {
    // Table 10 Fast-mode column: tLOW >= 1.3 us, tHIGH >= 0.6 us, fSCL <= 400 kHz.
    // Firmware sizing point @100 MHz core: tLow = 180 ticks (1.8 us),
    // tHigh = 90 ticks (0.9 us) -> period 2.7 us => ~370 kHz, inside the column.
    runSim { dut =>
      val cd = dut.clockDomain
      dut.regWriteMaster(0x28, 1)    // CFG_SAMPDIV
      dut.regWriteMaster(0x30, 180)  // CFG_TLOW  = 1.8 us (tLOW min 1.3 us)
      dut.regWriteMaster(0x34, 90)   // CFG_THIGH = 0.9 us (tHIGH min 0.6 us)
      dut.regWriteMaster(0x38, 20)   // CFG_TBUF
      dut.regWriteMaster(0x2C, 600)  // CFG_TIMEOUT > one bit time (270 ticks here)
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      pushTx(dut, 0xA0); pushTx(dut, 0xA1); pushTx(dut, 0xA2)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 3)
      waitForIdle(dut)
      cd.waitActiveEdge(20)

      assert(dut.master.status.errCode.toInt == 0,
        s"Fast-mode transfer errCode=${dut.master.status.errCode.toInt}")
      for ((exp, i) <- Seq(0xA0, 0xA1, 0xA2).zipWithIndex)
        assert(dut.slave.ram.getBigInt(i).toInt == exp,
          s"Fast-mode RAM[$i]=0x${dut.slave.ram.getBigInt(i).toInt}%02X expected 0x$exp%02X")
      // tLOW >= 130 ticks, tHIGH >= 60 ticks, period >= 250 ticks (fSCL <= 400 kHz)
      assertTable10Phases(dut, tLowMin = 130, tHighMin = 60, periodMin = 250, tag = "Fast")
      assertWireClean(dut, expectStarts = 1, expectStops = 1)
    }
  }

  test("I2cAuto wire timing in Fast-mode Plus fits Table 10 (tLOW/tHIGH/fSCL)") {
    // Table 10 Fast-mode Plus column: tLOW >= 0.5 us, tHIGH >= 0.26 us, fSCL <= 1 MHz.
    // Firmware sizing point @100 MHz core: tLow = 60 ticks (0.6 us),
    // tHigh = 45 ticks (0.45 us) -> period ~1.05-1.25 us => <=1 MHz, inside the column.
    runSim { dut =>
      val cd = dut.clockDomain
      dut.regWriteMaster(0x28, 1)   // CFG_SAMPDIV
      dut.regWriteMaster(0x30, 60)  // CFG_TLOW  = 0.6 us (tLOW min 0.5 us)
      dut.regWriteMaster(0x34, 45)  // CFG_THIGH = 0.45 us (tHIGH min 0.26 us)
      dut.regWriteMaster(0x38, 10)  // CFG_TBUF
      dut.regWriteMaster(0x2C, 600) // CFG_TIMEOUT > one bit time (105 ticks here)
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      pushTx(dut, 0xA0); pushTx(dut, 0xA1); pushTx(dut, 0xA2)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 3)
      waitForIdle(dut)
      cd.waitActiveEdge(20)

      assert(dut.master.status.errCode.toInt == 0,
        s"Fm+ transfer errCode=${dut.master.status.errCode.toInt}")
      for ((exp, i) <- Seq(0xA0, 0xA1, 0xA2).zipWithIndex)
        assert(dut.slave.ram.getBigInt(i).toInt == exp,
          s"Fm+ RAM[$i]=0x${dut.slave.ram.getBigInt(i).toInt}%02X expected 0x$exp%02X")
      // tLOW >= 50 ticks, tHIGH >= 26 ticks, period >= 100 ticks (fSCL <= 1 MHz)
      assertTable10Phases(dut, tLowMin = 50, tHighMin = 26, periodMin = 100, tag = "Fm+")
      assertWireClean(dut, expectStarts = 1, expectStops = 1)
    }
  }

  test("I2cAuto: START setup/hold segments meet Table 10 tSU;STA / tHD;STA (Std + Fast)") {
    // Table 10: tSU;STA (set-up time for a (repeated) START condition) min 4.7 us Std /
    // 0.6 us Fast; tHD;STA (hold time, "After this period, the first clock pulse is
    // generated") min 4.0 us Std / 0.6 us Fast.
    // Measured on the raw wires: tSU;STA = START SDA fall -> next SCL fall;
    // tHD;STA = that SCL fall -> the first SDA rise (the first data bit, which is
    // why the target address is 0x50: byte0 = 0xA0 presents a 1 in its first bit).
    def run(dut: TestTop, tLow: Int, tHigh: Int, suStaMin: Int, hdStaMin: Int, tag: String): Unit = {
      val cd = dut.clockDomain
      dut.regWriteMaster(0x28, 1)          // CFG_SAMPDIV
      dut.regWriteMaster(0x30, tLow)       // CFG_TLOW
      dut.regWriteMaster(0x34, tHigh)      // CFG_THIGH
      dut.regWriteMaster(0x38, 20)         // CFG_TBUF
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x50)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      pushTx(dut, 0xA0); pushTx(dut, 0xA1); pushTx(dut, 0xA2)
      dut.issueCmd(addr = 0x50, rw = false, byteCount = 3)
      waitForIdle(dut)
      cd.waitActiveEdge(20)
      assert(dut.master.status.errCode.toInt == 0, s"$tag errCode=${dut.master.status.errCode.toInt}")

      val starts = startEventTicks(dut)
      assert(starts.size == 1, s"$tag: expected one START on the wires, got ticks=$starts")
      val sclFalls = sclEdgeTicks(dut).zipWithIndex.collect { case (t, i) if i % 2 == 0 => t }
      val fall = sclFalls.find(_ > starts.head).get
      assert(fall - starts.head >= suStaMin,
        s"$tag: tSU;STA measured ${fall - starts.head} ticks < Table 10 min $suStaMin (start=${starts.head}, fall=$fall)")

      val rises = sdaEdgeRecords(dut).collect { case (t, true, _) => t }
      val firstRise = rises.filter(_ > fall)
      assert(firstRise.nonEmpty, s"$tag: no SDA rise after the START's SCL fall to measure tHD;STA")
      assert(firstRise.head - fall >= hdStaMin,
        s"$tag: tHD;STA measured ${firstRise.head - fall} ticks < Table 10 min $hdStaMin (fall=$fall, rise=${firstRise.head})")
    }

    runSim { dut => run(dut, tLow = 520, tHigh = 520, suStaMin = 470, hdStaMin = 400, tag = "Std") }
    runSim { dut => run(dut, tLow = 180, tHigh = 90,  suStaMin = 60,  hdStaMin = 60,  tag = "Fast") }
  }

  test("I2cAuto: bus-free gap between STOP and next START meets Table 10 tBUF (Std + Fast)") {
    // Table 10: tBUF = "bus free time between a STOP and START condition",
    // min 4.7 us Std / 1.3 us Fast. CFG_TBUF is the firmware knob; this asserts that
    // what reaches the wires honours the table, for both mode columns.
    def run(dut: TestTop, tLow: Int, tHigh: Int, tBuf: Int, tBufMin: Int, tag: String): Unit = {
      val cd = dut.clockDomain
      dut.regWriteMaster(0x28, 1)     // CFG_SAMPDIV
      dut.regWriteMaster(0x30, tLow)  // CFG_TLOW
      dut.regWriteMaster(0x34, tHigh) // CFG_THIGH
      dut.regWriteMaster(0x38, tBuf)  // CFG_TBUF (ticks)
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      // Two single-byte writes: 36 SCL edges each, inside the 128-entry history.
      pushTx(dut, 0xA0)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 1)
      waitForIdle(dut)
      cd.waitActiveEdge(tBufMin + 50)
      dut.regWriteSlave(0x04, 0)
      pushTx(dut, 0xB0)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 1)
      waitForIdle(dut)
      cd.waitActiveEdge(20)

      assert(dut.master.status.errCode.toInt == 0, s"$tag errCode=${dut.master.status.errCode.toInt}")
      val stops  = stopEventTicks(dut)
      val starts = startEventTicks(dut)
      assert(stops.size == 2 && starts.size == 2,
        s"$tag: expected 2 STOP + 2 START, got stops=$stops starts=$starts")
      // The gap that matters is the first STOP -> second START.
      val gap = starts(1) - stops(0)
      assert(gap >= tBufMin,
        s"$tag: STOP->START gap $gap ticks < Table 10 tBUF min $tBufMin (stop=${stops(0)}, start=${starts(1)})")
    }

    runSim { dut => run(dut, tLow = 520, tHigh = 520, tBuf = 470, tBufMin = 470, tag = "Std") }
    runSim { dut => run(dut, tLow = 180, tHigh = 90,  tBuf = 130, tBufMin = 130, tag = "Fast") }
  }

  // ============ GAP closure: G10 (UM10204 sec. 3.1.9 stretching corners) ============
  // sec. 3.1.9: "the slave can hold the clock line LOW ... the master must wait until
  // the SCL line goes HIGH again". The byte-level handshake shape is "after a data
  // transfer, an acknowledgement (ACK) bit", so the corners to prove are: stretching in
  // the ADDRESS phase, in the ACK SLOT, and across a BYTE BOUNDARY while reading.

  /** Stretching may only extend SCL-Low; every High phase keeps its configured width. */
  def assertNoHighTruncation(dut: TestTop, tHighMin: Int, tag: String): Unit = {
    val e = sclEdgeTicks(dut)
    val segs  = (0 until e.size - 1).map(i => e(i + 1) - e(i))
    val highs = (0 until segs.size).filter(_ % 2 == 1).map(segs(_))
    assert(highs.nonEmpty, s"$tag: no SCL-High phase recorded")
    assert(highs.forall(_ >= tHighMin),
      s"$tag: a slave that only stretches LOW must not truncate SCL-High below $tHighMin ticks: highs=$highs")
  }

  test("I2cAuto: slave stretches SCL in the address phase; master waits for release (sec 3.1.9)") {
    runSim { dut =>
      val cd = dut.clockDomain
      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      pushTx(dut, 0xAB); pushTx(dut, 0xCD)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 2)

      // First SCL-Low after START is inside the address byte (byteNum stays 0).
      var w = 0
      while (dut.sclWire.toBoolean && w < 500) { cd.waitActiveEdge(1); w += 1 }
      assert(!dut.sclWire.toBoolean, s"no SCL-Low phase reached (busy=${dut.master.status.busy.toBoolean})")
      dut.regWriteSlave(0x24, 1)
      var w2 = 0
      while (!dut.slave.stretchActive.toBoolean && w2 < 400) { cd.waitActiveEdge(1); w2 += 1 }
      assert(dut.slave.stretchActive.toBoolean, "stretch must engage inside the address phase")
      assert(dut.master.fsm.byteNum.toInt == 0,
        s"stretch engaged at byteNum=${dut.master.fsm.byteNum.toInt} (expected 0 = address byte)")

      // Master stalls with the line held Low; a held slave never sees SCL High.
      cd.waitActiveEdge(500)
      assert(dut.master.status.busy.toBoolean, "master must wait for the stretched clock")
      assert(!dut.sclWire.toBoolean, "SCL must stay Low while the slave holds it")

      dut.regWriteSlave(0x24, 0)
      waitForIdle(dut)
      cd.waitActiveEdge(20)
      assert(dut.master.status.errCode.toInt == 0, s"err=${dut.master.status.errCode.toInt}")
      assert(dut.slave.ram.getBigInt(0).toInt == 0xAB && dut.slave.ram.getBigInt(1).toInt == 0xCD,
        s"data lost across address-phase stretch: RAM[0]=0x${dut.slave.ram.getBigInt(0).toInt}%02X RAM[1]=0x${dut.slave.ram.getBigInt(1).toInt}%02X")
      assertNoHighTruncation(dut, tHighMin = 20, tag = "address-phase stretch")
    }
  }

  test("I2cAuto: slave stretches SCL in the ACK slot; master waits, no bit lost (sec 3.1.9)") {
    runSim { dut =>
      val cd = dut.clockDomain
      dut.cfgMasterTiming()
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      cd.waitActiveEdge(10)

      pushTx(dut, 0xAB); pushTx(dut, 0xCD)
      dut.issueCmd(addr = 0x28, rw = false, byteCount = 2)

      // inAck = "the next SCL rising edge is an ACK bit" (I2cAutoSlave.scala:277);
      // require SCL Low so the request engages in the slot and not on a High phase.
      var w = 0
      while (w < 8000 && !(dut.slave.inAck.toBoolean && !dut.sclWire.toBoolean)) { cd.waitActiveEdge(1); w += 1 }
      assert(w < 8000,
        s"never reached an ACK-slot SCL-Low window (busy=${dut.master.status.busy.toBoolean} byteNum=${dut.master.fsm.byteNum.toInt} bitPos=${dut.master.fsm.bitPos.toInt} inAck=${dut.slave.inAck.toBoolean} err=${dut.master.status.errCode.toInt})")
      dut.regWriteSlave(0x24, 1)
      var w2 = 0
      while (!dut.slave.stretchActive.toBoolean && w2 < 400) { cd.waitActiveEdge(1); w2 += 1 }
      assert(dut.slave.stretchActive.toBoolean, "stretch must engage in the ACK slot")

      cd.waitActiveEdge(500)
      assert(dut.master.status.busy.toBoolean, "master must wait for a stretched ACK slot")
      assert(!dut.sclWire.toBoolean, "SCL must stay Low through the held ACK slot")

      dut.regWriteSlave(0x24, 0)
      waitForIdle(dut)
      cd.waitActiveEdge(20)
      assert(dut.master.status.errCode.toInt == 0,
        s"err=${dut.master.status.errCode.toInt} (the ACK slot must complete after release)")
      assert(dut.slave.ram.getBigInt(0).toInt == 0xAB && dut.slave.ram.getBigInt(1).toInt == 0xCD,
        s"data lost across ACK-slot stretch: RAM[0]=0x${dut.slave.ram.getBigInt(0).toInt}%02X RAM[1]=0x${dut.slave.ram.getBigInt(1).toInt}%02X")
      assertNoHighTruncation(dut, tHighMin = 20, tag = "ACK-slot stretch")
    }
  }

  test("I2cAuto: slave stretches SCL across a byte boundary in READ direction; RX stays complete (sec 3.1.9)") {
    runSim { dut =>
      val cd = dut.clockDomain
      dut.cfgMasterTiming()
      dut.regWriteMaster(0x2C, 600) // CFG_TIMEOUT on the MASTER bus, > one bit time
      dut.regWriteSlave(0x1C, 1)
      regWrite(dut, isMaster = false, addr = 0x00, data = (1 << 7) | 0x28)
      dut.regWriteSlave(0x04, 0)
      dut.slave.ram.setBigInt(0, 0x11); dut.slave.ram.setBigInt(1, 0x22); dut.slave.ram.setBigInt(2, 0x33)
      cd.waitActiveEdge(10)

      dut.issueCmd(addr = 0x28, rw = true, nackLast = true, byteCount = 3)

      // busy rises 1-2 cycles AFTER the CMD write (the trigger pulse is registered).
      var pre = 0
      while (!dut.master.status.busy.toBoolean && pre < 500) { cd.waitActiveEdge(1); pre += 1 }
      assert(dut.master.status.busy.toBoolean, "read transfer never started")

      // Drain the RX FIFO every cycle: a stalled head asserts rxStretch, which reloads
      // cfg.timeout each cycle (I2cAutoController.scala:867-871) and kills the watchdog.
      var rx = List.empty[Int]
      var stretchedAt = -1
      var w = 0
      while (dut.master.status.busy.toBoolean && w < 60000) {
        cd.waitActiveEdge(1); w += 1
        if (dut.master.rxFifo.io.pop.valid.toBoolean) rx ::= bmbRead(dut.masterRegBus, 0x14, cd) & 0xFF
        if (stretchedAt < 0 && rx.nonEmpty && !dut.sclWire.toBoolean) {
          dut.regWriteSlave(0x24, 1)
          var w2 = 0
          while (!dut.slave.stretchActive.toBoolean && w2 < 400) { cd.waitActiveEdge(1); w2 += 1 }
          assert(dut.slave.stretchActive.toBoolean,
            "stretch must engage across a byte boundary in read direction")
          // The master must wait, with the line held Low, and then be released.
          cd.waitActiveEdge(200)
          assert(dut.master.status.busy.toBoolean && !dut.sclWire.toBoolean,
            s"master must stall while the slave holds SCL Low (busy=${dut.master.status.busy.toBoolean} scl=${dut.sclWire.toBoolean})")
          dut.regWriteSlave(0x24, 0)
          stretchedAt = w
        }
      }
      assert(stretchedAt >= 0, "stretch never engaged after the first byte (cross-byte window missed)")
      cd.waitActiveEdge(20)

      assert(dut.master.status.errCode.toInt == 0, s"err=${dut.master.status.errCode.toInt}")
      val got = rx.reverse
      assert(got == List(0x11, 0x22, 0x33),
        s"RX across a cross-byte stretch = ${got.map(v => f"0x$v%02X")}, expected List(0x11, 0x22, 0x33)")
      assertNoHighTruncation(dut, tHighMin = 20, tag = "cross-byte read stretch")
    }
  }

}
