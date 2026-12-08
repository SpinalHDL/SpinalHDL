package spinal.tester.scalatest

import spinal.core._
import spinal.core.sim._ // simPublic

/**
  * Shared wire-level I2C observer for SpinalSim test tops: a golden-frame
  * sniffer plus the UM10204 conformance guards, derived PURELY FROM THE WIRES
  * (no DUT internals), so it is an independent oracle.
  *
  * Feed it the open-drain wire levels (`scl`/`sda`, i.e. the AND of every
  * driver). Instantiate it inside a Component; read the taps as public vals
  * (`dut.wireProbe.sdaViolCnt`). All taps are `simPublic()`-ed.
  *
  *  - START = SDA falls while SCL High; STOP = SDA rises while SCL High
  *    (UM10204 sec. 3.1.4). Any OTHER SDA edge while SCL is High is a
  *    sec. 3.1.3 setup violation -> `sdaViolCnt`.
  *  - The violation guard arms only after the first START, so a power-up wire
  *    transient can never count.
  *  - `inject` masks testbench-driven SDA edges (forced injections are not
  *    DUT behaviour). Defaults to False.
  *
  * Sniffer: samples on SCL RISING edges (SDA is stable during SCL High, while
  * at the falling edge the master has already set up the NEXT bit). Sequence:
  * byte0[7..0] on rises n=0..7, ACK on n=8, byte1[7..0] on n=9..16, ACK1 n=17.
  * It re-arms on every START, so a Repeated-START frame overwrites the phase-1
  * capture — latch it yourself if you need both (see `I2cAutoSim.TestTop`).
  */
class I2cWireProbe(scl: Bool, sda: Bool, inject: Bool = False) extends Area {
  // ---- Golden-frame sniffer ----
  val snifByte0 = Reg(Bits(8 bits)) init(0)
  val snifByte1 = Reg(Bits(8 bits)) init(0)
  val snifAck0  = RegInit(True) // SDA level at byte0's ACK slot (Low = ACKed)
  val snifAck1  = RegInit(True) // SDA level at byte1's ACK slot (Low = ACKed)
  private val snifCnt   = Reg(UInt(5 bits)) init(0)
  private val snifArmed = RegInit(False)

  val sdaWPrev = RegInit(True)
  val sclWPrev = RegInit(True)
  when(!sda && sdaWPrev && scl) { snifArmed := True; snifCnt := U(0) } // START arms the sniffer
  when(scl && !sclWPrev) {
    when(snifArmed) {
      val n = snifCnt
      when(n < U(8)) { snifByte0((7 - n)(2 downto 0)) := sda }
      when(n === U(8)) { snifAck0 := sda }
      when(n > U(8) && n < U(17)) { snifByte1((16 - n)(2 downto 0)) := sda }
      when(n === U(17)) { snifAck1 := sda; snifArmed := False }
      snifCnt := snifCnt + U(1)
    }
  }

  // ---- Conformance guards (UM10204 sec. 3.1.3 / 3.1.4) ----
  val sdaChanged = sda =/= sdaWPrev
  val wireStart  = sdaChanged && scl && !sda
  val wireStop   = sdaChanged && scl && sda
  val sclRising  = scl && !sclWPrev
  val sclChanged = scl =/= sclWPrev

  val startCnt   = Reg(UInt(8 bits)) init(0)
  val stopCnt    = Reg(UInt(8 bits)) init(0)
  val sdaViolCnt = Reg(UInt(8 bits)) init(0)
  when(wireStart) { startCnt := startCnt + U(1) }
  when(wireStop)  { stopCnt  := stopCnt + U(1) }

  // Checking the edge shape on the SAME cycle avoids the off-by-one a trailing
  // suppression window would have for the edge cycle itself.
  val violArmed = RegInit(False)
  when(startCnt > U(0)) { violArmed := True }
  when(sdaChanged && scl && !(wireStart || wireStop) && !inject && violArmed) {
    sdaViolCnt := sdaViolCnt + U(1)
  }

  sdaWPrev := sda
  sclWPrev := scl

  snifByte0.simPublic(); snifByte1.simPublic()
  snifAck0.simPublic();  snifAck1.simPublic()
  startCnt.simPublic();  stopCnt.simPublic();  sdaViolCnt.simPublic()
}
