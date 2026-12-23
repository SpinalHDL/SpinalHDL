package spinal.lib.cpu.riscv.debug

import spinal.core._
import spinal.core.sim._
import spinal.lib._
import spinal.lib.com.jtag.Jtag
import spinal.tester.SpinalAnyFunSuite

import scala.collection.mutable.ArrayBuffer

/**
 * The bench plays both the JTAG probe and the debug module: DMI responses are only sent
 * when a test asks for it, so an access can stay pending or fail.
 *
 * Run: sbt "tester/testOnly spinal.lib.cpu.riscv.debug.DebugTransportModuleJtagTest"
 */

case class JtagDtmTestTop() extends Component {
  val p = DebugTransportModuleParameter(addressWidth = 7, version = 1, idle = 7)

  val io = new Bundle {
    val jtag = slave(Jtag())
    val bus = master(DebugBus(p.addressWidth))
  }

  val transport = DebugTransportModuleJtagTap(p, debugCd = ClockDomain.current)
  transport.io.jtag <> io.jtag
  transport.io.bus <> io.bus
}

class DebugTransportModuleJtagTest extends SpinalAnyFunSuite {
  // dmi.op, as written by the debugger and as reported by the DTM
  val NOP, SUCCESS = 0
  val READ = 1
  val WRITE, FAILED = 2
  val RESERVED, BUSY = 3

  case class Cmd(write: Boolean, address: Int, data: BigInt)
  case class Capture(op: Int, data: BigInt, address: Int)

  lazy val compiled = SimConfig.compile(JtagDtmTestTop())

  class Harness(val dut: JtagDtmTestTop) {
    val jtag = dut.io.jtag
    val cmds = ArrayBuffer[Cmd]()                 // everything which reached the debug module

    def start(): Unit = {
      jtag.tck #= false
      jtag.tms #= true
      jtag.tdi #= false
      dut.io.bus.cmd.ready #= true
      dut.io.bus.rsp.valid #= false
      dut.clockDomain.forkStimulus(period = 10)
      dut.clockDomain.onSamplings {
        val cmd = dut.io.bus.cmd
        if (cmd.valid.toBoolean && cmd.ready.toBoolean) {
          cmds += Cmd(cmd.write.toBoolean, cmd.address.toInt, cmd.data.toBigInt)
        }
      }
      dut.clockDomain.waitSampling(10)
      tms(1, 1, 1, 1, 1)                          // Test-Logic-Reset
      idle()
      cmds.clear()                                // the DTM may send garbage before that reset
    }

    /** One TCK cycle, TMS and TDI are stable around the rising edge. */
    def tck(tms: Boolean, tdi: Boolean = false): Boolean = {
      jtag.tms #= tms
      jtag.tdi #= tdi
      sleep(20)
      val tdo = jtag.tdo.toBoolean
      jtag.tck #= true
      sleep(20)
      jtag.tck #= false
      tdo
    }

    def tms(values: Int*): Unit = values.foreach(v => tck(tms = v == 1))

    /** Stay in Run-Test/Idle, long enough for a command or a response to cross. */
    def idle(): Unit = for (_ <- 0 until 10) tck(tms = false)

    def shift(value: BigInt, width: Int): BigInt = {
      val tdo = for (i <- 0 until width) yield tck(tms = i == width - 1, tdi = value.testBit(i))
      tms(1)                                      // Update
      idle()
      tdo.zipWithIndex.collect { case (true, i) => BigInt(1) << i }.sum
    }

    def irScan(instruction: Int): Unit = {
      tms(1, 1, 0, 0)
      shift(instruction, 5)
    }

    def drScan(value: BigInt, width: Int): BigInt = {
      tms(1, 0, 0)
      shift(value, width)
    }

    def dtmcs(value: BigInt = 0): BigInt = {
      irScan(0x10)
      val captured = drScan(value, 32)
      irScan(0x11)
      captured
    }

    def dmistat(): Int = ((dtmcs() >> 10) & 3).toInt
    def dmiReset(): Unit = dtmcs(1 << 16)
    def dtmHardReset(): Unit = dtmcs(1 << 17)

    def dmi(op: Int, address: Int = 0, data: BigInt = 0): Capture = {
      val captured = drScan((BigInt(address) << 34) | (data << 2) | op, 41)
      Capture((captured & 3).toInt, (captured >> 2) & 0xFFFFFFFFL, (captured >> 34).toInt)
    }

    def respond(data: BigInt = 0, error: Boolean = false): Unit = {
      dut.io.bus.rsp.data #= data
      dut.io.bus.rsp.error #= error
      dut.io.bus.rsp.valid #= true
      dut.clockDomain.waitSampling()
      dut.io.bus.rsp.valid #= false
      idle()
    }
  }

  def sim(name: String)(body: Harness => Unit): Unit = test(name) {
    compiled.doSim(name.replace(' ', '_')) { dut =>
      val h = new Harness(dut)
      h.start()
      h.irScan(0x11)
      body(h)
    }
  }

  sim("DMI read returns the address with the data") { h =>
    h.dmi(READ, 0x11)
    h.respond(0x12345678)
    assert(h.dmi(READ, 0x2A) == Capture(SUCCESS, 0x12345678, 0x11))
    h.respond(0x600DCAFE)
    assert(h.dmi(NOP) == Capture(SUCCESS, 0x600DCAFE, 0x2A))
    assert(h.cmds == Seq(Cmd(false, 0x11, 0), Cmd(false, 0x2A, 0)))

    h.dtmHardReset()
    assert(h.dmi(NOP).address == 0)
  }

  sim("busy blocks the DMI until dmireset") { h =>
    h.dmi(READ, 0x11)
    assert(h.dmi(WRITE, 0x17, 1).op == BUSY)      // the read is still pending
    h.respond(0x12345678)
    assert(h.dmi(WRITE, 0x17, 2).op == BUSY)      // completed, but busy is sticky
    assert(h.dmistat() == BUSY)
    assert(h.cmds == Seq(Cmd(false, 0x11, 0)))

    h.dmiReset()
    assert(h.dmi(WRITE, 0x17, 3) == Capture(SUCCESS, 0x12345678, 0x11))
    assert(h.cmds == Seq(Cmd(false, 0x11, 0), Cmd(true, 0x17, 3)))
  }

  sim("failed access blocks the DMI until dmireset") { h =>
    h.dmi(READ, 0x11)
    h.respond(error = true)
    assert(h.dmi(WRITE, 0x17, 1).op == FAILED)
    assert(h.dmi(WRITE, 0x17, 2).op == FAILED)
    assert(h.dmistat() == FAILED)
    assert(h.cmds == Seq(Cmd(false, 0x11, 0)))

    h.dmiReset()
    assert(h.dmi(WRITE, 0x17, 3).op == SUCCESS)
    assert(h.cmds == Seq(Cmd(false, 0x11, 0), Cmd(true, 0x17, 3)))
  }

  sim("reserved op blocks the DMI until dtmhardreset") { h =>
    h.dmi(RESERVED, 0x11)
    assert(h.dmi(WRITE, 0x17, 1).op == FAILED)
    assert(h.cmds.isEmpty)

    h.dtmHardReset()
    assert(h.dmi(WRITE, 0x17, 2).op == SUCCESS)
    assert(h.cmds == Seq(Cmd(true, 0x17, 2)))
  }
}
