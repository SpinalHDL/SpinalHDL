package spinal.lib.cpu.riscv.debug

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._

/** abstractcs.cmderr encodings. 6 is reserved; OTHER is 7.
  * Run: sbt "tester/testOnly spinal.lib.cpu.riscv.debug.DebugModuleSpecTest"
  */
class DebugModuleSpecTest extends AnyFunSuite {
  case class CmdErrBits() extends Component {
    val io = new Bundle {
      val none = out(DebugModuleCmdErr.NONE.asBits)
      val busy = out(DebugModuleCmdErr.BUSY.asBits)
      val notSupported = out(DebugModuleCmdErr.NOT_SUPPORTED.asBits)
      val exception = out(DebugModuleCmdErr.EXCEPTION.asBits)
      val haltResume = out(DebugModuleCmdErr.HALT_RESUME.asBits)
      val bus = out(DebugModuleCmdErr.BUS.asBits)
      val other = out(DebugModuleCmdErr.OTHER.asBits)
    }
    assert(io.other.getWidth == 3, "cmderr stays a 3-bit field when OTHER is 7")
  }

  test("cmderr encodings keep 0-5 and map OTHER to 7") {
    SimConfig.compile(CmdErrBits()).doSim { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.clockDomain.waitSampling()
      assert(dut.io.none.toInt == 0)
      assert(dut.io.busy.toInt == 1)
      assert(dut.io.notSupported.toInt == 2)
      assert(dut.io.exception.toInt == 3)
      assert(dut.io.haltResume.toInt == 4)
      assert(dut.io.bus.toInt == 5)
      assert(dut.io.other.toInt == 7)
    }
  }
}
