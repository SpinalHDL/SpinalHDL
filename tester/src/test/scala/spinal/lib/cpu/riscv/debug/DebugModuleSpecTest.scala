package spinal.lib.cpu.riscv.debug

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._

/** Debug Spec 1.0 encodings that are independent of the DTM `dtmcs.version`.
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

  def dmVersion(parameterVersion: Int): Int = {
    var got = -1
    SimConfig.compile(DebugModule(DebugModuleParameter(
      version = parameterVersion,
      harts = 1,
      progBufSize = 2,
      datacount = 1,
      hartsConfig = List(DebugModuleCpuConfig(32, 0, false))
    ))).doSim { dut =>
      val cd = dut.clockDomain
      val hart = dut.io.harts(0)
      dut.io.ctrl.cmd.valid #= false
      hart.halted #= true
      hart.running #= false
      hart.unavailable #= false
      hart.haveReset #= false
      hart.exception #= false
      hart.commit #= false
      hart.ebreak #= false
      hart.redo #= false
      hart.regSuccess #= false
      hart.resume.rsp.valid #= false
      hart.hartToDm.valid #= false
      hart.hartToDm.address #= 0
      hart.hartToDm.data #= 0
      cd.forkStimulus(10)
      cd.waitSampling(5)
      def dmi(wr: Boolean, addr: Int, data: BigInt = 0): BigInt = {
        val cmd = dut.io.ctrl.cmd
        cmd.valid #= true
        cmd.write #= wr
        cmd.address #= addr
        cmd.data #= data
        cd.waitSamplingWhere(cmd.ready.toBoolean)
        cmd.valid #= false
        cd.waitSamplingWhere(dut.io.ctrl.rsp.valid.toBoolean)
        dut.io.ctrl.rsp.data.toBigInt
      }
      dmi(true, 0x10, 1) // dmactive
      got = (dmi(false, 0x11) & 15).toInt
    }
    got
  }

  test("dmstatus.version is Debug Spec 1.0") {
    assert(dmVersion(DebugModuleParameter.specVersion1_0) == 3)
  }

  test("Debug Spec 0.13 is rejected") {
    val caught = intercept[IllegalArgumentException] {
      DebugModule(DebugModuleParameter(
        version = 2,
        harts = 1,
        progBufSize = 2,
        datacount = 1,
        hartsConfig = List(DebugModuleCpuConfig(32, 0, false))
      ))
    }
    assert(caught.getMessage.contains("Debug Spec 1.0"))
  }
}
