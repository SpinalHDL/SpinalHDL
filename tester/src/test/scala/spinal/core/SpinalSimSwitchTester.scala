package spinal.core

import spinal.core.sim._
import spinal.tester.scalatest.SpinalSimFunSuite

class SwitchTest extends Component {
  val io = new Bundle {
    val input = in SInt(3 bits)
    val output = out SInt(3 bits)
  }

  switch (io.input) {
    is (1, 2, 3) {
      io.output := 1
    }
    is (0) {
      io.output := 0
    }
    is (-1, -2, -3) {
      io.output := -1
    }
    default {
      io.output := -2
    }
  }
}

object SingleElementEnum extends SpinalEnum {
  val ONLY = newElement()
}

class SingleElementEnumSwitchTest extends Component {
  import SingleElementEnum._

  val io = new Bundle {
    val sel = in(SingleElementEnum())
    val enable = in Bool()
    val a, b = in Bits(8 bits)
    val muxed, defaulted, nested, unreachable = out Bits(8 bits)
  }

  val muxedReg = Reg(Bits(8 bits)) init (0)
  val muxed = io.sel.mux(ONLY -> io.a)
  when(io.enable) {
    muxedReg := muxed
  }
  io.muxed := muxedReg

  val selReg = Reg(SingleElementEnum()) init (ONLY)
  io.defaulted := 0
  switch(selReg) {
    is(ONLY) {
      io.defaulted := io.a
      selReg := io.sel
    }
  }

  io.nested := 1
  switch(io.sel) {
    is(ONLY) {
      val sum = io.a ^ io.b
      io.nested := 2
      when(io.enable) {
        switch(selReg) {
          is(ONLY) {
            io.nested := sum
          }
        }
      }
    }
  }

  io.unreachable := io.a
  switch(io.sel, coverUnreachable = true) {
    is(ONLY) {}
    default {
      io.unreachable := io.b
    }
  }
}

class SpinalSimSwitchTester extends SpinalSimFunSuite {
  test("compile") {
    SimConfig.withFstWave.compile(new SwitchTest)
  }

  test("enum with a single element") {
    SimConfig.compile(new SingleElementEnumSwitchTest).doSim { dut =>
      dut.io.enable #= false
      dut.clockDomain.forkStimulus(10)
      dut.clockDomain.waitSampling()

      var muxed = 0
      for (_ <- 0 until 100) {
        dut.io.enable.randomize()
        dut.io.a.randomize()
        dut.io.b.randomize()
        dut.clockDomain.waitSampling()

        val (enable, a, b) = (dut.io.enable.toBoolean, dut.io.a.toInt, dut.io.b.toInt)
        assert(dut.io.muxed.toInt == muxed)
        assert(dut.io.defaulted.toInt == a)
        assert(dut.io.nested.toInt == (if (enable) a ^ b else 2))
        assert(dut.io.unreachable.toInt == a)
        if (enable) muxed = a
      }
    }
  }
}
