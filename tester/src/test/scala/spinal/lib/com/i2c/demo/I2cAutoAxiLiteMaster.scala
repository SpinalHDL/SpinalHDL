package spinal.lib.com.i2c.demo

import spinal.core._
import spinal.lib.slave
import spinal.lib.bus.amba4.axilite.{AxiLite4, AxiLite4Config, AxiLite4SlaveFactory}
import spinal.lib.com.i2c.{I2c, I2cAutoMaster}

/**
  * AXI4-Lite memory-mapped I2C master: an `I2cAutoMaster` whose register map
  * is elaborated on a single AXI4-Lite slave port.
  *
  * The controller exposes no bus port of its own; `io.driveFrom(busCtrl, base)`
  * builds the map on ANY `BusSlaveFactory`, so this wrapper only supplies the
  * AXI4-Lite front-end (see Apb3I2cCtrl for the APB3 equivalent).
  *
  * The I2C pins are top-level ports: the open-drain physics lives in the
  * integrator's pad cells / FPGA IO buffers, not here.
  */
class I2cAutoAxiLiteMaster(fifoDepth: Int = 64, timerWidth: Int = 12) extends Component {
  val master = new I2cAutoMaster(I2cAutoMaster.Config(
    fifoDepth  = fifoDepth,
    timerWidth = timerWidth
  ))

  val io = new Bundle {
    val axil = slave(AxiLite4(I2cAutoAxiLiteMaster.getAxiLite4Config))
    val i2c  = spinal.lib.master(I2c())
    val irq  = out Bool()
  }

  io.i2c <> master.io.i2c
  io.irq := master.io.irq

  // Register map (CMD/BYTE_COUNT/TX_DATA/RX_DATA/STATUS/INT_*/CFG_*/CTRL, see
  // lib/.../i2c/README.md) based at offset 0 of this port.
  master.io.driveFrom(AxiLite4SlaveFactory(io.axil), 0)
}

object I2cAutoAxiLiteMaster {
  // The map is packed for 32-bit words and every offset is word-aligned
  // (0x00..0x40), which AxiLite4SlaveFactory asserts on.
  def getAxiLite4Config = AxiLite4Config(addressWidth = 8, dataWidth = 32)

  def main(args: Array[String]): Unit = {
    SpinalVerilog(new I2cAutoAxiLiteMaster())
  }
}
