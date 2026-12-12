package spinal.lib.misc

import spinal.lib.cpu.riscv.interrupt

package object plic {
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.Axi4Plic instead", "1.16.0")
  type Axi4Plic = interrupt.Axi4Plic

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.AxiLite4Plic instead", "1.16.0")
  type AxiLite4Plic = interrupt.AxiLite4Plic

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.WishbonePlic instead", "1.16.0")
  type WishbonePlic = interrupt.WishbonePlic

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.PlicGateway instead", "1.16.0")
  type PlicGateway = interrupt.PlicGateway

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.PlicGatewayActiveHigh instead", "1.16.0")
  type PlicGatewayActiveHigh = interrupt.PlicGatewayActiveHigh
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.PlicGatewayActiveHigh instead", "1.16.0")
  val PlicGatewayActiveHigh: interrupt.PlicGatewayActiveHigh.type = interrupt.PlicGatewayActiveHigh

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.PlicMapping instead", "1.16.0")
  type PlicMapping = interrupt.PlicMapping
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.PlicMapping instead", "1.16.0")
  val PlicMapping: interrupt.PlicMapping.type = interrupt.PlicMapping

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.PlicMapper instead", "1.16.0")
  val PlicMapper: interrupt.PlicMapper.type = interrupt.PlicMapper

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.PlicTarget instead", "1.16.0")
  type PlicTarget = interrupt.PlicTarget
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.PlicTarget instead", "1.16.0")
  val PlicTarget: interrupt.PlicTarget.type = interrupt.PlicTarget

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.MappedPlic instead", "1.16.0")
  type MappedPlic[T <: spinal.core.Data with spinal.lib.IMasterSlave] = interrupt.MappedPlic[T]

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkPlic instead", "1.16.0")
  type TilelinkPlic = interrupt.TilelinkPlic
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkPlic instead", "1.16.0")
  val TilelinkPlic: interrupt.TilelinkPlic.type = interrupt.TilelinkPlic

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkPlicFiber instead", "1.16.0")
  type TilelinkPlicFiber = interrupt.TilelinkPlicFiber
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkPlicFiber instead", "1.16.0")
  val TilelinkPlicFiber: interrupt.TilelinkPlicFiber.type = interrupt.TilelinkPlicFiber
}
