package spinal.lib

import spinal.lib.cpu.riscv.interrupt

package object misc {
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.Clint instead", "1.16.0")
  type Clint = interrupt.Clint
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.Clint instead", "1.16.0")
  val Clint: interrupt.Clint.type = interrupt.Clint

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.Apb3Clint instead", "1.16.0")
  type Apb3Clint = interrupt.Apb3Clint
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.Apb3Clint instead", "1.16.0")
  val Apb3Clint: interrupt.Apb3Clint.type = interrupt.Apb3Clint

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.WishboneClint instead", "1.16.0")
  type WishboneClint = interrupt.WishboneClint
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.WishboneClint instead", "1.16.0")
  val WishboneClint: interrupt.WishboneClint.type = interrupt.WishboneClint

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.AxiLite4Clint instead", "1.16.0")
  type AxiLite4Clint = interrupt.AxiLite4Clint
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.AxiLite4Clint instead", "1.16.0")
  val AxiLite4Clint: interrupt.AxiLite4Clint.type = interrupt.AxiLite4Clint

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.BmbClint instead", "1.16.0")
  type BmbClint = interrupt.BmbClint
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.BmbClint instead", "1.16.0")
  val BmbClint: interrupt.BmbClint.type = interrupt.BmbClint

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.MappedClint instead", "1.16.0")
  type MappedClint[T <: spinal.core.Data with IMasterSlave] = interrupt.MappedClint[T]

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkClint instead", "1.16.0")
  type TilelinkClint = interrupt.TilelinkClint
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkClint instead", "1.16.0")
  val TilelinkClint: interrupt.TilelinkClint.type = interrupt.TilelinkClint

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ClintPort instead", "1.16.0")
  type ClintPort = interrupt.ClintPort
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ClintPort instead", "1.16.0")
  val ClintPort: interrupt.ClintPort.type = interrupt.ClintPort

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkClintFiber instead", "1.16.0")
  type TilelinkClintFiber = interrupt.TilelinkClintFiber
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkClintFiber instead", "1.16.0")
  val TilelinkClintFiber: interrupt.TilelinkClintFiber.type = interrupt.TilelinkClintFiber
}
