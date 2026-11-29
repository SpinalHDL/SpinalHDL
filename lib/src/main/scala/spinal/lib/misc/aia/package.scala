package spinal.lib.misc

import spinal.lib.cpu.riscv.interrupt

package object aia {
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicMsiParam instead", "1.16.0")
  type APlicMsiParam = interrupt.APlicMsiParam
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicMsiParam instead", "1.16.0")
  val APlicMsiParam: interrupt.APlicMsiParam.type = interrupt.APlicMsiParam

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicGenParam instead", "1.16.0")
  type APlicGenParam = interrupt.APlicGenParam
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicGenParam instead", "1.16.0")
  val APlicGenParam: interrupt.APlicGenParam.type = interrupt.APlicGenParam

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicDomainParam instead", "1.16.0")
  type APlicDomainParam = interrupt.APlicDomainParam
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicDomainParam instead", "1.16.0")
  val APlicDomainParam: interrupt.APlicDomainParam.type = interrupt.APlicDomainParam

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicChildInfo instead", "1.16.0")
  type APlicChildInfo = interrupt.APlicChildInfo
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicChildInfo instead", "1.16.0")
  val APlicChildInfo: interrupt.APlicChildInfo.type = interrupt.APlicChildInfo

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicMsiPayload instead", "1.16.0")
  type APlicMsiPayload = interrupt.APlicMsiPayload
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicMsiPayload instead", "1.16.0")
  val APlicMsiPayload: interrupt.APlicMsiPayload.type = interrupt.APlicMsiPayload

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicMsiProducerFiber instead", "1.16.0")
  type APlicMsiProducerFiber = interrupt.APlicMsiProducerFiber

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicMsiConsumerFiber instead", "1.16.0")
  type APlicMsiConsumerFiber = interrupt.APlicMsiConsumerFiber

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlic instead", "1.16.0")
  type APlic = interrupt.APlic
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlic instead", "1.16.0")
  val APlic: interrupt.APlic.type = interrupt.APlic

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicDirectGateway instead", "1.16.0")
  type APlicDirectGateway = interrupt.APlicDirectGateway
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicDirectGateway instead", "1.16.0")
  val APlicDirectGateway: interrupt.APlicDirectGateway.type = interrupt.APlicDirectGateway

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicMSIGateway instead", "1.16.0")
  type APlicMSIGateway = interrupt.APlicMSIGateway
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicMSIGateway instead", "1.16.0")
  val APlicMSIGateway: interrupt.APlicMSIGateway.type = interrupt.APlicMSIGateway

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicMapping instead", "1.16.0")
  val APlicMapping: interrupt.APlicMapping.type = interrupt.APlicMapping

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicGenMsiPayload instead", "1.16.0")
  type APlicGenMsiPayload = interrupt.APlicGenMsiPayload
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicGenMsiPayload instead", "1.16.0")
  val APlicGenMsiPayload: interrupt.APlicGenMsiPayload.type = interrupt.APlicGenMsiPayload

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicMapper instead", "1.16.0")
  val APlicMapper: interrupt.APlicMapper.type = interrupt.APlicMapper

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicGenericRequest instead", "1.16.0")
  type APlicGenericRequest = interrupt.APlicGenericRequest

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicSourceMode instead", "1.16.0")
  val APlicSourceMode: interrupt.APlicSourceMode.type = interrupt.APlicSourceMode

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicDirectRequest instead", "1.16.0")
  type APlicDirectRequest = interrupt.APlicDirectRequest
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicDirectRequest instead", "1.16.0")
  val APlicDirectRequest: interrupt.APlicDirectRequest.type = interrupt.APlicDirectRequest

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicMSITarget instead", "1.16.0")
  type APlicMSITarget = interrupt.APlicMSITarget
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicMSITarget instead", "1.16.0")
  val APlicMSITarget: interrupt.APlicMSITarget.type = interrupt.APlicMSITarget

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicMSIRequest instead", "1.16.0")
  type APlicMSIRequest = interrupt.APlicMSIRequest
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicMSIRequest instead", "1.16.0")
  val APlicMSIRequest: interrupt.APlicMSIRequest.type = interrupt.APlicMSIRequest

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicSourceParam instead", "1.16.0")
  type APlicSourceParam = interrupt.APlicSourceParam
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicSourceParam instead", "1.16.0")
  val APlicSourceParam: interrupt.APlicSourceParam.type = interrupt.APlicSourceParam

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicSourceState instead", "1.16.0")
  type APlicSourceState = interrupt.APlicSourceState
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicSourceState instead", "1.16.0")
  val APlicSourceState: interrupt.APlicSourceState.type = interrupt.APlicSourceState

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicSource instead", "1.16.0")
  type APlicSource = interrupt.APlicSource
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicSource instead", "1.16.0")
  val APlicSource: interrupt.APlicSource.type = interrupt.APlicSource

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicFullSource instead", "1.16.0")
  type APlicFullSource = interrupt.APlicFullSource
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicFullSource instead", "1.16.0")
  val APlicFullSource: interrupt.APlicFullSource.type = interrupt.APlicFullSource

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicSourceActiveHigh instead", "1.16.0")
  type APlicSourceActiveHigh = interrupt.APlicSourceActiveHigh
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicSourceActiveHigh instead", "1.16.0")
  val APlicSourceActiveHigh: interrupt.APlicSourceActiveHigh.type = interrupt.APlicSourceActiveHigh

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicSourceActiveLow instead", "1.16.0")
  type APlicSourceActiveLow = interrupt.APlicSourceActiveLow
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicSourceActiveLow instead", "1.16.0")
  val APlicSourceActiveLow: interrupt.APlicSourceActiveLow.type = interrupt.APlicSourceActiveLow

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicSourceActiveRising instead", "1.16.0")
  type APlicSourceActiveRising = interrupt.APlicSourceActiveRising
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicSourceActiveRising instead", "1.16.0")
  val APlicSourceActiveRising: interrupt.APlicSourceActiveRising.type = interrupt.APlicSourceActiveRising

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicSourceActiveFalling instead", "1.16.0")
  type APlicSourceActiveFalling = interrupt.APlicSourceActiveFalling
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicSourceActiveFalling instead", "1.16.0")
  val APlicSourceActiveFalling: interrupt.APlicSourceActiveFalling.type = interrupt.APlicSourceActiveFalling

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicSourceActiveSpurious instead", "1.16.0")
  type APlicSourceActiveSpurious = interrupt.APlicSourceActiveSpurious
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.APlicSourceActiveSpurious instead", "1.16.0")
  val APlicSourceActiveSpurious: interrupt.APlicSourceActiveSpurious.type = interrupt.APlicSourceActiveSpurious

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicFileInfo instead", "1.16.0")
  type ImsicFileInfo = interrupt.ImsicFileInfo
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicFileInfo instead", "1.16.0")
  val ImsicFileInfo: interrupt.ImsicFileInfo.type = interrupt.ImsicFileInfo

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicFile instead", "1.16.0")
  type ImsicFile = interrupt.ImsicFile
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicFile instead", "1.16.0")
  val ImsicFile: interrupt.ImsicFile.type = interrupt.ImsicFile

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicOp instead", "1.16.0")
  val ImsicOp: interrupt.ImsicOp.type = interrupt.ImsicOp

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicCmd instead", "1.16.0")
  type ImsicCmd = interrupt.ImsicCmd
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicCmd instead", "1.16.0")
  val ImsicCmd: interrupt.ImsicCmd.type = interrupt.ImsicCmd

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicRsp instead", "1.16.0")
  type ImsicRsp = interrupt.ImsicRsp
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicRsp instead", "1.16.0")
  val ImsicRsp: interrupt.ImsicRsp.type = interrupt.ImsicRsp

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicAccess instead", "1.16.0")
  type ImsicAccess = interrupt.ImsicAccess
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicAccess instead", "1.16.0")
  val ImsicAccess: interrupt.ImsicAccess.type = interrupt.ImsicAccess

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicFileParameters instead", "1.16.0")
  type ImsicFileParameters = interrupt.ImsicFileParameters
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicFileParameters instead", "1.16.0")
  val ImsicFileParameters: interrupt.ImsicFileParameters.type = interrupt.ImsicFileParameters

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicFileRamLogic instead", "1.16.0")
  type ImsicFileRamLogic = interrupt.ImsicFileRamLogic
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicFileRamLogic instead", "1.16.0")
  val ImsicFileRamLogic: interrupt.ImsicFileRamLogic.type = interrupt.ImsicFileRamLogic

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicFileRam instead", "1.16.0")
  type ImsicFileRam = interrupt.ImsicFileRam
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicFileRam instead", "1.16.0")
  val ImsicFileRam: interrupt.ImsicFileRam.type = interrupt.ImsicFileRam

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicTriggerMapper instead", "1.16.0")
  val ImsicTriggerMapper: interrupt.ImsicTriggerMapper.type = interrupt.ImsicTriggerMapper

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicMapping instead", "1.16.0")
  type ImsicMapping = interrupt.ImsicMapping
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicMapping instead", "1.16.0")
  val ImsicMapping: interrupt.ImsicMapping.type = interrupt.ImsicMapping

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.ImsicTrigger instead", "1.16.0")
  val ImsicTrigger: interrupt.ImsicTrigger.type = interrupt.ImsicTrigger

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.MappedAPlic instead", "1.16.0")
  type MappedAPlic[T <: spinal.core.Data with spinal.lib.IMasterSlave] = interrupt.MappedAPlic[T]

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkAPlic instead", "1.16.0")
  type TilelinkAPlic = interrupt.TilelinkAPlic
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkAPlic instead", "1.16.0")
  val TilelinkAPlic: interrupt.TilelinkAPlic.type = interrupt.TilelinkAPlic

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkAPlicMsiSender instead", "1.16.0")
  type TilelinkAPlicMsiSender = interrupt.TilelinkAPlicMsiSender
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkAPlicMsiSender instead", "1.16.0")
  val TilelinkAPlicMsiSender: interrupt.TilelinkAPlicMsiSender.type = interrupt.TilelinkAPlicMsiSender

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkAPlicMsiSenderFiber instead", "1.16.0")
  type TilelinkAPlicMsiSenderFiber = interrupt.TilelinkAPlicMsiSenderFiber
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkAPlicMsiSenderFiber instead", "1.16.0")
  val TilelinkAPlicMsiSenderFiber: interrupt.TilelinkAPlicMsiSenderFiber.type = interrupt.TilelinkAPlicMsiSenderFiber

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkAPlicFiber instead", "1.16.0")
  type TilelinkAPlicFiber = interrupt.TilelinkAPlicFiber
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkAPlicFiber instead", "1.16.0")
  val TilelinkAPlicFiber: interrupt.TilelinkAPlicFiber.type = interrupt.TilelinkAPlicFiber

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.MappedImsicTrigger instead", "1.16.0")
  type MappedImsicTrigger[T <: spinal.core.Data with spinal.lib.IMasterSlave] = interrupt.MappedImsicTrigger[T]

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkImsicTrigger instead", "1.16.0")
  type TilelinkImsicTrigger = interrupt.TilelinkImsicTrigger
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkImsicTrigger instead", "1.16.0")
  val TilelinkImsicTrigger: interrupt.TilelinkImsicTrigger.type = interrupt.TilelinkImsicTrigger

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.MappedCoreImsicTrigger instead", "1.16.0")
  type MappedCoreImsicTrigger[T <: spinal.core.Data with spinal.lib.IMasterSlave] = interrupt.MappedCoreImsicTrigger[T]

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkCoreImsicTrigger instead", "1.16.0")
  type TilelinkCoreImsicTrigger = interrupt.TilelinkCoreImsicTrigger
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkCoreImsicTrigger instead", "1.16.0")
  val TilelinkCoreImsicTrigger: interrupt.TilelinkCoreImsicTrigger.type = interrupt.TilelinkCoreImsicTrigger

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkCoreImsicTriggerFiber instead", "1.16.0")
  type TilelinkCoreImsicTriggerFiber = interrupt.TilelinkCoreImsicTriggerFiber
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkCoreImsicTriggerFiber instead", "1.16.0")
  val TilelinkCoreImsicTriggerFiber: interrupt.TilelinkCoreImsicTriggerFiber.type = interrupt.TilelinkCoreImsicTriggerFiber

  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkImsicTriggerFiber instead", "1.16.0")
  type TilelinkImsicTriggerFiber = interrupt.TilelinkImsicTriggerFiber
  @deprecated("Use spinal.lib.cpu.riscv.interrupt.TilelinkImsicTriggerFiber instead", "1.16.0")
  val TilelinkImsicTriggerFiber: interrupt.TilelinkImsicTriggerFiber.type = interrupt.TilelinkImsicTriggerFiber
}
