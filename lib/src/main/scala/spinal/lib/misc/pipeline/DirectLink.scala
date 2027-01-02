package spinal.lib.misc.pipeline

import spinal.core._
import spinal.idslplugin.Location
import spinal.lib._

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer

object DirectLink {
  def apply(up : Node, down : Node) : DirectLink = new DirectLink(up, down)
}

/** A very simple [[Link]] that connects two nodes with signals only.
  *
  * It as an [[up]] and a down [[down]] nodes.
  */
class DirectLink(val up : Node, val down : Node) extends Link {
  down.up = this
  up.down = this

  override def ups: Seq[Node] = List(up)
  override def downs: Seq[Node] = List(down)

  override def propagateDown(): Unit = {
    propagateDownAll()
    if(up.ctrl.valid.nonEmpty) down.valid

    // The upstream node is checked separately for the forwarded request.
    down.ctrl.forgetOneSupported = true
  }
  override def propagateUp(): Unit = {
    propagateUpAll()
    down.ctrl.forgetOne.foreach(_ => up.ctrl.forgetOneCreate())
    if(down.ctrl.cancel.nonEmpty) up.cancel
    if(down.ctrl.ready.nonEmpty) up.ready
  }

  override def build(): Unit = {
    if(down.ctrl.valid.nonEmpty) down.valid := up.isValid
    if(up.ctrl.ready.nonEmpty) up.ready := down.ready
    up.ctrl.forgetOne.foreach(_ := down.ctrl.forgetOne.get)
    up.ctrl.cancel.foreach(_ := down.ctrl.cancel.get)
    Link.connectDatas(up, down)
  }
}
