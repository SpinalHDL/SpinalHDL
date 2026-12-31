package spinal.core

import org.scalatest.funsuite.AnyFunSuite

import java.util.concurrent.{CyclicBarrier, Executors}
import scala.concurrent.duration.Duration
import scala.concurrent.{Await, ExecutionContext, Future}

class EnumConcurrentNamingTester extends AnyFunSuite {
  class Holder extends AreaObject {
    val enums = for (i <- 0 until 200) yield {
      val e = new SpinalEnum { val A, B = newElement() }
      e.setPartialName(this, s"Op$i", Nameable.DATAMODEL_WEAK)
    }
  }

  class Top(holder: Holder) extends Component {
    val sel = in port Bool()
    val outs = holder.enums.map { e =>
      val o = out port e()
      o := (sel ? e.elements(0) | e.elements(1))
      o
    }
  }

  test("global enums keep their names under concurrent elaboration") {
    val threads = 4
    val pool = Executors.newFixedThreadPool(threads)
    implicit val ec: ExecutionContext = ExecutionContext.fromExecutorService(pool)
    try {
      for (_ <- 0 until 20) {
        val holder = new Holder
        val barrier = new CyclicBarrier(threads)
        val runs = Future.sequence((0 until threads).map(t => Future {
          barrier.await()
          SpinalConfig(targetDirectory = s"tmp/EnumConcurrentNaming/$t")
            .generateVerilog(new Top(holder))
          holder.enums.map(_.getName())
        }))
        for (names <- Await.result(runs, Duration.Inf)) {
          assert(names == holder.enums.indices.map(i => s"Holder_Op$i"))
        }
      }
    } finally pool.shutdown()
  }
}
