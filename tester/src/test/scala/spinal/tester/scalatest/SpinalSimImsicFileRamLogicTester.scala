package spinal.tester.scalatest

import spinal.core._
import spinal.core.sim._
import spinal.lib.cpu.riscv.interrupt._
import spinal.lib.sim.{SimStreamAssert, StreamDriver}

class SpinalSimImsicFileRamLogicTester() extends SpinalSimFunSuite {
  import ImsicOp._

  for (xlen <- Seq(32, 64); sources <- Seq(64, 256)) {
    test(s"rv$xlen-sources$sources") {
      val p = ImsicFileParameters(hartId = 0, guestId = 0, sourceNum = sources, xlen = xlen, portNum = 2)
      SimConfig.compile(new SimDut(p)).doSim { dut =>
        val reference = new ReferenceModel(p)
        run(dut, reference)
      }
    }
  }

  private class SimDut(params: ImsicFileParameters) extends ImsicFileRamLogic(params) {
    setDefinitionName(s"ImsicFileRamLogic_${params.xlen}_${params.sourceNum}")

    private def probe(mem: Mem[Bits]): Int => BigInt = {
      if (lineNum == 1) {
        // A single-word Mem becomes a register during elaboration.
        val word = mem.readAsync(U(0, lineWidth bits), writeFirst).setCompositeName(mem, "word").simPublic()
        _ => word.toBigInt
      } else {
        mem.simPublic()
        line => mem.getBigInt(line)
      }
    }

    val readIp = probe(ip)
    val readIe = probe(ie)
    iepCache.foreach(_.simPublic())

    fsm.postBuild { fsm.stateReg.simPublic() }
    arbiter.locked.simPublic()
    arbiter.maskLocked.foreach(_.simPublic())
    portOhReg.simPublic()

    port.doIp.simPublic()
    port.address.simPublic()
    port.write.data.simPublic()
    port.write.mask.simPublic()
    port.read.data.simPublic()
    port.read.maskedData.simPublic()
    port.read.ipData.simPublic()
    port.read.ieData.simPublic()
  }

  private case class Request(port: Int, op: ImsicOp.E, doIp: Boolean, line: Int, data: BigInt, mask: BigInt)

  private case class Cycle(
      started: Boolean,
      remaining: Int,
      active: Option[Request],
      locked: Option[Int],
      ready: Option[Int],
      ip: BigInt,
      ie: BigInt,
      identity: Int
  ) {
    def response: Option[Request] = active.filter(_ => remaining == 1)
    def candidate: Int = (ip & ie).lowestSetBit.max(0)
  }

  private class ReferenceModel(p: ImsicFileParameters) {
    private var started = false
    private var remaining = 0
    private var active = Option.empty[Request]
    private var locked = Option.empty[Int]
    private var ip = BigInt(0)
    private var ie = BigInt(0)
    private var identity = 0

    private def write(req: Request): Unit = {
      val offset = req.line * p.xlen
      val old = if (req.doIp) ip else ie
      val updated = ((old &~ (req.mask << offset)) | (req.data << offset)).clearBit(0)
      if (req.doIp) ip = updated else ie = updated
    }

    def step(inputs: Array[Option[Request]]): Cycle = {
      val selected = locked.orElse(inputs.indices.find(i => inputs(i).isDefined))
      val ready = if (started && remaining == 0) selected else None
      val current = Cycle(started, remaining, active, locked, ready, ip, ie, identity)

      started = true
      locked = if (ready.isDefined) None else selected
      active match {
        case None =>
          active = ready.flatMap(i => inputs(i))
          active.foreach(req => remaining = if (req.op == WRITE) 3 else 1)
        case Some(req) =>
          if (remaining == 3) write(req)
          remaining -= 1
          if (remaining == 0) {
            if (req.op == WRITE) identity = current.candidate
            active = None
          }
      }
      current
    }
  }

  private def compare(dut: SimDut, inputs: Array[Option[Request]], expected: Cycle): Unit = {
    import dut.p.xlen
    val fsm = dut.fsm
    val state = expected.remaining match {
      case 0 if !expected.started                    => fsm.stateBoot
      case 0                                         => fsm.IDLE
      case 1 if expected.active.exists(_.op == READ) => fsm.READ
      case 1                                         => fsm.UPDATE
      case 2                                         => fsm.QUERY
      case 3                                         => fsm.WRITE
    }
    assert(fsm.stateReg.toEnum == fsm.enumOf(state))
    assert(dut.io.identity.toInt == expected.identity)

    val fullMask = (BigInt(1) << xlen) - 1
    def word(bits: BigInt, line: Int): BigInt = (bits >> (line * xlen)) & fullMask
    for (line <- 0 until dut.lineNum) {
      assert(dut.readIp(line) == word(expected.ip, line), s"ip[$line]")
      assert(dut.readIe(line) == word(expected.ie, line), s"ie[$line]")
      assert(dut.iepCache(line).toBoolean == (word(expected.ip & expected.ie, line) != 0), s"iepCache[$line]")
    }

    assert(dut.arbiter.locked.toBoolean == expected.locked.isDefined)
    for (i <- dut.io.port.indices) {
      val port = dut.io.port(i)
      assert(port.cmd.valid.toBoolean == inputs(i).isDefined, s"port $i valid")
      expected.locked.foreach { owner =>
        assert(dut.arbiter.maskLocked(i).toBoolean == (i == owner))
        if (i == owner) assert(port.cmd.valid.toBoolean)
      }
      assert(port.cmd.ready.toBoolean == expected.ready.contains(i), s"port $i ready")
      assert(port.rsp.valid.toBoolean == expected.response.exists(_.port == i), s"port $i response")
    }

    expected.active.foreach { req =>
      assert(dut.portOhReg.toInt == (1 << req.port))
      assert(dut.port.doIp.toBoolean == req.doIp)
      assert(dut.port.write.data.toBigInt == req.data)
      assert(dut.port.write.mask.toBigInt == req.mask)

      if (state == fsm.READ || state == fsm.WRITE) {
        val data = word(if (req.doIp) expected.ip else expected.ie, req.line)
        val other = word(if (req.doIp) expected.ie else expected.ip, req.line)
        assert(dut.port.address.toInt == req.line)
        assert(dut.port.read.data.toBigInt == data)
        assert(dut.port.read.maskedData.toBigInt == other)
        if (state == fsm.READ) assert(dut.io.port(req.port).rsp.data.toBigInt == data)
      } else {
        val line = expected.candidate / xlen
        assert(dut.port.address.toInt == line)
        if (state == fsm.UPDATE) {
          assert(dut.port.read.ipData.toBigInt == word(expected.ip, line))
          assert(dut.port.read.ieData.toBigInt == word(expected.ie, line))
        }
      }
    }
  }

  private def run(dut: SimDut, reference: ReferenceModel): Unit = {
    import dut.p.{portNum, sourceNum, xlen}
    val cd = dut.clockDomain
    val ports = dut.io.port
    val lines = 0 until dut.lineNum
    val fullMask = (BigInt(1) << xlen) - 1
    cd.forkStimulus(10)
    SimTimeout(200000)

    val inputs = Array.fill[Option[Request]](portNum)(None)
    var pending = 0
    var cycle = 0

    // Sample before StreamDriver replaces accepted requests for the next cycle.
    cd.onSamplings {
      val expected = reference.step(inputs)
      withClue(s"cycle $cycle, inputs ${inputs.mkString(", ")}: ") {
        compare(dut, inputs, expected)
      }
      expected.ready.foreach(i => inputs(i) = None)
      if (expected.response.isDefined) pending -= 1
      cycle += 1
    }

    val (drivers, queues) = ports.map { port =>
      new SimStreamAssert(port.cmd, cd)
      StreamDriver.queue(port.cmd, cd)
    }.unzip
    drivers.foreach(_.setFactor(1.0f))

    def send(port: Int, op: ImsicOp.E, doIp: Boolean, line: Int, data: BigInt = 0, mask: BigInt = fullMask): Unit = {
      val req = Request(port, op, doIp, line, if (op == WRITE) data & mask else data, mask)
      pending += 1
      queues(port).enqueue { cmd =>
        inputs(port) = Some(req)
        cmd.op #= req.op
        cmd.doIp #= req.doIp
        cmd.address #= req.line
        cmd.data #= req.data
        cmd.mask #= req.mask
      }
    }

    def drain(): Unit = {
      cd.waitSamplingWhere(pending == 0)
      cd.waitSampling()
    }

    def readAll(): Unit = {
      for (line <- lines) {
        send(0, READ, doIp = true, line = line)
        send(1, READ, doIp = false, line = line)
      }
      drain()
    }

    readAll()

    // Port 1 must keep its grant when port 0 returns during the write.
    val high = BigInt(1) << (xlen - 1)
    send(0, WRITE, doIp = true, line = lines.last, data = high)
    send(1, WRITE, doIp = false, line = lines.last, data = high)
    cd.waitSamplingWhere(ports(0).cmd.ready.toBoolean)
    assert(ports(1).cmd.valid.toBoolean)
    cd.waitSampling()
    send(0, READ, doIp = false, line = lines.last)
    cd.waitSamplingWhere(ports(1).cmd.ready.toBoolean)
    assert(ports(0).cmd.valid.toBoolean)
    drain()
    assert(dut.io.identity.toInt == sourceNum - 1)

    // Bit zero is reserved. A zero mask must preserve the previous write.
    send(0, WRITE, doIp = true, line = 0, data = 3, mask = 3)
    send(0, WRITE, doIp = true, line = 0, mask = 0)
    send(0, WRITE, doIp = false, line = 0, data = 3, mask = 3)
    drain()
    readAll()
    assert(dut.io.identity.toInt == 1)
    send(1, WRITE, doIp = true, line = 0, mask = 2)
    drain()
    assert(dut.io.identity.toInt == sourceNum - 1)

    drivers.foreach(_.setFactor(0.35f))
    for (_ <- 0 until (2000 * durationFactor).toInt) {
      send(
        port = simRandom.nextInt(portNum),
        op = if (simRandom.nextBoolean()) WRITE else READ,
        doIp = simRandom.nextBoolean(),
        line = simRandom.nextInt(dut.lineNum),
        data = BigInt(xlen, simRandom),
        mask = BigInt(xlen, simRandom)
      )
    }
    drain()

    for (line <- lines) {
      send(0, WRITE, doIp = true, line = line)
      send(0, WRITE, doIp = false, line = line)
    }
    drain()
    assert(dut.io.identity.toInt == 0)
    readAll()
  }
}
