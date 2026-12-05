package spinal.lib.cpu.riscv.debug

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._

case class DebugModuleCpuConfig(xlen : Int,
                                flen : Int,
                                withFpuRegAccess : Boolean)

case class DebugModuleParameter(var version : Int,
                                var harts : Int,
                                var progBufSize : Int,
                                var datacount : Int,
                                var hartsConfig : Seq[DebugModuleCpuConfig],
                                var withSysBus: Boolean = false)

object DebugModuleParameter {
  /** `dmstatus.version` for Debug Spec 1.0. Independent of `dtmcs.version`.
    * Debug Spec 0.13 (value 2) is not implemented.
    */
  val specVersion1_0 = 3
}


object DebugDmToHartOp extends SpinalEnum{
  val DATA, EXECUTE, REG_WRITE, REG_READ = newElement()
}

case class DebugDmToHart() extends Bundle{
  val op = DebugDmToHartOp()
  val address = UInt(5 bits)
  val data = Bits(32 bits)
  val size  = UInt(3 bits)
}

case class DebugHartToDm() extends Bundle{
  val address = UInt(4 bits)
  val data = Bits(32 bits)
}

case class DebugHartBus() extends Bundle with IMasterSlave {
  val halted, running, unavailable = Bool()
  val exception, commit, ebreak, redo, regSuccess = Bool()  //Can only be set when the CPU is in debug mode
  val ackReset, haveReset = Bool()
  val resume = FlowCmdRsp()
  val haltReq = Bool()

  val dmToHart = Flow(DebugDmToHart())
  val hartToDm = Flow(DebugHartToDm())

  override def asMaster() = {
    in(halted, running, unavailable, haveReset, exception, commit, ebreak, redo, regSuccess)
    master(resume)
    master(dmToHart)
    slave(hartToDm)
    out(haltReq, ackReset)
  }
}

object DebugModuleCmdErr extends SpinalEnum {
  val NONE, BUSY, NOT_SUPPORTED, EXCEPTION, HALT_RESUME, BUS, OTHER = newElement()
  // Debug Spec 1.0 abstractcs.cmderr: 6 is reserved, 7 is "other".
  // binarySequential would number OTHER as 6.
  defaultEncoding = SpinalEnumEncoding("cmderr")(
    NONE -> 0,
    BUSY -> 1,
    NOT_SUPPORTED -> 2,
    EXCEPTION -> 3,
    HALT_RESUME -> 4,
    BUS -> 5,
    OTHER -> 7
  )
}

case class DebugSysBusCmd() extends Bundle{
  val wr = Bool()
  val address = UInt(32 bits)
  val data = Bits(32 bit)
  val size = UInt(2 bit)
}

case class DebugSysBusRsp() extends Bundle{
  val error = Bool()
  val data = Bits(32 bit)
}

case class DebugSysBus() extends Bundle with IMasterSlave{
  val cmd = Stream(DebugSysBusCmd())
  val rsp = Flow(DebugSysBusRsp())

  override def asMaster(): Unit = {
    master(cmd)
    slave(rsp)
  }
}

object DebugModule{
  val CSR_DATA = 0x7B4
  // Component's constructor registers a toplevel, so reject 0.13 before `new`.
  def apply(p : DebugModuleParameter): DebugModule = {
    require(p.version == DebugModuleParameter.specVersion1_0,
      s"DebugModule implements Debug Spec 1.0 only; dmstatus.version must be ${DebugModuleParameter.specVersion1_0} (got ${p.version})")
    new DebugModule(p)
  }
  def csrr(dataId : Int, regId : UInt) = B(0x00002073 | (CSR_DATA + dataId << 20), 32 bits) | (regId.asBits << 7).resized
  def csrw(dataId : Int, regId : UInt) = B(0x00001073 | (CSR_DATA + dataId << 20), 32 bits) | (regId.asBits << 15).resized
  def ebreak() = B(0x00100073, 32 bits)
}

case class DebugModule(p : DebugModuleParameter) extends Component{
  import DebugModule._
  val io = new Bundle {
    val ctrl = slave(DebugBus(7))
    val ndmreset = out Bool()
    val harts = Vec.fill(p.harts)(master(DebugHartBus()))
    val sysBus = p.withSysBus generate master(DebugSysBus())
  }

  val factory = new DebugBusSlaveFactory(io.ctrl)

  val dmactive = factory.createReadAndWrite(Bool(), 0x10, 0) init(False)
  val dmCd = ClockDomain(ClockDomain.current.clock, reset = dmactive, config = ClockDomain.current.config.copy(resetKind = ASYNC, resetActiveLevel = LOW))

  val logic = dmCd on new Area{
    val dmcontrol = new Area {
      val ndmreset = factory.createReadAndWrite(Bool(), 0x10, 1) init(False)
      val clrresethaltreq = null //TODO ?
      val setresethaltreq = null //TODO ?
      val hartreset = null

      val hartSelLoNew = factory.nonStopWrite(UInt(10 bits), 16)
      val hartSelHiNew = factory.nonStopWrite(UInt(10 bits), 6)
      val hartSelNew = hartSelHiNew @@ hartSelLoNew
      val hartSelLo = factory.createReadAndWrite(UInt(10 bits), 0x10, 16) init(0)
      val hartSelHi = factory.createReadAndWrite(UInt(10 bits), 0x10, 6) init(0)
      val hartSel = hartSelHi @@ hartSelLo
      val hartSelExists = hartSel < p.harts
      val haltSet = factory.setOnSet(False, 0x10, 31)
      val haltClear = factory.setOnClear(False, 0x10, 31)
      val resumeReq = factory.setOnSet(False, 0x10, 30) clearWhen(haltSet)
      val ackhavereset = factory.setOnSet(False, 0x10, 28)

      val hartSelAarsizeLimit = p.hartsConfig.map(v => U(log2Up(v.xlen/8))).read(hartSel.resized)
      val hartSelHasFpu = p.hartsConfig.map(v => (if(v.flen != 0) True else False)).read(hartSel.resized)
      val hartSelFpuRegAccess = p.hartsConfig.map(v => (if(v.withFpuRegAccess) True else False)).read(hartSel.resized)
      val hartSelAarsizeLimitF = p.hartsConfig.map(v => U(log2Up(if(v.withFpuRegAccess) v.flen/8 else 0))).read(hartSel.resized)

      val harts = for((bus, hartId) <- io.harts.zipWithIndex) yield new Area{
        val haltReq = RegInit(False)
        bus.haltReq := haltReq
        bus.resume.setIdle()
        when(hartSelNew === hartId){
          haltReq := (haltReq || haltSet) && !haltClear
          bus.resume.cmd.valid := resumeReq
        }
      }

      io.ndmreset := ndmreset
    }


    val toHarts = Flow(DebugDmToHart()).setIdle()
    val fromHarts = Flow(DebugHartToDm())
    fromHarts.valid := io.harts.map(_.hartToDm.valid).orR
    fromHarts.payload := MuxOH.or(io.harts.map(_.hartToDm.valid), io.harts.map(_.hartToDm.payload), bypassIfSingle = true)
    val harts = for(hartId <- 0 until p.harts) yield new Area{
      val sel = dmcontrol.hartSel === hartId
      val bus = io.harts(hartId)
      val resumeReady = !bus.resume.isPending(1) && RegInit(False).setWhen(bus.resume.cmd.valid)
      def halted = bus.halted
      def running = bus.running
      def unavailable = bus.unavailable
      def haveReset = bus.haveReset
      bus.dmToHart << toHarts.throwWhen(toHarts.op =/= DebugDmToHartOp.DATA && !sel)
      // Like haltreq/resumereq, ackhavereset applies to the hartsel value written in the same access.
      bus.ackReset := RegNext(dmcontrol.hartSelNew === hartId && dmcontrol.ackhavereset)
    }

    val selected = new Area{
      val hart = Reg(UInt(log2Up(p.harts) bits))
      val running = io.harts.map(_.running).read(hart)
      val halted = io.harts.map(_.halted).read(hart)
      val commit = io.harts.map(_.commit).read(hart)
      val regSuccess = io.harts.map(_.regSuccess).read(hart)
      val exception = io.harts.map(_.exception).read(hart)
      val ebreak = io.harts.map(_.ebreak).read(hart)
      val redo = io.harts.map(_.redo).read(hart)
    }

    val haltsum = new Area{
      assert(p.harts <= 32)
      val value = U(0, 32 bits)
      for(g <- 0 until (p.harts+31)/32){
        when(dmcontrol.hartSel >> 5 === g){
          for(hid <- g*32 to (g*32+31 min p.harts-1)){
            value(hid%32) := harts(hid).halted
          }
        }
      }
      factory.read(value, 0x40)
    }

    val dmstatus = new Area{
      val version = factory.read(U(p.version, 4 bits), 0x11, 0)
      val authenticated = factory.read(True, 0x11, 7)

      val anyHalted  = factory.read(harts.map(h =>  h.sel && h.halted     ).orR , 0x11, 8)
      // Without hasel exactly one hart is selected, so the all* flags must be 0 when it doesn't exist:
      // a nonexistent hart is in the nonexistent state only, not also halted/running/unavailable.
      def allOf(f : Bool) = dmcontrol.hartSelExists && f
      val allHalted  = factory.read(allOf(harts.map(h => !h.sel || h.halted     ).andR), 0x11, 9)
      val anyRunning = factory.read(harts.map(h =>  h.sel && h.running    ).orR , 0x11, 10)
      val allRunning = factory.read(allOf(harts.map(h => !h.sel || h.running    ).andR), 0x11, 11)
      val anyUnavail = factory.read(harts.map(h =>  h.sel && h.unavailable).orR , 0x11, 12)
      val allUnavail = factory.read(allOf(harts.map(h => !h.sel || h.unavailable).andR), 0x11, 13)
      val anyNonExistent = factory.read(dmcontrol.hartSel >= p.harts, 0x11, 14)
      val allNonExistent = factory.read(anyNonExistent, 0x11, 15)
      val anyResumeAck = factory.read(harts.map(h =>  h.sel && h.resumeReady).orR, 0x11, 16)
      val allResumeAck = factory.read(allOf(harts.map(h => !h.sel || h.resumeReady).andR), 0x11, 17)
      val anyHaveReset = factory.read(harts.map(h =>  h.sel && h.haveReset).orR, 0x11, 18)
      val allHaveReset = factory.read(allOf(harts.map(h => !h.sel || h.haveReset).andR), 0x11, 19)

//      val hasresethaltreq = factory.read(True, 0x11, 5)
      val impebreak = factory.read(True, 0x11, 22)
    }


    val hartInfo = new Area{
      val dataaddr   = factory.read(U(0, 4 bits), 0x12, 0)
      val datasize   = factory.read(U(0, 4 bits), 0x12, 12)
      val dataaccess = factory.read(False, 0x12, 16)
      val nscratch   = factory.read(U(0, 4 bits), 0x12, 20)
    }

    val sb = p.withSysBus generate new Area{
      val sbcs = new Area{
        val sbversion = factory.read(U(1, 3 bits), 0x38, 29)

        val sbaccess = factory.createReadAndWrite(UInt(3 bits), 0x38, 17) init(2)

        val sbbusyerror = factory.createReadAndClearOnSet(Bool(), 0x38, 22) init(False)
        val sbbusy = factory.read(Bool(), 0x38, 21)
        val sbreadonaddr = factory.createReadAndWrite(Bool(), 0x38, 20) init(False)
        val sbautoincrement = factory.createReadAndWrite(Bool(), 0x38, 16) init(False)
        val sbreadondata = factory.createReadAndWrite(Bool(), 0x38, 15) init(False)
        val sberror = factory.createReadAndClearOnSet(UInt(3 bits), 0x38, 12) init(0)
        val sbasize = factory.read(U(32, 7 bits), 0x38, 5)

        // 128 and 64 bit not supported yet
        val sbaccess128 = factory.read(False, 0x38, 4)
        val sbaccess64 = factory.read(False, 0x38, 3)
        // 32 bit access IS supported
        val sbaccess32 = factory.read(True, 0x38, 2)
        // 16 and 8 bit not supported yet
        val sbaccess16 = factory.read(False, 0x38, 1)
        val sbaccess8 = factory.read(False, 0x38, 0)
      }
  
      val sbaddress0 = factory.createReadOnly(UInt(32 bits), 0x39) init(0)
      val sbdata0 = factory.createReadOnly(Bits(32 bits), 0x3c) init(0)

      val sysBusX = new Area {
        val sysBusCmdValid = RegInit(False)
        val sysBusWrite = RegInit(False)
        val sysBusBusy = RegInit(False)
        val sysBusReady = !sbcs.sbbusy && !sbcs.sbbusyerror && (sbcs.sberror === 0)

        sbcs.sbbusy := sysBusBusy

        io.sysBus.cmd.valid := sysBusCmdValid
        io.sysBus.cmd.payload.wr := sysBusWrite
        io.sysBus.cmd.payload.address := sbaddress0
        io.sysBus.cmd.payload.data := sbdata0
        io.sysBus.cmd.payload.size := 3 //If you add capabilities here, please, update the debug module fiber makeSysbusTilelink

        when(sysBusBusy && io.sysBus.cmd.fire) {
          sysBusCmdValid := False
        }

        // bus response, it completes writes as well as reads
        when(sysBusBusy && io.sysBus.rsp.fire) {
          when(io.sysBus.rsp.error) {
            sbcs.sberror := 7
          } otherwise {
            when(!sysBusWrite) {
              sbdata0 := io.sysBus.rsp.data
            }
            when(sbcs.sbautoincrement) {
              sbaddress0 := sbaddress0 + 4
            }
          }
          sysBusBusy := False
        }

        // sbaddress0 write
        factory.onWrite(0x39) {
          when(sbcs.sbbusy) {
            sbcs.sbbusyerror := True
          } otherwise {
            sbaddress0 := io.ctrl.cmd.payload.data.asUInt
            when(sysBusReady && sbcs.sbreadonaddr) {
              when(sbcs.sbaccess =/= 2) {
                // 32 bit accesses only
                sbcs.sberror := 4
              } elsewhen(io.ctrl.cmd.payload.data(1 downto 0) =/= 0) {
                sbcs.sberror := 3
              } otherwise {
                sysBusBusy := True
                sysBusWrite := False
                sysBusCmdValid := True
              }
            }
          }
        }

        // sbdata0 write
        factory.onWrite(0x3c) {
          when(sbcs.sbbusy) {
            sbcs.sbbusyerror := True
          } elsewhen(sysBusReady) {
            when(sbcs.sbaccess =/= 2) {
              // 32 bit accesses only
              sbcs.sberror := 4
            } elsewhen(sbaddress0(1 downto 0) =/= 0) {
              sbcs.sberror := 3
            } otherwise {
              sbdata0 := io.ctrl.cmd.payload.data
              sysBusBusy := True
              sysBusWrite := True
              sysBusCmdValid := True
            }
          }
        }

        // sbdata0 read
        factory.onRead(0x3c) {
          when(sbcs.sbbusy) {
            sbcs.sbbusyerror := True
          } elsewhen(sysBusReady && sbcs.sbreadondata) {
            when(sbcs.sbaccess =/= 2) {
              // 32 bit accesses only
              sbcs.sberror := 4
            } elsewhen(sbaddress0(1 downto 0) =/= 0) {
              sbcs.sberror := 3
            } otherwise {
              sysBusBusy := True
              sysBusWrite := False
              sysBusCmdValid := True
            }
          }
        }
      }
    }

    val abstractcs = new Area{
      val dataCount = factory.read(U(p.datacount, 4 bits), 0x16, 0)
      val cmdErr = factory.createReadOnly(DebugModuleCmdErr(), 0x16, 8) init(DebugModuleCmdErr.NONE)
      val busy = factory.createReadOnly(Bool(), 0x16, 12) init(False)
      val progBufSize = factory.read(U(p.progBufSize, 5 bits), 0x16, 24)

      val noError = cmdErr === DebugModuleCmdErr.NONE
      // Only an idle abstractcs write may clear the sticky error.
      factory.onWrite(0x16) {
        when(!busy) {
          cmdErr.assignFromBits(cmdErr.asBits & ~io.ctrl.cmd.data(10 downto 8))
        }
      }
      val error = DebugModuleCmdErr()
      error := DebugModuleCmdErr.NONE
    }

    val progbufX = new Area{
      val trigged = io.ctrl.cmd.valid && io.ctrl.cmd.address >= 0x20 && io.ctrl.cmd.address < 0x20 + p.progBufSize
      val mem = Mem.fill(p.progBufSize)(Bits(32 bits))
      when(trigged){
        factory.cmdToRsp.error := False
        // Reads are supported as zero, but still count as accesses for busy/autoexec.
        factory.cmdToRsp.data := 0
        when(io.ctrl.cmd.write && !abstractcs.busy) {
          mem.write(io.ctrl.cmd.address.resized, io.ctrl.cmd.data)
        }
      }
    }

    val dataX = new Area{
      val readMem = Mem.fill(p.datacount)(Bits(32 bits))

      val trigged = False
      // A debugger write accepted by the DM, i.e. while no abstract command is running.
      val hostWrite = False
      val cmdAddress = (io.ctrl.cmd.address - 4).resize(log2Up(p.datacount) bits)

      // The debugger reads readMem, so its own writes have to land there as well as in the hart.
      // The hart has priority: it only writes while a command is busy, when hostWrite is blocked.
      readMem.write(
        address = fromHarts.valid ? fromHarts.address.resize(log2Up(p.datacount) bits) | cmdAddress,
        data = fromHarts.valid ? fromHarts.data | io.ctrl.cmd.data,
        enable = fromHarts.valid || hostWrite
      )

      when(io.ctrl.cmd.valid && io.ctrl.cmd.address >= 0x04 &&  io.ctrl.cmd.address < 0x04 + p.datacount){
        trigged := True
        hostWrite := io.ctrl.cmd.write && !abstractcs.busy

        toHarts.valid   setWhen(hostWrite)
        toHarts.op      := DebugDmToHartOp.DATA
        toHarts.address := cmdAddress.resized
        toHarts.data    := io.ctrl.cmd.data

        factory.cmdToRsp.error := False
        factory.cmdToRsp.data := readMem.readAsync(cmdAddress.resized)
      }
    }

    val abstractAuto = new Area{
      val autoexecdata = factory.createReadOnly(Bits(p.datacount bits), 0x18, 0) init(0)
      val autoexecProgbuf = factory.createReadOnly(Bits(p.progBufSize bits), 0x18, 16) init(0)

      factory.onWrite(0x18) {
        when(!abstractcs.busy) {
          autoexecdata := io.ctrl.cmd.data(0, p.datacount bits)
          autoexecProgbuf := io.ctrl.cmd.data(16, p.progBufSize bits)
        }
      }

      val trigger = progbufX.trigged && autoexecProgbuf(io.ctrl.cmd.address.resized) || dataX.trigged && autoexecdata(dataX.cmdAddress.resized)
    }

    val command = new StateMachine{
      val withFpuAccess = p.hartsConfig.exists(_.withFpuRegAccess)
      val IDLE, DECODE, READ_INT_REG, WRITE_INT_REG, WAIT_DONE, POST_EXEC, POST_EXEC_WAIT = new State()
      val READ_FPU_REG, WRITE_FPU_REG = withFpuAccess generate new State()

      setEntry(IDLE)
      val executionCounter = Reg(UInt(log2Up(p.progBufSize) bits))
      val commandRequest = factory.isWriting(0x17)
      val data = Reg(Bits(32 bits))
      factory.onWrite(0x17) {
        when(!abstractcs.busy && abstractcs.noError) {
          data := io.ctrl.cmd.data
        }
      }
      val access = new Area{
        case class Args() extends Bundle{
          val regno = UInt(16 bits)
          val write = Bool()
          val transfer = Bool()
          val postExec = Bool()
          val aarpostincrement = Bool()
          val aarsize = UInt(3 bits)
        }
        val args = data.as(Args())
        val transferInteger = args.regno(15 downto 5) === 0x80 // 0x1000..0x101f
        val transferFloat = args.regno(15 downto 5) === 0x81 // 0x1020..0x103f
        // A missing FPR is an exception, not an unsupported abstract-access path.
        // FLEN describes register existence; withFpuRegAccess describes DM support.
        val missingRegister = args.transfer && transferFloat && !dmcontrol.hartSelHasFpu
        val unsupportedOptions = data(23) || args.aarpostincrement ||
          args.transfer && (args.aarsize < 2 || args.aarsize > 4)
        // With transfer=0 neither regno nor aarsize participates in the command.
        // CSR/custom abstract access remains optional and unsupported here.
        val notSupported = unsupportedOptions || args.transfer && (
          (!transferInteger && !transferFloat) ||
          (transferFloat && !dmcontrol.hartSelFpuRegAccess) ||
          args.aarsize > (transferFloat ? dmcontrol.hartSelAarsizeLimitF | dmcontrol.hartSelAarsizeLimit))
      }

      val request = commandRequest || abstractAuto.trigger
      when(io.harts.map(e => e.exception).orR){
        abstractcs.error := DebugModuleCmdErr.EXCEPTION
      }

      IDLE.onEntry(
        abstractcs.busy := False
      )
      IDLE.whenIsActive{
        executionCounter := 0
        when(request && abstractcs.noError) {
          // hartSel.resized aliases a nonexistent hart onto an existing one, while toHarts is only
          // delivered to the hart matching the full hartSel, so the command would never complete.
          when(!dmcontrol.hartSelExists || !io.harts.map(_.halted).read(dmcontrol.hartSel.resized)){
            abstractcs.error := DebugModuleCmdErr.HALT_RESUME
          } otherwise {
            selected.hart := dmcontrol.hartSel.resized
            abstractcs.busy := True
            goto(DECODE)
          }
        }
      }
      DECODE.whenIsActive{
        goto(IDLE)
        switch(data(31 downto 24)) {
          is(0) { //access register
            when(access.missingRegister && !access.unsupportedOptions) {
              abstractcs.error := DebugModuleCmdErr.EXCEPTION
            } elsewhen(access.notSupported) {
              abstractcs.error := DebugModuleCmdErr.NOT_SUPPORTED
            } otherwise {
              when(access.args.postExec){
                goto(POST_EXEC)
              }
              when(access.args.transfer) {
                when(!access.args.regno(5)) {
                  when(access.args.write) {
                    goto(WRITE_INT_REG)
                  } otherwise {
                    goto(READ_INT_REG)
                  }
                } otherwise {
                  if(withFpuAccess) {
                    when(access.args.write) {
                      goto(WRITE_FPU_REG)
                    } otherwise {
                      goto(READ_FPU_REG)
                    }
                  }
                }
              }
            }
          }
          default{
            abstractcs.error := DebugModuleCmdErr.NOT_SUPPORTED
          }
        }
      }

      def writeInstruction(states : (State, State))(instruction : Bits): Unit ={
        states._1 whenIsActive {
          toHarts.valid := True
          toHarts.op := DebugDmToHartOp.EXECUTE
          toHarts.data := instruction
          goto(states._2)
        }
      }

      writeInstruction(WRITE_INT_REG     -> WAIT_DONE) (csrr(0, access.args.regno(4 downto 0)))
      writeInstruction(READ_INT_REG      -> WAIT_DONE) (csrw(0, access.args.regno(4 downto 0)))

      toHarts.size := access.args.aarsize.resized
      if(withFpuAccess) {
        WRITE_FPU_REG.whenIsActive {
          toHarts.valid := True
          toHarts.op := DebugDmToHartOp.REG_WRITE
          toHarts.address := access.args.regno.resized
          goto(WAIT_DONE)
        }

        READ_FPU_REG.whenIsActive {
          toHarts.valid := True
          toHarts.op := DebugDmToHartOp.REG_READ
          toHarts.address := access.args.regno.resized
          goto(WAIT_DONE)
        }
      }

      WAIT_DONE.whenIsActive{
        when(selected.commit || selected.regSuccess){
          goto(IDLE)
          when(access.args.postExec){
            goto (POST_EXEC)
          }
        }
      }

      POST_EXEC.whenIsActive{
        toHarts.valid := True
        toHarts.op := DebugDmToHartOp.EXECUTE
        toHarts.data := progbufX.mem.readAsync(executionCounter)
        goto(POST_EXEC_WAIT)
      }

      POST_EXEC_WAIT.whenIsActive{
        when(selected.ebreak || selected.exception || selected.commit) {
          executionCounter := executionCounter + 1
          goto(IDLE)
        }
        when(selected.redo || selected.commit && executionCounter =/= p.progBufSize - 1){
          goto(POST_EXEC)
        }
      }
    }
    // A busy access wins over an error from the command on the same cycle, and
    // remains sticky while that command runs to completion. cmderr is only valid
    // to the debugger once busy is low (Debug Specification 1.0, abstractcs).
    val busyAccess = abstractcs.busy && (
      factory.isWriting(0x17) || factory.isWriting(0x16) || factory.isWriting(0x18) ||
      progbufX.trigged || dataX.trigged)
    when(abstractcs.noError) {
      when(busyAccess) {
        abstractcs.cmdErr := DebugModuleCmdErr.BUSY
      } elsewhen(abstractcs.error =/= DebugModuleCmdErr.NONE) {
        abstractcs.cmdErr := abstractcs.error
      }
    }
  }
}
