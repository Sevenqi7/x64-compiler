package cigrid.backend

import scala.collection.mutable.ListBuffer
import scala.collection.mutable.Map

import cigrid.ir._
import cigrid.ast._
import cigrid.utils.deref_escape

import X64AsmOp._
import X64AsmOperand._
import X64Predicate._
import X64GeneralRegs._
import cigrid.CigridMain
import cigrid.backend.Liveness.ASM_LEVEL
import scala.compiletime.ops.int

class CodeGenertor {

    val ir_asm_map = Map[Instruction, ListBuffer[X64AsmInst]]()

    val allocator: RegisterAllocator = new VirtualAllocator

    def find_operand(codes: ListBuffer[X64AsmInst], value: Value, types: String = "RMI"): Option[X64AsmOperand] = {
        // search in registers
        if (types.contains('R')) {
            if (!value.isInstanceOf[Constant[?]]) {
                val reg = allocator.reg_alloc_table.get(value)
                if (reg.isDefined) return Some(Reg(reg.get))
            }
        }
        // search in stack
        if (types.contains('M')) {
            val stackpos = allocator.locate_value(value)
            if (stackpos != -1) return Some(RegAddr(RSP, stackpos))
        }
        value match {
            case v:       Constant[_]                                          =>
                val imm = v.valtype match {
                    case IRTypeEnum.I8  => v.intval.asInstanceOf[Char].toInt
                    case IRTypeEnum.I32 => v.intval.asInstanceOf[Int]
                    case _              => assert(false)
                }
                if (types.contains('I')) {
                    return Some(Imm(imm))
                }
                if (types.contains('R')) {
                    val tmpreg = allocator.alloc_reg(value)
                    codes.append(new X64AsmInst(MOV, List(Reg(tmpreg), Imm(imm))))
                    return Some(Reg(tmpreg))
                }
            case globptr: GlobalVar if (globptr.subtype == IRTypeEnum.Pointer) =>
                if (types.contains("M")) {
                    return Some(Label(globptr.name))
                }
            case globvar: GlobalVar                                            =>
                if (types.contains("M")) {
                    return Some(LabelAddr(globvar.name, globvar.init_val.valtype.size))
                }
            case _ =>
        }
        assert(false, value)
        None
    }

    def gen_add_inst(addinst: AddInst): ListBuffer[X64AsmInst] = {
        val codes = ListBuffer[X64AsmInst]()
        val op1   = find_operand(codes, addinst.lhs)
        val op2   = find_operand(codes, addinst.rhs)
        assert(op1.isDefined && op2.isDefined)
        val dest  = allocator.alloc_reg(addinst)
        codes.append(new X64AsmInst(MOV, List(Reg(dest), op1.get), addinst.toIrString()))
        codes.append(new X64AsmInst(ADD, List(Reg(dest), op2.get)))
    }

    def gen_sub_inst(subinst: SubInst): ListBuffer[X64AsmInst] = {
        val codes = ListBuffer[X64AsmInst]()
        val op1   = find_operand(codes, subinst.lhs)
        val op2   = find_operand(codes, subinst.rhs)
        assert(op1.isDefined && op2.isDefined)
        val dest  = allocator.alloc_reg(subinst)
        codes.append(new X64AsmInst(MOV, List(Reg(dest), op1.get), subinst.toIrString()))
        codes.append(new X64AsmInst(SUB, List(Reg(dest), op2.get)))
    }

    def gen_and_inst(andinst: AndInst): ListBuffer[X64AsmInst] = {
        val codes = ListBuffer[X64AsmInst]()
        val op1   = find_operand(codes, andinst.lhs).get
        val op2   = find_operand(codes, andinst.rhs).get
        val dest  = allocator.alloc_reg(andinst)
        codes.append(new X64AsmInst(MOV, List(Reg(dest), op1), andinst.toString()))
        codes.append(new X64AsmInst(AND, List(Reg(dest), op2), andinst.toString()))
    }

    def gen_or_inst(orinst: OrInst): ListBuffer[X64AsmInst] = {
        val codes = ListBuffer[X64AsmInst]()
        val op1   = find_operand(codes, orinst.lhs).get
        val op2   = find_operand(codes, orinst.rhs).get
        val dest  = allocator.alloc_reg(orinst)
        codes.append(new X64AsmInst(MOV, List(Reg(dest), op1), orinst.toString()))
        codes.append(new X64AsmInst(OR, List(Reg(dest), op2), orinst.toString()))
    }

    def gen_ashr_inst(ashrinst: AShrInst): ListBuffer[X64AsmInst] = {
        val codes = ListBuffer[X64AsmInst]()
        val op1   = find_operand(codes, ashrinst.lhs).get
        val op2   = find_operand(codes, ashrinst.rhs).get
        val dest  = allocator.alloc_reg(ashrinst)
        codes.appendAll(allocator.release_reg(RCX))
        codes.append(new X64AsmInst(MOV, List(Reg(RCX), op2)))
        codes.append(new X64AsmInst(MOV, List(Reg(dest), op1), ashrinst.toString()))
        codes.append(new X64AsmInst(SAR, List(Reg(dest), Reg(RCX.to8bits())), ashrinst.toString()))
    }

    def gen_shl_inst(shlinst: ShlInst): ListBuffer[X64AsmInst] = {
        val codes = ListBuffer[X64AsmInst]()
        val op1   = find_operand(codes, shlinst.lhs).get
        val op2   = find_operand(codes, shlinst.rhs).get
        val dest  = allocator.alloc_reg(shlinst)
        codes.appendAll(allocator.release_reg(RCX))
        codes.append(new X64AsmInst(MOV, List(Reg(RCX), op2)))
        codes.append(new X64AsmInst(MOV, List(Reg(dest), op1), shlinst.toString()))
        codes.append(new X64AsmInst(SHL, List(Reg(dest), Reg(RCX.to8bits())), shlinst.toString()))
    }

    def gen_xor_inst(xorinst: XorInst): ListBuffer[X64AsmInst] = {
        val codes = ListBuffer[X64AsmInst]()
        val op1   = find_operand(codes, xorinst.lhs).get
        val op2   = find_operand(codes, xorinst.rhs).get
        val dest  = allocator.alloc_reg(xorinst)
        codes.append(new X64AsmInst(MOV, List(Reg(dest), op1), xorinst.toString()))
        codes.append(new X64AsmInst(XOR, List(Reg(dest), op2), xorinst.toString()))
    }

    def gen_mul_inst(mulinst: MulInst): ListBuffer[X64AsmInst] = {
        val codes = ListBuffer[X64AsmInst]()
        var tmpreg: X64Register = null
        codes ++= allocator.release_reg(RAX)
        codes ++= allocator.release_reg(RDX)
        val multiplicand = find_operand(codes, mulinst.lhs).get
        val multiplier   = find_operand(codes, mulinst.rhs, "RM").get
        codes.append(new X64AsmInst(MOV, List(Reg(RAX), multiplicand), mulinst.toIrString()))
        codes.append(new X64AsmInst(IMUL, List(multiplier)))
        val dest         = allocator.alloc_reg(mulinst)
        codes.append(new X64AsmInst(MOV, List(Reg(dest), Reg(RAX))))
        if (tmpreg != null) codes.appendAll(allocator.release_reg(tmpreg))
        codes
    }

    def gen_sdiv_inst(sdivinst: SDivInst): ListBuffer[X64AsmInst] = {
        val codes    = ListBuffer[X64AsmInst]()
        codes ++= allocator.release_reg(X64GeneralRegs.RAX)
        codes ++= allocator.release_reg(X64GeneralRegs.RDX)
        codes.append(new X64AsmInst(MOV, List(Reg(RDX), Imm(0)), sdivinst.toIrString()))
        val dividend = find_operand(codes, sdivinst.lhs).get
        val divider  = find_operand(codes, sdivinst.rhs, "RM").get
        codes.append(new X64AsmInst(MOV, List(Reg(RAX), dividend)))
        codes.append(new X64AsmInst(IDIV, List(divider)))
        val dest     = allocator.alloc_reg(sdivinst)
        codes.append(new X64AsmInst(MOV, List(Reg(dest), Reg(RAX))))
    }

    def gen_srem_inst(sreminst: SRemInst): ListBuffer[X64AsmInst] = {
        val codes    = ListBuffer[X64AsmInst]()
        codes ++= allocator.release_reg(X64GeneralRegs.RAX)
        codes ++= allocator.release_reg(X64GeneralRegs.RDX)
        codes.append(new X64AsmInst(MOV, List(Reg(RDX), Imm(0)), sreminst.toIrString()))
        val dividend = find_operand(codes, sreminst.lhs).get
        val divider  = find_operand(codes, sreminst.rhs, "RM").get
        codes.append(new X64AsmInst(MOV, List(Reg(RAX), dividend)))
        codes.append(new X64AsmInst(IDIV, List(divider)))
        val dest     = allocator.alloc_reg(sreminst)
        codes.append(new X64AsmInst(MOV, List(Reg(dest), Reg(RDX))))
    }

    def gen_ret_inst(retinst: RetInst): ListBuffer[X64AsmInst] = {
        val codes = ListBuffer[X64AsmInst]()
        if (retinst.retval != null) {
            val retval = find_operand(codes, retinst.retval)
            assert(retval.isDefined)
            codes.append(X64AsmInst(MOV, List(Reg(RAX), retval.get), retinst.toIrString()))
        }
        codes.append(X64AsmInst(RET, List()))
    }

    def gen_load_inst(loadinst: LoadInst): ListBuffer[X64AsmInst] = {
        val codes       = ListBuffer[X64AsmInst]()
        var addr        = find_operand(codes, loadinst.raddr).get
        val load_opsize = loadinst.valtype match {
            case IRTypeEnum.I1      => 1
            case IRTypeEnum.I8      => 1
            case IRTypeEnum.I32     => 4
            case IRTypeEnum.Pointer => 8
            case _                  => ???
        }
        addr match {
            case Reg(reg)                                    =>
                addr = RegAddr(reg, opsize = load_opsize)
            case RegAddr(base, offset, index, scale, opsize) =>
                addr = RegAddr(base, offset, index, scale, load_opsize)
            case Label(name)                                 =>
                addr = LabelAddr(name)
            case _                                           =>
        }
        val dest        = allocator.alloc_reg(loadinst)
        if (load_opsize != 8)
            codes.append(X64AsmInst(MOVSX, List(Reg(dest), addr), loadinst.toIrString()))
        else
            codes.append(X64AsmInst(MOV, List(Reg(dest), addr), loadinst.toIrString()))
    }

    def gen_store_inst(storeinst: StoreInst): ListBuffer[X64AsmInst] = {
        val codes  = ListBuffer[X64AsmInst]()
        assert(storeinst.waddr.valtype == IRTypeEnum.Pointer)
        var addr   = find_operand(codes, storeinst.waddr).get
        var src    = find_operand(codes, storeinst.wdata).get
        var opsize = storeinst.wdata.valtype.size
        opsize = if (opsize == 1) 8 else opsize
        addr match {
            case Reg(reg)                               =>
                addr = RegAddr(reg, opsize = opsize)
            case RegAddr(base, offset, index, scale, _) =>
                addr = RegAddr(base, offset, index, scale, opsize)
            case Label(name)                            =>
                addr = LabelAddr(name, opsize)
            case _                                      =>
        }
        src match {
            case Reg(reg) =>
                src = Reg(reg.toSubReg(opsize * 8))
            case _        =>
        }

        codes.append(X64AsmInst(MOV, List(addr, src), storeinst.toIrString()))
    }

    def gen_icmp_inst(icmpinst: ICmpInst): ListBuffer[X64AsmInst] = {
        val codes = ListBuffer[X64AsmInst]()
        var lop   = find_operand(codes, icmpinst.lhs).get
        val rop   = find_operand(codes, icmpinst.rhs).get
        val pred  = icmpinst.predicate
        val dest  = allocator.alloc_reg(icmpinst)
        if (lop.isImm && rop.isImm) {
            val lval = lop.asInstanceOf[Imm].intval
            val rval = rop.asInstanceOf[Imm].intval
            var result = 
            pred match {
                case Predicate.EQ => lval == rval
                case Predicate.NE => lval != rval
                case Predicate.SGE => lval >= rval
                case Predicate.SGT => lval > rval
                case Predicate.SLE => lval <= rval
                case Predicate.SLT => lval < rval 
            }
            codes.append(X64AsmInst(MOV, List(Reg(dest), if(result) Imm(1) else Imm(0))))
        }else{
            codes.append(X64AsmInst(CMP, List(lop, rop)))
            codes.append(X64AsmInst(MOV, List(Reg(dest), Imm(0))))
            codes.append(X64AsmInst(SET(pred), List(Reg(dest.to8bits()))))
        }
    }

    def gen_br_inst(brinst: BrInst): ListBuffer[X64AsmInst] = {
        val codes = ListBuffer[X64AsmInst]()
        if (brinst.cond == null) {
            codes.append(new X64AsmInst(JMP, List(Label(brinst.branch_if.name))))
            return codes
        }
        val cond  = find_operand(codes, brinst.cond, "R").get
        codes.append(new X64AsmInst(CMP, List(cond, Imm(0))))
        codes.append(new X64AsmInst(JC(NZ), List(Label(brinst.branch_if.name))))
        codes.append(new X64AsmInst(JMP, List(Label(brinst.branch_else.name))))
    }

    def gen_call_inst(callinst: CallInst): ListBuffer[X64AsmInst] = {
        val codes     = ListBuffer[X64AsmInst]()
        val param_num = callinst.params.length
        assert(param_num <= 6, "TODO: more than 6 arguments")
        gprarglist
            .take(param_num).zipWithIndex.map { case (reg, index) =>
                val ret = allocator.release_reg(reg)
                val arg = find_operand(codes, callinst.params(index)).get
                ret.append(
                    new X64AsmInst(MOV, List(Reg(reg), arg), s"Pass ${index}th arugment ${callinst.params(index)}")
                )
                ret
            }.foreach(codes.appendAll(_))
        if (callinst.callee.name == "printf")
            codes.append(new X64AsmInst(MOV, List(Reg(RAX), Imm(0))))
        codes.append(new X64AsmInst(CALL, List(Label(s"$$${callinst.callee.name}"))))
        if (callinst.valtype != TypeEnum.VoidType) {
            val dest = allocator.alloc_reg(callinst)
            codes.append(new X64AsmInst(MOV, List(Reg(dest), Reg(RAX))))
        }
        codes
    }

    def gen_getelemptr_inst(getelemptr_inst: GetElementPtrInst): ListBuffer[X64AsmInst] = {
        val codes       = ListBuffer[X64AsmInst]()
        val base        = find_operand(codes, getelemptr_inst.address).get
        val index       = find_operand(codes, getelemptr_inst.index).get
        val dest        = allocator.alloc_reg(getelemptr_inst)
        val byte_offset = getelemptr_inst.elementtype match {
            case IRTypeEnum.I8      => 0
            case IRTypeEnum.I32     => 2 // !NOTE: currently i32 is treated as 8-byte type
            case IRTypeEnum.Pointer => 3
            case _                  => ???
        }
        codes.append(new X64AsmInst(MOV, List(Reg(dest), index), getelemptr_inst.toIrString()))
        codes.append(new X64AsmInst(SHL, List(Reg(dest), Imm(byte_offset))))
        codes.append(new X64AsmInst(ADD, List(Reg(dest), base)))
    }

    val phi_reg_map:                    Map[PhiInst, X64Register] = Map()
    def gen_phi_inst(phiinst: PhiInst): ListBuffer[X64AsmInst]    = {
        phi_reg_map.update(phiinst, allocator.alloc_reg(phiinst))
        ListBuffer()
    }

    def gen_alloca_inst(allocainst: AllocaInst): ListBuffer[X64AsmInst] = {
        allocator.push_value(allocainst)
        ListBuffer()
    }

    def phi_eliminate(fn: Function): Unit = {
        for (bb <- fn.bb_list) {
            val phi_insts = bb.collect { case phi: PhiInst => phi }
            phi_insts.foreach(phi =>
                val codes    = ListBuffer[X64AsmInst]()
                phi.altern.foreach { case (incoming, pred) =>
                    if (pred.isEmpty) {
                        val nullinst = new NullInst
                        pred.append(nullinst)
                        ir_asm_map.update(nullinst, ListBuffer())
                    } 
                    val last_ir = pred.last
                    val codes = ir_asm_map(last_ir)
                    val src      = find_operand(codes, incoming)
                    val dest     = phi_reg_map(phi)
                    codes.prepend(new X64AsmInst(MOV, List(Reg(dest), src.get), phi.toIrString()))
                    // codes.clear()
                }
            )
        }
    }

    // def phi_eliminate(fn: Function): Unit = {
    //     for (bb <- fn.bb_list) {
    //         val phi_insts = bb.collect { case phi: PhiInst => phi }
    //         phi_insts.foreach(phi =>
    //             val nullinst = new NullInst
    //             val codes    = ListBuffer[X64AsmInst]()
    //             phi.altern.foreach { case (incoming, pred) =>
    //                 val src      = find_operand(codes, incoming)
    //                 val dest     = phi_reg_map(phi)
    //                 nullinst.add_use(incoming)
    //                 assert(codes.isEmpty)
    //                 codes.append(new X64AsmInst(MOV, List(Reg(dest), src.get), phi.toIrString()))
    //                 val copy = nullinst.copy()
    //                 if (pred.isEmpty) {
    //                     pred.append(copy)
    //                 } else {
    //                     pred.insert(pred.size - 1, copy)
    //                 }
    //                 ir_asm_map.addOne(copy -> codes.map(i => i))
    //                 codes.clear()
    //             }
    //         )
    //     }
    // }

    def generate_inst(inst: Instruction): ListBuffer[X64AsmInst] = {
        inst match {
            case addinst:     AddInst           => gen_add_inst(addinst)
            case subinst:     SubInst           => gen_sub_inst(subinst)
            case mulinst:     MulInst           => gen_mul_inst(mulinst)
            case sdivinst:    SDivInst          => gen_sdiv_inst(sdivinst)
            case sreminst:    SRemInst          => gen_srem_inst(sreminst)
            case allocainst:  AllocaInst        => gen_alloca_inst(allocainst)
            case retinst:     RetInst           => gen_ret_inst(retinst)
            case loadinst:    LoadInst          => gen_load_inst(loadinst)
            case storeinst:   StoreInst         => gen_store_inst(storeinst)
            case icmpinst:    ICmpInst          => gen_icmp_inst(icmpinst)
            case brinst:      BrInst            => gen_br_inst(brinst)
            case callinst:    CallInst          => gen_call_inst(callinst)
            case andinst:     AndInst           => gen_and_inst(andinst)
            case orinst:      OrInst            => gen_or_inst(orinst)
            case shlinst:     ShlInst           => gen_shl_inst(shlinst)
            case ashrinst:    AShrInst          => gen_ashr_inst(ashrinst)
            case xorinst:     XorInst           => gen_xor_inst(xorinst)
            case geteleminst: GetElementPtrInst => gen_getelemptr_inst(geteleminst)
            case phiinst:     PhiInst           => gen_phi_inst(phiinst)
            case _ => ???
        }
    }

    def generate_func(func: Function): Unit = {
        if (func.bb_list.isEmpty)
            return

        allocator.reset()

        // prepare arguments
        val param_num = func.params.length
        assert(param_num <= 6)
        func.params.zip(gprarglist).foreach { case (param, reg) =>
            allocator.reg_alloc_table += param -> reg
        }
        func.bb_list.foreach(_.foreach { inst =>
            ir_asm_map.addOne(inst -> generate_inst(inst))
        })

        // dump liveness
        phi_eliminate(func)
        if (CigridMain.liveness)
            Liveness.dump_lvness(func, ir_asm_map, allocator.reg_alloc_table)
        else if (CigridMain.intfgraph) {
            Liveness.dump_intfgraph(func, ir_asm_map, allocator.reg_alloc_table)
        } else {
            allocator match {
                case virtual_alloc: VirtualAllocator => {
                    if (CigridMain.regalloc) {
                        val lvness      = Liveness.analyse(func, ir_asm_map, allocator.reg_alloc_table, ASM_LEVEL)
                        val intfgraph   = Liveness.intf_build(lvness.map(_._2))
                        val vir_phy_map = virtual_alloc.graph_color(intfgraph)
                        func.bb_list.foreach(_.foreach { ir =>
                            ir_asm_map(ir).foreach(virtual_alloc.update_reg(vir_phy_map, _))
                        })
                        virtual_alloc.spill_all(ir_asm_map)

                    } else {
                        if (!CigridMain.virtual_reg) {
                            virtual_alloc.spill_all(ir_asm_map)
                        }
                    }
                    func.bb_list.foreach(_.foreach(ir => virtual_alloc.elimnate_mem2mem(ir_asm_map(ir))))
                    val fstir = func.bb_list.find(!_.isEmpty).get.head
                    // println(s"fstir: ${fstir.toIrString()}")
                    virtual_alloc.save_callee_reg(fstir, ir_asm_map)
                    ir_asm_map.values.foreach { case asmcodes: ListBuffer[X64AsmInst] =>
                        asmcodes.filterInPlace {
                            case asm if (asm.op == MOV) =>
                                asm.operands(0) != asm.operands(1)
                            case _                      => true
                        }

                    }
                }
                case _ => ???
            }
        }
    }

    def generate(module: Module): Unit = {
        for (fn <- module.functions.values) {
            generate_func(fn)
            module.asmcodes.addOne(fn -> ir_asm_map.clone())
            ir_asm_map.clear()
        }
    }
}
