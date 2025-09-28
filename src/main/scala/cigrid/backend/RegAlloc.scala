package cigrid.backend

import scala.collection.mutable.Map
import scala.collection.mutable.Stack
import scala.collection.mutable.ListBuffer

import cigrid.ir._
import cigrid.backend.X64AsmOp._
import cigrid.backend.X64AsmOperand._
import cigrid.backend.X64GeneralRegs._
import cigrid.backend.VirtualReg.is_virtual_reg

abstract class RegisterAllocator {
    val reg_alloc_table = Map[Value, X64Register]()
    val stack           = Stack[(Value, Int)]()

    // !Try to get an available register
    def make_reg(): Option[X64Register]

    // !NOTE: This function should always return a valid register
    def alloc_reg(value: Value, width : Int = 64):     X64Register
    def release_reg(reg: X64Register): ListBuffer[X64AsmInst]

    def stackSize = stack.map(_._2).reduceOption(_ + _).getOrElse(0)
    def reset(): Unit = {
        stack.clear()
        reg_alloc_table.clear()
    }

    // !Push a value into stack
    def push_value(value: Value):   Unit = {
        stack.push((value, 8))
    }

    // !return the position of a Value on stack
    def locate_value(value: Value): Int  = {
        var ret = 0
        stack
            .scanLeft(0)((acc, pair) => acc + pair._2)
            .zip(stack.map(_._1))
            .find { case (_, v) => v == value }
            .map(_._1)
            .getOrElse(-1)

    }
    // def release_reg()
}

//! A register allocator that always has enough virtual registers to allocate 
class VirtualAllocator extends RegisterAllocator {

    override def reset(): Unit = {
        reg_alloc_table.clear()
        stack.clear()
        VirtualReg.reset()
    }

    def make_reg():              Option[X64Register] = {
        val ret = Some(new VirtualReg)
        ret
    }
    def alloc_reg(value: Value, width: Int = 64): X64Register         = {
        val ret = make_reg()
        assert(ret.isDefined)
        // value match {
        //     case _: Constant[?] => 
        //     case _ =>
        //     }
        reg_alloc_table += value -> ret.get
        ret.get
    }

    def release_reg(reg: X64Register): ListBuffer[X64AsmInst] = {
        val ret   = ListBuffer[X64AsmInst]()
        val value = reg_alloc_table.find(_._2 == reg).map(_._1)
        if (value.isDefined) {
            val replacer = make_reg().get
            ret.append(new X64AsmInst(X64AsmOp.MOV, List(Reg(replacer), Reg(reg))))
            reg_alloc_table.update(value.get, replacer)
        }
        ret
    }

    val vir_phy_table = Map[VirtualReg, X64GeneralRegs]()
    def color_all(intfgraph: Map[Definable, ListBuffer[Definable]]) : Unit = {
        
    }

    //! Coloring the inteference graph with a greedy algorithm
    //! If a virtual register is not able to be colored, it will remain in the original place and be spilled later, by calling spill_all()
    def graph_color(intfgraph : Map[Definable, ListBuffer[Definable]]) : Map[VirtualReg, X64GeneralRegs] = {
        val vir_phy_map      = Map[VirtualReg, X64GeneralRegs]()
        val intfgraph_sorted = intfgraph.toList.sortBy(_._2.size).reverse
        // currently save R10, R11 for spilling
        val colors = gprlist.filter(i => i != RBP && i != RSP && i != R10 && i != R11)
        // val colors           = List(RAX, RBX)    // used in testing spilling function
        for (node <- intfgraph_sorted) {
            if (VirtualReg.is_virtual_reg(node._1)) {
                // coloring with greedy algorithm
                val used_colors = node._2.flatMap {
                    case phyreg: X64GeneralRegs => Some(phyreg)
                    case subreg: X64SubReg      =>
                        assert(!subreg.parent.isInstanceOf[VirtualReg])
                        Some(subreg.parent)
                    case virreg: VirtualReg     =>
                        vir_phy_map.get(virreg)
                    case x => // unreachable
                        assert(false, x)
                }
                val node_color  = colors.find(c => !used_colors.exists(_ == c))

                if (node_color.isDefined) {
                    vir_phy_map.addOne(node._1.asInstanceOf[VirtualReg] -> node_color.get)
                    for ((k, v) <- reg_alloc_table) {
                        if (v == node._1.asInstanceOf[VirtualReg])
                            reg_alloc_table.update(k, node_color.get)
                    }
                }
                // else: spill it later
            }
        }
        vir_phy_map
    }

    //! Replace virtual registers with physical registers 
    //! Only replace the virtual registers that are assignend to a physic registers
    def update_reg(vir_phy_map : Map[VirtualReg, X64GeneralRegs], asm: X64AsmInst) : Unit = {
        asm.operands.zipWithIndex.foreach { case (opr, i) =>
            opr match {
                case Reg(reg: VirtualReg)                                         =>
                    if (vir_phy_map.keys.exists(_ == reg))
                        asm.operands = asm.operands.updated(i, Reg(vir_phy_map(reg)))
                case Reg(reg: X64SubReg) if (reg.parent.isInstanceOf[VirtualReg]) =>
                    if (vir_phy_map.keys.exists(_ == reg.parent))
                        asm.operands = asm.operands
                            .updated(
                                i,
                                Reg(
                                    vir_phy_map(reg.parent.asInstanceOf[VirtualReg])
                                        .toSubReg(reg.width)
                                )
                            )
                case RegAddr(base, offset, index, scale, opsize)                  =>
                    val nbase  =
                        if (
                            VirtualReg
                                .is_virtual_reg(base) && vir_phy_map.keys.exists(_ == base)
                        )
                            vir_phy_map(base.to64bits().asInstanceOf[VirtualReg])
                        else base
                    val nindex =
                        if (
                            VirtualReg
                                .is_virtual_reg(index) && vir_phy_map.keys.exists(_ == index)
                        )
                            vir_phy_map(index.to64bits().asInstanceOf[VirtualReg])
                        else index
                    asm.operands = asm.operands
                        .updated(i, RegAddr(nbase, offset, nindex, scale, opsize))

                case _ =>
            }
        }
    }

    // ! Replace all virtual register in reg_alloc_table with a allocated memory space on the stack
    // ! Also update the position of the pre-allocated memory on stack, such as 
    // ! the space allocated by AllocaInst for local variables
    // ! Besides it also replace all virtual register in RegAddr type operand with an intermidiate register R11
    def spill_all(ir_asm_map: Map[Instruction, ListBuffer[X64AsmInst]]): Unit = {
        val tmpreg             = X64GeneralRegs.R11
        var virtual_reg_num = 0
        reg_alloc_table.toList.foreach{
            case(value, reg) =>
                reg match
                    case vitrual_reg: VirtualReg =>
                        push_value(value)
                        virtual_reg_num += 1
                    case _ =>
        }
        val reg_stackpos_table = stack
            .scanLeft(0)((acc, pair) => acc + pair._2)
            .zip(stack.map(_._1))
            .flatMap { case (stackpos, v) =>
                if (reg_alloc_table.get(v).isDefined){
                    val tmpreg = reg_alloc_table(v)
                    List((tmpreg, RegAddr(X64GeneralRegs.RSP, stackpos)))
                }
                else List()
            }.toMap

        for((ir, codes) <- ir_asm_map){
            var i = 0
            while (i < codes.length) {
                codes(i) match {
                    case asm: X64AsmInst => {
                        for ((operand, index) <- asm.operands.zipWithIndex) {
                            operand match {
                                case Reg(reg) =>
                                    reg match {
                                        case virtual_reg: VirtualReg =>
                                            asm.operands = asm.operands.updated(index, reg_stackpos_table(virtual_reg))
                                        case virtual_subreg: X64SubReg if(is_virtual_reg(virtual_subreg)) => 
                                            asm.operands = asm.operands.updated(index, reg_stackpos_table(virtual_subreg.parent))
                                        case _ =>
                                    }
                                case opr: RegAddr =>
                                    opr.base match {
                                        case X64GeneralRegs.RSP =>
                                            val new_offset = opr.offset + virtual_reg_num * 8
                                            asm.operands =
                                                asm.operands.updated(index, RegAddr(X64GeneralRegs.RSP, new_offset, opr.index, opr.scale, opr.opsize))
                                        case virtual_reg: VirtualReg =>
                                            val stackpos = reg_stackpos_table(virtual_reg)
                                            codes.insert(i, new X64AsmInst(MOV, List(Reg(tmpreg), stackpos)))
                                            i += 1
                                            asm.operands = asm.operands.updated(index, RegAddr(tmpreg, opr.offset, opr.index, opr.scale, opr.opsize))
                                        case _                  =>
                                    }
                                case _                      =>
                            }
                        }
                    }
                }
                i += 1
            }
        }
    }

    // ! Note: Elimnate all mem-to-mem operation with a intermidiate register R10
    // ! Also handle those instructions that require a register as operand (e.g. op1 of movsx)
    def elimnate_mem2mem(codes: ListBuffer[X64AsmInst]): Unit = {
        val tmpreg = X64GeneralRegs.R10
        var i      = 0
        while (i < codes.length) {
            codes(i) match {
                case inst: X64AsmInst => {
                    if(inst.op.equals(MOVSX) && inst.operands(0).isMemType) {
                        codes.insert(
                            i+1,
                            X64AsmInst(X64AsmOp.MOV, List(inst.operands(0), X64AsmOperand.Reg(tmpreg)))
                        )
                        inst.operands = inst.operands.updated(0, X64AsmOperand.Reg(tmpreg))
                        i += 1
                    }
                    if (inst.operands.count(_.isMemType) == 2) {
                        codes.insert(i, X64AsmInst(X64AsmOp.MOV, List(X64AsmOperand.Reg(tmpreg), inst.operands(1))))
                        i += 1
                        val opsize = inst.operands(0) match {
                            case LabelAddr(name, opsize) => opsize
                            case ImmAddr(intval, opsize) => opsize
                            case RegAddr(base, offset, index, scale, opsize) => opsize
                            case _ => assert(false, inst.operands(0))
                        }
                        inst.operands = inst.operands.updated(1, X64AsmOperand.Reg(tmpreg.toSubReg(opsize * 8)))
                    } else if (inst.op.isInstanceOf[X64AsmOp.SET] && inst.operands(0).isMemType) {
                        codes.insert(
                            i,
                            X64AsmInst(X64AsmOp.MOV, List(X64AsmOperand.Reg(tmpreg), X64AsmOperand.Imm(0)))
                        )
                        i += 1
                        codes.insert(
                            i + 1,
                            X64AsmInst(X64AsmOp.MOV, List(inst.operands(0), X64AsmOperand.Reg(tmpreg)))
                        )
                        inst.operands = inst.operands.updated(0, X64AsmOperand.Reg(tmpreg.to8bits()))
                        i += 1
                    }
                }
            }
            i += 1
        }
    }

    // ! add code to maintain stack size in the head and tail of the function
    // ! very redundant, much more space to improve
    def save_callee_reg(fstir: Instruction, ir_asm_map: Map[Instruction, ListBuffer[X64AsmInst]]): Unit = {
        val callee_save_regs = X64GeneralRegs.callee_save_regs.intersect(reg_alloc_table.values.toList)
        val caller_save_regs = X64GeneralRegs.caller_save_regs.intersect(reg_alloc_table.values.toList)
        callee_save_regs.foreach(reg => ir_asm_map(fstir).prepend(
            new X64AsmInst(X64AsmOp.PUSH, List(Reg(reg)))
        ))
        if (stackSize != 0) {
            ir_asm_map(fstir).prepend(
                new X64AsmInst(
                    X64AsmOp.SUB,
                    List(
                        Reg(X64GeneralRegs.RSP),
                        Imm(stackSize)
                    )
                )
            )
        }
        for((ir, codes) <- ir_asm_map) {
            var i = 0
            while (i < codes.length) {
                codes(i) match {
                    case inst: X64AsmInst => {
                        if (inst.op == X64AsmOp.RET) {
                            callee_save_regs.foreach {reg =>
                                codes.insert(i, new X64AsmInst(X64AsmOp.POP, List(Reg(reg))))   
                                i += 1 
                            }
                            if (stackSize != 0) {
                                codes.insert(
                                    i,
                                    new X64AsmInst(
                                        X64AsmOp.ADD,
                                        List(X64AsmOperand.Reg(X64GeneralRegs.RSP), Imm(stackSize))
                                    )
                                )
                                i += 1
                            }
                        }
                        else if(inst.op == X64AsmOp.CALL) {
                            caller_save_regs.foreach {
                                reg => codes.insert(i, new X64AsmInst(X64AsmOp.PUSH, List(Reg(reg))))
                                i += 1
                            }
                            caller_save_regs.reverse.foreach {
                                reg => codes.insert(i+1, new X64AsmInst(X64AsmOp.POP, List(Reg(reg))))
                                i += 1
                            }
                        }
                    }
                }
                i += 1
            }
        }
    }
    
}

// class ColoringAllocator extends RegisterAllocator {
//     override def make_reg(): Option[X64Register] = ???
//     override def alloc_reg(value: Value): X64Register = ???
//     def release_reg(reg: X64Register): ListBuffer[X64AsmInst] = {
//         if(reg_alloc_table.values.exists(_ == reg)){
//             ListBuffer(new X64AsmInst(X64AsmOp.PUSH, List(Reg(reg))))
//             // push_value(reg_alloc_table.)
//         }
//         else ListBuffer()
//     }   
// }