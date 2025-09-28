package cigrid.backend

import X64GeneralRegs._
import cigrid.ir.Predicate
import cigrid.ast.BinaryOperator
import cigrid.ir.CFGNode

abstract class AsmOp(symbol: String) {
    override def toString(): String = symbol
}
abstract class AsmOperand(symbol: String) {
    override def toString(): String = symbol
}

object X64Predicate {
    implicit def PredicateIrtoX64(pred: Predicate) : X64Predicate = {
        pred match {
            case Predicate.EQ => Z
            case Predicate.NE => NZ
            case Predicate.SGE => GE
            case Predicate.SLE => LE
            case Predicate.SGT => G
            case Predicate.SLT => L
            case null => ???
        }
    }
}

enum X64Predicate(symbol: String) {
    case O extends X64Predicate("o")
    case NO extends X64Predicate("no")
    case C extends X64Predicate("c")
    case NC extends X64Predicate("nc")
    case Z extends X64Predicate("z")
    case NZ extends X64Predicate("nz")
    case BE extends X64Predicate("be")
    case A extends X64Predicate("a")
    case S extends X64Predicate("s")
    case NS extends X64Predicate("ns")
    case P extends X64Predicate("p")
    case NP extends X64Predicate("np")
    case L extends X64Predicate("l")
    case GE extends X64Predicate("ge")
    case LE extends X64Predicate("le")
    case G extends X64Predicate("g")
}

enum X64AsmOp(symbol: String) extends AsmOp(symbol) {
    case MOV extends X64AsmOp ("mov") 
    case MOVSX extends X64AsmOp("movsx")
    case ADD extends X64AsmOp ("add")
    case SUB extends X64AsmOp ("sub")
    case IMUL extends X64AsmOp ("imul")
    case MUL extends X64AsmOp ("mul")
    case IDIV extends X64AsmOp("idiv")
    case DIV extends X64AsmOp("div")
    case CMP extends X64AsmOp("cmp")
    case CMOV(pred: X64Predicate) extends X64AsmOp(s"cmov$pred")
    case SET(pred: X64Predicate) extends X64AsmOp(s"set$pred")
    case JMP    extends X64AsmOp("jmp")
    case JC(pred: X64Predicate)    extends X64AsmOp(s"j$pred")
    case AND extends X64AsmOp("and")
    case OR extends X64AsmOp("or")
    case SHL extends X64AsmOp("shl")
    case SAR extends X64AsmOp("sar")
    case SHR extends X64AsmOp("shr")
    case XOR extends X64AsmOp("xor")
    case PUSH extends X64AsmOp("push")
    case POP extends X64AsmOp("pop")
    case CALL extends X64AsmOp("call")
    case RET extends X64AsmOp ("ret")
}

enum X64AsmOperand(symbol: String) extends AsmOperand(symbol) {
    case Imm(intval: Int) extends X64AsmOperand(intval.toString())
    case ImmAddr(intval: Int, opsize: Int = 8) extends X64AsmOperand(opsize match{
        case 8 => s"qword [${intval.toString()}]"
        case 4 => s"dword [${intval.toString()}]"
        case 2 => s"word [${intval.toString()}]"
        case 1 => s"byte [${intval.toString()}]"
        case _ => ???
    })
    case Reg(reg: X64Register) extends X64AsmOperand(reg.toString())
    case RegAddr(base: X64Register, offset: Int = 0, index: X64Register = null, scale: Int = 0, opsize: Int = 8) extends X64AsmOperand({
        var ret = base.toString()
        if(index != null) {
            assert(scale != 0)
            ret = ret + s"+${index.toString()}*$scale"
        }
        if(offset > 0) ret = ret + s"+$offset" 
        opsize match {
            case 8 => s"qword [$ret]"
            case 4 => s"dword [$ret]"
            case 2 => s"word [$ret]"
            case 1 => s"byte [$ret]"
            case _ => ???
        }        
    })
    case Label(name: String) extends X64AsmOperand(name)
    case LabelAddr(name: String, opsize: Int = 8) extends X64AsmOperand(opsize match {
            case 8 => s"qword [$name]"
            case 4 => s"dword [$name]"
            case 2 => s"word [$name]"
            case 1 => s"byte [$name]"
            case _ => ???
        }   )
    
    def isMemType : Boolean = this match {
        case ImmAddr(intval, opsize) => true
        case RegAddr(base, offset, index, scale, opsize) => true
        case LabelAddr(name, opsize) => true
        case _ => false
    }

    def isImm: Boolean = this match {
        case Imm(intval) => true
        case _ => false
    }

    def hasVirtualReg: Boolean = this match {
        case Reg(reg) => VirtualReg.is_virtual_reg(reg)
        case RegAddr(base, offset, index, scale, opsize) => 
            VirtualReg.is_virtual_reg(base) && VirtualReg.is_virtual_reg(index)
        case _ => false
    }
}

object X64AsmOperand {
    def fromStack(pos: Int) : RegAddr = {
        RegAddr(RBP, pos)
    }
}

abstract class X64AssemblyObject {
    var comment = ""
    def setComment(s: String) : Unit = {
        comment = s
    }

    def toPrettyString() : String = {
        val comment_str = if (comment.isEmpty()) "" else s"; $comment"
        toString() + "  \t\t" + comment_str
    }
}

class X64AsmLable(label_str: String) extends X64AssemblyObject{
    override def toString(): String = {
        s"$label_str:"
    }
}

class X64AsmInst(val op: X64AsmOp, var operands: List[X64AsmOperand]) extends X64AssemblyObject with CFGNode{
    override def toString(): String = {
        if(operands.isEmpty) op.toString()
        else s"$op  ${operands.map(_.toString()).reduce(_ ++ ", " ++ _)}"
    }

    override def toPrettyString() : String = {
        val comment_str = if (comment.isEmpty()) "" else s"; $comment"
        "\t" + toString() + "  \t\t" + comment_str
    }

    private def add_use(opr: X64AsmOperand) : Unit = {
        opr match {
            case X64AsmOperand.Reg(reg) => 
                use_set.add(reg.to64bits())
            case X64AsmOperand.RegAddr(base, offset, index, scale, opsize) => 
                use_set.add(base.to64bits())
                if(index != null) {
                    use_set.add(index.to64bits())
                }
            case _ =>
        }      
    }

    private def add_def(opr: X64AsmOperand) : Unit = {
        opr match {
            case X64AsmOperand.Reg(reg) => 
                def_set.add(reg.to64bits())
            case X64AsmOperand.RegAddr(base, offset, index, scale, opsize) =>
                def_set.add(base.to64bits())
                if(index != null) {
                    def_set.add(index.to64bits())
                }
            case _ =>
        }      
    }

    op match {
        case X64AsmOp.JMP => 
        case X64AsmOp.CALL => 
        case X64AsmOp.RET => 
        case X64AsmOp.CMP => 
            operands.foreach(add_use(_))
        case X64AsmOp.IMUL => 
            add_use(X64AsmOperand.Reg(RAX))
            add_use(X64AsmOperand.Reg(RDX))
            add_use(operands(0))
        case X64AsmOp.MUL => 
            add_use(X64AsmOperand.Reg(RAX))
            add_use(X64AsmOperand.Reg(RDX))
            add_use(operands(0))
        case X64AsmOp.IDIV => 
            add_use(operands(0))
            add_use(X64AsmOperand.Reg(RAX))
            add_use(X64AsmOperand.Reg(RDX))
        case X64AsmOp.DIV => 
            add_use(operands(0))
            add_use(X64AsmOperand.Reg(RAX))
            add_use(X64AsmOperand.Reg(RDX))
        case X64AsmOp.JC(pred) => 
        case _ => 
            add_def(operands(0))
            operands.drop(1).foreach(add_use(_))
    }

    def this(op: X64AsmOp, oprands: List[X64AsmOperand], msg: String) = {
        this(op, oprands)
        this.setComment(msg)
    }
}
