package cigrid.backend

import cigrid.ir.Definable

abstract class CigridReg(val symbol: String) extends Definable {
    val width: Int
    override def toString(): String = symbol
}

abstract class X64Register(symbol: String) extends CigridReg(symbol) {
    override val width: Int = 64

    val subreg32 :  X64SubReg
    val subreg16 :  X64SubReg
    val subreg8  :  X64SubReg

    def to64bits() : X64Register = this
    def to32bits() : X64SubReg = subreg32
    def to16bits() : X64SubReg = subreg16
    def to8bits()  : X64SubReg = subreg8
    
    def toSubReg(width: Int) : X64Register = {
        width match
            case 64 => this
            case 32 => subreg32
            case 16 => subreg16
            case 8  => subreg8
            case _  => assert(false, s"unsupported width: $width")
    }
}

object VirtualReg {
    var counter : Int = 0
    def nextId() = {
        val ret = counter
        counter = counter + 1
        counter
    }
    def reset(): Unit = {
        counter = 0
    }
    def is_virtual_reg(reg: CigridReg) : Boolean = {
        reg match {
            case _: VirtualReg => true
            case x: X64SubReg => x.parent.isInstanceOf[VirtualReg]
            case _ => false
        }
    }

    def is_virtual_reg(defn: Definable) : Boolean = {
        defn match{
            case reg: CigridReg => is_virtual_reg(reg)
            case _ => false 
        }
    }

}

class VirtualReg extends X64Register(s"tmp_${VirtualReg.nextId()}") {
    override val subreg8  = new X64SubReg(s"${symbol}b", this, 8)
    override val subreg16 = new X64SubReg(s"${symbol}w", this, 16)
    override val subreg32 = new X64SubReg(s"${symbol}d", this, 32)
}

class X64SubReg(symbol: String, val parent: X64Register, override val width: Int) extends X64Register(symbol) {
    override val subreg8  = parent.to8bits()
    override val subreg16 = parent.to16bits()
    override val subreg32 = parent.to32bits()
    override def to64bits() : X64Register = parent
    override def toSubReg(width: Int) : X64Register = {
        width match
            case 64 => parent
            case 32 => subreg32
            case 16 => subreg16
            case 8  => subreg8
            case _  => assert(false, s"unsupported width: $width")
    }
}

object X64GeneralRegs {
    val gprlist: List[X64GeneralRegs] = List(
        X64GeneralRegs.RAX, X64GeneralRegs.RBX, X64GeneralRegs.RCX, X64GeneralRegs.RDX,
        X64GeneralRegs.RSI, X64GeneralRegs.RDI, X64GeneralRegs.RBP, X64GeneralRegs.RSP,
        X64GeneralRegs.R8, X64GeneralRegs.R9, X64GeneralRegs.R10, X64GeneralRegs.R11,
        X64GeneralRegs.R12, X64GeneralRegs.R13, X64GeneralRegs.R14, X64GeneralRegs.R15
    )
    val gprarglist: List[X64GeneralRegs] = List(
        X64GeneralRegs.RDI, X64GeneralRegs.RSI, X64GeneralRegs.RDX, X64GeneralRegs.RCX,
        X64GeneralRegs.R8, X64GeneralRegs.R9
    )
    val callee_save_regs: List[X64GeneralRegs] = List(
        X64GeneralRegs.RBX,
        X64GeneralRegs.RBP,
        X64GeneralRegs.R12,
        X64GeneralRegs.R13,
        X64GeneralRegs.R14,
        X64GeneralRegs.R15
    ) 
    val caller_save_regs: List[X64GeneralRegs] = List(
        X64GeneralRegs.RDI, 
        X64GeneralRegs.RSI, 
        X64GeneralRegs.RDX, 
        X64GeneralRegs.RCX, 
        X64GeneralRegs.R8, 
        X64GeneralRegs.R9, 
    )
}

enum X64GeneralRegs(name64: String, name32: String, name16: String, name8:String) extends X64Register(name64) {

    override val subreg32 = new X64SubReg(name32, this, 32)
    override val subreg16 = new X64SubReg(name16, this, 16)
    override val subreg8 =  new X64SubReg(name8, this, 8)

    case    RAX extends X64GeneralRegs("rax", "eax", "ax", "al")
    case    RBX extends X64GeneralRegs("rbx", "ebx", "bx", "bl")
    case    RCX extends X64GeneralRegs("rcx", "ecx", "cx", "cl")
    case    RDX extends X64GeneralRegs("rdx", "edx", "dx", "dl")
    case    RSI extends X64GeneralRegs("rsi", "esi", "si", "sil")
    case    RDI extends X64GeneralRegs("rdi", "edi", "di", "dil")
    case    RBP extends X64GeneralRegs("rbp", "ebp", "bp", "bpl")
    case    RSP extends X64GeneralRegs("rsp", "esp", "sp", "s")
    case    R8  extends X64GeneralRegs("r8", "r8d", "r8w", "r8b")
    case    R9  extends X64GeneralRegs("r9", "r9d", "r9w", "r9b")
    case    R10 extends X64GeneralRegs("r10", "r10d", "r10w", "r10b")
    case    R11 extends X64GeneralRegs("r11", "r11d", "r11w", "r11b")
    case    R12 extends X64GeneralRegs("r12", "r12d", "r12w", "r12b")
    case    R13 extends X64GeneralRegs("r13", "r13d", "r13w", "r13b")
    case    R14 extends X64GeneralRegs("r14", "r14d", "r14w", "r14b")
    case    R15 extends X64GeneralRegs("r15", "r15d", "r15w", "r15b")
}


