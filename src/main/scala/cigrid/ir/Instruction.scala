package cigrid.ir

import scala.collection.mutable.Set
import scala.collection.mutable

abstract class Instruction extends Value with CFGNode {
    var comment: String = ""
    def add_use(v : Value ) : Unit = {
        v match {
            case _: Constant[?] =>
            case _: GlobalVar =>  
            case _ =>
                use_set.add(v)
        }
    }
    def toIrString(): String
    def getOperands(): List[Value]
    def replaceOperand(original: Value, target: Value) : Unit
}

enum Predicate(symbol : String) {
    case EQ extends Predicate("eq")
    case NE extends Predicate("ne")
    case SGE extends Predicate("sge")
    case SGT extends Predicate("msgt")
    case SLE extends Predicate("sle")
    case SLT extends Predicate("slt")

    override def toString(): String = symbol
}

abstract class BinaryInst(var lhs: Value, var rhs: Value) extends Instruction {
    val op : String

    def_set.add(this)
    add_use(lhs)
    add_use(rhs)

    override def toIrString(): String = s"%$id = $op $lhs, $rhs"
    override def getOperands(): List[Value] = List(lhs, rhs)
    override def replaceOperand(original: Value, target: Value): Unit = {
        if(lhs == original) {
            lhs = target
            use_set.remove(original)
            add_use(target)
        }
        if(rhs == original) {
            rhs = target
            use_set.remove(original)
            add_use(target)
        }
    }
}

class AllocaInst(val alloctype: IRTypeEnum) extends Instruction {
    override val valtype = IRTypeEnum.Pointer
    override def toIrString(): String = s"%$id = alloca $alloctype, align 8"
    def_set.add(this)

    override def getOperands(): List[Value] = List()
    override def replaceOperand(original: Value, target: Value): Unit = {}
}

class AddInst(lhs: Value, rhs: Value) extends BinaryInst(lhs , rhs) {
    override val op: String = "add"
    override val valtype = IRTypeEnum.I32
    // override def toIrString(): String = s"%$id = add $lhs, $rhs"
}

class SubInst(lhs: Value, rhs: Value) extends BinaryInst(lhs , rhs) {
    override val op: String = "sub"
    override val valtype = IRTypeEnum.I32
    // override def toIrString(): String = s"%$id = sub $lhs, $rhs"
}

class XorInst(lhs: Value, rhs: Value) extends BinaryInst(lhs , rhs) {
    override val op: String = "xor"
    override val valtype = IRTypeEnum.I32
    // override def toIrString(): String = s"%$id = xor $lhs, $rhs"
}

class AndInst(lhs: Value, rhs: Value) extends BinaryInst(lhs , rhs) {
    override val op: String = "and"
    override val valtype = IRTypeEnum.I32
    // override def toIrString(): String = s"%$id = and $lhs, $rhs"
}

class OrInst(lhs: Value, rhs: Value) extends BinaryInst(lhs , rhs) {
    override val op: String = "Or"
    override val valtype = IRTypeEnum.I32
    // override def toIrString(): String = s"%$id = Or $lhs, $rhs"
}

class ShlInst(lhs: Value, rhs: Value) extends BinaryInst(lhs , rhs) {
    override val op: String = "shl"
    override val valtype = IRTypeEnum.I32
    // override def toIrString(): String = s"%$id = shl $lhs, $rhs"
}

class AShrInst(lhs: Value, rhs: Value) extends BinaryInst(lhs , rhs) {
    override val op: String = "ashr"
    override val valtype = IRTypeEnum.I32
    // override def toIrString(): String = s"%$id = ashr $lhs, $rhs"
}

class ICmpInst(var lhs: Value, var rhs: Value, val predicate: Predicate) extends Instruction {
    override val valtype = IRTypeEnum.I1
    add_use(lhs)
    add_use(rhs)
    def_set.add(this)
    override def toIrString(): String = s"%$id = icmp $predicate $lhs, $rhs"
    override def getOperands(): List[Value] = List(lhs, rhs)
    override def replaceOperand(original: Value, target: Value): Unit = {
        if(lhs == original) {
            lhs = target
            use_set.remove(original)
            add_use(target)
        }
        if(rhs == original) {
            rhs = target
            use_set.remove(original)
            add_use(target)
        }
    }
}

class MulInst(lhs: Value, rhs: Value) extends BinaryInst(lhs , rhs) {
    override val op: String = "mul"
    override val valtype = IRTypeEnum.I32
    // override def toIrString(): String = s"%$id = mul $lhs, $rhs"
}

class SDivInst(lhs: Value, rhs: Value) extends BinaryInst(lhs , rhs) {
    override val op: String = "sdiv"
    override val valtype = IRTypeEnum.I32
    // override def toIrString(): String = s"%$id = sdiv $lhs, $rhs"
}

class SRemInst(lhs: Value, rhs: Value) extends BinaryInst(lhs , rhs) {
    override val op: String = "srem"
    override val valtype = IRTypeEnum.I32
    // override def toIrString(): String = s"%$id = srem $lhs, $rhs"
}

class StoreInst(var wdata: Value, var waddr: Value) extends Instruction {
    override val valtype = IRTypeEnum.Void
    override def toIrString(): String = s"store $wdata, $waddr, align 8"

    add_use(wdata)
    add_use(waddr)

    override def getOperands(): List[Value] = List(wdata, waddr)
    override def replaceOperand(original: Value, target: Value): Unit = {
        if(wdata == original) {
            wdata = target
            use_set.remove(original)
            add_use(target)
        }
        if(waddr == original) {
            waddr = target
            use_set.remove(original)
            add_use(target)
        }
    }
}

class LoadInst(val width: IRTypeEnum, var raddr: Value) extends Instruction {
    override val valtype = width
    override def toIrString(): String = s"%$id = load $width, $raddr"
    add_use(raddr)
    def_set.add(this)

    override def getOperands(): List[Value] = List(raddr)
    override def replaceOperand(original: Value, target: Value): Unit = {
        if(raddr == original) {
            raddr = target
            use_set.remove(original)
            add_use(target)
        }
    }
}

class CallInst(val callee: Function, var params: List[Value]) extends Instruction {
    override val valtype:      IRTypeEnum = callee.rettype
    override def toIrString(): String     = {
        val param_str = params.map(_.toString()).reduceOption(_ ++ ", " ++ _).getOrElse("")
        valtype match {
            case cigrid.ir.IRTypeEnum.Void =>  s"call ${callee.rettype} @${callee.name}($param_str)"
            case _ => s"%$id = call ${callee.rettype} @${callee.name}($param_str)"
        }
        
    }
    params.foreach(add_use(_))
    if(this.valtype != IRTypeEnum.Void)
        def_set.add(this)

    override def getOperands(): List[Value] = List.from(params)
    override def replaceOperand(original: Value, target: Value): Unit = {
        for((param, i) <- params.zipWithIndex) {
            if(param == original){
                params = params.updated(i, target)
                use_set.remove(param)
                add_use(target)
            }
        }
    }
}

class RetInst(var retval: Value) extends Instruction {
    override val valtype:      IRTypeEnum = IRTypeEnum.Void
    override def toIrString(): String     = {
        if(retval != null) s"ret $retval" else s"ret void"
    }

    if(retval != null)
        add_use(retval)

    override def getOperands(): List[Value] = List(retval)
    override def replaceOperand(original: Value, target: Value): Unit = {
        if(retval == original) {
            retval = target
            use_set.remove(original)
            add_use(target)
        }
    }
}

class GetElementPtrInst(val elementtype: IRTypeEnum, var address: Value, var index: Value) extends  Instruction {
    override val valtype: IRTypeEnum = IRTypeEnum.Pointer
    override def toIrString(): String = {
        s"%$id = getelementptr ${elementtype}, $address, $index"
    }
    add_use(address)
    add_use(index)
    def_set.add(this)

    override def getOperands(): List[Value] = List(address, index)
    override def replaceOperand(original: Value, target: Value): Unit = {
        if(address == original) {
            address = target
            use_set.remove(original)
            add_use(target)
        }
        if(index == original) {
            index = target
            use_set.remove(original)
            add_use(target)
        }
    }
}

class BrInst(var cond: Value, val branch_if: BasicBlock, val branch_else: BasicBlock) extends Instruction{
    override val valtype:   IRTypeEnum = IRTypeEnum.Void
    override def toIrString(): String = {
        if(cond != null)
            s"br $cond label %${branch_if.name}, %${branch_else.name}"
        else s"br label %${branch_if.name}"
    }

    if(cond != null)
        add_use(cond)

    def this(target: BasicBlock) = {
        this(null, target, null)
    }
    override def getOperands(): List[Value] = List(cond)
    override def replaceOperand(original: Value, target: Value): Unit = {
        if(cond == original) {
            use_set.remove(original)
            add_use(target)
            cond = target
        }
    }
}

// Do nothing
case class NullInst() extends Instruction {
    override def getOperands(): List[Value] = ???
    override def replaceOperand(original: Value, target: Value): Unit = ???
    override val valtype: IRTypeEnum = IRTypeEnum.Void
    override def toIrString(): String = "UNEXPETED NULL INST"
}

class PhiInst(val alloca: AllocaInst, var altern : List[(Value, BasicBlock)]) extends Instruction {
    override val valtype: IRTypeEnum = alloca.alloctype
    override def getOperands(): List[Value] = altern.map(_._1)
    override def replaceOperand(original: Value, target: Value): Unit = {
        ??? 
    }

    def setPhiArgs(args: List[(Value, BasicBlock)]) : Unit = {
        altern = args
        args.map(_._1).foreach{add_use(_)}
    }
    override def toIrString(): String = s"%$id = phi $valtype ${altern.map(i => s"[${i._1}, ${i._2.name}]").mkString(", ")}" + s"   #$comment"
    def_set.add(this)
}