package cigrid.ir

import scala.collection.mutable.ListBuffer
import scala.collection.mutable.Set
import scala.collection.mutable.Map

trait Definable

trait CFGNode {
    var control:    Value   = null
    var branch:     CFGNode = null
    var branchelse: CFGNode = null

    val predecessor = Set[CFGNode]()
    val successor   = Set[CFGNode]()
    val def_set     = Set[Definable]()
    val use_set     = Set[Definable]()
    def set_branch(cond: Value, branch_next: CFGNode, branch_else: CFGNode = null): Unit = {
        branch     = branch_next
        branchelse = branch_else
        control    = cond

        branch.predecessor.add(this)
        if (branch_else != null) {
            this.successor.add(branch_else)
            branch_else.predecessor.add(this)
        }
        this.successor.add(branch)
    }

    // Make sure every node is unique
    override def hashCode(): Int = System.identityHashCode(this) 
    override def equals(obj: Any): Boolean = obj match {
        case that: CFGNode => this.hashCode() == that.hashCode()
        case _ => false
    }

    def isLinear():     Boolean = (branchelse == null)
    def isIncomplete(): Boolean = (branch == null)
}

class BasicBlock extends ListBuffer[Instruction] with CFGNode {
    var name = ""
    val in_blocks:           ListBuffer[BasicBlock] = ListBuffer()
    override def toString(): String                 = {
        s"%$name:\t\n" ++ this.map("    " + _.toIrString() + "\n").reduceOption(_ ++ _).getOrElse("").mkString
    }

    def setName(s: String): Unit = {
        name = s
    }

    def prepend_inst(inst: Instruction) : Unit = {
        this.prepend_inst(inst)
        def_set.addAll(inst.def_set)
        inst.use_set.foreach {
            case use: Value =>
                use_set.addAll(inst.use_set.filter(!def_set.contains(_)))
            case _ =>
        }     
    }

    def append_inst(inst: Instruction): Unit = {
        if (in_blocks.isEmpty) this.append(inst)
        else in_blocks.last.append(inst)
        def_set.addAll(inst.def_set)
        inst.use_set.foreach {
            case use: Value =>
                use_set.addAll(inst.use_set.filter(!def_set.contains(_)))
            case _ =>
        }
    }

    def toFlatList(): ListBuffer[BasicBlock] = {
        val ret = ListBuffer[BasicBlock](this)
        this.in_blocks.foreach {
            case b: BasicBlock if (!b.in_blocks.isEmpty) =>
                ret.appendAll(b.toFlatList())
            case b: BasicBlock                           => ret.append(b)
        }
        ret
    }


}
