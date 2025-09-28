package cigrid.ir

import scala.collection.mutable.ListBuffer
import scala.collection.mutable.Set

import cigrid.ast._
import cigrid.utils
import scala.annotation.meta.param

object IRTypeEnum {

    def fromAstType(decltype: TypeEnum) : IRTypeEnum = {
        decltype match {
            case TypeEnum.IntType => I32
            case TypeEnum.CharType => I8
            case TypeEnum.FloatType =>  ???
            case TypeEnum.VoidType => Void
            case TypeEnum.PointerType(subtype) => Pointer
            case _ => ???
        }
    } 

    // TODO:
    def fromAstStruct(struct: StructDecl) : Struct = {
        ???
    }
}

enum IRTypeEnum(val symbol: String, val size: Int) {
    case Void extends IRTypeEnum("void", 0)
    case I32 extends IRTypeEnum("i32", 4)
    case I8 extends IRTypeEnum("i8", 1)
    case I1 extends IRTypeEnum("i1", 1)
    case Pointer extends IRTypeEnum(s"ptr", 8) 
    case Struct(val members: List[IRTypeEnum]) extends  IRTypeEnum(???, ???)

    override def toString(): String = symbol
}

trait GlobalObj {
    def toIrString() : String 
}

abstract class Value extends Definable{
    var id:   Int    = -1
    var name: String = ""
    val valtype: IRTypeEnum

    def setName(s: String): Unit = name = s
    def setId(new_id: Int): Unit = id   = new_id
    override def toString(): String = s"$valtype %$id"
}

class Constant[T](val intval: T) extends Value {
    override val valtype: IRTypeEnum = intval match {
        case integer: Int    =>  IRTypeEnum.I32
        case character: Char =>  IRTypeEnum.I8
        case string: String  => IRTypeEnum.Pointer
        case _ => assert(false, s"unsupported type $intval")    
    }   
    override def toString(): String = {
        intval match{
            case interger: Int => s"i32 $intval"
            case ch: Char => s"i8 ${ch.toInt}"
        }
    }
}

class GlobalVar(val init_val: Constant[?] = Constant[Int](0)) extends Value with GlobalObj{
    override val valtype: IRTypeEnum = IRTypeEnum.Pointer
    //! The global variable itself is a pointer pointing to where it is in memory.
    //! The subtype here is its actual type.
    val subtype : IRTypeEnum = init_val.intval match {
        case integer: Int => IRTypeEnum.I32
        case character: Char => IRTypeEnum.I8
        case str: String => IRTypeEnum.Pointer
    }
    override def toString(): String = {
        s"ptr @$name"
    }
    override def toIrString(): String = {
        init_val match {
            case const: Constant[?]  =>
                const.intval match {
                    case constant: Int => s"@$name = global $init_val"
                    case character: Char => s"@$name = global $init_val"
                    case str: String => s"@$name = constant [${str.length()} x ${IRTypeEnum.I8}] c\"${utils.deref_escape(str)}\\00\""
                }
        }
        
    }
}

class Function(val rettype: IRTypeEnum, val params: List[Parameter], var bb_list : ListBuffer[BasicBlock]) extends Value with GlobalObj{

    override val valtype: IRTypeEnum = rettype

    override def toString(): String = s"$valtype @$name"
    override def toIrString(): String = {
        val param_codes = params.map(
            p => p.valtype.toString() ++ " noundef " ++ s"%${p.id}"
        ).reduceOption(_ ++ ", " ++ _).getOrElse("")
        val bb_codes = bb_list.map(_.toString() + "\n").reduceOption(_ ++ _).getOrElse("")
        if(bb_codes.isEmpty())
            s"declare @$name($param_codes);"
        else
            s"define @$name($param_codes){\n${bb_codes.dropRight(1)}}"
    }

    val use_map = scala.collection.mutable.Map[Value, Set[Instruction]]()
    // def_map is not needed since every variable is defined only once in SSA

    def update_use_map() : Unit = {
        
        bb_list.foreach(bb => 
            bb.def_set.clear()
            bb.use_set.clear()
            bb.foreach{ ir =>
                bb.def_set.addAll(ir.def_set)
                ir.use_set.foreach {
                    case use: Value =>
                    bb.use_set.addAll(ir.use_set.filter(!bb.def_set.contains(_)))
                    case _ =>
                }
            }
        )
        bb_list.foreach(_.def_set.foreach(defn => use_map.update(defn.asInstanceOf[Value], Set())))
        params.foreach(use_map.addOne(_, Set()))
        bb_list.foreach(_.foreach(ir => {
            ir.use_set.foreach(use => {
                if(!use_map.get(use.asInstanceOf[Value]).isDefined)
                    println(use.asInstanceOf[Instruction].toIrString())
                use_map(use.asInstanceOf[Value]).add(ir)
            })
        }))
    }
}

class Parameter(val paramtype: IRTypeEnum) extends Value {
    override val valtype: IRTypeEnum = paramtype
}
