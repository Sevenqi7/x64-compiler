package cigrid.ast

import DeclSpecifier._

enum DeclSpecifier {
    case NoSpec extends DeclSpecifier
    case Extern extends DeclSpecifier
}

enum TypeEnum(symbol: String) {
    case VoidType extends TypeEnum("TVoid")
    case IntType extends TypeEnum("TInt")
    case FloatType extends TypeEnum("TFloat")
    case CharType extends TypeEnum("TChar")
    case StructType(var symbol: String) extends TypeEnum(s"TIdent(\"$symbol\")")    
    case PointerType[T <: TypeEnum](subtype: TypeEnum) extends TypeEnum(s"TPoint($subtype)")

    def baseType : TypeEnum = {
        this match {
            case PointerType(subtype) => subtype
            case _ => this
        }
    }

    def isPointer() : Boolean = {
        this match {
            case PointerType(subtype) => true
            case _ => false
        }
    }

    def isBuiltInType() : Boolean = {
        this match {
            case StructType(symbol) => false
            case _ => true
        }
    }

    override def toString(): String = symbol
}


abstract class Decl(specif: DeclSpecifier) extends CigridASTType {
    val declspecif = specif
    val declname : String
    val decltype : TypeEnum
}

abstract class VarDecl(specif: DeclSpecifier, init_decltype: TypeEnum) extends Decl(specif) {
    val varname : String
    val declname = varname
    val init_val : Expr
}
case class GlobalVarDecl(specif: DeclSpecifier, decltype: TypeEnum, varname:String, init_val: Expr = null) extends VarDecl(specif, decltype) {
    override def toString(): String = {
    if(specif == Extern)
        s"GVarDecl(${decltype.toString()}, \"${varname}\")"
    else 
        s"GVarDef(${decltype.toString()}, \"${varname}\", ${init_val.toString()})"
    }
}
case class LocalVarDecl(specif: DeclSpecifier, decltype: TypeEnum,  varname:String, init_val: Expr = null) extends VarDecl(specif, decltype) {
    override def toString(): String = {
        s"SVarDef(${decltype.toString()}, \"${varname}\", ${init_val.toString()})"
    }
}

abstract class PtrDecl(specif: DeclSpecifier, decltype: TypeEnum) extends VarDecl(specif, decltype) {
}

case class LocalPtrDecl(decltype: TypeEnum, varname: String, init_val: Expr) extends PtrDecl(NoSpec, decltype) {
    override def toString(): String = {
        s"SVarDef(TPoint(${decltype.toString()}), \"$varname\", ${init_val.toString()})"
    }
}

case class GlobalPtrDecl(decltype: TypeEnum, varname: String, init_val: Expr) extends PtrDecl(NoSpec, decltype) {
    override def toString(): String = {
        s"GVarDef(TPoint(${decltype.toString()}), \"$varname\", ${init_val.toString()})"
    }
}

case class ParamVarDecl(decltype: TypeEnum, paramname : String) extends VarDecl(NoSpec, decltype){
    override val declname = paramname
    override val varname = paramname
    override val init_val: Expr = null

    override def toString(): String = {
                s"(${decltype}, \"$paramname\")"
    }
}
case class FunctionDecl(specif: DeclSpecifier,  decltype: TypeEnum, funcname:String, params: List[ParamVarDecl], var body: CompoundStmt) extends Decl(specif) {
    val declname = funcname

    override def toString(): String = {
        val params_str = params.size match {
            case 0 => ""
            case 1 => params(0).toString()
            case _ => params.map(_.toString()).reduce(_ + _)
        }
        if(body == null){
            assert(specif == Extern)
            s"GFuncDecl(${decltype.toString()}, \"$funcname\", {${params_str}})"
        }
        else
        s"GFuncDef(${decltype.toString()}, \"$funcname\", {${params_str}}, \n${body.toPrettyString(1)})"
    }
}

case class StructDecl(structname: String, members: List[VarDecl]) extends Decl(NoSpec){
    val declname: String = structname
    val decltype: TypeEnum = TypeEnum.StructType(structname)
    val init_val = NullExpr()
    override def toString(): String = {
        val indent = "  "
        val member_str = if(!members.isEmpty)members.map(d => {
            s"(${d.decltype.toString()}, \"${d.declname}\")"
        }).reduce(_ + _)else ""
        s"GStruct(\"$structname\", {${member_str}})"
    }
}
