package cigrid.ast

import cigrid.utils._

abstract class CigridASTType {
    var source_line = -1    // -1 means an invalid value and it should not be printed out when a semantic error occur

}

abstract class Expr extends CigridASTType 

abstract case class Operator(prio: Int, is_rassoc : Boolean, symbol: String) {
    override def toString(): String = symbol
}

//! The lower the value of prio, the higher the precedence of the operator.
enum UnaryOperator(prio: Int, is_rassoc : Boolean, symbol: String) extends Operator(prio, is_rassoc, symbol) {
    case Inv extends UnaryOperator(0, true, "~")    // -> ~       
    case Neg extends UnaryOperator(0, true, "-")    // -> -
    case Not extends UnaryOperator(0, true, "!")    // -> !
}

enum BinaryOperator(prio: Int, is_rassoc : Boolean, symbol: String) extends Operator(prio, is_rassoc, symbol) {
    case HIGHEST_PRIO extends BinaryOperator(0, false, "HIGHEST_PRIO")
    case Mul          extends BinaryOperator(1, false, "*")  // -> *
    case Mod          extends BinaryOperator(1, false, "%")  // -> %
    case Div          extends BinaryOperator(1, false, "/")  // -> /
    case Add          extends BinaryOperator(2, false, "+")  // -> +
    case Sub          extends BinaryOperator(2, false, "-")  // -> -
    case Lsh          extends BinaryOperator(3, false, "<<") // -> <<
    case Rsh          extends BinaryOperator(3, false, ">>") // -> >>
    case LE           extends BinaryOperator(4, false, "<=") // -> <=
    case GT           extends BinaryOperator(4, false, ">")  // -> >
    case LT           extends BinaryOperator(4, false, "<")  // -> <
    case GE           extends BinaryOperator(4, false, ">=") // -> >=
    case EQ           extends BinaryOperator(5, false, "==") // -> ==
    case NE           extends BinaryOperator(5, false, "!=") // -> !=
    case And          extends BinaryOperator(6, false, "&")  // -> &
    case Or           extends BinaryOperator(7, false, "|")  // -> |
    case LAnd         extends BinaryOperator(8, false, "&&") // -> &&
    case LOr          extends BinaryOperator(9, false, "||") // -> ||
    case Assign       extends BinaryOperator(10, true, "=")  // -> =
    case LOWEST_PRIO  extends BinaryOperator(99, false, "LOWEST_PRIO")
}

case class NullExpr() extends Expr {
    override def toString(): String = {
        ""
    }
}

//! UnaryExpr -> unaop Expr
case class UnaryExpr(op : UnaryOperator, operand : Expr) extends Expr {
    override def toString() : String = {
        s"EUnOp(${op.toString()}, " + operand.toString() + ')'
    }
}
//! BinaryExpr -> Expr binop Expr
case class BinaryExpr(op : BinaryOperator, lhs : Expr, rhs: Expr) extends Expr {
    override def toString(): String = {
        this.op match {
            case BinaryOperator.Assign => ???
            case _ => s"EBinOp(${op.toString()}, "  + lhs.toString() + ", " + rhs.toString() + ')'
        }
    }
}

//! Function or Variable
abstract class IdentExpr extends Expr {
    val varname: String
    var decl : Decl = null 
}

//! ident
case class VarExpr(varname: String) extends IdentExpr{
    override def toString(): String = {
        s"EVar(\"${varname}\")"
    }
}

//! SubscriptExpr -> ident "[" expr "]" ["." ident]
case class SubscriptExpr(varname: String, subscript: Expr, member: String) extends IdentExpr {
    val member_str = if(member.isEmpty()) "" else s"\"$member\""
    override def toString(): String = {
        s"EArrayAccess(\"${varname}\", ${subscript.toString()}, $member_str)"
    }
}

//! CallExpr -> ident "(" [expr {",", expr} ] ")"
case class CallExpr(callee : String, params: List[Expr]) extends IdentExpr {
    val varname = callee
    override def toString(): String = {
        val params_str = if(params.isEmpty) "" else params.map(_.toString()).reduce(_ + ' ' + _)
        s"ECall(\"${callee}\", {$params_str})"
    }
}

//! ParenExpr -> '(' Expr ')'
case class ParenExpr(content: Expr) extends Expr {
    override def toString(): String = content.toString()
}

//! CommaExpr -> Expr {',' Expr}
case class CommaExpr(exprlist : List[Expr]) extends Expr {}

case class NewExpr(decltype: TypeEnum, size: Expr) extends Expr{
    override def toString(): String = {
        s"ENew(${decltype.toString()}, ${size.toString()})"
    }
}

// ! Literal value of integer, character or string
case class ConstantExpr[T](constant: T) extends Expr {

    override def toString() : String = {
        constant match {
            case x : Int => s"EInt($x)"
            case x : Char =>  "EChar('" + deref_escape(x) + "')"
            case x : String => s"EString(\"${x.map(deref_escape(_)).toList.mkString}\")"
            case _ => println("error! unknown constant type"); sys.exit(1)
        }
    }     
}
