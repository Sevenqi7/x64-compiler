package cigrid.ast

abstract class Stmt extends CigridASTType {
    def toPrettyString(indent_num: Int) = "  " * indent_num + toString()
}

case class NullStmt() extends Stmt {
    override def toString(): String = "SNull"
}

case class ExprStmt(expr: Expr) extends Stmt {
    override def toString(): String = s"SExpr(${expr.toString()})"
}
// ! A Code block - '{' stmts '}'
case class CompoundStmt(stmts: List[Stmt]) extends Stmt {
    override def toPrettyString(indent_num: Int): String = {
        val indent_fst = "  " * indent_num
        // val indent     = "  " * (indent_num + 1)
        if (!stmts.isEmpty)
            s"${indent_fst}SScope({\n" + stmts
                .map(_.toPrettyString(indent_num + 1) + "\n").reduce(_ + _)
                .dropRight(1) + "\n" + indent_fst + "})"
        else s"${indent_fst}SScope({\n\n" + indent_fst + "})"
    }

    override def toString(): String = {
        if (!stmts.isEmpty)
            s"SScope({" + stmts.map(_.toString()).reduce(_ + _) + "})"
        // toPrettyString(1)
        else ""
    }
}

// ! Loops or Switch-case statement
abstract class BreakableStmt extends Stmt

// ! TK_WHILE '(' cond ')' loopbody
case class WhileStmt(cond: Expr, var loopbody: Stmt) extends BreakableStmt {
    override def toPrettyString(indent_num: Int): String = {
        val indent = "  " * indent_num
        s"${indent}SWhile(${cond.toString()},\n${loopbody.toPrettyString(indent_num + 1)})"
    }
    override def toString():                      String = {
        s"SWhile(${cond.toString()}, ${loopbody.toString()})"
    }
}

// ! "for" "(" varassign ";" expr ";" "assign")
case class ForStmt(initial: Stmt, cond: Expr, increment: Stmt, loopbody: Stmt) extends BreakableStmt {

    override def toPrettyString(indent_num: Int): String = {
        val whileform = loopbody match {
            case cb: CompoundStmt => WhileStmt(cond, CompoundStmt(List(cb, increment)))
            case s:  Stmt         => WhileStmt(cond, CompoundStmt(List(s, increment)))
        }
        CompoundStmt(List(initial, whileform)).toPrettyString(indent_num)
    }

    override def toString(): String = {
        val whileform = loopbody match {
            case cb: CompoundStmt => WhileStmt(cond, CompoundStmt(List(cb, increment)))
            case s:  Stmt         => WhileStmt(cond, CompoundStmt(List(s, increment)))
        }
        CompoundStmt(List(initial, whileform)).toString()
    }
}

// ! ty Ident "=" expr ";"
// ! I misunderstood cigird support multiple declartion within a statement,
// ! so I use a list here, but I prefer reserving rather than discarding it with a single Decl instead
case class DeclStmt(decllist: List[VarDecl]) extends Stmt {
    override def toString(): String = {
        assert(decllist.size == 1, "It should be only 1 variable being declared in a statement")
        val decl = decllist(0)
        decl.toString()
    }
}

// ! "if" "(" cond ")" stmt [ else stmt ]
case class IfStmt(cond: Expr, ifstmt: Stmt, elsestmt: Stmt) extends Stmt {

    override def toPrettyString(indent_num: Int): String = {
        val indent = "  " * indent_num
        if (elsestmt == null)
            s"${indent}SIf($cond, \n${ifstmt.toPrettyString(indent_num + 1)}, )"
        else
            s"${indent}SIf($cond, \n${ifstmt.toPrettyString(indent_num + 1)}, \n${elsestmt
                .toPrettyString(indent_num + 1)})"
    }

    override def toString(): String = {
        if (elsestmt == null)
            s"SIf($cond, ${ifstmt.toString()})"
        else
            s"SIf($cond, ${ifstmt.toString()}, ${elsestmt.toString()})"
    }
}

// ! "break" ";"
case class BreakStmt() extends Stmt {
    override def toString(): String = "SBreak"
}

// ! "delete" "[" "]" ident ";"
case class DeleteStmt(varexpr: VarExpr) extends Stmt {
    override def toString(): String = {
        s"SDelete(\"${varexpr.varname}\")"
    }
}

// ! varassign ";"
case class AssignStmt(lvalue: IdentExpr, rvalue: Expr) extends Stmt {
    override def toString(): String = {
        lvalue match {
            case SubscriptExpr(decl, subscript, member) =>
                val member_str = if (member.isEmpty()) "" else s"\"$member\""
                s"SArrayAssign(\"${lvalue.varname}\", ${subscript.toString()}, $member_str, ${rvalue.toString()})"
            case _                                      => s"SVarAssign(\"${lvalue.varname}\", ${rvalue.toString()})"
        }
    }
}

// ! "return" expr ";"
case class ReturnStmt(retval: Expr) extends Stmt {
    override def toString(): String = {
        s"SReturn(${retval.toString()})"
    }
}
