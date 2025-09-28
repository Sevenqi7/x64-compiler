package cigrid.ast

import SemanticChecker._

import scala.collection.mutable.Stack
import scala.collection.mutable.Map
import scala.quoted.Type

class SemanticException(val errobj: CigridASTType, msg: String) extends Exception(msg)

object SemanticChecker {
    def semerror(errobj: CigridASTType, msg: String) = throw new SemanticException(errobj, msg)
}

class SemanticChecker(name_check: Boolean, type_check: Boolean) {
    private val symbol_table_stack  = Stack[Map[String, Decl]]()
    private val global_symbol_table = Map[String, Decl]()
    private def symbol_table        = symbol_table_stack.top

    class Context {
        var func: Option[FunctionDecl]  = None
        var loop: Option[BreakableStmt] = None
    }

    def add_symbol(name: String, decl: Decl): Unit = {
        if (symbol_table_stack.isEmpty) {
            // global symble
            if (global_symbol_table.get(name).isDefined)
                semerror(decl, s"global symbol \"$name\" has been declared!")
            global_symbol_table += (name -> decl)
        } else {
            assert(!symbol_table_stack.isEmpty)
            if (symbol_table.get(name).isDefined)
                semerror(decl, s"local symbol \"$name\" has been declared in this code block")
            symbol_table += (name -> decl)
        }
    }

    def find_symbol(name: String): Option[Decl] = {
        // local symbol table
        val ret = symbol_table_stack.reverse.collectFirst {
            case st if (st.get(name).isDefined) => st.get(name).get
        }
        if (ret.isDefined) ret else global_symbol_table.get(name)
    }

    def find_global_symbol(name: String): Option[Decl] = {
        global_symbol_table.get(name)
    }

    val context: Context = new Context()

    def enterblock(): Unit = {
        symbol_table_stack.push(Map())
        if (context.func.isDefined)
            context.func.get.params.foreach(param => {
                check_declared(param)
                add_symbol(param.paramname, param)
            })
    }

    def leaveblock(): Unit = {
        symbol_table_stack.pop()
    }

    def check_declared(ident: IdentExpr): TypeEnum = {
        val vardecl = find_symbol(ident.varname)
        val ok      = vardecl.isDefined
        if (!ok && (name_check | type_check)) semerror(ident, s"used undefined symbol \"${ident.varname}\"")
        ident.decl = vardecl.get    // bind the symbol with its declaration
        vardecl.get.decltype
    }

    def check_declared(decl: Decl): TypeEnum = {
        decl.decltype.baseType match {
            case TypeEnum.StructType(symbol) =>
                val ok = find_symbol(symbol).isDefined
                if (!ok && (name_check | type_check)) semerror(decl, s"used undefined symbol \"${symbol}\"")
            case _                           =>
        }
        decl.decltype
    }

    def check_array(expr: SubscriptExpr): TypeEnum = {
        val decl = find_symbol(expr.varname).get
        decl.decltype match {
            case TypeEnum.PointerType(subtype) => {
                if (!expr.member.isEmpty()) {
                    subtype match {
                        case TypeEnum.StructType(symbol) => {
                            val struct = find_symbol(symbol).get.asInstanceOf[StructDecl]
                            val member = struct.members.find(_.declname == expr.member)
                            if (!member.isDefined)
                                semerror(
                                    expr,
                                    s"struct type \"$symbol\" doesn't have a member named \"${expr.member}\""
                                )
                            member.get.decltype
                        }

                        case _ =>
                            semerror(
                                expr,
                                s"request for member \"${expr.member}\" in something not a structure or union"
                            )
                    }
                } else
                    subtype
            }
            case _ => semerror(expr, s"invalid indexing. variable ${decl.declname} is not declared as a pointer")
        }

    }

    def check_operation(expr: Expr): Unit = {
        expr match {
            case UnaryExpr(op, operand) => {
                operand match {
                    case VarExpr(varname)               => {
                        val decl = find_symbol(varname).get
                        decl.decltype match {
                            case TypeEnum.PointerType(subtype) =>
                                semerror(
                                    expr,
                                    s"pointer type variable \"${decl.declname}\" doesn't support operation \"$op\""
                                )

                            case _ =>
                        }
                    }
                    case ConstantExpr(constant: String) =>
                        semerror(expr, s"string literval doesn't support operation \"$op\"")
                    case _                              =>
                }
            }

            case BinaryExpr(op, lhs, rhs) => {
                if (op != BinaryOperator.NE && op != BinaryOperator.EQ) {
                    lhs match {
                        case CallExpr(callee, params)       => {
                            val proto = find_global_symbol(callee).get
                            proto.decltype match {
                                case TypeEnum.PointerType(subtype) =>
                                    semerror(
                                        expr,
                                        s"pointer type variable \"${proto.declname}\" doesn't support operation \"$op\""
                                    )

                                case _ =>
                            }
                        }
                        case VarExpr(varname)               => {
                            val decl = find_symbol(varname).get
                            decl.decltype match {
                                case TypeEnum.PointerType(subtype) =>
                                    semerror(
                                        expr,
                                        s"pointer type variable \"${decl.declname}\" doesn't support operation \"$op\""
                                    )

                                case _ =>
                            }
                        }
                        case ConstantExpr(constant: String) =>
                            semerror(expr, s"string literval doesn't support operation \"$op\"")

                        case _ =>
                    }
                    rhs match {
                        case CallExpr(callee, params)       => {
                            val proto = find_global_symbol(callee).get
                            proto.decltype match {
                                case TypeEnum.PointerType(subtype) =>
                                    semerror(
                                        expr,
                                        s"pointer type variable \"${proto.declname}\" doesn't support operation \"$op\""
                                    )

                                case _ =>
                            }
                        }
                        case VarExpr(varname)               => {
                            val decl = find_symbol(varname).get
                            decl.decltype match {
                                case TypeEnum.PointerType(subtype) =>
                                    semerror(
                                        expr,
                                        s"pointer type variable \"${decl.declname}\" doesn't support operation \"$op\""
                                    )

                                case _ =>
                            }
                        }
                        case ConstantExpr(constant: String) =>
                            semerror(expr, s"string literval doesn't support operation \"$op\"")

                        case _ =>
                    }
                }
            }
        }
    }

    def check_call(call: CallExpr): TypeEnum = {
        val func = find_symbol(call.callee)
        func match {
            case Some(proto: FunctionDecl) =>
                // !NOTE: comment out this check to support printf
                if (call.params.length != proto.params.length && call.callee != "printf")
                    semerror(
                        call,
                        s"Expect ${proto.params.length} arguments to call ${proto.funcname}, found ${call.params.length}"
                    )

            case _ => semerror(call, "Try to call an undefined function")
        }
        call.params.foreach(check_expr(_))
        func.get.decltype
    }

    def check_expr(expr: Expr): TypeEnum = {
        expr match {
            case e: SubscriptExpr   => {
                val ptr = check_declared(e);
                check_expr(e.subscript)
                if (type_check) check_array(e)
                else TypeEnum.IntType
            }
            case e: VarExpr         => check_declared(e)
            case e: UnaryExpr       => check_operation(e); check_expr(e.operand)
            case e: BinaryExpr      =>
                val lhs_type = check_expr(e.lhs);
                val rhs_type = check_expr(e.rhs);
                if (type_check) {
                    check_operation(e)
                }
                TypeEnum.IntType // binary operation always produce integer result in cigrid
            case e: CallExpr        => check_call(e)
            case e: ParenExpr       => check_expr(e.content)
            case e: NewExpr         => check_expr(e.size); TypeEnum.PointerType(e.decltype)
            case e: ConstantExpr[?] => {
                e.constant match {
                    case x: Int    => TypeEnum.IntType
                    case x: Char   => TypeEnum.CharType
                    case x: String => TypeEnum.PointerType(TypeEnum.CharType)
                    case _ => semerror(e, s"unknown constant type: ${e}")
                }
            }
            case e: NullExpr        => TypeEnum.VoidType // should only exist in return statement
            case _ => semerror(expr, s"unreachable case in check_expr(): $expr") // unreachable
        }
    }

    def get_struct_name(decl: Decl): Option[String] = {
        decl.decltype.baseType match {
            case TypeEnum.StructType(symbol) => Some(symbol)
            case _                           => None
        }
    }

    def is_type_compatible(ltype: TypeEnum, rtype: TypeEnum): Boolean = {
        ltype match {
            case TypeEnum.CharType     => rtype == TypeEnum.CharType || rtype == TypeEnum.IntType
            case TypeEnum.IntType      => rtype == TypeEnum.CharType || rtype == TypeEnum.IntType
            case _ if (ltype == rtype) => true
            case _                     => false
        }
    }

    def check_assign(lval: Expr, rval: Expr): Unit = {
        val lval_type = check_expr(lval)
        val rval_type = check_expr(rval)
        var ok        = is_type_compatible(lval_type, rval_type)
        if (lval_type.baseType != lval_type) {
            rval match {
                case ConstantExpr(constant: Int) => ok = (constant == 0) // assign null to pointer
                case _                           =>
            }
        }

        if (type_check && !ok) {
            semerror(lval, s"cannot assign a $rval_type value to a $lval_type variable")
        }
    }

    def check_stmt(stmt: Stmt): Unit = {
        stmt match {
            case DeclStmt(decllist)         => {
                add_symbol(decllist(0).declname, decllist(0))
                if (decllist(0).init_val != null) {
                    check_assign(VarExpr(decllist(0).declname), decllist(0).init_val)
                    check_expr(decllist(0).init_val)
                }
            }
            case AssignStmt(lvalue, rvalue) => {
                check_assign(lvalue, rvalue)
            }

            case ExprStmt(expr) => check_expr(expr)

            case WhileStmt(cond, loopbody) => {
                check_expr(cond)
                check_stmt(loopbody)
            }

            case ForStmt(initial, cond, increment, loopbody) => {
                enterblock()
                check_stmt(initial)
                check_expr(cond)
                check_stmt(loopbody)
                check_stmt(increment)
                leaveblock()
            }

            case IfStmt(cond, ifstmt, elsestmt) => {
                check_expr(cond)
                check_stmt(ifstmt)
                check_stmt(elsestmt)
            }

            case CompoundStmt(stmts) => {
                enterblock()
                stmts.foreach(check_stmt(_))
                leaveblock()
            }

            case DeleteStmt(varexpr) => {
                check_declared(varexpr)
            }

            case ReturnStmt(retval) => {
                val prototype = context.func.get.decltype
                val rettype   = check_expr(retval)
                if (type_check && !is_type_compatible(prototype, rettype))
                    semerror(stmt, s"unmatched type of return value. Expect $prototype, found $rettype")
            }
            case _                  =>
        }
    }

    def check(program: List[Decl]): Unit = {
        for (decl <- program) {
            decl match {
                case func:   FunctionDecl => {
                    // ! check if it has been declared before
                    val funcdecl = find_symbol(func.funcname)
                    if (type_check && funcdecl.isDefined) {
                        funcdecl.get match {
                            case FunctionDecl(specif, decltype, funcname, params, body) => {
                                if (func.params != params) semerror(func, "conflict function protype")
                                if (body != null || decltype != func.decltype)
                                    semerror(func, "conflict function protype")
                                global_symbol_table.update(funcname, func)
                            }
                            case _ => semerror(func, s"conflicting types for ${decl.declname}")
                        }
                    } else {
                        add_symbol(decl.declname, decl)
                    }
                    context.func = Some(func)
                    check_stmt(func.body)
                    context.func = None
                }
                case glbvar: VarDecl      => {
                    add_symbol(decl.declname, decl)
                }
                case struct: StructDecl   => {
                    add_symbol(decl.declname, decl)
                    enterblock()
                    struct.members.foreach { check_declared(_) }
                    leaveblock()
                }
                case _ => ???
            }
        }
    }
}
