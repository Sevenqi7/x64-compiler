package cigrid.ast

import scala.collection.mutable.Stack
import scala.collection.mutable.Queue
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.Map

// import ConstantType._
import TokenEnum._
import Parser._

class ParseException(token: Token, msg: String) extends Exception(msg) {
    val error_token = token
}

object Parser {
    def parseerror(token: Token, msg: String)                  = throw new ParseException(token, msg)
    def parseerrorif(cond: Boolean, token: Token, msg: String) = if (cond) throw new ParseException(token, msg)

    def is_cmtok(token: Token): Boolean = {
        token == TK_COMMENT || token == TK_MLCOMMENT
    }

    def tok2binop(token: Token): BinaryOperator = {
        token.id match {
            case TK_ADD  => BinaryOperator.Add
            case TK_SUB  => BinaryOperator.Sub
            case TK_MUL  => BinaryOperator.Mul
            case TK_DIV  => BinaryOperator.Div
            case TK_MOD  => BinaryOperator.Mod
            case TK_LSH  => BinaryOperator.Lsh
            case TK_RSH  => BinaryOperator.Rsh
            case TK_LE   => BinaryOperator.LE
            case TK_GT   => BinaryOperator.GT
            case TK_LT   => BinaryOperator.LT
            case TK_GE   => BinaryOperator.GE
            case TK_EQ   => BinaryOperator.EQ
            case TK_NE   => BinaryOperator.NE
            case TK_AND  => BinaryOperator.And
            case TK_OR   => BinaryOperator.Or
            case TK_LAND => BinaryOperator.LAnd
            case TK_LOR  => BinaryOperator.LOr
            case TK_ASS  => BinaryOperator.Assign
            case _       => parseerror(token, s"expect binary operator, found token: ${token.id}")
        }
    }

    def tok2type(token: Token): TypeEnum = {
        token.id match {
            case TK_INT   => TypeEnum.IntType
            case TK_CHAR  => TypeEnum.CharType
            case TK_FLOAT => TypeEnum.FloatType
            case TK_VOID  => TypeEnum.VoidType
            case _        => parseerror(token, s"expect type, found token: ${token.id}")
        }
    }
}

class Parser(init_lexer: Lexer) {
    var cur_func: Option[FunctionDecl] = None

    private val lexer:     Lexer = init_lexer
    private var token:     Token = {
        var ret = init_lexer.lex_token()
        while (is_cmtok(ret) && ret != TK_NONE) ret = init_lexer.lex_token()
        ret
    }
    private var nexttoken: Token = {
        var ret = init_lexer.lex_token()
        while (is_cmtok(ret) && ret != TK_NONE) ret = init_lexer.lex_token()
        ret
    }

    private val symble_table_stack  = Stack[Map[String, Decl]]()
    private val global_symble_table = Map[String, Decl]()

    def expect(predict: TokenEnum, msg: String): Boolean = {
        if (token == predict) {
            next()
            true
        } else parseerror(token, msg)
    }

    def next(): Unit = {
        token         = nexttoken
        nexttoken     = lexer.lex_token()
        while (is_cmtok(nexttoken) && nexttoken != TK_NONE)
            nexttoken = lexer.lex_token()
        // parseerrorif(token == TK_NONE, "Unexpected EOF")
    }

    def nextif(predict: TokenEnum): Boolean = {
        if (token == predict) {
            next()
            true
        } else false
    }

    def nextif(set: List[TokenEnum]): Boolean = {
        if (set.exists(token == _)) {
            next()
            true
        } else false
    }

    def ifnext(predict: TokenEnum): Boolean = {
        nexttoken == predict
    }

    def ifnext(set: List[TokenEnum]): Boolean = {
        set.exists(nexttoken == _)
    }

    def ifnow(predict: TokenEnum): Boolean = {
        token == predict
    }

    def ifnow(set: List[TokenEnum]): Boolean = {
        set.exists(token == _)
    }

    def parse_decl_type(): TypeEnum = {
        var ret: TypeEnum = null
        token.id match {
            case TK_IDENT => ret = TypeEnum.StructType(token.detail)
            case _        => ret = tok2type(token)
        }
        next()
        while (nextif(TK_MUL)) ret = TypeEnum.PointerType(ret)
        ret
    }

    def parse_expr(): Expr = {
        // parse_comma_expr()
        parse_binary_expr()
    }

    def parse_unary_expr(): Expr = {
        var op:  UnaryOperator = null
        var ret: Expr          = null
        val line = token.line
        token.id match {
            case TK_SUB => op = UnaryOperator.Neg
            case TK_NOT => op = UnaryOperator.Not
            case TK_INV => op = UnaryOperator.Inv
            case _      =>
        }
        if (op != null) {
            next()
            ret = UnaryExpr(op, parse_unary_expr())
        } else ret = parse_primary_expr()

        ret.source_line = line
        ret
    }

    def parse_call_expr(): CallExpr = {
        val callee = token.detail
        val params = ListBuffer[Expr]()
        next() // parse IDENT
        next() // parse '('
        while (token != TK_RPAREN) {
            params.append(parse_binary_expr())
            nextif(TK_COMMA)
        }
        expect(TK_RPAREN, "expect ')' after arguments list")
        CallExpr(callee, params.toList)
    }

    // ! Primary exprssions include constants, identifier and expression within a pair of parenesses
    def parse_primary_expr(): Expr = {
        var ret: Expr = null
        val line = token.line
        token.id match {
            case TK_IDENT if (ifnext(TK_LPAREN))   => ret = parse_call_expr()
            case TK_IDENT if (ifnext(TK_LBRACKET)) => {
                val arrname = token.detail
                next() // parse TK_IDENT
                next() // parse '['
                val subscript = parse_expr()
                expect(TK_RBRACKET, "expect ']' after subscript expression")
                val member    = if (nextif(TK_DOT)) {
                    val ret = token.detail
                    next()
                    ret
                } else ""
                ret = SubscriptExpr(arrname, subscript, member)
            }

            case TK_IDENT => {
                ret = VarExpr(token.detail)
                next()
            }
            case TK_NEW   => ret = parse_new_expr();
            case TK_INTVAL if (token.detail.startsWith("0x") || token.detail.startsWith("0X")) =>
                ret = ConstantExpr[Int](Integer.parseInt(token.detail.drop(2), 16)); next()
            case TK_INTVAL => ret = ConstantExpr[Int](token.detail.toInt); next()
            case TK_FLTVAL => ret = ConstantExpr[Float](token.detail.toFloat); next()
            case TK_CHVAL  => ret = ConstantExpr[Char](token.detail(1)); next()
            case TK_STRING => ret = ConstantExpr[String](token.detail.drop(1).dropRight(1)); next()
            case TK_LPAREN => {
                next()
                ret = ParenExpr(parse_expr())
                expect(TK_RPAREN, "expect ')' after expression")
            }

            // case TK_SEMICOLON => ret = NullExpr()
            case _            => parseerror(token, s"Expect expressions, found unknown ${token.detail}")
        }

        ret.source_line = line
        ret
    }

    // ! Note that this function return with Expr type (not BinaryExpr)
    // ! Since it also parse the expression which has no binary operator
    // ! e.g. a single UnaryExpr or ConstantExpr like '!b' or '3'
    // ! It actually need a better name, but I have not thought about it yet
    def parse_binary_expr(): Expr = {
        val opqueue         = Queue[BinaryOperator]()
        val exprqueue       = Queue[Expr]()
        val opstack         = Stack[BinaryOperator]()
        var exprstack       = Stack[Expr]()
        val line            = token.line
        val fstexpr         = parse_unary_expr()
        val exprTerminators = List(TK_SEMICOLON, TK_COMMA, TK_RPAREN, TK_RBRACE, TK_RBRACKET, TK_NONE)

        if (exprTerminators.exists(token == _))
            return fstexpr

        exprqueue.enqueue(fstexpr)
        while (!exprTerminators.exists(token == _)) {
            val op   = tok2binop(token)
            opqueue.enqueue(op)
            next()
            val expr = parse_unary_expr()
            expr match {
                case NullExpr() => parseerror(token, s"expect expression after '$op'")
                case _          => exprqueue.enqueue(expr)
            }
        }

        val expr_index = 0
        exprstack.push(exprqueue.dequeue())
        while (!opqueue.isEmpty) {
            def prev_op = if (opstack.isEmpty) BinaryOperator.LOWEST_PRIO else opstack.top

            val op = opqueue.dequeue()
            if ((op.prio < prev_op.prio)) {
                exprstack.push(exprqueue.dequeue())
                opstack.push(op)
            } else {
                while (op.prio >= prev_op.prio) {
                    val rhs = exprstack.pop()
                    val lhs = exprstack.pop()
                    exprstack.push(BinaryExpr(opstack.pop(), lhs, rhs))
                }
                exprstack.push(exprqueue.dequeue())
                opstack.push(op)
            }
        }

        while (!opstack.isEmpty) {
            val rhs = exprstack.pop()
            val lhs = exprstack.pop()
            val op  = opstack.pop()
            exprstack.push(BinaryExpr(op, lhs, rhs))
        }
        assert(exprstack.size == 1, exprstack.toList)
        val ret = exprstack.top
        ret.source_line = line
        ret
    }

    // ! Alternative way to parse binary expressions with precedence climbing
    // def parse_binary_expr(prio: Int = 99): Expr = {
    //     var ret: Expr = parse_unary_expr()
    //     val exprTerminators = List(TK_SEMICOLON, TK_COMMA, TK_RPAREN, TK_RBRACE, TK_NONE)
    //     if (exprTerminators.exists(token == _))
    //         return ret
    //     else {
    //         var op = tok2binop(token)
    //         while (op.prio < prio) {
    //             next()
    //             val rhs = parse_binary_expr(op.prio)
    //             assert(op != BinaryOperator.Assign)
    //             ret = BinaryExpr(op, ret, rhs)
    //             if (exprTerminators.exists(token == _))
    //                 return ret
    //             op = tok2binop(token)
    //         }
    //     }
    //     ret
    // }

    def parse_comma_expr(): Expr = {
        val line     = token.line
        val fstexpr  = parse_binary_expr()
        val exprlist = ListBuffer[Expr](fstexpr)
        while (ifnext(TK_COMMA)) {
            exprlist.append(parse_binary_expr())
        }
        if (exprlist.size == 1) {
            fstexpr.source_line = line
            fstexpr
        } else {
            assert(false, "cigrid seems to not have comma expression")
            // CommaExpr(exprlist.toList)
        }
    }

    def parse_new_expr(): NewExpr = {
        assert(token == TK_NEW)
        val line     = token.line
        next()
        val decltype = parse_decl_type()
        expect(TK_LBRACKET, "a 'new' expression must specify the size of the array")
        val size     = parse_expr()
        expect(TK_RBRACKET, "expect ']' at the end of 'new' expression")
        val ret      = NewExpr(decltype, size)
        ret.source_line = line
        ret
    }

    def parse_stmt(): Stmt = {
        var ret: Stmt = null
        val line = token.line
        token.id match {
            case TK_SEMICOLON => ret = NullStmt(); next()
            case TK_IF        => ret = parse_if_stmt()
            case TK_WHILE     => ret = parse_while_stmt()
            case TK_FOR       => ret = parse_for_stmt()
            case TK_BREAK     => ret = parse_break_stmt()
            case TK_RETURN    => ret = parse_return_stmt()
            case TK_LBRACE    => ret = parse_block()
            case TK_INT       => ret = parse_decl_stmt()
            case TK_FLOAT     => ret = parse_decl_stmt()
            case TK_CHAR      => ret = parse_decl_stmt()
            case TK_VOID      => ret = parse_decl_stmt()
            case TK_DELETE    => ret = parse_delete_stmt()

            case TK_IDENT if (ifnext(List(TK_ASS, TK_INC, TK_DEC, TK_LBRACKET))) => {
                ret = parse_assign_stmt()
                expect(TK_SEMICOLON, "expect ';' after statement")
            }

            // struct
            case TK_IDENT if (ifnext(TK_MUL))                                    => {
                ret = parse_decl_stmt()
            }
            case _                                                               =>
                ret = ExprStmt(parse_expr())
                expect(TK_SEMICOLON, "expect ';' after expressions")
        }
        ret.source_line = line
        ret
    }

    def parse_vardef(decltype: TypeEnum, declspecif: DeclSpecifier = DeclSpecifier.NoSpec): VarDecl = {
        val is_array = nextif(TK_MUL)
        val varname  = token.detail
        val line     = token.line
        var ret: VarDecl = null
        expect(TK_IDENT, "expect identifier")
        if (is_array) {
            if (cur_func.isDefined) {
                expect(TK_ASS, "An array must be created with 'new' expression in cigrid")
                ret = LocalPtrDecl(decltype, varname, parse_primary_expr())
            } else
                ret = GlobalPtrDecl(decltype, varname, parse_primary_expr())
        } else if (cur_func.isDefined) {
            // local variable
            if (nextif(TK_ASS)) ret = LocalVarDecl(declspecif, decltype, varname, parse_binary_expr())
            else ret                = LocalVarDecl(declspecif, decltype, varname)
        } else {
            if (nextif(TK_ASS)) ret = GlobalVarDecl(declspecif, decltype, varname, parse_binary_expr())
            else ret                = GlobalVarDecl(declspecif, decltype, varname)
        }
        ret.source_line = line
        ret
    }

    def parse_struct_decl(): StructDecl = {
        assert(token == TK_STRUCT)
        next()
        val structname = token.detail
        expect(TK_IDENT, "expect identifier after struct")
        expect(TK_LBRACE, "expect '{' before field definition")
        val members    = ListBuffer[VarDecl]()
        while (!nextif(List(TK_RBRACE, TK_NONE))) {
            val decltype = parse_decl_type()
            members.append(parse_vardef(decltype))
            expect(TK_SEMICOLON, "expect ';' after each field of struct")
        }
        expect(TK_SEMICOLON, "expect ';' after struct declaration")
        StructDecl(structname, members.toList)
    }

    // ! varassign
    def parse_decl_stmt(): Stmt = {
        val line = token.line
        if (token == TK_IDENT && !ifnext(TK_MUL)) {
            val ret = parse_assign_stmt()
            expect(TK_SEMICOLON, "expect ';' after variable declaration")
            ret.source_line = line
            ret
        } else {
            val decltype = parse_decl_type()
            val decllist = ListBuffer[VarDecl]()
            // ! Function declaration in function is not supported
            decllist.append(parse_vardef(decltype))
            while (ifnext(TK_IDENT) && nextif(TK_COMMA)) decllist.append(parse_vardef(decltype))
            parseerrorif(token != TK_SEMICOLON || decllist.isEmpty, token, "expect ident or '('")
            expect(TK_SEMICOLON, "expect ';' after variable declaration")
            val ret      = DeclStmt(decllist.toList)
            ret.source_line = line
            ret
        }
    }

    // ! This function doesn't consume ';', since it could also be the last statement of for loop
    def parse_assign_stmt(): Stmt = {
        assert(token == TK_IDENT)
        assert(ifnext(List(TK_ASS, TK_INC, TK_DEC, TK_LBRACKET, TK_LPAREN)))

        var ret: AssignStmt = null
        val line     = token.line
        val lvalname = token.detail
        if (ifnext(TK_LPAREN)) return ExprStmt(parse_call_expr())

        val decl = LocalVarDecl(DeclSpecifier.NoSpec, TypeEnum.IntType, lvalname, null)
        next() // parse TK_IDENT
        token.id match {
            case TK_LBRACKET => {
                next()
                val subscript = parse_expr()
                expect(TK_RBRACKET, "expect ']' after subscript")
                val member    = if (nextif(TK_DOT)) {
                    val ret = token.detail
                    next()
                    ret
                } else ""
                val lval      = SubscriptExpr(lvalname, subscript, member)
                var rval: Expr = null
                token.id match {
                    case TK_ASS => next(); rval = parse_expr()
                    case TK_INC => next(); rval = BinaryExpr(BinaryOperator.Add, lval, ConstantExpr[Int](1))
                    case TK_DEC => next(); rval = BinaryExpr(BinaryOperator.Sub, lval, ConstantExpr[Int](1))
                    case _      =>
                        parseerror(
                            token,
                            "standalone subscript expression is not allowed in cigrid, expect an assignment"
                        )
                }
                ret = AssignStmt(lval, rval)
            }

            case TK_ASS => {
                val lval = VarExpr(lvalname)
                next() // parse '='
                val rval = parse_expr()
                ret = AssignStmt(lval, rval)
            }

            case _ => {
                val lval = VarExpr(lvalname)
                val op   = if (token == TK_INC) BinaryOperator.Add else BinaryOperator.Sub
                val rval = BinaryExpr(op, lval, ConstantExpr[Int](1))
                ret = AssignStmt(lval, rval)
                next() // parse '++' '--'
            }
        }
        ret.source_line = line
        ret
    }

    def parse_if_stmt(): IfStmt = {
        val line     = token.line
        assert(token == TK_IF)
        next()
        parseerrorif(!nextif(TK_LPAREN), token, "expect '(' for branch condition")
        val cond     = parse_binary_expr()
        parseerrorif(!nextif(TK_RPAREN), token, "expect ')' after condition expression")
        val ifstmt   = parse_stmt()
        val elsestmt = if (nextif(TK_ELSE)) parse_stmt() else null
        val ret      = IfStmt(cond, ifstmt, elsestmt)
        ret.source_line = line
        ret
    }

    def parse_while_stmt(): WhileStmt = {
        assert(token == TK_WHILE)
        assert(cur_func != null)
        val line = token.line
        next()
        expect(TK_LPAREN, "expect condition for while statement")
        val cond = parse_expr()
        expect(TK_RPAREN, "unclosing parenthesis")
        val ret  = WhileStmt(cond, null)
        ret.loopbody    = parse_stmt()
        ret.loopbody match {
            case NullStmt() => parseerror(token, "empty loop body is not allowed in cigrid")
            case _          =>
        }
        ret.source_line = line
        ret
    }

    def parse_for_stmt(): ForStmt = {
        assert(token == TK_FOR)
        assert(cur_func != null)
        val line = token.line
        next()

        val line_begin = token.line
        var ret: ForStmt = null
        expect(TK_LPAREN, "expect condition for for loop")
        val initial   = parse_decl_stmt()
        val cond      = parse_expr()
        expect(TK_SEMICOLON, "expect ';' after condition in for loop")
        val increment = parse_assign_stmt()
        val line_end  = token.line
        expect(TK_RPAREN, "expect ')' after loopbody")
        parseerrorif(line_begin != line_end, token, "control section of for loop should be within one line")
        val loopbody  = parse_stmt()
        ret             = ForStmt(initial, cond, increment, loopbody)
        ret.source_line = line
        ret
    }

    def parse_break_stmt(): BreakStmt = {
        val line = token.line
        assert(token == TK_BREAK)
        next()
        expect(TK_SEMICOLON, "expect ';' after break statement")
        val ret  = BreakStmt()
        ret.source_line = line
        ret
    }

    def parse_return_stmt(): ReturnStmt = {
        val line = token.line
        assert(token == TK_RETURN)
        parseerrorif(cur_func == null, token, "expect a function to return from")
        // TODO: type checking
        next()
        val ret  = ReturnStmt(parse_expr())
        ret.source_line = line
        expect(TK_SEMICOLON, "expect ';' after return statement")
        ret
    }

    def parse_delete_stmt(): DeleteStmt = {
        assert(token == TK_DELETE)
        val line_begin = lexer.line
        next()
        expect(TK_LBRACKET, "expect '[' after delete")
        expect(TK_RBRACKET, "expect ']' after delete")
        parseerrorif(token != TK_IDENT, token, "only an identifier could be deleted")
        val ident      = token.detail
        val line_end   = lexer.line
        parseerrorif(line_begin != line_end, token, "delete statement should be within one line")
        next()
        val ret        = DeleteStmt(VarExpr(ident))
        expect(TK_SEMICOLON, "expect ';' after statement")
        ret.source_line = line_begin
        ret
    }

    def parse_block(): CompoundStmt = {
        val stmtlist = ListBuffer[Stmt]()
        assert(token == TK_LBRACE)
        next()
        while (token != TK_RBRACE) stmtlist.append(parse_stmt())
        next()
        CompoundStmt(stmtlist.toList)
    }

    def parse_func_params(): List[ParamVarDecl] = {
        val paramlist = ListBuffer[ParamVarDecl]()
        assert(token == TK_LPAREN)
        next()
        while (token != TK_RPAREN) {
            val line      = token.line
            val decltype  = parse_decl_type()
            // ! anonymous parameter is not supported
            val paramname = token.detail
            expect(TK_IDENT, "anonymous parameter is not supported")
            val param     = ParamVarDecl(decltype, paramname)
            param.source_line = line
            paramlist.append(param)
            nextif(TK_COMMA)
        }
        paramlist.toList
    }

    def parse_func_decl(decltype: TypeEnum, declspecif: DeclSpecifier = DeclSpecifier.NoSpec): FunctionDecl = {
        assert(token == TK_IDENT)
        var ret: FunctionDecl = null
        val line     = token.line
        val funcname = token.detail
        next()
        assert(token == TK_LPAREN)
        val params   = parse_func_params()
        expect(TK_RPAREN, "expect ')' after parameters")
        ret             = FunctionDecl(declspecif, decltype, funcname, params, null)
        cur_func        = Some(ret)
        token.id match {
            // ! Declaration without implementation
            case TK_SEMICOLON => {
                next()
            }
            case TK_LBRACE    => {
                ret.body = parse_block()
            }

            case _ => parseerror(token, "expect function body or ';'")
        }
        cur_func        = None
        ret.source_line = line
        ret
    }

    def parse_global_decl(): List[Decl] = {
        assert(symble_table_stack.isEmpty)
        val global_decls = ListBuffer[Decl]()
        while (token != TK_NONE) {
            val declspecif = if (nextif(TK_EXTERN)) DeclSpecifier.Extern else DeclSpecifier.NoSpec
            if (token == TK_STRUCT)
                global_decls.append(parse_struct_decl())
            else {
                val decltype = parse_decl_type()
                nexttoken.id match {
                    // global function
                    case TK_LPAREN => global_decls.append(parse_func_decl(decltype, declspecif))
                    // global variable
                    case _         =>
                        global_decls.append(parse_vardef(decltype, declspecif))
                        expect(TK_SEMICOLON, "expect ';' after global symbol declaration")
                }
            }
        }
        global_decls.toList
    }

    def parse(): List[Decl] = {
        parse_global_decl()
    }
}
