package cigrid.ir

import scala.collection.mutable.Map
import scala.collection.mutable.ListBuffer

import cigrid.ast._
import cigrid.ir.IRTypeEnum.fromAstType
import cigrid.backend.X64AsmInst

class Module {
    // IR relevance
    val globobj   = ListBuffer[GlobalObj]()
    val functions = Map[String, Function]()
    val globvars  = Map[String, GlobalVar]()
    
    // Assembly codes relevance
    val asmcodes = Map[Function, Map[Instruction, ListBuffer[X64AsmInst]]]()

    def dump_ir() : Unit = {
        assert(!globobj.isEmpty)
        globobj.map(g => g.toIrString() + "\n").foreach(println(_))
    }

    def dump_asm() : Unit = {
        if (functions.get("main").isDefined)
            println("\t\tglobal main")

        println("\t\tsection .data")
        globvars.foreach {
            case (name, value) => {
                value.init_val.intval match {
                    case int: Int    =>
                        println(s"${name}\t\tdd\t$int")
                    case str: String =>
                            println(s"${name}\t\tdb\t${str.map(_.toInt.toString()).reduce(_ ++ ", " ++ _)}, 0")
                    case _ =>   
                }
                
            }
        }   

        println("\t\tsection .text")
        globobj.collect{case f: Function => f}.foreach{
            fn =>
                if(fn.bb_list.isEmpty)
                    println(s"\t\textern $$${fn.name}")
                else {
                    println(s"${fn.name}: ")
                    val ir_asm_map = asmcodes(fn)
                    fn.bb_list.foreach{
                        bb => println(s"${bb.name}: ")
                        bb.foreach{
                            ir => 
                                ir_asm_map(ir).foreach(asm => println(asm.toPrettyString()))
                        }
                    }
                }
        }
    }
}

class ASTToIRTranslator {
    class IRTransContext {
        var cur_block:       Option[BasicBlock] = None
        var cur_func:        Option[Function]   = None
        private var var_map: Map[Decl, Value]   = Map()
        private var ssa_id:  Int                = 0
        private var literal_id: Int             = 0
        private val alloca_insts = ListBuffer[AllocaInst]()

        def append_inst(inst: Instruction): Unit = {
            assert(cur_block.isDefined)
            inst match {
                case alloca: AllocaInst => alloca_insts.append(alloca)
                case _ => cur_block.get.append_inst(inst)
            }
        }

        def append_block(block: BasicBlock): Unit = {
            if(!cur_func.get.bb_list.isEmpty && cur_func.get.bb_list.last.branch == null)
                cur_func.get.bb_list.last.set_branch(null, block, null)
            cur_func.get.bb_list.append(block)
        }

        def enterfunc(funcdecl: FunctionDecl, func: Function): Unit = {
            cur_func  = Some(func)
            cur_block = Some(new BasicBlock())
            alloca_insts.clear()
            for((paramdecl, param) <- funcdecl.params.zip(func.params)) {
                val alloca = new AllocaInst(param.paramtype)
                append_inst(alloca)
                append_inst(new StoreInst(param, alloca))
                record_var(paramdecl, alloca)
            }
            ssa_id = 0
        }

        def leavefunc(): Unit = {
            val params = cur_func.get.params
            append_block(cur_block.get)
            val bb_list = cur_func.get.bb_list.flatMap(_.toFlatList())
            // !Move AllocaInst to the front of function
            alloca_insts.reverse.foreach{i => 
                bb_list(0).prepend(i)
                bb_list(0).def_set.addAll(i.def_set)
                bb_list(0).use_set.remove(i)
            }
            params.foreach(p => 
                p.setId(ssa_id)
                ssa_id += 1    
            )
        
            bb_list.zipWithIndex.foreach { case (bb, index) =>
                bb.setName(s"${cur_func.get.name}.$index")
                bb.foreach { i =>
                    if(i.valtype != IRTypeEnum.Void){
                        i.setId(ssa_id)
                        ssa_id += 1
                    }
                }   
            }
            
            
            // !Insert a ret instruction for void function
            // TODO: Do this by checking CFG instead of traversing the entire function
            val has_ret = !bb_list.map(_.find(_.isInstanceOf[RetInst]).isDefined).reduce(_ || _)
            if(has_ret) {
                bb_list.last.append(new RetInst(null))
            }
            
            cur_func.get.bb_list = bb_list
            cur_func = None
            cur_block = None
        }

        def record_var(vardecl: VarDecl, address: Value): Unit = {
            assert(!var_map.get(vardecl).isDefined, s"There should only be one unique address for each VarDecl object, $vardecl")
            var_map += vardecl -> address
        }

        def locate_var(vardecl: Decl): Value = {
            val address = var_map.get(vardecl)
            if(address.isDefined) 
                return address.get
            val global = module.globvars.get(vardecl.declname)
            if(global.isDefined) return global.get
            assert(false, s"$vardecl not in map")
        }

        // !FIXME: Exception occurs when given an empty string
        def record_lieral_stirng(string: String) : GlobalVar = {
            val str = new GlobalVar(new Constant[String](string))
            str.setName(s"_STR_$literal_id")
            module.globvars += str.name -> str
            module.globobj.append(str)
            literal_id += 1
            str
        }

        def varmap_clear() : Unit = {
            var_map.clear()
        }
    }

    val module  = new Module
    val context = new IRTransContext

    def prepare_env() : Unit = {
        val clib_malloc = new Function(IRTypeEnum.Pointer, List(new Parameter(IRTypeEnum.I32)), ListBuffer())
        val clib_free = new Function(IRTypeEnum.Void, List(new Parameter(IRTypeEnum.Pointer)), ListBuffer())
        List(clib_free, clib_malloc).foreach(_.params.zipWithIndex.foreach{
            case (param, index) => param.setId(index)
        })
        clib_malloc.setName("malloc")
        clib_free.setName("free")
        module.functions += "malloc" -> clib_malloc
        module.functions += "free" -> clib_free
        module.globobj.appendAll(List(clib_malloc, clib_free))
    }

    //!NOTE: Implement logical compare operator by short-circuit
    def translate_logic_and(expr: BinaryExpr, block: BasicBlock): Instruction = {
        val next = new BasicBlock
        val exit = new BasicBlock
        
        val lhs = translate_expr(expr.lhs, block)
        val result_addr = new AllocaInst(IRTypeEnum.I1)
        context.append_inst(result_addr)
        val lhs_result = new ICmpInst(lhs, Constant[Int](0), Predicate.NE) 
        block.append_inst(lhs_result)
        block.append_inst(new StoreInst(lhs_result, result_addr))
        block.append_inst(new BrInst(lhs_result, next, exit))

        val rhs = translate_expr(expr.rhs, next)
        val rhs_result = new ICmpInst(rhs, Constant[Int](0), Predicate.NE)
        next.append_inst(rhs_result)
        next.append_inst(new StoreInst(rhs_result, result_addr))
        next.append_inst(new BrInst(exit))

        val result = new LoadInst(IRTypeEnum.I1, result_addr)
        block.in_blocks.appendAll(List(next, exit))
        block.set_branch(lhs_result, next, exit)

        result
    }

    def translate_logic_or(expr:BinaryExpr, block: BasicBlock): Instruction = {
        val next = new BasicBlock
        val exit = new BasicBlock
        
        val lhs = translate_expr(expr.lhs, block)
        val result_addr = new AllocaInst(IRTypeEnum.I1)
        context.append_inst(result_addr)
        val lhs_result = new ICmpInst(lhs, Constant[Int](0), Predicate.NE) 
        block.append_inst(lhs_result)
        block.append_inst(new StoreInst(lhs_result, result_addr))
        block.append_inst(new BrInst(lhs_result, exit, next))

        val rhs = translate_expr(expr.rhs, next)
        val rhs_result = new ICmpInst(rhs, Constant[Int](0), Predicate.NE)
        next.append_inst(rhs_result)
        next.append_inst(new StoreInst(rhs_result, result_addr))
        next.append_inst(new BrInst(exit))

        val result = new LoadInst(IRTypeEnum.I1, result_addr)
        block.in_blocks.appendAll(List(next, exit))
        block.set_branch(lhs_result, exit, next)
        result
    }

    def translate_binary_expr(expr: BinaryExpr, block: BasicBlock): Value = {
        var ret: Instruction = null
        expr.op match {
            case BinaryOperator.LAnd =>ret = translate_logic_and(expr, block)
            case BinaryOperator.LOr => ret = translate_logic_or(expr, block)
            case _ =>
                val lhs = translate_expr(expr.lhs, block)
                val rhs = translate_expr(expr.rhs, block)
                expr.op match {
                    case BinaryOperator.Add => ret = AddInst(lhs, rhs)
                    case BinaryOperator.Sub => ret = SubInst(lhs, rhs)
                    case BinaryOperator.Mul => ret = MulInst(lhs, rhs)
                    case BinaryOperator.Div => ret = SDivInst(lhs, rhs)
                    case BinaryOperator.Mod => ret = SRemInst(lhs, rhs)
                    case BinaryOperator.EQ  => ret = ICmpInst(lhs, rhs, Predicate.EQ)
                    case BinaryOperator.NE  => ret = ICmpInst(lhs, rhs, Predicate.NE)
                    case BinaryOperator.GE  => ret = ICmpInst(lhs, rhs, Predicate.SGE)
                    case BinaryOperator.GT  => ret = ICmpInst(lhs, rhs, Predicate.SGT)
                    case BinaryOperator.LE  => ret = ICmpInst(lhs, rhs, Predicate.SLE)
                    case BinaryOperator.LT  => ret = ICmpInst(lhs, rhs, Predicate.SLT)
                    case BinaryOperator.And => ret = AndInst(lhs, rhs)
                    case BinaryOperator.Or  => ret = OrInst(lhs, rhs) 
                    case BinaryOperator.Lsh => ret = ShlInst(lhs, rhs)
                    case BinaryOperator.Rsh => ret = AShrInst(lhs, rhs)
                    case _ => ???
                }
        }
        block.append_inst(ret)
        ret
    }

    def translate_unary_expr(expr: UnaryExpr, block: BasicBlock): Value = {
        var ret: Instruction = null
        val operand = translate_expr(expr.operand, block)
        expr.op match {
            case UnaryOperator.Neg =>
                ret = new SubInst(new Constant[Int](0), operand)
            case UnaryOperator.Inv =>
                ret = new XorInst(operand, new Constant[Int](-1))
            case UnaryOperator.Not =>
                ret = new ICmpInst(operand, new Constant[Int](0), Predicate.EQ)
            case null              => ???
        }
        block.append_inst(ret)
        ret
    }

    def translate_var_expr(expr: VarExpr, block: BasicBlock): Value = {
        val address   = context.locate_var(expr.decl)
        val width     = IRTypeEnum.fromAstType(expr.decl.decltype)
        val load_inst = new LoadInst(width, address)
        block.append_inst(load_inst)
        load_inst
    }

    def translate_call_expr(expr: CallExpr, block: BasicBlock): Value = {
        val proto     = module.functions(expr.callee)
        val params    = expr.params.map(translate_expr(_, block))
        val call_inst = new CallInst(proto, params)
        block.append_inst(call_inst)
        call_inst
    }

    def translate_subscript_expr(expr: SubscriptExpr, block: BasicBlock) : Value = {
        assert(expr.decl.decltype.isPointer())
        val address = context.locate_var(expr.decl)
        val index = translate_expr(expr.subscript, block)
        val elemtype = fromAstType(expr.decl.decltype.baseType)
        val getelemptr_inst = new GetElementPtrInst(elemtype, address, index)
        val load_inst = new LoadInst(elemtype, getelemptr_inst)
        block.append_inst(getelemptr_inst)
        block.append_inst(load_inst)
        load_inst
    }

    def translate_new_expr(expr: NewExpr, block: BasicBlock): Value = {
        val size = translate_expr(expr.size, block)
        val shifter = expr.decltype match {
            case TypeEnum.CharType => 1
            //!NOTE: currently int is treated as an 8-byte type to simplify code generation
            //! the operand size needs to be explicitly specified in x64. I really dont't like it :(
            case TypeEnum.IntType => 2
            case TypeEnum.PointerType(subtype) => 3
            case _ => ???
        }
        val byte_size = new ShlInst(size, Constant[Int](shifter))
        block.append_inst(byte_size)
        val malloc = module.functions("malloc")
        val call_inst = new CallInst(malloc, List(byte_size))
        block.append_inst(call_inst)
        call_inst
    }

    def translate_expr(expr: Expr, block: BasicBlock): Value = {
        expr match {
            case ConstantExpr(constant: Int)  => new Constant[Int](constant)
            case ConstantExpr(constant: Char) => new Constant[Char](constant)
            case ConstantExpr(constant: String) => context.record_lieral_stirng(constant)
            case e: BinaryExpr => translate_binary_expr(e, block)
            case e: VarExpr    => translate_var_expr(e, block)
            case e: ParenExpr  => translate_expr(e.content, block)
            case e: CallExpr   => translate_call_expr(e, block)
            case e: UnaryExpr  => translate_unary_expr(e, block)
            case e: NewExpr    => translate_new_expr(e, block)
            case e: SubscriptExpr => translate_subscript_expr(e, block)
            case _ => ???
        }
    }

    def translate_decl_stmt(declstmt: DeclStmt): Unit = {
        for (vardecl <- declstmt.decllist) {
            val allocatype = IRTypeEnum.fromAstType(vardecl.decltype)
            val address    = new AllocaInst(allocatype)
            context.append_inst(address)
            context.record_var(vardecl, address)
            if (vardecl.init_val != null) {
                val init_val = translate_expr(vardecl.init_val, context.cur_block.get)
                context.append_inst(new StoreInst(init_val, address))
            }
        }
    }

    def translate_assign_stmt(assignstmt: AssignStmt): Unit = {
        val rval = translate_expr(assignstmt.rvalue, context.cur_block.get)
        assignstmt.lvalue match {
            case varexpr: VarExpr => {
                val address = context.locate_var(varexpr.decl)
                context.append_inst(new StoreInst(rval, address))
            }
            case subexpr: SubscriptExpr => {
                val offset = translate_expr(subexpr.subscript, context.cur_block.get)
                val proto = context.locate_var(subexpr.decl)
                val base = new LoadInst(IRTypeEnum.Pointer, proto)
                val elemtype = fromAstType(subexpr.decl.decltype.baseType)
                context.append_inst(base)
                val address = new GetElementPtrInst(elemtype, base, offset)
                context.append_inst(address)
                context.append_inst(new StoreInst(rval, address))
            }
            case _ => ???
        }
    }

    def translate_if_stmt(ifstmt: IfStmt): Unit = {
        val cond        = translate_expr(ifstmt.cond, context.cur_block.get)
        val branch_if   = new BasicBlock
        val branch_exit = new BasicBlock
        val branch_else = if (ifstmt.elsestmt != null) Some(new BasicBlock) else None
        if (branch_else.isDefined){
            context.append_inst(new BrInst(cond, branch_if, branch_else.get))
            branch_else.get.set_branch(null, branch_exit, null)
            context.cur_block.get.set_branch(cond, branch_if, branch_else.get)
        }
        else{
            context.append_inst(new BrInst(cond, branch_if, branch_exit))
            context.cur_block.get.set_branch(cond, branch_if, branch_exit)
        }
        
        context.append_block(context.cur_block.get)
        context.cur_block = Some(branch_if)
        translate_stmt(ifstmt.ifstmt)
        context.cur_block.get.set_branch(null, branch_exit, null)
        context.append_inst(new BrInst(branch_exit))
        context.append_block(context.cur_block.get)
        if (branch_else.isDefined) {
            context.cur_block = branch_else
            translate_stmt(ifstmt.elsestmt)
            context.append_inst(new BrInst(branch_exit))
            context.append_block(context.cur_block.get)
        }
        context.cur_block = Some(branch_exit)
    }

    def translate_while_stmt(whilestmt: WhileStmt): Unit = {
        val loop_entry = new BasicBlock
        var loop_body  = new BasicBlock
        val loop_exit  = new BasicBlock
        val prev_block = context.cur_block.get
        
        context.cur_block = Some(loop_entry)
        context.append_block(prev_block)
        val condition = translate_expr(whilestmt.cond, loop_entry)
        loop_entry.set_branch(condition, loop_body, loop_exit)
        loop_entry.append_inst(new BrInst(condition, loop_body, loop_exit))
        context.append_block(loop_entry)

        context.cur_block = Some(loop_body)
        translate_stmt(whilestmt.loopbody)
        loop_body         = context.cur_block.get

        loop_body.append_inst(new BrInst(loop_entry))
        loop_body.set_branch(null, loop_entry, null)
        context.append_block(loop_body)
        context.cur_block = Some(loop_exit)
    }

    def translate_for_stmt(forstmt: ForStmt) : Unit = {
        val loop_entry = new BasicBlock
        var loop_body  = new BasicBlock
        val loop_exit  = new BasicBlock
        val prev_block = context.cur_block.get

        translate_stmt(forstmt.initial)
        context.append_block(prev_block)
        val condition = translate_expr(forstmt.cond, loop_entry)
        loop_entry.set_branch(condition, loop_body, loop_exit)
        loop_entry.append_inst(new BrInst(condition, loop_body, loop_exit))

        context.cur_block = Some(loop_body)
        translate_stmt(forstmt.loopbody)
        loop_body         = context.cur_block.get
        translate_stmt(forstmt.increment)
        loop_body.append_inst(new BrInst(loop_entry))

        context.append_block(loop_entry)
        context.append_block(loop_body)
        context.cur_block = Some(loop_exit)
    }

    def translate_return_stmt(retstmt: ReturnStmt): Unit = {
        val retval = translate_expr(retstmt.retval, context.cur_block.get)
        context.append_inst(new RetInst(retval))
    }

    def translate_delete_stmt(deletestmt: DeleteStmt) : Unit = {
        val vardecl = deletestmt.varexpr.decl
        val address = context.locate_var(vardecl)
        val free = module.functions("free")
        context.append_inst(new CallInst(free, List(address)))
    }

    def translate_stmt(stmt: Stmt): Unit = {
        stmt match {
            case retstmt:    ReturnStmt   => translate_return_stmt(retstmt)
            case declstmt:   DeclStmt     => translate_decl_stmt(declstmt)
            case assignstmt: AssignStmt   => translate_assign_stmt(assignstmt)
            case exprstmt:   ExprStmt     => translate_expr(exprstmt.expr, context.cur_block.get)
            case ifstmt:     IfStmt       => translate_if_stmt(ifstmt)
            case whilestmt:  WhileStmt    => translate_while_stmt(whilestmt)
            case forstmt:    ForStmt      => translate_for_stmt(forstmt)
            case codeblock:  CompoundStmt => codeblock.stmts.foreach(translate_stmt(_))
            case deletestmt: DeleteStmt => translate_delete_stmt(deletestmt)
            case _ => assert(false, s"uninplemented type of translation: $stmt")
        }
    }

    def translate_function(funcdecl: FunctionDecl): Unit = {
        assert(funcdecl.body != null || funcdecl.specif == DeclSpecifier.Extern)
        context.varmap_clear()
        val rettype = IRTypeEnum.fromAstType(funcdecl.decltype)
        val params  = funcdecl.params.zipWithIndex.map {
            case (param, index) => {
                val paramtype = IRTypeEnum.fromAstType(param.decltype)
                val ret = new Parameter(paramtype)
                ret.setName(param.paramname)
                ret.setId(index)
                ret
            }
        }
        val fn      = new Function(rettype, params, ListBuffer())
        fn.setName(funcdecl.funcname)
        module.functions += (funcdecl.funcname -> fn)
        if (funcdecl.body != null) {
            context.enterfunc(funcdecl, fn)
            funcdecl.body.stmts.foreach(translate_stmt(_))
            context.leavefunc()
        }
        fn.update_use_map()
        module.globobj.append(fn)
    }

    def translate_vardecl(vardecl: VarDecl): Unit = {
        vardecl match {
            case globvar: GlobalVarDecl => 
                vardecl.init_val match {
                    case ConstantExpr(constant: Int) => 
                        val initial = Constant[Int](constant)
                        val globvar = new GlobalVar(initial)
                        module.globvars += (vardecl.declname -> globvar)
                        module.globobj.append(globvar)
                        globvar.setName(vardecl.varname)
                        context.record_var(vardecl, globvar)
                    case ConstantExpr(constant: String) =>
                        val initial = Constant[String](constant)
                        val globvar = new GlobalVar(initial)
                        module.globvars += (vardecl.declname -> globvar)
                        module.globobj.append(globvar)
                        globvar.setName(vardecl.varname)
                        context.record_var(vardecl, globvar)
                    case _ => ???
                }
            case globptr: GlobalPtrDecl => ???
            case _ => ???
        }
    }

    // TODO: translate struct
    def translate_struct(struct: StructDecl): Unit = {
        ???
    }

    def translate(glob_decls: List[Decl]): Module = {
        prepare_env()
        glob_decls.foreach {
            case func:    FunctionDecl  => translate_function(func)
            case globvar: GlobalVarDecl => translate_vardecl(globvar)
            case struct:  StructDecl    => translate_struct(struct)
        }
        module
    }
}
