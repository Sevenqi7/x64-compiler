package cigrid.ir.pass

import cigrid.ir._
import DominatorTree._

import scala.collection.mutable.Stack
import scala.collection.mutable.Set
import scala.collection.mutable.ListBuffer

// !NOTE: Pass optimization similar to LLVM. Curretnly only mem2reg is implemented.
object CigridPass {

    def renumber(fn: Function): Unit = {
        var ssa_id   = 0
        var block_id = 0
        fn.params.foreach(param => {
            param.setId(ssa_id)
            ssa_id += 1
        })
        // fn.bb_list.filterInPlace(!_.isEmpty)
        fn.bb_list.foreach(bb   => {
            bb.setName(s"${fn.name}.$block_id")
            block_id += 1
            bb.foreach { ir =>
                if (ir.valtype != IRTypeEnum.Void) {
                    ir.setId(ssa_id)
                    ssa_id += 1
                }
            }
        })
    }

    def mem2reg(module: Module): Unit = {
        def is_promotable(alloca: Instruction, fn: Function): Boolean = {
            if (!fn.use_map.get(alloca).isDefined)
                return true
            else {
                val uses = fn.use_map(alloca)
                uses.map {
                    case store:  StoreInst   => alloca != store.wdata
                    case load:   LoadInst    => true
                    case irinst: Instruction => false
                }.reduce(_ & _)
            }
        }

        module.functions
            .map(_._2).filter(!_.bb_list.isEmpty).foreach(fn => {
                val doms    = computeDominators(fn.bb_list)
                val domTree = buildDominatorTree(fn.bb_list)
                val df      = buildDominanceFrontier(fn.bb_list)

                // ! All alloca instruction should have beed prepended to the first basic block
                // ! before in the AST-IR Translator.
                if (!fn.bb_list.isEmpty) {
                    val promotable_list = fn.bb_list(0).collect { case x: AllocaInst => x }.filter(is_promotable(_, fn))
                    val inserted_phi    = collection.mutable.Map.from(fn.bb_list.map(bb => bb -> Set[PhiInst]()).toMap)
                    var iterate_done    = false
                    while (!iterate_done) {
                        var has_new_phi = false
                        fn.bb_list.foreach(block =>
                            df(block).foreach(frontier => {
                                promotable_list
                                    .filter(alloca =>
                                        block.exists {
                                            case store: StoreInst if store.waddr == alloca => true
                                            case phi:   PhiInst if phi.alloca == alloca    => true
                                            case _ => false
                                        }
                                    ).foreach { alloca =>
                                        if (!inserted_phi(frontier).exists(_.alloca == alloca)) {
                                            val phi = new PhiInst(alloca, List())
                                            phi.comment = alloca.toString()
                                            inserted_phi(frontier).add(phi)
                                            frontier.prepend(phi)
                                            has_new_phi = true
                                        }
                                    }
                            })
                        )
                        iterate_done = !has_new_phi
                    }
                    val alloca_val_map: Map[AllocaInst, Stack[Value]] = promotable_list
                        .map(alloca => {
                            val fstst    = fn.bb_list.flatten
                                .collect { case store: StoreInst =>
                                    store
                                }.find(_.waddr == alloca)
                            assert(fstst.isDefined)
                            val init_val = fstst.get.wdata
                            alloca -> Stack(init_val)
                        }).toMap

                    val block_ver_map   = collection.mutable.Map[BasicBlock, Map[Instruction, Value]]()
                    val traversed_block = collection.mutable.Set[BasicBlock]()

                    def rename_variable(bb: BasicBlock): Unit = {
                        val predecessors = bb.predecessor.map(_.asInstanceOf[BasicBlock])
                        if (traversed_block.contains(bb))
                            return

                        for (ir <- bb) {
                            ir match {
                                case store: StoreInst if (promotable_list.exists(_ == store.waddr)) =>
                                    alloca_val_map(store.waddr.asInstanceOf[AllocaInst]).push(store.wdata)
                                case phi:   PhiInst if (promotable_list.exists(_ == phi.alloca))    =>
                                    alloca_val_map(phi.alloca).push(phi)
                                case load:  LoadInst if (promotable_list.exists(_ == load.raddr))   =>
                                    val source  = promotable_list.find(_ == load.raddr).get
                                    if (alloca_val_map(source).isEmpty)
                                        println(source)
                                    val new_val = alloca_val_map(source).top
                                    for (use <- fn.use_map(load)) {
                                        val operands = use.getOperands()
                                        for (i <- operands.indices) {
                                            if (operands(i) == load) {
                                                use.replaceOperand(operands(i), new_val)
                                            }
                                        }
                                    }
                                case _ =>
                            }
                        }

                        traversed_block.add(bb)
                        block_ver_map.update(bb, alloca_val_map.map(m => (m._1, m._2.top)))
                        if (domTree.get(bb).isDefined) {
                            while (!domTree(bb).map(traversed_block(_)).reduce(_ & _)) {
                                for (leaf <- domTree(bb)) {
                                    rename_variable(leaf)
                                }
                            }
                        }

                        for (ir <- bb) {
                            ir match {
                                case store: StoreInst if (promotable_list.exists(_ == store.waddr)) =>
                                    val source = promotable_list.find(_ == store.waddr).get
                                    alloca_val_map(source).pop()
                                case phi:   PhiInst if (promotable_list.exists(_ == phi.alloca))    =>
                                    val source = promotable_list.find(_ == phi.alloca).get
                                    alloca_val_map(source).pop()
                                case _ =>
                            }
                        }
                    }

                    rename_variable(fn.bb_list(0))
                    // fn.bb_list.foreach { bb =>
                    //     println(bb.name + " " + df(bb).map(_.name))
                    //     if (df(bb).contains(bb))
                    //         println(bb.name)
                    // }

                    for (bb <- fn.bb_list) {
                        if (!bb.isEmpty) {
                            def is_deprecated(v: Definable): Boolean = {
                                v match {
                                    case alloca: AllocaInst if (promotable_list.contains(alloca))        =>
                                        true
                                    case store:  StoreInst if (promotable_list.exists(_ == store.waddr)) =>
                                        true
                                    case load:   LoadInst if (promotable_list.exists(_ == load.raddr))   =>
                                        true
                                    case _ => false
                                }
                            }
                            inserted_phi(bb).foreach(phi => {
                                val predecessors = bb.predecessor.map(_.asInstanceOf[BasicBlock])
                                val phi_args = predecessors.map(pred => (block_ver_map(pred)(phi.alloca), pred)).toList
                                phi.setPhiArgs(phi_args)
                            })
                            bb.filterInPlace(!is_deprecated(_))
                            bb.def_set.filterInPlace(!is_deprecated(_))
                            bb.use_set.filterInPlace(!is_deprecated(_))
                        }
                    }
                    renumber(fn)
                }
                fn.update_use_map()
            })
    }
}
