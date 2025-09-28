package cigrid.backend

import scala.collection.mutable.Set
import scala.collection.mutable.Map
import scala.collection.mutable.SortedMap
import scala.collection.mutable.ListBuffer

import cigrid.ir._
import cigrid.CigridMain.liveness
import cigrid.backend.X64GeneralRegs.gprarglist
import cigrid.CigridMain

object Tabulator {
    def format(table: Seq[Seq[Any]]) = table match {
        case Seq() => ""
        case _     =>
            val sizes = for (row <- table) yield (for (cell <- row) yield if (cell == null) 0 else cell.toString.length)
            val colSizes = for (col <- sizes.transpose) yield col.max
            val rows     = for (row <- table) yield formatRow(row, colSizes)
            formatRows(rowSeparator(colSizes), rows)
    }

    def formatRows(rowSeparator: String, rows: Seq[String]): String = (rowSeparator ::
        rows.head ::
        rowSeparator ::
        rows.tail.toList :::
        rowSeparator ::
        List()).mkString("\n")

    def formatRow(row: Seq[Any], colSizes: Seq[Int]) = {
        val cells =
            (for ((item, size) <- row.zip(colSizes)) yield if (size == 0) "" else ("%" + size + "s").format(item))
        cells.mkString("|", "|", "|")
    }

    def rowSeparator(colSizes: Seq[Int]) = colSizes.map { "-" * _ }.mkString("+", "+", "+")
}

class Liveness(val node: CFGNode) {
    val live_in  = Set[Definable]()
    val live_out = Set[Definable]()
}

object Liveness {

    val BLOCK_LEVEL = 0
    val IR_LEVEL    = 1
    val ASM_LEVEL   = 2

    def analyse(
        fn:              Function,
        ir_asm_map:      Map[Instruction, ListBuffer[X64AsmInst]],
        reg_alloc_table: Map[Value, X64Register],
        level:           Int
      ): List[(String, Liveness)] = {

        val bb_lvness     = ListBuffer.from(fn.bb_list.map(bb => (bb.name, Liveness(bb), false)))
        val bb_lvness_map = bb_lvness.map(lv => lv._2.node -> lv._2).toMap
        fn.params.foreach(bb_lvness_map(fn.bb_list(0)).live_in.add(_))
        def is_ok()       = bb_lvness.map(_._3).reduce(_ & _)
        while (!is_ok()) {
            bb_lvness.zipWithIndex.foreach {
                case (lv, i) => {
                    val prev_in  = lv._2.live_in.toSet
                    val prev_out = lv._2.live_out.toSet
                    lv._2.live_out.clear()
                    lv._2.node.successor.foreach(n => lv._2.live_out ++= bb_lvness_map(n).live_in)
                    // lv._2.node.successor.foreach(n => lv._2.live_out.addAll(bb_lvness_map(n).live_in))
                    // lv._2.live_in.addAll(lv._2.node.use_set ++ (lv._2.live_out -- lv._2.node.def_set))
                    val new_in = lv._2.node.use_set ++ (lv._2.live_out -- lv._2.node.def_set)
                    lv._2.live_in.clear()
                    lv._2.live_in ++= new_in
                    if (lv._2.live_in == prev_in && lv._2.live_out == prev_out)
                        bb_lvness.update(i, (lv._1, lv._2, true))
                    else
                        bb_lvness.update(i, (lv._1, lv._2, false))
                }
            }
        }

        val phi_args = Map[Value, Value]()
        for (bb <- fn.bb_list) {
            val phi_insts = bb.collect { case phi: PhiInst => phi }
            phi_insts.foreach(phi =>
                phi.altern.foreach {
                    case (v, pred) if (!v.isInstanceOf[Constant[?]]) => {
                        bb_lvness_map(pred).live_out.add(v)
                        bb_lvness_map(bb).live_in.add(v)
                        if (!pred.def_set.contains(v)) {
                            bb_lvness_map(pred).live_in.add(v)
                        }
                        phi_args.update(v, phi)
                    }
                    case _ =>
                }
            )
        }

        if (level == BLOCK_LEVEL)
            return bb_lvness.map(lv => (lv._1, lv._2)).toList

        // IR level
        fn.bb_list.toList.filter(!_.isEmpty).flatMap { bb =>
            val inst_lvness     = ListBuffer.from(bb.map(inst => (inst.toIrString(), Liveness(inst))))
            val inst_lvness_map = inst_lvness.map(lv => lv._2.node -> lv._2).toMap
            val last_inst_lv    = inst_lvness.last._2
            last_inst_lv.live_out.addAll(bb_lvness_map(bb).live_out)
            last_inst_lv.live_in.addAll(
                last_inst_lv.node.use_set ++ (last_inst_lv.live_out -- last_inst_lv.node.def_set)
            )
            inst_lvness.reverse.zipWithIndex.foreach {
                case (lv, i) => {
                    if (i != 0) {
                        lv._2.live_out.addAll(inst_lvness.reverse(i - 1)._2.live_in)
                        lv._2.live_in.addAll(lv._2.node.use_set ++ (lv._2.live_out -- lv._2.node.def_set))
                    }
                }
            }

            if (level == IR_LEVEL)
                inst_lvness.map(lv => (lv._1, lv._2)).toList
            else {
                assert(level == ASM_LEVEL)
                bb.flatMap { ir_inst =>
                    val asm_list   = ir_asm_map(ir_inst)
                    val asm_lvness =
                        ListBuffer.from(asm_list.map(asm => (asm.toString(), Liveness(asm.asInstanceOf[X64AsmInst]))))
                    if (!asm_list.isEmpty) {
                        val last_asm_lv = asm_lvness.last._2
                        if(ir_inst == bb.last) {
                            // ir_inst match {
                            //     case _: BrInst => 
                            //     case _: RetInst => 
                            //     case _: NullInst =>
                            //     case _ => assert(false)
                            // }
                            asm_list.foreach(_.def_set.foreach(last_asm_lv.live_out.add(_)))
                            // last_asm_lv
                        }

                        inst_lvness_map(ir_inst).live_out.foreach {
                            case alloca: AllocaInst                           =>
                            case v:      Value if (phi_args.get(v).isDefined) =>
                                val tmpreg = reg_alloc_table(phi_args(v))
                                last_asm_lv.live_out.add(reg_alloc_table(phi_args(v)))
                                last_asm_lv.live_out.add(reg_alloc_table(v))
                            case v: Value => last_asm_lv.live_out.add(reg_alloc_table(v))
                            case x => assert(false, "unreachable")
                        }
                        last_asm_lv.live_in.addAll(
                            last_asm_lv.node.use_set ++ (last_asm_lv.live_out -- last_asm_lv.node.def_set)
                        )

                        asm_lvness.reverse.zipWithIndex.foreach {
                            case (lv, i) => {
                                if (i != 0) {
                                    lv._2.live_out.addAll(asm_lvness.reverse(i - 1)._2.live_in)
                                    lv._2.live_in.addAll(lv._2.node.use_set ++ (lv._2.live_out -- lv._2.node.def_set))
                                }
                            }
                        }
                    }
                    asm_lvness
                        .map(lv => (lv._1, lv._2)).toList
                }
            }
        }
    }

    def dump_lvness(
        fn:              Function,
        ir_asm_map:      Map[Instruction, ListBuffer[X64AsmInst]],
        reg_alloc_table: Map[Value, X64Register]
      ): Unit = {
        if (!fn.bb_list.isEmpty) {
            println(s"${fn.name}: ")
            if (CigridMain.dumpir) {
                // do analysis at assembly instruction level when passing "--ir" argument
                val block_lvness = analyse(fn, ir_asm_map, reg_alloc_table, BLOCK_LEVEL)
                val ir_lvness    = analyse(fn, ir_asm_map, reg_alloc_table, IR_LEVEL)
                println(
                    Tabulator.format(
                        List(List("block", "live_in", "live_out")) ++ block_lvness.map(lv =>
                            List(lv._1, lv._2.live_in.mkString(", "), lv._2.live_out.mkString(", "))
                        )
                    )
                )
                println(s"${fn.name}: ")
                fn.bb_list.foreach(bb =>
                    println(
                        s"${bb.name}, pred: {${bb.predecessor
                            .map(_.asInstanceOf[BasicBlock].name).reduceOption(_ ++ ", " ++ _).getOrElse("")}}, succ: {${bb.successor
                            .map(_.asInstanceOf[BasicBlock].name).reduceOption(_ ++ ", " ++ _).getOrElse(
                                ""
                            )}}, defs: {${bb.def_set}}, uses: {${bb.use_set}}"
                    )
                )

                println(
                    Tabulator.format(
                        List(List("IR instruction", "live_in", "live_out")) ++ ir_lvness.map(lv =>
                            List(lv._1, lv._2.live_in.mkString(", "), lv._2.live_out.mkString(", "))
                        )
                    )
                )

            } else if (CigridMain.dumpasm) {
                // do analysis at assembly instruction level when passing "--asm" argument
                val asm_lvness = analyse(fn, ir_asm_map, reg_alloc_table, ASM_LEVEL)
                println(
                    Tabulator.format(
                        //     // List(List("block", "live_in", "live_out")) ++ bb_list.map(bb => analyse(bb_list))
                        List(List("Assembly", "live_in", "live_out", "defs", "uses")) ++ asm_lvness.map(lv =>
                            List(
                                lv._1,
                                lv._2.live_in.mkString(", "),
                                lv._2.live_out.mkString(", "),
                                lv._2.node.def_set,
                                lv._2.node.use_set
                            )
                        )
                    )
                )
            } else {
                // By default do analysis at block level
                val block_lvness = analyse(fn, ir_asm_map, reg_alloc_table, BLOCK_LEVEL)
                println(
                    Tabulator.format(
                        List(List("block", "live_in", "live_out")) ++ block_lvness.map(lv =>
                            List(lv._1, lv._2.live_in.mkString(", "), lv._2.live_out.mkString(", "))
                        )
                    )
                )
                fn.bb_list.foreach(bb =>
                    println(
                        s"${bb.name}, pred: {${bb.predecessor
                            .map(_.asInstanceOf[BasicBlock].name).reduceOption(_ ++ ", " ++ _).getOrElse("")}}, succ: {${bb.successor
                            .map(_.asInstanceOf[BasicBlock].name).reduceOption(_ ++ ", " ++ _).getOrElse(
                                ""
                            )}}, defs: {${bb.def_set}}, uses: {${bb.use_set}}"
                    )
                )
            }
            println()

        }
    }

    def intf_build(lvness: List[Liveness]): Map[Definable, ListBuffer[Definable]] = {
        val ret = Map[Definable, ListBuffer[Definable]]()
        lvness.map(_.node.def_set.foreach(df => ret.addOne(df -> ListBuffer())))
        lvness.foreach { lv =>
            lv.node.def_set.foreach { df =>
                ret(df).appendAll(lv.live_out.filter(_ != df))
                lv.live_out.filter(_ != df).foreach { out =>
                    if (ret.get(out).isDefined)
                        ret(out).append(df)
                }
            }
        }
        for (key <- ret.keySet) {
            ret(key) = ret(key).distinct
        }
        ret
    }

    def dump_intfgraph(
        fn:              Function,
        ir_asm_map:      Map[Instruction, ListBuffer[X64AsmInst]],
        reg_alloc_table: Map[Value, X64Register]
      ): Unit = {
        if (CigridMain.dumpir) {
            val ir_lvness = analyse(fn, ir_asm_map, reg_alloc_table, IR_LEVEL)
            val intf      = intf_build(ir_lvness.map(_._2))
            println(
                Tabulator.format(
                    List(List("Node", " Edge")) ++ intf.map { case (n, e) =>
                        List(n, e.mkString(","))
                    }
                )
            )
        } else {
            val asm_lvness = analyse(fn, ir_asm_map, reg_alloc_table, ASM_LEVEL)
            val intf       = intf_build(asm_lvness.map(_._2))
            println(
                Tabulator.format(
                    List(List("Node", " Edge")) ++ intf.map { case (n, e) =>
                        List(n, e.mkString(","))
                    }
                )
            )
        }
    }

}
