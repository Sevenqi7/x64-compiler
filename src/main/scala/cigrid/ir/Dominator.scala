package cigrid.ir

import scala.collection.mutable.ListBuffer
import scala.collection.mutable.Set

object DominatorTree {

    // 计算支配者集合
    def computeDominators(cfg: ListBuffer[BasicBlock]): Map[BasicBlock, Set[BasicBlock]] = {
        val allBlocks  = scala.collection.mutable.Set.from(cfg.flatMap(_.toFlatList()).toSet)
        val dominators = scala.collection.mutable.Map[BasicBlock, Set[BasicBlock]]()

        // 初始化支配者集合
        for (block <- allBlocks) {
            if (block == cfg.head) {
                dominators(block) = Set(block) // 入口基本块的支配者只有自己
            } else {
                dominators(block) = allBlocks // 其他基本块的支配者初始化为所有基本块
            }
        }

        // 迭代计算支配者集合
        var changed = true
        while (changed) {
            changed = false
            for (block <- allBlocks if block != cfg.head) {
                val newDominators = block.predecessor
                    .map(pred => dominators(pred.asInstanceOf[BasicBlock]))
                    .reduceOption(_ intersect _)
                    .getOrElse(Set.empty)
                    .union(Set(block)) // 支配者集合是前驱支配者集合的交集加上自身

                if (newDominators != dominators(block)) {
                    dominators(block) = newDominators
                    changed           = true
                }
            }
        }

        dominators.toMap
    }

    def buildImmDominators(cfg: ListBuffer[BasicBlock]): Map[BasicBlock, BasicBlock] = {
        val dominators = computeDominators(cfg)
        val idom       = scala.collection.mutable.Map[BasicBlock, BasicBlock]()

        // 计算直接支配者
        for (block <- cfg.flatMap(_.toFlatList())) {
            if (block == cfg.head) {
                idom(block) = null
            } else {
                val dominatorsWithoutSelf = dominators(block) - block
                idom(block) = dominatorsWithoutSelf
                    .find(dom => {
                        !(dominatorsWithoutSelf - dom)
                            .map(i => dominators(i).contains(dom)).reduceOption(_ | _).getOrElse(false)
                    }).get
            }
        }
        idom.toMap
    }

    // 构建支配树
    def buildDominatorTree(cfg: ListBuffer[BasicBlock]): Map[BasicBlock, List[BasicBlock]] = {
        val idom    = buildImmDominators(cfg) // 直接支配者（immediate dominator）
        val domTree = scala.collection.mutable.Map.from(idom.groupBy(_._2).mapValues(_.keys.toList).toMap)
        domTree.remove(null)
        domTree.toMap
    }

    def buildDominanceFrontier(cfg: ListBuffer[BasicBlock]): Map[BasicBlock, Set[BasicBlock]] = {
        val dominators        = computeDominators(cfg)
        val idom              = buildImmDominators(cfg)
        val dominanceFrontier = scala.collection.mutable.Map[BasicBlock, Set[BasicBlock]]()
        val allBlocks         = cfg.toSet

        for (block <- allBlocks) {
            dominanceFrontier(block) = Set()
        }

        // // 计算支配边界
        // for (block <- allBlocks) {
        //     for (pred <- block.predecessor) {
        //         var runner = pred.asInstanceOf[BasicBlock]
        //         while (runner != dominators(block).find(_ == runner).orNull) {
        //             dominanceFrontier(runner) += block
        //             runner = dominators(runner).find(_ != runner).orNull
        //         }
        //     }
        // }

        for (block <- allBlocks) {
            for (pred <- block.predecessor.map(_.asInstanceOf[BasicBlock])) {
                var runner = pred
                while (runner != null  && runner != idom(block) ) { // X 不是 B 的直接支配节点
                    dominanceFrontier(runner) += block                      // B 影响 X 的支配边界
                    runner = idom.getOrElse(runner, null) // 往上找
                }
            }
        }
        dominanceFrontier.toMap
    }

    // 打印支配树
    def printDominatorTree(idom: Map[BasicBlock, BasicBlock]): Unit = {
        for ((block, dom) <- idom) {
            if (dom == null) {
                println(s"${block.name} has no dominator (entry block)")
            } else {
                println(s"${block.name} is dominated by ${dom.name}")
            }
        }
    }
}
