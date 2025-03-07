package wacc
import scala.collection.mutable

def rebuildIR(
    cfg: ControlFlowGraph, 
    preheaderMap: Map[CFGNodeID, CFGNode], 
    mergedLoops:  Map[CFGNodeID, Set[CFGNodeID]]
    ): List[IRInstr] = {
    val result = mutable.ListBuffer[IRInstr]()
    val visited = mutable.Set[CFGNodeID]()
    val sortedNodes = cfg.nodes.sortBy(_.blockId)

    sortedNodes.foreach{ node =>
        val nodeID = node.blockId
        if (!visited.contains(nodeID)) {
            val loopsWithThisNode = mergedLoops.toSeq.filter { 
                case (_, loopBB) => loopBB.contains(nodeID)}
            val sortedLoops = loopsWithThisNode.sortBy(-_._2.size)
            for ((header, loopBB) <- sortedLoops) {
                if (!visited.contains(preheaderMap(header).blockId)) {
                    result ++= preheaderMap(header).block.instructions
                    visited += preheaderMap(header).blockId
                }
            }
            result ++= node.block.instructions
            visited += node.blockId
        }
    }
    result.toList
}
