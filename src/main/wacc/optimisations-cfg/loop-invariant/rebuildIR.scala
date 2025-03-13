package wacc
import scala.collection.mutable

def rebuildIR(
    cfg: ControlFlowGraph, 
    table: TempVarTable,
    preheaderMap: Option[Map[CFGNodeID, CFGNode]], 
    mergedLoops:  Option[Map[CFGNodeID, Set[CFGNodeID]]]
    ): (List[IRInstr], TempVarTable) = {
    val result = mutable.ListBuffer[IRInstr]()
    val visited = mutable.Set[CFGNodeID]()
    val usedTemps = mutable.Set[Int]()
    val usedLabel = mutable.Set[IRLabel]()
    val sortedNodes = cfg.nodes.sortBy(_.blockId)

    def processInstructions(instrs: List[IRInstr]): Unit = {
        instrs.foreach { instr =>
            val (temps, labels) = extractTempFromIRInstr(instr)
            usedTemps ++= temps.toSet
            usedLabel ++= labels.toSet
            result += instr
        }
    }

    val resInstr = (preheaderMap, mergedLoops) match {
        case (None, None) =>
            sortedNodes.foreach{ node =>
            val nodeID = node.blockId
            if (!visited.contains(nodeID)) {
                val instrs = node.block.instructions
                processInstructions(instrs)
                visited += node.blockId
            }}
            // table.cleanTableWithUsedTemps(usedTemps.toSet)
            result.toList
        case (Some(preheaderMap), Some(mergedLoops)) =>
            sortedNodes.foreach{ node =>
            val nodeID = node.blockId
            if (!visited.contains(nodeID)) {
                val loopsWithThisNode = mergedLoops.toSeq.filter { 
                    case (_, loopBB) => loopBB.contains(nodeID)}
                val sortedLoops = loopsWithThisNode.sortBy(-_._2.size)
                for ((header, loopBB) <- sortedLoops) {
                    if (!visited.contains(preheaderMap(header).blockId)) {
                        val preHeaderInstrs = preheaderMap(header).block.instructions
                        processInstructions(preHeaderInstrs)
                        visited += preheaderMap(header).blockId
                    }
                }
                val instrs = node.block.instructions
                processInstructions(instrs)
                visited += node.blockId
            }}
            // table.cleanTableWithUsedTemps(usedTemps.toSet)
            result.toList
        case _ => throw new RuntimeException("Invalid arguments for rebuildIR")
        }
    val finalTemps: mutable.Set[Int] = mutable.Set()
    resInstr.foreach{instr =>
        val (temps, _) = extractTempFromIRInstr(instr)
        finalTemps ++= temps}
    // table.cleanTableWithUsedTemps(finalTemps.toSet)
    (resInstr, table)

}

