package wacc
import scala.collection.mutable

def insertPreheaders(
    cfg: ControlFlowGraph, 
    allLoopInvariants: Map[CFGNodeID, Set[Invariant]],
    backEdges: Set[CFGEdge]
    ): (ControlFlowGraph, Map[CFGNodeID, CFGNode]) = {

    val loopsNeedingPreheaders: Set[CFGNodeID] = allLoopInvariants.keys.toSet

    val newNodes = mutable.ListBuffer[CFGNode]() 
    val newEdges = mutable.ListBuffer[CFGEdge]() ++ cfg.edges

    val croppedNodes = mutable.ListBuffer[CFGNodeID]()
    var nextAvailableId = cfg.nodes.map(_.blockId).max + 1
    val preHeaderMap =  mutable.Map[CFGNodeID, CFGNode]()

    // create the new nodes as preheaders
    loopsNeedingPreheaders.foreach { header =>
        val invariants = allLoopInvariants(header)
        var preheaderInstrs = mutable.ListBuffer[IRInstr]()
        //  Process the blocks where invariants are actually defined
        invariants.foreach { case Invariant(_, bb, index) =>
            val blockNode = cfg.nodes.find(_.blockId == bb).get
            val hoistedInstrs = blockNode.block.instructions(index)
            // Collect all hoisted instructions for the preheader
            println(s"hoistedInstr: ${hoistedInstrs}")
            preheaderInstrs +=  hoistedInstrs
        }
        
        // Redirect edges pointing to the loop header 
        // that are not back edges to point to the preheader
        val updatedEdges = newEdges.map { edge =>
            if (edge.to == header && !backEdges.contains(edge)) {
                val blockInFront = cfg.nodes.find(_.blockId == edge.from).get
                val lastInstr = blockInFront.block.instructions.last
                lastInstr match {
                    case IRJump(_) | IRJumpTrue(_, _) => 
                        croppedNodes += edge.from
                        preheaderInstrs += lastInstr
                    case _ => 
                }

                CFGEdge(edge.from, nextAvailableId, edge.label)
            }
            else edge
        } ++ Seq(CFGEdge(nextAvailableId, header, None))  //  Add preheader → header edge

        newEdges.clear()
        newEdges ++= updatedEdges

        // Create the new preheader block with concatenated instructions
        val preheaderBlock = BasicBlock(nextAvailableId, preheaderInstrs.toList)
        val preheaderNode = CFGNode(nextAvailableId , preheaderBlock)
        preHeaderMap(header) = preheaderNode
        newNodes += preheaderNode

        nextAvailableId += 1
    }

    val blockToChangedLines =
        allLoopInvariants.values.flatten.groupBy(_.bb).mapValues(_.map(_.index).toSet) 
    val updatedNodes = cfg.nodes.map { case CFGNode(id, block) =>
    if (blockToChangedLines.contains(id)) {
        // Get indices to remove for this block
        val indicesToRemove = blockToChangedLines(id)
        
        // Keep only instructions whose index is NOT in the removal set
        val newInstructions = block.instructions.zipWithIndex.collect {
            case (instr, idx) if !indicesToRemove.contains(idx) => instr
        }
        
        CFGNode(id, BasicBlock(id, newInstructions))
    } else {
        // No changes needed, keep the block as is
        CFGNode(id, block)
    }
    }
    println(s"blockToChangedLines: ${blockToChangedLines}")
    newNodes ++= updatedNodes
    // Return updated CFG

    val finalNodes = newNodes.map {
        case CFGNode(id, BasicBlock(bbid, instr)) if croppedNodes.toList.contains(id) =>
            CFGNode(id, BasicBlock(bbid, instr.init)) 
        case other => other
    }
    val resCFG = ControlFlowGraph(cfg.entryNode, cfg.exitNode, finalNodes.toList, newEdges.toList)
    (resCFG, preHeaderMap.toMap)
}
