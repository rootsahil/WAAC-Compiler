package wacc
import scala.collection.mutable

def insertPreheaders(
    cfg: ControlFlowGraph, 
    allLoopInvariants: Map[CFGNodeID, Set[Invariant]]
    ): ControlFlowGraph = {

    val loopsNeedingPreheaders: Set[CFGNodeID] = allLoopInvariants.keys.toSet

    val newNodes = mutable.ListBuffer[CFGNode]() ++ cfg.nodes
    val newEdges = mutable.ListBuffer[CFGEdge]() ++ cfg.edges

    val newNodesMap = mutable.Map[CFGNodeID, BasicBlock]()
    var nextAvailableId = newNodes.map(_.blockId).max + 1

    // create the new nodes as preheaders
    loopsNeedingPreheaders.foreach { header =>
        val headerNode = newNodes.find(_.blockId == header).get
        val invariants = allLoopInvariants(header)
        
        var preheaderInstrs: List[IRInstr] = List()
        

        //  Process the blocks where invariants are actually defined
        val updatedNodeMap = allLoopInvariants(header).groupBy(_.bb).map { case (bb, invariants) =>
            val blockNode = newNodes.find(_.blockId == bb).get
            val (hoistedInstrs, remainingInstrs) = blockNode.block.instructions.zipWithIndex.partition {
                case (_, idx) => invariants.exists(_.index == idx)
            }

            // Collect all hoisted instructions for the preheader
            preheaderInstrs ++= hoistedInstrs.map(_._1)

            // Return the updated block (without invariants)
            bb -> BasicBlock(bb, remainingInstrs.map(_._1))
        }

        // Store updated blocks in `newHeaderMap`
        newNodesMap  ++= updatedNodeMap 
        val preheaderBlock = BasicBlock(nextAvailableId, preheaderInstrs)
        // Create the new preheader block with concatenated instructions
        newNodes += CFGNode(nextAvailableId , preheaderBlock)

        // Redirect edges pointing to the loop header to point to the preheader
        val updatedEdges = newEdges.map { edge =>
            if (edge.to == header) CFGEdge(edge.from, nextAvailableId, edge.label)
            else edge
        } ++ Seq(CFGEdge(nextAvailableId, header, None))  //  Add preheader → header edge

        newEdges.clear()
        newEdges ++= updatedEdges

        nextAvailableId += 1
    }
    val updatedNodes = newNodes.map {
        case CFGNode(id, originalBlock) if loopsNeedingPreheaders.contains(id) =>
            CFGNode(id, newNodesMap.getOrElse(id, originalBlock)) // Updated loop block
        case other => other
    }
    

    // Return updated CFG
    ControlFlowGraph(cfg.entryNode, cfg.exitNode, updatedNodes.toList, newEdges.toList)
}
