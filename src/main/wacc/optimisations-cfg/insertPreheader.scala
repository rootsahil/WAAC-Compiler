package wacc
import scala.collection.mutable

def insertPreheaders(
    cfg: ControlFlowGraph, 
    allLoopInvariants: Map[CFGNodeID, Set[Invariant]],
    backEdges: Set[CFGEdge]
    ): (ControlFlowGraph, Map[CFGNodeID, CFGNode]) = {

    val loopsNeedingPreheaders: Set[CFGNodeID] = allLoopInvariants.keys.toSet

    val newNodes = mutable.ListBuffer[CFGNode]() ++ cfg.nodes
    val newEdges = mutable.ListBuffer[CFGEdge]() ++ cfg.edges

    val newNodesMap = mutable.Map[CFGNodeID, BasicBlock]()
    var nextAvailableId = newNodes.map(_.blockId).max + 1
    val preHeaderMap =  mutable.Map[CFGNodeID, CFGNode]()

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
        
        

        // Redirect edges pointing to the loop header to point to the preheader
        val updatedEdges = newEdges.map { edge =>
            if (edge.to == header && !backEdges.contains(edge)) {
                val blockInFront = newNodes.find(_.blockId == edge.from).get
                val lastInstr = blockInFront.block.instructions.last
                lastInstr match {
                    case IRJump(_) | IRJumpTrue(_, _) => 
                        newNodesMap(edge.from) = BasicBlock(edge.from, blockInFront.block.instructions.init)
                        preheaderInstrs ++= List(lastInstr)
                    case _ => 
                }

                CFGEdge(edge.from, nextAvailableId, edge.label)
            }
            else edge
        } ++ Seq(CFGEdge(nextAvailableId, header, None))  //  Add preheader → header edge

        newEdges.clear()
        newEdges ++= updatedEdges
        // Create the new preheader block with concatenated instructions
        val preheaderBlock = BasicBlock(nextAvailableId, preheaderInstrs)
        val preheaderNode = CFGNode(nextAvailableId , preheaderBlock)
        preHeaderMap(header) = preheaderNode
        newNodes += preheaderNode

        nextAvailableId += 1
    }
    val updatedNodes = newNodes.map {
        case CFGNode(id, _) if newNodesMap.contains(id) =>
            CFGNode(id, newNodesMap(id)) // Updated loop block
        case other => other
    }
    // Return updated CFG
    val resCFG = ControlFlowGraph(cfg.entryNode, cfg.exitNode, updatedNodes.toList, newEdges.toList)
    (resCFG, preHeaderMap.toMap)
}
