package wacc

case class CFGNode(blockId: CFGNodeID, block: BasicBlock)  // or you can just store BasicBlock
case class CFGEdge(from: CFGNodeID, to: CFGNodeID, label: Option[String]) // store block IDs and optional label

case class ControlFlowGraph(
  entryNode: CFGNodeID,
  exitNode: CFGNodeID,
  nodes: List[CFGNode],
  edges: List[CFGEdge]
)

def constructCFG(irInstrs: List[IRInstr]): ControlFlowGraph = {
  val leaders = identifyLeaders(irInstrs)
  val blocks  = partitionIntoBasicBlocks(irInstrs, leaders)

  // Use -1 for dummy entry and -2 for dummy exit.
  val entryId = -1
  val exitId  = -2

  // Create dummy entry and exit blocks.
  val entryBlock = BasicBlock(entryId, List())
  val exitBlock  = BasicBlock(exitId, List())

  // Create CFG nodes for dummy entry, real blocks, and dummy exit.
  val entryNode = CFGNode(entryId, entryBlock)
  val realNodes = blocks.map(b => CFGNode(b.id, b))
  val exitNode  = CFGNode(exitId, exitBlock)

  // Build the complete node list.
  val nodesBuf = entryNode :: (realNodes ::: List(exitNode))
  val edgesBuf = scala.collection.mutable.ListBuffer[CFGEdge]()

  // 1. Add edge from dummy entry to the first real block.
  if (blocks.nonEmpty) {
    edgesBuf += CFGEdge(entryId, blocks.head.id, None)
  }

  // Build a mapping from label names to block IDs from real blocks.
  val labelToBlock: Map[String, Int] = blocks.flatMap { block =>
    block.instructions.headOption.collect {
      case IRLabelDef(IRLabel(lbl)) => (lbl, block.id)
    }
  }.toMap

  // 2. For each real block, add edges according to its last instruction.
  for (i <- blocks.indices) {
    val block    = blocks(i)
    val blockId  = block.id
    val instrs   = block.instructions

    if (instrs.nonEmpty) {
      instrs.last match {
        case IRJump(IRLabel(lbl)) =>
          labelToBlock.get(lbl) match {
            case Some(targetId) =>
              edgesBuf += CFGEdge(blockId, targetId, None)
            case None => // No target found; skip.
          }
        case IRJumpTrue(_, IRLabel(lbl)) =>
          labelToBlock.get(lbl) match {
            case Some(targetId) =>
              edgesBuf += CFGEdge(blockId, targetId, Some("T"))
            case None => // No target found; skip.
          }
          // Fall-through edge for the false case.
          if (i + 1 < blocks.length) {
            edgesBuf += CFGEdge(blockId, blocks(i + 1).id, Some("F"))
          }
        case IRExit(_) | IRReturn(_) =>
          edgesBuf += CFGEdge(blockId, exitId, None)
        case _ =>
          // Fall-through edge if not ending with an explicit jump.
          if (i + 1 < blocks.length) {
            edgesBuf += CFGEdge(blockId, blocks(i + 1).id, None)
          }
      }
    } else {
      // If the block is empty, add fall-through edge to the next block.
      if (i + 1 < blocks.length) {
        edgesBuf += CFGEdge(blockId, blocks(i + 1).id, None)
      }
    }
  }

  // Build and return the CFG.
  ControlFlowGraph(
    entryNode = entryNode.blockId,  // Use .blockId, not .id
    exitNode  = exitNode.blockId,
    nodes     = nodesBuf,
    edges     = edgesBuf.toList
  )
}
