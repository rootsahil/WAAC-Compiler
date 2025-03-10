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
  val blocks = partitionIntoBasicBlocks(irInstrs, leaders)
  // We map labels to block IDs so 
  // if we see IRJump(IRLabel("foo")), we know which block it targets.
  val labelToBlockId: Map[String, Int] = blocks.flatMap { block =>
    // If the block starts with a label definition, record it.
    block.instructions.headOption.collect {
      case IRLabelDef(IRLabel(lbl)) => (lbl, block.id)
    }
  }.toMap

  // We will accumulate edges in a ListBuffer:
  val edges = scala.collection.mutable.ListBuffer[CFGEdge]()
  val nodes: List[CFGNode] = blocks.map(block => CFGNode(block.id, block))

  // Make up two extra IDs for entry/exit, or you can pick negative numbers, etc.
  val entryId = -1
  val exitId  = -2

  // 1. Create edge (entry -> B1).
  // We assume blocks.head is the first block in the program:
  if (blocks.nonEmpty) {
    edges += CFGEdge(entryId, blocks.head.id, None)
  }

  // 2. Traverse each block and figure out how it ends:
  for (i <- blocks.indices) {

    // current block
    val block       = blocks(i)

    // current id for block 
    val blockId     = block.id

    // instructions within the block 
    val instructions = block.instructions

    // checking the end instruction for this block 
    if (instructions.nonEmpty) {
        
      val lastInstr = instructions.last


      lastInstr match {
        case IRJump(IRLabel(lbl)) =>
          // unconditional jump -> add edge to that label’s block
          labelToBlockId.get(lbl).foreach { targetId =>
            edges += CFGEdge(blockId, targetId, None)  // no label for unconditional
          }

        case IRJumpTrue(_, IRLabel(lbl)) =>
          // conditional jump: T-edge to the label’s block
          // plus an F-edge to the *next* block (if it exists)
          labelToBlockId.get(lbl).foreach { targetId =>
            edges += CFGEdge(blockId, targetId, Some("T"))
          }
          // F-edge goes to next block in the list if there is a next block
          if (i + 1 < blocks.length) {
            val fallthroughId = blocks(i + 1).id
            edges += CFGEdge(blockId, fallthroughId, Some("F"))
          }

        case IRExit(_) =>
          // This block ends the program -> link to exit node
          edges += CFGEdge(blockId, exitId, None)

        case IRReturn(_) =>
          // In many compilers, return from main = end program => add edge to exit.
          // Or if you are also constructing a CFG for *functions*, you might do
          // something more advanced. For WACC’s main program, presumably:
          edges += CFGEdge(blockId, exitId, None)

        case _ =>
          // If last instruction is not an unconditional jump, not a return, etc.,
          // then we add a fallthrough edge to the next block (if any)
          if (i + 1 < blocks.length) {
            val nextId = blocks(i + 1).id
            edges += CFGEdge(blockId, nextId, None)
          }
      }
    }
    else {
      // If the block is empty for some reason, just link to the next block if it exists
      if (i + 1 < blocks.length) {
        edges += CFGEdge(blockId, blocks(i + 1).id, None)
      }
    }
  }

  // 3. For each block that “contains an exit from the program,” we already handled
  //    IRExit/IRReturn above, linking them to `exitId`.
  //    (If your IR uses some other instructions for program termination, handle them similarly.)

  // Finally, build and return the CFG
  ControlFlowGraph(
    entryNode = entryId,
    exitNode  = exitId,
    nodes     = nodes,
    edges     = edges.toList
  )
}


