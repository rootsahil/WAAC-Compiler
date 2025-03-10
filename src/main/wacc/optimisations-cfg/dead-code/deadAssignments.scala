package wacc 

def removeDeadAssignments(
    cfg: ControlFlowGraph,
    blockLiveness: Map[Int, (Set[IRTemp], Set[IRTemp])]
): ControlFlowGraph = {

  // We will build new basic blocks with dead stores removed
  val newNodes = cfg.nodes.map { node =>
    val bID = node.block.id
    val (inB, outB) = blockLiveness(bID) // from your computeBlockLiveness
    val origInstrs = node.block.instructions

    // local liveSet starts as what's live at block exit
    var liveSet = outB

    // We'll collect instructions in reverse
    val reversedKeptInstrs = scala.collection.mutable.ListBuffer[IRInstr]()

    // Traverse from last to first
    for (instr <- origInstrs.reverse) {
      instr match {
        // For an assignment: x = something
        case IRAssign(dst, src) =>
          if (!liveSet.contains(dst)) {
            // This assignment is dead -> skip it (i.e. don't add it to reversedKeptInstrs)
          } else {
            // It's live -> we keep it
            reversedKeptInstrs.prepend(instr)

            // Update the liveSet:
            // 1. Remove dst since it's being redefined here
            liveSet = liveSet - dst
            // 2. Add all used variables on the RHS
            liveSet = liveSet ++ varsInOperand(src)
          }

        // For instructions that do not define a new variable
        case other =>
          // If it uses any variables, they become live
          val used = usedVars(other)
          if (used.nonEmpty) {
            reversedKeptInstrs.prepend(instr)
            liveSet = liveSet ++ used
          } else {
            // If it uses no variables, you can decide if it must be kept or not
            // For example, "print(5)" might still do something, so keep it if it's a side-effect.
            // If it's purely a no-op, skip it. Usually, I'd just keep it if it has side effects:
            reversedKeptInstrs.prepend(instr)
          }
      }
    }

    // Now reversedKeptInstrs holds the final instructions for this block, in correct order (we used prepend).
    val newBlock = node.block.copy(instructions = reversedKeptInstrs.toList)

    // Return a new CFGNode
    node.copy(block = newBlock)
  }

  // Build a new CFG using the updated nodes but the same edges
  cfg.copy(nodes = newNodes)
}
