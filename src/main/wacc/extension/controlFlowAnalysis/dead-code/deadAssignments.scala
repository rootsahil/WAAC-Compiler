package wacc

// Function to remove dead assignments from a control flow graph (CFG)
def removeDeadAssignments(
    cfg: ControlFlowGraph, // Input control flow graph to analyze
    blockLiveness: Map[
      Int,
      (Set[IRTemp], Set[IRTemp])
    ] // Mapping of block IDs to their live-in and live-out sets
): ControlFlowGraph = {

  // Create new set of nodes with dead assignments removed
  val newNodes = cfg.nodes.map { node =>
    val bID = node.block.id // Get the current block ID
    val (inB, outB) = blockLiveness(
      bID
    ) // Retrieve live-in and live-out variables for the block
    val origInstrs =
      node.block.instructions // Original instructions in the block

    var liveSet = outB // Initialize live set to the live-out variables
    val reversedKeptInstrs =
      scala.collection.mutable
        .ListBuffer[IRInstr]() // Buffer to store instructions to keep

    // Iterate through the instructions in reverse order
    for (instr <- origInstrs.reverse) {
      instr match {
        // Handle assignment instructions (e.g. x = y)
        case IRAssign(dst, src) =>
          if (!liveSet.contains(dst)) {
            // Dead assignment detected: Skip the instruction
          } else {
            // Keep the instruction, update the live set
            reversedKeptInstrs.prepend(
              instr
            ) // Add instruction to the front of the buffer
            liveSet -= dst // Remove the destination from the live set
            liveSet ++= varsInOperand(
              src
            ) // Add variables used in the source operand to the live set
          }

        // Handle assignment instructions for IRTemp destination
        case IRAssignment(dst @ IRTemp(_), src) =>
          if (!liveSet.contains(dst)) {
            // Dead assignment detected: Skip the instruction
          } else {
            // Keep the instruction, update the live set
            reversedKeptInstrs.prepend(
              instr
            ) // Add instruction to the front of the buffer
            liveSet -= dst // Remove the destination from the live set
            liveSet ++= varsInOperand(
              src
            ) // Add variables used in the source operand to the live set
          }

        // Keep all label definitions regardless of liveness
        case _: IRLabelDef =>
          reversedKeptInstrs.prepend(
            instr
          ) // Add label definitions to the buffer without any checks

        // Handle other types of instructions
        case other =>
          val used =
            usedVars(other) // Get the set of variables used in this instruction
          // Check for side effects or used variables
          if (hasSideEffect(other) || used.nonEmpty) {
            reversedKeptInstrs.prepend(
              instr
            ) // Keep the instruction if it has side effects or uses variables
            liveSet ++= used // Update the live set with used variables
          }
      }
    }

    // Update the node's block with the kept instructions
    node.copy(block = node.block.copy(instructions = reversedKeptInstrs.toList))
  }

  // Return a new control flow graph with updated nodes
  cfg.copy(nodes = newNodes)
}
