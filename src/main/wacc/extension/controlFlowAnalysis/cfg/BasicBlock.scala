package wacc

case class BasicBlock(id: Int, instructions: List[IRInstr])

// We scan through IR instructions and group them into basic blocks, when we find a leader, we start a new block
def partitionIntoBasicBlocks(
    ir: List[IRInstr],
    leaders: Set[Int]
): List[BasicBlock] = {
  val blocks = scala.collection.mutable.ListBuffer[BasicBlock]()
  // Convert to H'ashSet for O(1) lookups and O(n) conversion
  val leadersSet = leaders.toSet

  val currentInstructions = scala.collection.mutable.ListBuffer[IRInstr]()
  var currentBlockStart = ZERO_OFFSET

  // Loop n times so O(n)
  for ((instr, index) <- ir.zipWithIndex) {
    if (leadersSet.contains(index) && currentInstructions.nonEmpty) {
      // If this is a leader and we have collected instructions, finalize the current block
      blocks += BasicBlock(currentBlockStart, currentInstructions.toList)
      currentInstructions.clear()
      currentBlockStart = index // Start new block
    }

    currentInstructions += instr
  }

  // Add the last block if there are remaining instructions
  if (currentInstructions.nonEmpty) {
    blocks += BasicBlock(currentBlockStart, currentInstructions.toList)
  }

  blocks.toList
}
