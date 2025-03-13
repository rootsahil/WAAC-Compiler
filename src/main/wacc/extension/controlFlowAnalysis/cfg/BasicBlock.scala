package wacc

case class BasicBlock(id: Int, instructions: List[IRInstr])

// We scan through IR instructions and group them into basic blocks, when we find a leader, we start a new block
def partitionIntoBasicBlocks(ir: List[IRInstr], leaders: Set[Int]): List[BasicBlock] = {
  val blocks = scala.collection.mutable.ListBuffer[BasicBlock]()
  // Convert to H'ashSet for O(1) lookups and O(n) conversion 
  val leadersSet = leaders.toSet  

  val currentInstructions = scala.collection.mutable.ListBuffer[IRInstr]()
  var currentBlockStart = 0

  // Loop n times so O(n)
  for ((instr, index) <- ir.zipWithIndex) {
    if (leadersSet.contains(index) && currentInstructions.nonEmpty) {
      // If this is a leader and we have collected instructions, finalize the current block
      blocks += BasicBlock(currentBlockStart, currentInstructions.toList)
      currentInstructions.clear()
      currentBlockStart = index  // Start new block
    }

    currentInstructions += instr
  }

  // Add the last block if there are remaining instructions
  if (currentInstructions.nonEmpty) {
    blocks += BasicBlock(currentBlockStart, currentInstructions.toList)
  }

  blocks.toList
}

// previous implementation has O (n log n) eww

// def partitionIntoBasicBlocks(ir: List[IRInstr], leaders: Set[Int]): List[BasicBlock] = {
//   // Ensure ordered processing
//   val sortedLeaders = leaders.toList.sorted  
//   val blocks = scala.collection.mutable.ListBuffer[BasicBlock]()

//   for (i <- sortedLeaders.indices) {
//     val startIdx = sortedLeaders(i)
//     val endIdx = if (i + 1 < sortedLeaders.length) sortedLeaders(i + 1) else ir.length
    
//     // Get all instructions in this block
//     val blockInstructions = ir.slice(startIdx, endIdx)  
//     blocks += BasicBlock(startIdx, blockInstructions)
//   }

//   blocks.toList
// }
