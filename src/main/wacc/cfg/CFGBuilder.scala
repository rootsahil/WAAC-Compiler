// package wacc

// // Basic Block Representation
// case class BasicBlock(id: Int, instructions: List[IRInstr])

// // Control Flow Graph Components
// case class CFGNode(blockId: Int, block: BasicBlock)
// case class CFGEdge(from: Int, to: Int, label: Option[String])

// // Complete CFG Representation
// case class ControlFlowGraph(
//   entryNode: Int,
//   exitNode: Int,
//   nodes: List[CFGNode],
//   edges: List[CFGEdge]
// )

// // CFG Constructor Class
// class CFGConstructor(ir: List[IRInstr]) {

//   // Identify Leaders in IR Instructions
//   private def identifyLeaders(): Set[Int] = {
//     val leaders = scala.collection.mutable.Set[Int]()
//     if (ir.nonEmpty) leaders += 0

//     for ((instr, lineNo) <- ir.zipWithIndex) {
//       instr match {
//         case IRLabelDef(IRLabel(lbl))       => leaders += lineNo
//         case IRJump(IRLabel(lbl))           => leaders += lineNo + 1
//         case IRJumpTrue(_, IRLabel(lbl))    => leaders += lineNo + 1
//         case IRCall(_, IRLabel(lbl))        => leaders += lineNo + 1
//         case IRReturn(_)                    => if (lineNo + 1 < ir.length) leaders += (lineNo + 1)
//         case _ =>
//       }
//     }
//     leaders.toSet
//   }

//   // Partition IR into Basic Blocks
//   private def partitionIntoBasicBlocks(leaders: Set[Int]): List[BasicBlock] = {
//     val blocks = scala.collection.mutable.ListBuffer[BasicBlock]()
//     val leadersSet = leaders.toSet
//     var currentInstructions = scala.collection.mutable.ListBuffer[IRInstr]()
//     var currentBlockStart = 0

//     for ((instr, index) <- ir.zipWithIndex) {
//       if (leadersSet.contains(index) && currentInstructions.nonEmpty) {
//         blocks += BasicBlock(currentBlockStart, currentInstructions.toList)
//         currentInstructions.clear()
//         currentBlockStart = index
//       }
//       currentInstructions += instr
//     }

//     if (currentInstructions.nonEmpty) {
//       blocks += BasicBlock(currentBlockStart, currentInstructions.toList)
//     }

//     blocks.toList
//   }

//   // Construct Control Flow Graph with interprocedural handling for calls/returns
//   def constructCFG(): ControlFlowGraph = {
//     val leaders = identifyLeaders()
//     val blocks = partitionIntoBasicBlocks(leaders)

//     // Mapping from label to basic block id for function definitions (or jump targets)
//     val labelToBlockId: Map[String, Int] = blocks.flatMap { block =>
//       block.instructions.headOption.collect {
//         case IRLabelDef(IRLabel(lbl)) => (lbl, block.id)
//       }
//     }.toMap

//     // Build mapping for function calls:
//     // For each call, record the fall-through block id (the block immediately after the call)
//     val callReturnMap = scala.collection.mutable.Map[String, List[Int]]()
//     for (i <- blocks.indices) {
//       val block = blocks(i)
//       block.instructions.lastOption match {
//         case Some(IRCall(_, IRLabel(lbl))) =>
//           if (i + 1 < blocks.length) {
//             val ft = blocks(i + 1).id
//             callReturnMap(lbl) = callReturnMap.getOrElse(lbl, List()) :+ ft
//           }
//         case _ =>
//       }
//     }

//     val edges = scala.collection.mutable.ListBuffer[CFGEdge]()
//     val nodes: List[CFGNode] = blocks.map(block => CFGNode(block.id, block))
//     val entryId = -1  // artificial entry node
//     val exitId = -2   // artificial exit node

//     // Add edge from entry node to the first basic block
//     if (blocks.nonEmpty) {
//       edges += CFGEdge(entryId, blocks.head.id, None)
//     }

//     // Process each basic block and add edges based on the last instruction.
//     for (i <- blocks.indices) {
//       val block = blocks(i)
//       val blockId = block.id
//       val instructions = block.instructions

//       if (instructions.nonEmpty) {
//         val lastInstr = instructions.last
//         lastInstr match {
//           case IRJump(IRLabel(lbl)) =>
//             labelToBlockId.get(lbl).foreach(targetId =>
//               edges += CFGEdge(blockId, targetId, None)
//             )

//           case IRJumpTrue(_, IRLabel(lbl)) =>
//             labelToBlockId.get(lbl).foreach(targetId =>
//               edges += CFGEdge(blockId, targetId, Some("T"))
//             )
//             if (i + 1 < blocks.length) {
//               edges += CFGEdge(blockId, blocks(i + 1).id, Some("F"))
//             }

//           case IRCall(_, IRLabel(lbl)) =>
//             // Add a "call" edge from the call instruction to the entry of the callee.
//             labelToBlockId.get(lbl).foreach(targetId =>
//               edges += CFGEdge(blockId, targetId, Some("call"))
//             )
//             // Also add a fall-through edge to the block immediately after the call.
//             if (i + 1 < blocks.length) {
//               edges += CFGEdge(blockId, blocks(i + 1).id, Some("after_call"))
//             }

//           case IRReturn(_) =>
//             // If this block starts with a function label and the function has been called,
//             // add a "return" edge to all recorded caller fall-through sites.
//             block.instructions.headOption match {
//               case Some(IRLabelDef(IRLabel(lbl))) if callReturnMap.contains(lbl) =>
//                 callReturnMap(lbl).foreach(retId =>
//                   edges += CFGEdge(blockId, retId, Some("ret"))
//                 )
//               case _ =>
//                 // Otherwise, link to the global exit.
//                 edges += CFGEdge(blockId, exitId, None)
//             }

//           case IRExit(_) =>
//             edges += CFGEdge(blockId, exitId, None)

//           case _ =>
//             // Default: add fall-through edge to the next block (if any)
//             if (i + 1 < blocks.length) {
//               edges += CFGEdge(blockId, blocks(i + 1).id, None)
//             }
//         }
//       } else {
//         // Empty block; simply connect to the next block
//         if (i + 1 < blocks.length) {
//           edges += CFGEdge(blockId, blocks(i + 1).id, None)
//         }
//       }
//     }

//     ControlFlowGraph(entryNode = entryId, exitNode = exitId, nodes = nodes, edges = edges.toList)
//   }
// }



















// // package wacc

// // // Basic Block Representation
// // case class BasicBlock(id: Int, instructions: List[IRInstr])

// // // Control Flow Graph Components
// // case class CFGNode(blockId: Int, block: BasicBlock)
// // case class CFGEdge(from: Int, to: Int, label: Option[String])

// // // Complete CFG Representation
// // case class ControlFlowGraph(
// //   entryNode: Int,
// //   exitNode: Int,
// //   nodes: List[CFGNode],
// //   edges: List[CFGEdge]
// // )

// // // CFG Constructor Class
// // class CFGConstructor(ir: List[IRInstr]) {

// //   // Identify Leaders in IR Instructions
// //   private def identifyLeaders(): Set[Int] = {
// //     val leaders = scala.collection.mutable.Set[Int]()
// //     if (ir.nonEmpty) leaders += 0

// //     for ((instr, lineNo) <- ir.zipWithIndex) {
// //       instr match {
// //         case IRLabelDef(IRLabel(lbl)) => leaders += lineNo
// //         case IRJump(IRLabel(lbl)) => leaders += lineNo + 1
// //         case IRJumpTrue(_, IRLabel(lbl)) => leaders += lineNo + 1
// //         case IRCall(_, IRLabel(lbl)) => leaders += lineNo + 1
// //         case IRReturn(_) => if (lineNo + 1 < ir.length) leaders += (lineNo + 1)
// //         case _ =>
// //       }
// //     }
// //     leaders.toSet
// //   }

// //   // Partition IR into Basic Blocks
// //   private def partitionIntoBasicBlocks(leaders: Set[Int]): List[BasicBlock] = {
// //     val blocks = scala.collection.mutable.ListBuffer[BasicBlock]()
// //     val leadersSet = leaders.toSet
// //     var currentInstructions = scala.collection.mutable.ListBuffer[IRInstr]()
// //     var currentBlockStart = 0

// //     for ((instr, index) <- ir.zipWithIndex) {
// //       if (leadersSet.contains(index) && currentInstructions.nonEmpty) {
// //         blocks += BasicBlock(currentBlockStart, currentInstructions.toList)
// //         currentInstructions.clear()
// //         currentBlockStart = index
// //       }
// //       currentInstructions += instr
// //     }

// //     if (currentInstructions.nonEmpty) {
// //       blocks += BasicBlock(currentBlockStart, currentInstructions.toList)
// //     }

// //     blocks.toList
// //   }

// //   // Construct Control Flow Graph
// //   def constructCFG(): ControlFlowGraph = {
// //     val leaders = identifyLeaders()
// //     val blocks = partitionIntoBasicBlocks(leaders)

// //     val labelToBlockId: Map[String, Int] = blocks.flatMap { block =>
// //       block.instructions.headOption.collect {
// //         case IRLabelDef(IRLabel(lbl)) => (lbl, block.id)
// //       }
// //     }.toMap

// //     val edges = scala.collection.mutable.ListBuffer[CFGEdge]()
// //     val nodes: List[CFGNode] = blocks.map(block => CFGNode(block.id, block))
// //     val entryId = -1
// //     val exitId = -2

// //     if (blocks.nonEmpty) {
// //       edges += CFGEdge(entryId, blocks.head.id, None)
// //     }

// //     for (i <- blocks.indices) {
// //       val block = blocks(i)
// //       val blockId = block.id
// //       val instructions = block.instructions

// //       if (instructions.nonEmpty) {
// //         val lastInstr = instructions.last

// //         lastInstr match {
// //           case IRJump(IRLabel(lbl)) =>
// //             labelToBlockId.get(lbl).foreach(targetId => edges += CFGEdge(blockId, targetId, None))

// //           case IRJumpTrue(_, IRLabel(lbl)) =>
// //             labelToBlockId.get(lbl).foreach(targetId => edges += CFGEdge(blockId, targetId, Some("T")))
// //             if (i + 1 < blocks.length) {
// //               edges += CFGEdge(blockId, blocks(i + 1).id, Some("F"))
// //             }

// //           case IRExit(_) | IRReturn(_) =>
// //             edges += CFGEdge(blockId, exitId, None)

// //           case _ =>
// //             if (i + 1 < blocks.length) {
// //               edges += CFGEdge(blockId, blocks(i + 1).id, None)
// //             }
// //         }
// //       } else {
// //         if (i + 1 < blocks.length) {
// //           edges += CFGEdge(blockId, blocks(i + 1).id, None)
// //         }
// //       }
// //     }

// //     ControlFlowGraph(entryNode = entryId, exitNode = exitId, nodes = nodes, edges = edges.toList)
// //   }
// // }



















// // package wacc

// // object CFGBuilder {
// //   /**
// //    * Build the Control Flow Graph from a list of IR instructions (intraprocedural).
// //    */
// //   def buildCFG(instructions: List[IRInstr]): ControlFlowGraph = {
// //     // 1. Identify leaders => produce a list of basic blocks
// //     val blocks = formBasicBlocks(instructions)

// //     // 2. Create CFGNodes from the blocks
// //     val nodes = blocks.map(b => CFGNode(b.startIdx, b.instrs))

// //     // 3. Create edges
// //     val edges = linkBasicBlocks(blocks)

// //     // We can define entryNode = blocks.head.startIdx (or 0)
// //     val entryNode = if (blocks.nonEmpty) blocks.head.startIdx else -1
// //     // For exitNode, we can choose a special ID or the last block
// //     // We'll define a special -2 for exit, or just use last block's ID.
// //     // We'll do special -2 for demonstration
// //     val exitNode = -2

// //     // Return the assembled CFG
// //     ControlFlowGraph(entryNode, exitNode, nodes, edges)
// //   }

// //   // Represents a set of instructions forming one BasicBlock
// //   private case class BasicBlock(
// //     startIdx: Int,
// //     instrs: List[IRInstr]
// //   )

// //   /**
// //    * Identify leaders and form basic blocks using the standard rules:
// //    *  - The 1st instruction is a leader
// //    *  - Any label definition is a leader
// //    *  - The target of any jump or jumpTrue is a leader
// //    *  - The instruction after a jump/jumpTrue is a leader
// //    */
// //   private def formBasicBlocks(instrs: List[IRInstr]): List[BasicBlock] = {
// //     if (instrs.isEmpty) return Nil

// //     // 1. find leader indices
// //     val leaders = mutable.Set[Int](0)

// //     // Map label -> index
// //     val labelIndexMap = mutable.Map[String, Int]()

// //     // Identify label definitions
// //     for ((instr, i) <- instrs.zipWithIndex) {
// //       instr match {
// //         case IRLabelDef(IRLabel(name)) =>
// //           labelIndexMap(name) = i
// //           leaders += i
// //         case _ => ()
// //       }
// //     }

// //     // Identify jump instructions
// //     for ((instr, i) <- instrs.zipWithIndex) {
// //       instr match {
// //         case IRJump(IRLabel(label)) =>
// //           // The target is a leader
// //           labelIndexMap.get(label).foreach(idx => leaders += idx)
// //           // The instruction after a jump is also a leader (if any)
// //           if (i + 1 < instrs.size) {
// //             leaders += (i + 1)
// //           }

// //         case IRJumpTrue(_, IRLabel(label)) =>
// //           // True target
// //           labelIndexMap.get(label).foreach(idx => leaders += idx)
// //           // The next instruction is the false branch => leader
// //           if (i + 1 < instrs.size) {
// //             leaders += (i + 1)
// //           }

// //         case IRReturn(_) | IRExit(_) =>
// //           // After a return/exit, next instruction is also a leader if it exists
// //           if (i + 1 < instrs.size) {
// //             leaders += (i + 1)
// //           }

// //         case _ => ()
// //       }
// //     }

// //     // 2. sort the leaders
// //     val sortedLeaders = leaders.toList.sorted

// //     // 3. build blocks by slicing from leader to next leader
// //     val blocks = sortedLeaders.zipWithIndex.map { case (leaderIdx, idx) =>
// //       val blockEnd =
// //         if (idx + 1 < sortedLeaders.size) sortedLeaders(idx + 1)
// //         else instrs.size
// //       val slice = instrs.slice(leaderIdx, blockEnd)
// //       BasicBlock(leaderIdx, slice)
// //     }

// //     blocks
// //   }

// //   /**
// //    * For each BasicBlock, examine its last instruction and add edges accordingly.
// //    */
// //   private def linkBasicBlocks(blocks: List[BasicBlock]): List[CFGEdge] = {
// //     val edges = mutable.ListBuffer[CFGEdge]()
// //     // create a map from start index to block
// //     val blockMap = blocks.map(b => b.startIdx -> b).toMap
// //     val blockOrder = blocks.map(_.startIdx).sorted

// //     // helper to find next block in lexical order
// //     def nextBlock(currentId: Int): Option[BasicBlock] = {
// //       val idx = blockOrder.indexOf(currentId)
// //       if (idx >= 0 && idx + 1 < blockOrder.size) {
// //         Some(blockMap(blockOrder(idx + 1)))
// //       } else None
// //     }

// //     // helper to find block that *defines* a certain label
// //     def blockByLabel(label: IRLabel): Option[BasicBlock] = {
// //       blocks.find { block =>
// //         block.instrs.exists {
// //           case IRLabelDef(lab) => lab == label
// //           case _ => false
// //         }
// //       }
// //     }

// //     for (block <- blocks) {
// //       block.instrs.lastOption match {
// //         case Some(IRJump(IRLabel(lbl))) =>
// //           // Jump => single edge
// //           blockByLabel(IRLabel(lbl)).foreach { targetBlk =>
// //             edges += CFGEdge(block.startIdx, targetBlk.startIdx, None)
// //           }

// //         case Some(IRJumpTrue(_, IRLabel(lbl))) =>
// //           // True edge
// //           blockByLabel(IRLabel(lbl)).foreach { targetBlk =>
// //             edges += CFGEdge(block.startIdx, targetBlk.startIdx, Some("T"))
// //           }
// //           // False edge => next block in order
// //           nextBlock(block.startIdx).foreach { nxt =>
// //             edges += CFGEdge(block.startIdx, nxt.startIdx, Some("F"))
// //           }

// //         case Some(_: IRReturn) | Some(_: IRExit) =>
// //           // no normal successor (end of function or exit)
// //           ()

// //         case _ =>
// //           // normal fall-through if there's a next block
// //           nextBlock(block.startIdx).foreach { nxt =>
// //             edges += CFGEdge(block.startIdx, nxt.startIdx, None)
// //           }
// //       }
// //     }

// //     edges.toList
// //   }
// // }