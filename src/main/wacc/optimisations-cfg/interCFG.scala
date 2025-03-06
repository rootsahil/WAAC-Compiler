// package wacc

// import scala.collection.mutable
// import scala.collection.mutable.{Set => MSet}
// import wacc._
// // A basic block groups a sequence of IR instructions that execute sequentially.
// // Each block is associated with the function (by its IRLabel) and given a unique id.
// // If the block begins with a label definition, we record that in leaderLabel.
// case class BasicBlock(
//   funcLabel: IRLabel, 
//   id: Int,
//   instrs: List[IRInstr],
//   leaderLabel: Option[IRLabel] = None
// ) {
//   override def toString: String = s"${funcLabel.label}_block$id"
// }

// // We distinguish three kinds of edges: Normal (intraprocedural flow), Call, and Return.
// object EdgeKind extends Enumeration {
//   val Normal, Call, Return = Value
// }
// case class CFGEdge(
//   from: BasicBlock,
//   to: BasicBlock,
//   kind: EdgeKind.Value
// ) {
//   override def toString: String = s"$from -> $to [${kind.toString}]"
// }

// // A Graph holds a set of basic blocks (nodes) and CFG edges.
// class Graph {
//   val nodes: MSet[BasicBlock] = MSet()
//   val edges: MSet[CFGEdge] = MSet()
//   var entry: Option[BasicBlock] = None
  
//   def addNode(b: BasicBlock): Unit = nodes += b
//   def addEdge(from: BasicBlock, to: BasicBlock, kind: EdgeKind.Value): Unit =
//     edges += CFGEdge(from, to, kind)
// }

// // -------------------------------------------------------------------
// // CFGBuilder builds basic blocks and CFGs for individual functions,
// // and then merges them into an ICFG with interprocedural call/return edges.
// // -------------------------------------------------------------------
// object CFGBuilder {

//   // Given a list of IR instructions for a function, partition them into basic blocks.
//   // A leader is: the first instruction; any IRLabelDef; or an instruction immediately following
//   // a jump, conditional branch, return, or call.
//   def buildBasicBlocks(funcLabel: IRLabel, instrs: List[IRInstr]): List[BasicBlock] = {
//     val leaders = mutable.Set[Int]()
//     if (instrs.nonEmpty) leaders += 0

//     for (i <- instrs.indices) {
//       instrs(i) match {
//         case IRLabelDef(lbl) =>
//           // Label definitions mark the start of a block.
//           leaders += i
//         case IRJump(_) | IRJumpTrue(_, _) | IRReturn(_) | IRCall(_, _) =>
//           if (i + 1 < instrs.length) leaders += (i + 1)
//         case _ => // nothing to do for other instructions
//       }
//     }
    
//     val sortedLeaders = leaders.toList.sorted
//     // Build blocks: each block starts at a leader index and ends just before the next leader.
//     val blocks = sortedLeaders.zipWithIndex.map { case (start, idx) =>
//       val end = if (idx < sortedLeaders.size - 1) sortedLeaders(idx + 1) else instrs.length
//       val blockInstrs = instrs.slice(start, end)
//       val leaderLabel = blockInstrs.headOption match {
//         case Some(IRLabelDef(lbl)) => Some(lbl)
//         case _ => None
//       }
//       BasicBlock(funcLabel, idx, blockInstrs, leaderLabel)
//     }
//     blocks
//   }

//   // Build an intraprocedural CFG for a single function.
//   // Returns both the list of basic blocks and the Graph.
//   def buildCFGForFunction(funcLabel: IRLabel, instrs: List[IRInstr]): (List[BasicBlock], Graph) = {
//     val blocks = buildBasicBlocks(funcLabel, instrs)
//     val graph = new Graph
//     blocks.foreach(graph.addNode)
//     if (blocks.nonEmpty) graph.entry = Some(blocks.head)

//     // Map IRLabel to basic block for jump targets (if a block starts with a label).
//     val labelToBlock: Map[IRLabel, BasicBlock] = blocks.flatMap { block =>
//       block.leaderLabel.map(lbl => lbl -> block)
//     }.toMap

//     // Add normal edges based on the last instruction of each block.
//     for ((block, idx) <- blocks.zipWithIndex) {
//       block.instrs.lastOption match {
//         case Some(instr) =>
//           instr match {
//             case IRJump(target) =>
//               // Jump to the block starting with the target label.
//               labelToBlock.get(target).foreach { targetBlock =>
//                 graph.addEdge(block, targetBlock, EdgeKind.Normal)
//               }
//             case IRJumpTrue(_, target) =>
//               // Conditional jump: add an edge to the target and a fall-through edge.
//               labelToBlock.get(target).foreach { targetBlock =>
//                 graph.addEdge(block, targetBlock, EdgeKind.Normal)
//               }
//               if (idx + 1 < blocks.size)
//                 graph.addEdge(block, blocks(idx + 1), EdgeKind.Normal)
//             case IRReturn(_) =>
//               // Return instruction: no fall-through.
//             case IRCall(_, _) =>
//               // Call instruction: add fall-through edge.
//               if (idx + 1 < blocks.size)
//                 graph.addEdge(block, blocks(idx + 1), EdgeKind.Normal)
//             case _ =>
//               // Default: add fall-through edge if not the last block.
//               if (idx + 1 < blocks.size)
//                 graph.addEdge(block, blocks(idx + 1), EdgeKind.Normal)
//           }
//         case None =>
//       }
//     }
//     (blocks, graph)
//   }

//   // Build the interprocedural control flow graph (ICFG) from all functions.
//   // funcIRMap maps function labels to their IR information (including body instructions).
//   def buildICFG(funcIRMap: Map[IRLabel, FuncIRInfo]): Graph = {
//     // Build a CFG for each function.
//     val funcCFGs: Map[IRLabel, (List[BasicBlock], Graph)] = funcIRMap.map { case (funcLabel, info) =>
//       funcLabel -> buildCFGForFunction(funcLabel, info.bodyInstr)
//     }.toMap

//     // Create a unified ICFG.
//     val icfg = new Graph
//     for { (_, (_, cfg)) <- funcCFGs } {
//       cfg.nodes.foreach(icfg.addNode)
//       cfg.edges.foreach { edge =>
//         icfg.addEdge(edge.from, edge.to, edge.kind)
//       }
//     }

//     // Add interprocedural edges:
//     // For each basic block that ends with an IRCall, add a call edge to the callee’s entry block,
//     // and add a return edge from every callee block that ends with IRReturn back to the block
//     // following the call block in the caller.
//     for { (callerFuncLabel, (callerBlocks, callerCFG)) <- funcCFGs } {
//       for ((block, idx) <- callerBlocks.zipWithIndex) {
//         block.instrs.lastOption match {
//           case Some(IRCall(_, calleeLabel)) =>
//             funcCFGs.get(calleeLabel) match {
//               case Some((calleeBlocks, calleeCFG)) =>
//                 // Add call edge: from the caller block to the entry block of the callee.
//                 calleeCFG.entry.foreach { calleeEntry =>
//                   icfg.addEdge(block, calleeEntry, EdgeKind.Call)
//                 }
//                 // Add return edges: from every callee exit block (ending with IRReturn)
//                 // back to the block immediately following the call block (if it exists).
//                 if (idx + 1 < callerBlocks.size) {
//                   val returnSite = callerBlocks(idx + 1)
//                   val calleeExitBlocks = calleeBlocks.filter { b =>
//                     b.instrs.lastOption match {
//                       case Some(IRReturn(_)) => true
//                       case _ => false
//                     }
//                   }
//                   calleeExitBlocks.foreach { exitBlock =>
//                     icfg.addEdge(exitBlock, returnSite, EdgeKind.Return)
//                   }
//                 }
//               case None =>
//                 // If the callee is not in our map (e.g. an external function), skip interprocedural edges.
//             }
//           case _ => // Not a call instruction; do nothing.
//         }
//       }
//     }

//     // Optionally, set the ICFG entry to that of the main function.
//     funcCFGs.find { case (lbl, _) => lbl.label == "main" }
//       .flatMap { case (_, (_, cfg)) => cfg.entry }
//       .foreach(icfg.entry = _)

//     icfg
//   }
// }
