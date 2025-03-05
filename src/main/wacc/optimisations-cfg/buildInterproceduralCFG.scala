// def buildInterproceduralCF(): ControlFlowGraph = {
//   import FuncIRMap.getAllFunctions

//   // A container to hold the CFG for each function
//   // We'll combine them later.
//   case class FuncCFGData(
//     blocks:   List[BasicBlock],
//     nodes:    List[CFGNode],
//     edges:    List[CFGEdge],
//     entryId:  Int,            // ID of the first block in that function
//     retBlockIds: List[Int]    // IDs of blocks that end in IRReturn
//   )

//   val funcDataMap = scala.collection.mutable.Map[IRLabel, FuncCFGData]()
//   val allEdges    = scala.collection.mutable.ListBuffer[CFGEdge]()
//   val allNodes    = scala.collection.mutable.ListBuffer[CFGNode]()

//   // 1) Build intraprocedural CFG for each function in FuncIRMap
//   for ((funcLabel, funcInfo) <- getAllFunctions) {
//     val ir = funcInfo.bodyIR

//     // Identify leaders (with call as terminator)
//     val leaders = identifyLeaders(ir)
//     // Partition
//     val blocks = partitionIntoBasicBlocks(ir, leaders)
//     // Build intraprocedural edges ignoring calls/returns
//     val (nodes, edges) = buildIntraproceduralCFG(blocks)

//     // The entry block = blocks.head.id
//     val entryId = if (blocks.nonEmpty) blocks.head.id else -999

//     // Collect the blocks that end with IRReturn
//     val retBlocks = blocks.collect {
//       case b if b.instructions.nonEmpty && b.instructions.last.isInstanceOf[IRReturn] =>
//         b.id
//     }

//     // Keep them for later
//     funcDataMap(funcLabel) = FuncCFGData(
//       blocks      = blocks,
//       nodes       = nodes,
//       edges       = edges,
//       entryId     = entryId,
//       retBlockIds = retBlocks
//     )

//     // We'll combine them all in a single big CFG
//     allNodes ++= nodes
//     allEdges ++= edges
//   }

//   //
//   // 2) Add cross‐function edges (call site -> callee entry, callee return -> caller continuation).
//   //

//   // We need quick lookup of "funcLabel -> entryId" and "funcLabel -> retBlockIds"
//   val funcEntryMap:  Map[IRLabel, Int]       = funcDataMap.view.mapValues(_.entryId).toMap
//   val funcRetMap:    Map[IRLabel, List[Int]] = funcDataMap.view.mapValues(_.retBlockIds).toMap

//   // For each function, look at each block that ends with IRCall
//   // Then add an edge from "call block" to "callee's entry block."
//   // Also record a "continuation block" for returning.
//   val callSites = scala.collection.mutable.ListBuffer[
//     (IRLabel /*callee*/, Int /*callBlockId*/, Option[Int] /*continuation*/ )
//   ]()

//   for ((funcLabel, fdata) <- funcDataMap) {
//     val blocks = fdata.blocks
//     for ((block, idx) <- blocks.zipWithIndex) {
//       if (block.instructions.nonEmpty) {
//         block.instructions.last match {
//           case IRCall(_, IRLabel(calleeName)) =>
//             // link callBlock -> callee entry
//             // We have an IRLabel(calleeName). The actual function IR is likely stored under IRLabel(calleeName).
//             funcEntryMap.get(IRLabel(calleeName)).foreach { calleeEntry =>
//               allEdges += CFGEdge(block.id, calleeEntry, Some(s"call $calleeName"))
//             }
//             // continuation is the next block in the same function, if it exists
//             val contBlock =
//               if (idx + 1 < blocks.size) Some(blocks(idx+1).id) else None

//             // record the call site
//             callSites += ((IRLabel(calleeName), block.id, contBlock))

//           case _ => ()
//         }
//       }
//     }
//   }

//   // Now connect each callee's return block -> all possible caller continuations
//   // (context-insensitive: all returns can go to all callers).
//   for ((calleeLabel, retBlocks) <- funcRetMap) {
//     // find all call sites that call 'calleeLabel'
//     val theseCalls = callSites.filter(_._1 == calleeLabel)
//     for (retBlk <- retBlocks; (_, callBlockId, maybeCont) <- theseCalls) {
//       maybeCont.foreach { contId =>
//         allEdges += CFGEdge(retBlk, contId, Some(s"return-to-$callBlockId"))
//       }
//     }
//   }

//   //
//   // 3) Optionally add a global entry node that calls "main"
//   //
//   // If you have a known "main" function label, do something like:
//   //   val globalEntryId = -1
//   //   allEdges += CFGEdge(globalEntryId, funcEntryMap(IRLabel("main")), Some("start main"))
//   //   ...
//   //

//   // Build final list of nodes.  If you did add a global entry node, you can:
//   //   val globalEntryNode = CFGNode(-1, BasicBlock(-1, Nil))
//   //   allNodes += globalEntryNode
//   //   val globalExitId = -2
//   //   ...
//   // Or skip if you prefer multiple entries/exits.

//   // For now, let’s pick “entryNode” and “exitNode” arbitrarily:
//   val entryId = -1
//   val exitId  = -2

//   // Finally, return one big CFG
//   ControlFlowGraph(
//     entryNode = entryId,
//     exitNode  = exitId,
//     nodes     = allNodes.toList,
//     edges     = allEdges.toList
//   )
// }