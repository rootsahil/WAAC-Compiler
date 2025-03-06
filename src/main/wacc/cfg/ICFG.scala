// package wacc

// case class InterCallEdge(
//     callerCFG: String,      // e.g. "main" or function label
//     callerBlock: Int,       // the block with the IRCall
//     calleeLabel: IRLabel,   // e.g. IRLabel("wacc_getPair")
//     calleeEntryBlock: Int
// )

// case class InterReturnEdge(
//     calleeCFG: String,      // the function label as a String
//     returnBlock: Int,       // block with IRReturn
//     callerCFG: String,      // which CFG do we return to? "main"? or a function label
//     fallThroughBlock: Int   // block that comes after the call in the caller
// )

// /**
//   * A top-level interprocedural CFG structure. It references:
//   *   1) mainCFG: the CFG for main
//   *   2) functionCFGs: the CFGs for each function
//   *   3) callEdges: call site -> function entry
//   *   4) returnEdges: function return -> caller fall-through
//   */
// case class InterproceduralCFG(
//     mainCFG: ControlFlowGraph,
//     functionCFGs: Map[String, ControlFlowGraph],
//     callEdges: List[InterCallEdge],
//     returnEdges: List[InterReturnEdge]
// )

// /**
//   * Builds separate CFGs for main + each function, then records
//   * interprocedural links (call edges, return edges).
//   */
// object InterproceduralCFGBuilder {

//   /**
//     * Build an interprocedural CFG, given:
//     *   - mainIR: the instructions for main
//     *   - funcIRs: a map from IRLabel -> instructions for each function
//     */
//   def buildInterproceduralCFG(
//       mainIR: List[IRInstr],
//       funcIRs: Map[IRLabel, List[IRInstr]]
//   ): InterproceduralCFG = {

//     // 1) Build a CFG for main
//     val mainCFG = new CFGConstructor(mainIR).constructCFG()

//     // 2) Build a CFG for each function => labelName -> ControlFlowGraph
//     val functionCFGMap: Map[String, ControlFlowGraph] = funcIRs.map {
//       case (lbl, irList) =>
//         val cfg = new CFGConstructor(irList).constructCFG()
//         lbl.label -> cfg
//     }

//     // 3) Combine them into a single map of "CFG name" -> ControlFlowGraph
//     //    so we can handle calls from main or from other functions uniformly.
//     val allCFGs: Map[String, ControlFlowGraph] =
//       Map("main" -> mainCFG) ++ functionCFGMap

//     // 4) Collect interprocedural call edges from each CFG
//     val callEdges =
//       // Collect calls in main
//       collectCallEdges("main", mainCFG, allCFGs) ++
//       // Collect calls in each function
//       functionCFGMap.flatMap { case (fnLabel, fnCFG) =>
//         collectCallEdges(fnLabel, fnCFG, allCFGs)
//       }

//     // 5) Collect return edges: link IRReturn in callee -> fall-through in caller
//     val returnEdges = linkReturnsToCallSites(callEdges, allCFGs)

//     // 6) Return the final interprocedural structure
//     InterproceduralCFG(
//       mainCFG,
//       functionCFGMap,
//       callEdges,
//       returnEdges
//     )
//   }

//   /**
//     * Collect call edges from a single CFG (named 'cfgName').
//     * For each IRCall, we connect:
//     *   (callerCFG, callerBlock) => (calleeLabel, calleeEntryBlock).
//     */
//   private def collectCallEdges(
//       cfgName: String,
//       cfg: ControlFlowGraph,
//       allCFGs: Map[String, ControlFlowGraph]
//   ): List[InterCallEdge] = {

//     // Identify each function's "entry block."
//     // Typically the first real block is at blocks.head.id, after the artificial -1.
//     val funcEntryBlockId: Map[String, Int] = allCFGs.collect {
//       case (name, fnCfg) if fnCfg.nodes.nonEmpty =>
//         // The first block in this CFG
//         name -> fnCfg.nodes.head.blockId
//     }

//     val edges = scala.collection.mutable.ListBuffer[InterCallEdge]()

//     // For each block, if it ends with IRCall(...), record a call edge
//     cfg.nodes.foreach { node =>
//       val block = node.block
//       block.instructions.lastOption match {
//         case Some(IRCall(_, IRLabel(fnName))) =>
//           // If we have a function named fnName in allCFGs
//           funcEntryBlockId.get(fnName).foreach { calleeBlock =>
//             edges += InterCallEdge(
//               callerCFG = cfgName,
//               callerBlock = block.id,
//               calleeLabel = IRLabel(fnName),
//               calleeEntryBlock = calleeBlock
//             )
//           }

//         case _ => ()
//       }
//     }

//     edges.toList
//   }

//   /**
//     * Build return edges: For each function's return block, link back
//     * to the caller's "fall-through" block after the call.
//     */
//   private def linkReturnsToCallSites(
//       callEdges: Iterable[InterCallEdge],
//       allCFGs: Map[String, ControlFlowGraph]
//   ): List[InterReturnEdge] = {

//     // 1) Build a "callSiteFallThroughMap":
//     //    functionName => List of (callerCFGName, callerBlockId, fallThroughBlockId)
//     //    so we know: "If we call function F from block X in CFG 'main', we
//     //    fall through to block Y after the call."
//     val callSiteFallThroughMap =
//       buildCallSiteFallThroughMap(callEdges, allCFGs)

//     val returnEdges = scala.collection.mutable.ListBuffer[InterReturnEdge]()

//     // 2) For each function, gather blocks that end in IRReturn
//     //    Then create edges to each caller's "fall-through" block
//     for ((fnName, fnCfg) <- allCFGs if fnName != "main") {
//       // We assume only non-main CFGs are actual functions with returns,
//       // though you could unify that logic if main can call itself, etc.
//       val returnBlocks = fnCfg.nodes.filter { node =>
//         node.block.instructions.lastOption match {
//           case Some(_: IRReturn) => true
//           case _                 => false
//         }
//       }

//       // For each place the function was called
//       callSiteFallThroughMap.get(fnName).foreach { calls =>
//         // calls: List of (callerCFG, callerBlock, fallThroughBlock)
//         for (rBlock <- returnBlocks; (callerName, _callerBlock, ftBlock) <- calls) {
//           returnEdges += InterReturnEdge(
//             calleeCFG = fnName,
//             returnBlock = rBlock.block.id,
//             callerCFG = callerName,
//             fallThroughBlock = ftBlock
//           )
//         }
//       }
//     }

//     returnEdges.toList
//   }

//   /**
//     * For each call site, find the "fall-through" block in the caller.
//     * Then store it in a map:
//     *   "functionName" -> List[(callerName, callerBlock, fallThroughBlock)]
//     * so we can link the function's return blocks back to that fall-through.
//     */
//   private def buildCallSiteFallThroughMap(
//       callEdges: Iterable[InterCallEdge],
//       allCFGs: Map[String, ControlFlowGraph]
//   ): Map[String, List[(String, Int, Int)]] = {

//     val result = scala.collection.mutable.Map[String, List[(String, Int, Int)]]()

//     // Helper to find a "fall-through" or "after_call" edge from callerBlock
//     def findFallThrough(callerCFG: ControlFlowGraph, blockId: Int): Option[Int] = {
//       // Try to find an edge from blockId that is labeled "after_call"
//       // or a normal unlabeled edge
//       callerCFG.edges.find(e => e.from == blockId && e.label.contains("after_call"))
//         .map(_.to)
//         .orElse {
//           // If we have no "after_call" label, try any unlabeled fall-through edge
//           callerCFG.edges.find(e => e.from == blockId && e.label.isEmpty).map(_.to)
//         }
//     }

//     // For each call edge, find the caller's fall-through block
//     // Then add an entry to "functionName" => (callerCFG, callerBlock, fallThroughBlock)
//     for (ce <- callEdges) {
//       // Look up the caller CFG from the combined map
//       allCFGs.get(ce.callerCFG).foreach { callerCFG =>
//         findFallThrough(callerCFG, ce.callerBlock).foreach { ftBlock =>
//           val oldList = result.getOrElse(ce.calleeLabel.label, Nil)
//           result(ce.calleeLabel.label) =
//             (ce.callerCFG, ce.callerBlock, ftBlock) :: oldList
//         }
//       }
//     }

//     result.toMap
//   }

// }
