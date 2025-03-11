package wacc


def controlFlowAnalysis(ir: List[IRInstr]): Unit = {
  // 1) Construct the CFG
  var cfg = constructCFG(ir)
  println("\n==== Initial Control Flow Graph (CFG) ====")
  prettyPrintCFG(cfg)

  // 2) Local constant folding
  cfg = localConstantFold(cfg)
  println("\n==== CFG After Constant Folding ====")
  prettyPrintCFG(cfg)

  // 3) Remove dead if-block edges
  cfg = removeDeadIfBlocks(cfg)
  println("\n==== CFG After Removing Dead If Edges ====")
  prettyPrintCFG(cfg)

  // 4) Remove unreachable blocks via BFS
  cfg = removeUnreachableBlocks(cfg)
  println("\n==== Final CFG (After Removing Unreachable Blocks) ====")
  prettyPrintCFG(cfg)

  // 5) Compute block-level liveness
  println("\n==== [Phase 5] Computing Block-Level Liveness Analysis ====")
  val blockLiveness = computeBlockLiveness(cfg)

  // 6) Remove dead assignments based on liveness analysis
  cfg = removeDeadAssignments(cfg, blockLiveness)
  println("\n==== [Phase 6] CFG After Removing Dead Assignments (Liveness-Based) ====")
  prettyPrintCFG(cfg)

  // // 7) Remove newly unreachable blocks (after removing dead assignments)
  // cfg = removeUnreachableBlocks(cfg)
  // println("\n==== [Phase 7] CFG After Removing Unreachable Blocks (Post Dead Assignment Removal) ====")
  // prettyPrintCFG(cfg)

  // // 8) Merge empty blocks (jump-threading)
  // cfg = mergeEmptyBlocks(cfg)
  // println("\n==== [Phase 8] CFG After Merging Empty Blocks (Jump Threading) ====")
  // prettyPrintCFG(cfg)

  // // 9) Remove unused labels
  // cfg = removeUnusedLabels(cfg)
  // println("\n==== [Phase 9] CFG After Removing Unused Labels ====")
  // prettyPrintCFG(cfg)

  // // 10) Remove newly unreachable blocks (after label removal)
  // cfg = removeUnreachableBlocks(cfg)
  // println("\n==== [Phase 10] CFG After Removing Unreachable Blocks (Post Label Removal) ====")
  // prettyPrintCFG(cfg)


  // 5) Reaching definitions, dominators, loops, etc.
//   val genKill = computeGenKill(cfg)
//   prettyPrintGenKillSets(genKill)
//   val reachingDefs = computeReachingDefinitions(cfg, genKill)
//   prettyPrintReachingDefinitions(reachingDefs)

//   val dominators = computeDominator(cfg)
//   prettyPrintDominators(dominators)

//   val backEdges = findBackEdges(cfg, dominators)
//   val naturalLoops = findNaturalLoops(cfg, backEdges)
//   val mergedLoops = mergeLoops(naturalLoops)
//   prettyPrintMergedLoops(mergedLoops)

//   val allLoopInvariants = mergedLoops.map {
//     case (header, loopBB) => header -> findLoopInvariants(loopBB, reachingDefs, cfg)
//   }
//   prettyPrintLoopInvariants(allLoopInvariants)
}
