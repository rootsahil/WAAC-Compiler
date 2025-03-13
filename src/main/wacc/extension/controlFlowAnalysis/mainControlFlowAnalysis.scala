package wacc

def controlFlowAnalysis(ir: List[IRInstr], table: TempVarTable): (List[IRInstr], TempVarTable) = {
  // 1) Construct the CFG
  var cfg = constructCFG(ir)
  println("\n==== [Phase 1] Initial Control Flow Graph (CFG) ====")
  prettyPrintCFG(cfg)

  // 2) Local constant folding
  cfg = localConstantFold(cfg)
  println("\n==== [Phase 2] CFG After Local Constant Folding (Propagation of Constants) ====")
  prettyPrintCFG(cfg)

  // 3) Remove dead if-block edges
  cfg = removeDeadIfBlocks(cfg)
  println("\n==== [Phase 3] CFG After Removing Dead If-Block Edges ====")
  prettyPrintCFG(cfg)
  if (cfg.nodes.isEmpty) then return (List(), TempVarTable())

  // 4) Remove unreachable blocks
  cfg = removeUnreachableBlocks(cfg)
  println("\n==== [Phase 4] CFG After Removing Unreachable Blocks ====")
  prettyPrintCFG(cfg)
  if (cfg.nodes.isEmpty) then return (List(), TempVarTable())

  // 5) Compute block-level liveness
  println("\n==== [Phase 5] Computing Block-Level Liveness Analysis ====")
  val blockLiveness = computeBlockLiveness(cfg)
  println(blockLiveness)

  // 6) Remove dead assignments
  cfg = removeDeadAssignments(cfg, blockLiveness)
  println("\n==== [Phase 6] CFG After Removing Dead Assignments ====")
  prettyPrintCFG(cfg)
  if (cfg.nodes.isEmpty) then return (List(), TempVarTable())

  // 7) Remove newly unreachable blocks
  cfg = removeUnreachableBlocks(cfg)
  println("\n==== [Phase 7] CFG After Removing Unreachable Blocks ====")
  prettyPrintCFG(cfg)
  if (cfg.nodes.isEmpty) then return (List(), TempVarTable())

  // // 8) Merge empty blocks (jump-threading)
  // cfg = mergeEmptyBlocks(cfg)
  // println("\n==== [Phase 8] CFG After Merging Empty Blocks ====")
  // prettyPrintCFG(cfg)
  // if (cfg.nodes.isEmpty) then return (List(), TempVarTable())

  // // 9) Remove unused labels
  // cfg = removeUnusedLabels(cfg)
  // println("\n==== [Phase 9] CFG After Removing Unused Labels ====")
  // prettyPrintCFG(cfg)
  // if (cfg.nodes.isEmpty) then return (List(), TempVarTable())

  // // NEW STEP: Remove empty blocks
  // cfg = removeEmptyBlocks(cfg)
  // println("\n==== [Phase 9.5] CFG After Removing Empty Blocks ====")
  // prettyPrintCFG(cfg)
  // if (cfg.nodes.isEmpty) then return (List(), TempVarTable())

  // // 10) Remove unreachable blocks again
  // cfg = removeUnreachableBlocks(cfg)
  // println("\n==== [Phase 10] CFG After Removing Unreachable Blocks (Post Label Removal) ====")
  // prettyPrintCFG(cfg)
  // if (cfg.nodes.isEmpty) then return (List(), TempVarTable())

  // 11) Advanced Flow Analysis: Reaching Definitions, Dominators, Loops, and Invariant Detection
  println("\n==== [Phase 11] Computing Reaching Definitions ====")
  val genKill = computeGenKill(cfg)
  val reachingDefs = computeReachingDefinitions(cfg, genKill)
  prettyPrintGenKillSets(genKill)

  // 12) Compute dominator sets
  println("\n==== [Phase 12] Computing Dominator Analysis ====")
  val dominators = computeDominator(cfg)

  // 13) Identify natural loops in the CFG
  println("\n==== [Phase 13] Identifying Natural Loops in the CFG ====")
  val backEdges = findBackEdges(cfg, dominators)
  val naturalLoops = findNaturalLoops(cfg, backEdges)
  val mergedLoops = mergeLoops(naturalLoops)
  if (mergedLoops.isEmpty) {
    println("There are no loops in this program, control flow analysis ends.")
    return rebuildIR(cfg, table, None, None)
  }
  
  // 14) Detect loop invariants
  println("\n==== [Phase 14] Detecting Loop Invariants ====")
  val allLoopInvariants = mergedLoops.map { 
    case (header, loopBB) => header -> findLoopInvariants(loopBB, reachingDefs, cfg)
  }
  if (allLoopInvariants.values.flatMap(identity).isEmpty) {
    println("There are no loop invariants, control flow analysis ends.")
    return rebuildIR(cfg, table, None, None)
  } else {
    prettyPrintMergedLoops(mergedLoops)
    prettyPrintLoopInvariants(allLoopInvariants)
  }
  
  // 15) Insert new preheaders and update the CFG for loop invariants
  val (newcfg, preheaderMap) = insertPreheaders(cfg, allLoopInvariants, backEdges)
  println("\n==== [Phase 15] CFG After Inserting Preheaders ====")
  prettyPrintCFG(newcfg)
  
  // 16) Rebuild IR from the updated CFG
  val (newIR, newTable) = rebuildIR(newcfg, table, Some(preheaderMap), Some(mergedLoops))
  newIR.foreach(instr => println(instr))
  println("\n==== [Final Phase] CFG Analysis Complete! ====")
  
  // Return the final IR and TempVarTable
  (newIR, newTable)
}
