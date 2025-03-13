package wacc 

import AnalysisMode.* 

enum AnalysisMode {
    case ANALYSIS_MODE_ON
    case ANALYSIS_MODE_OFF
}

def loopAnalysis(
    ir: List[IRInstr], 
    table: TempVarTable, 
    analysisMode: AnalysisMode
    ): (List[IRInstr], TempVarTable) = {
  // 1) Construct the CFG
  val cfg = constructCFG(ir)
  println("\n==== [Loop Analysis Phase 1] Initial Control Flow Graph (CFG) ====")
  analysisMode match {
    case ANALYSIS_MODE_ON => prettyPrintCFG(cfg)
    case ANALYSIS_MODE_OFF => 
  }
  

  // 2) Compute gen and kill sets
  println("\n==== [Loop Analysis Phase 2] Computing Reaching Definitions ====")
  val genKill = computeGenKill(cfg)
  val reachingDefs = computeReachingDefinitions(cfg, genKill)
  analysisMode match {
    case ANALYSIS_MODE_ON => prettyPrintGenKillSets(genKill)
    case ANALYSIS_MODE_OFF => 
  }

  // 3) Compute dominator sets
  println("\n==== [Loop Analysis Phase 3] Computing Dominator Analysis ====")
  val dominators = computeDominator(cfg)

  // 4) Identify natural loops in the CFG
  println("\n==== [Loop Analysis Phase 4] Identifying Natural Loops in the CFG ====")
  val backEdges = findBackEdges(cfg, dominators)
  val naturalLoops = findNaturalLoops(cfg, backEdges)
  val mergedLoops = mergeLoops(naturalLoops)
  if (mergedLoops.isEmpty) {
    println("There are no loops in this program, control flow analysis ends.")
    return rebuildIR(cfg, table, None, None)
  }
  
  // 5) Detect loop invariants
  println("\n==== [Loop Analysis Phase 5] Detecting Loop Invariants ====")
  val allLoopInvariants = mergedLoops.map { 
    case (header, loopBB) => header -> findLoopInvariants(loopBB, reachingDefs, cfg)
  }
  if (allLoopInvariants.values.flatMap(identity).isEmpty) {
    println("There are no loop invariants, control flow analysis ends.")
    return rebuildIR(cfg, table, None, None)
  } else {
    analysisMode match {
    case ANALYSIS_MODE_ON => 
        prettyPrintMergedLoops(mergedLoops)
        prettyPrintLoopInvariants(allLoopInvariants)
    case ANALYSIS_MODE_OFF => 
  }
  }
  
  // 6) Insert new preheaders and update the CFG for loop invariants
  val (newcfg, preheaderMap) = insertPreheaders(cfg, allLoopInvariants, backEdges)
  println("\n==== [Loop Analysis Phase 6] CFG After Inserting Preheaders ====")
  analysisMode match {
    case ANALYSIS_MODE_ON => prettyPrintCFG(newcfg)
    case ANALYSIS_MODE_OFF => 
  }
  
  
  // 7) Rebuild IR from the updated CFG
  val (newIR, newTable) = rebuildIR(newcfg, table, Some(preheaderMap), Some(mergedLoops))
  analysisMode match {
    case ANALYSIS_MODE_ON => newIR.foreach(instr => println(instr))
    case ANALYSIS_MODE_OFF => 
  }
  
  println("\n==== CFG Analysis Complete! ====")
  
  // Return the final IR and TempVarTable
  (newIR, newTable)
}
