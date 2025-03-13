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
  
  analysisMode match {
    case ANALYSIS_MODE_ON  => 
      println("\n==== [Loop Analysis Phase 1] Initial Control Flow Graph (CFG) ====")
      prettyPrintCFG(cfg)
    case ANALYSIS_MODE_OFF =>
  }

  // 2) Compute gen and kill sets
  val genKill = computeGenKill(cfg)
  val reachingDefs = computeReachingDefinitions(cfg, genKill)
  analysisMode match {
    case ANALYSIS_MODE_ON  => 
        println("\n==== [Loop Analysis Phase 2] Computing Reaching Definitions ====")
        prettyPrintGenKillSets(genKill)
    case ANALYSIS_MODE_OFF =>
  }

  // 3) Compute dominator sets
 
  val dominators = computeDominator(cfg)
  analysisMode match {
      case ANALYSIS_MODE_ON =>
        println("\n==== [Loop Analysis Phase 3] Computing Dominator Analysis ====")
      case ANALYSIS_MODE_OFF =>
    }

  // 4) Identify natural loops in the CFG
  val backEdges = findBackEdges(cfg, dominators)
  val naturalLoops = findNaturalLoops(cfg, backEdges)
  val mergedLoops = mergeLoops(naturalLoops)
  if (mergedLoops.isEmpty) {
    analysisMode match {
      case ANALYSIS_MODE_ON =>
        println("There are no loops in this program.")
        println("==== Loop Analysis Complete! ====")
      case ANALYSIS_MODE_OFF =>
    }
    return rebuildIR(cfg, table, None, None)
  }
  analysisMode match {
      case ANALYSIS_MODE_ON =>
        println(
    "\n==== [Loop Analysis Phase 4] Identifying Natural Loops in the CFG ===="
  )
        prettyPrintMergedLoops(mergedLoops)
      case ANALYSIS_MODE_OFF =>
    }

  // 5) Detect loop invariants
  val allLoopInvariants = mergedLoops.map { case (header, loopBB) =>
    header -> findLoopInvariants(loopBB, reachingDefs, cfg)
  }
  if (allLoopInvariants.values.flatMap(identity).isEmpty) {
    analysisMode match {
      case ANALYSIS_MODE_ON =>
        println("There are no loop invariants.")
        println("==== Loop Analysis Complete! ====")
      case ANALYSIS_MODE_OFF =>
    }
    return rebuildIR(cfg, table, None, None)
  } else {
    analysisMode match {
      case ANALYSIS_MODE_ON =>
          println("\n==== [Loop Analysis Phase 5] Detecting Loop Invariants ====")
        prettyPrintLoopInvariants(allLoopInvariants)
      case ANALYSIS_MODE_OFF =>
    }
  }

  // 6) Insert new preheaders and update the CFG for loop invariants
  val (newcfg, preheaderMap) =
    insertPreheaders(cfg, allLoopInvariants, backEdges)
  analysisMode match {
    case ANALYSIS_MODE_ON  => 
       println("\n==== [Loop Analysis Phase 6] CFG After Inserting Preheaders ====")
       prettyPrintCFG(newcfg)
    case ANALYSIS_MODE_OFF =>
  }

  // 7) Rebuild IR from the updated CFG
  val (newIR, newTable) =
    rebuildIR(newcfg, table, Some(preheaderMap), Some(mergedLoops))
  analysisMode match {
    case ANALYSIS_MODE_ON  => 
      println("Optimised Final IR:\n")
      newIR.foreach(instr => println(instr))
      println("==== Loop Analysis Complete! ====")
    case ANALYSIS_MODE_OFF =>
  }

  // Return the final IR and TempVarTable
  (newIR, newTable)
}
