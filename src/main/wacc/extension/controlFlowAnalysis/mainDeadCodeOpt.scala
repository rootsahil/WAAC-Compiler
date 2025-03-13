package wacc
import AnalysisMode.* 

def deadCodeAnalysis(
    ir: List[IRInstr], 
    table: TempVarTable, 
    analysisMode: AnalysisMode
    ): (List[IRInstr], TempVarTable) = {
  // 1) Construct the CFG
  var cfg = constructCFG(ir)
  println("\n==== [Phase 1] Initial Control Flow Graph (CFG) ====")
  analysisMode match {
    case ANALYSIS_MODE_ON => prettyPrintCFG(cfg)
    case ANALYSIS_MODE_OFF => 
  }

  // 2) Local constant folding
  val (cf, moveNext) = localConstantFold(cfg)
  if (moveNext) {
    return (ir, table)
  }
  cfg = cf
  println("\n==== [Phase 2] CFG After Local Constant Folding (Propagation of Constants) ====")
  analysisMode match {
    case ANALYSIS_MODE_ON => prettyPrintCFG(cfg)
    case ANALYSIS_MODE_OFF => 
  }

  // 3) Remove dead if-block edges
  cfg = removeDeadIfBlocks(cfg)
  println("\n==== [Phase 3] CFG After Removing Dead If-Block Edges ====")
  analysisMode match {
    case ANALYSIS_MODE_ON => prettyPrintCFG(cfg)
    case ANALYSIS_MODE_OFF => 
  }
  if (cfg.nodes.isEmpty) then return (List(), TempVarTable())

  // 4) Remove unreachable blocks
  cfg = removeUnreachableBlocks(cfg)
  println("\n==== [Phase 4] CFG After Removing Unreachable Blocks ====")
  analysisMode match {
    case ANALYSIS_MODE_ON => prettyPrintCFG(cfg)
    case ANALYSIS_MODE_OFF => 
  }
  if (cfg.nodes.isEmpty) then return (List(), TempVarTable())

  // 5) Compute block-level liveness
  // println("\n==== [Phase 5] Computing Block-Level Liveness Analysis ====")
  // val blockLiveness = computeBlockLiveness(cfg)
  // analysisMode match {
  //   case ANALYSIS_MODE_ON => println(blockLiveness)
  //   case ANALYSIS_MODE_OFF => 
  // }

  // // 6) Remove dead assignments
  // cfg = removeDeadAssignments(cfg, blockLiveness)
  // println("\n==== [Phase 6] CFG After Removing Dead Assignments ====")
  // analysisMode match {
  //   case ANALYSIS_MODE_ON => prettyPrintCFG(cfg)
  //   case ANALYSIS_MODE_OFF => 
  // }
  // if (cfg.nodes.isEmpty) then return (List(), TempVarTable())

  // 7) Remove newly unreachable blocks
  cfg = removeUnreachableBlocks(cfg)
  println("\n==== [Phase 7] CFG After Removing Unreachable Blocks ====")
  analysisMode match {
    case ANALYSIS_MODE_ON => prettyPrintCFG(cfg)
    case ANALYSIS_MODE_OFF => 
  }
  if (cfg.nodes.isEmpty) then return (List(), TempVarTable())

  rebuildIR(cfg, table, None, None)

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
}
