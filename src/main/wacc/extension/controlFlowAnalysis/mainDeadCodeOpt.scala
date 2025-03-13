package wacc
import AnalysisMode.*

def deadCodeAnalysis(
    ir: List[IRInstr],
    table: TempVarTable,
    analysisMode: AnalysisMode
): (List[IRInstr], TempVarTable) = {
  // 1) Construct the CFG
  var cfg = constructCFG(ir)
  analysisMode match {
    case ANALYSIS_MODE_ON  => 
      println("\n==== [Dead Code Phase 1] Initial Control Flow Graph (CFG) ====")
      prettyPrintCFG(cfg)
    case ANALYSIS_MODE_OFF =>
  }

  // 2) Local constant folding
  val (cf, moveNext) = localConstantFold(cfg)
  if (moveNext) {
    return (ir, table)
  }
  cfg = cf
  analysisMode match {
    case ANALYSIS_MODE_ON  => 
      println("\n==== [Dead Code Phase 2] CFG After Local Constant Folding (Propagation of Constants) ====")
      prettyPrintCFG(cfg)
    case ANALYSIS_MODE_OFF =>
  }

  // 3) Remove dead if-block edges
  cfg = removeDeadIfBlocks(cfg)
  analysisMode match {
    case ANALYSIS_MODE_ON =>
      println(
        "\n==== [Dead Code Phase 3] CFG After Removing Dead If-Block Edges ===="
      )
      prettyPrintCFG(cfg)
    case ANALYSIS_MODE_OFF =>
  }
  if (cfg.nodes.isEmpty) then return (List(), TempVarTable())

  // 4) Remove unreachable blocks
  cfg = removeUnreachableBlocks(cfg)
  analysisMode match {
    case ANALYSIS_MODE_ON =>
      println(
        "\n==== [Dead Code Phase 4] CFG After Removing Unreachable Blocks ===="
      )
      prettyPrintCFG(cfg)
    case ANALYSIS_MODE_OFF =>
  }
  if (cfg.nodes.isEmpty) then return (List(), TempVarTable())

  // 5) Remove newly unreachable blocks
  cfg = removeUnreachableBlocks(cfg)
  analysisMode match {
    case ANALYSIS_MODE_ON =>
      println(
        "\n==== [Dead Code Phase 5] CFG After Removing Unreachable Blocks ===="
      )
      prettyPrintCFG(cfg)
    case ANALYSIS_MODE_OFF =>
  }
  if (cfg.nodes.isEmpty) then return (List(), TempVarTable())

  rebuildIR(cfg, table, None, None)
}
