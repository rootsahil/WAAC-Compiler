package wacc

def controlFlowAnalysis(ir: List[IRInstr]): List[IRInstr] = {
    // contruct the cfg 
    val cfg = constructCFG(ir)
    prettyPrintCFG(cfg)

    // find the reaching definition 
    val genKill = computeGenKill(cfg)
    val reachingDefs = computeReachingDefinitions(cfg, genKill)

    // find the dominator sets
    val dominators = computeDominator(cfg)

    // identify the loops
    val backEdges = findBackEdges(cfg, dominators)
    val naturalLoops = findNaturalLoops(cfg, backEdges)
    val mergedLoops = mergeLoops(naturalLoops)
    if (mergedLoops.isEmpty) {
      println("There are no loops in this program, control flow analysis ends.")
      return ir
    }

    // find all loop invariants
    val allLoopInvariants = mergedLoops.map { 
      case (header, loopBB) => header -> findLoopInvariants(loopBB, reachingDefs, cfg)
    }
    if (allLoopInvariants.values.flatMap(identity).isEmpty) {
      println("There are no loop invariants, control flow analysis ends.")
      return ir
    } else {
      // prettyPrintGenKillSets(genKill)
      // prettyPrintReachingDefinitions(reachingDefs)
      // prettyPrintDominators(dominators)
      prettyPrintMergedLoops(mergedLoops)
      prettyPrintLoopInvariants(allLoopInvariants)
    }
    
    // insert the new preheader and update the blocks inside the nodes 
    val (newcfg, preheaderMap) = insertPreheaders(cfg, allLoopInvariants, backEdges) 
    prettyPrintCFG(newcfg)
    val newIR = rebuildIR(newcfg, preheaderMap, mergedLoops)
    newIR.foreach {
      instr => println(instr)
    }
    newIR
}