package wacc

def controlFlowAnalysis(ir: List[IRInstr]): Unit = {
    // contruct the cfg 
    val cfg = constructCFG(ir)
    prettyPrintCFG(cfg)

    // find the reaching definition 
    val genKill = computeGenKill(cfg)
    prettyPrintGenKillSets(genKill)
    val reachingDefs = computeReachingDefinitions(cfg, genKill)
    prettyPrintReachingDefinitions(reachingDefs)

    // find the dominator sets
    val dominators = computeDominator(cfg)
    prettyPrintDominators(dominators)

    // identify the loops
    val backEdges = findBackEdges(cfg, dominators)
    val naturalLoops = findNaturalLoops(cfg, backEdges)
    val mergedLoops = mergeLoops(naturalLoops)
    prettyPrintMergedLoops(mergedLoops)

    // find all loop invariants
    val allLoopInvariants = mergedLoops.map { 
      case (header, loopBB) => header -> findLoopInvariants(loopBB, reachingDefs, cfg)
    }
    prettyPrintLoopInvariants(allLoopInvariants)

    // insert the new preheader and update the blocks inside the nodes 
    val newcfg = insertPreheaders(cfg, allLoopInvariants) 
    prettyPrintCFG(newcfg)

}