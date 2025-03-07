package wacc
import scala.collection.mutable

case class Invariant(temp: IRTemp, bb: CFGNodeID, index: Int)

def findLoopInvariants(
    loopBB: Set[CFGNodeID], 
    reachingDefs: Map[CFGNodeID, ReachingDefinitions], 
    cfg: ControlFlowGraph
): Set[Invariant] = {
    // println("begin finding loop invariant")
    var loopInvariants: mutable.Set[Invariant] = mutable.Set()
    var changed = true
    while (changed) {
        changed = false
        val newInvariants: mutable.Set[Invariant] = mutable.Set()
        for (bb <- loopBB; node <- cfg.nodes.find(_.blockId == bb)) {
            node.block.instructions.zipWithIndex.foreach { case (instr, idx) =>
                val updatedInvariants = instr match {
                    case IRAssign(candidate, IRBinOp(_, src1, src2)) =>
                        // println(s"evaluating if this assign is invariant: ${instr}")
                        insertValidInvariantOperand(candidate, List(src1, src2), bb, reachingDefs, loopBB, cfg, loopInvariants.toSet, idx)
                    case IRAssign(candidate, IRUnOp(_, src1)) =>
                        // println(s"evaluating if this assign is invariant: ${instr}")
                        insertValidInvariantOperand(candidate, List(src1), bb, reachingDefs, loopBB, cfg, loopInvariants.toSet, idx)
                    case IRAssign(candidate, operand) => 
                        operand match {
                            case atom: IRAtom => 
                                // println(s"evaluating if this assign is invariant: ${instr}")
                                insertValidInvariantOperand(candidate, List(atom), bb, reachingDefs, loopBB, cfg,loopInvariants.toSet, idx)
                            case _ => Set()
                        }
                        
                    case _ => Set()
                }
                // println(s"updatedInvariant = ${updatedInvariants}")
                newInvariants ++= updatedInvariants
                // println(s"newVariants = ${newInvariants}")
            }
        }
        // println(s"before calculating the change, loopInvariant = ${loopInvariants}")
        changed = newInvariants.exists(i => !loopInvariants.contains(i))
        // println(s"change = ${changed}")
        // println(s"newInvariants = ${newInvariants}")
        loopInvariants ++= newInvariants
    }

    loopInvariants.toSet
}

private def insertValidInvariantOperand(
    candidate: IRTemp,   // The variable we are trying to mark as invariant
    srcs: List[IRAtom],  // One or two source operands
    currentbb: CFGNodeID,
    reachingDefs: Map[CFGNodeID, ReachingDefinitions],
    loopBB: Set[CFGNodeID],
    cfg: ControlFlowGraph,
    currentInvariants: Set[Invariant],
    idx: Int
): Set[Invariant] = {
    
    if (isRedefinedInLoop(candidate, loopBB, currentbb, reachingDefs)) {
        // println(s"${candidate} is redifined in the loop ${loopBB}")
        return Set()
    }

    //  Check if ALL sources are either constants or already invariant
    if (srcs.forall (atom => isConstantOrValidTemp(atom, currentbb, reachingDefs, loopBB, cfg, currentInvariants))) {
        val newInvariant = Invariant(candidate, currentbb, idx)
        if (!currentInvariants.contains(newInvariant)) {
            // println(s"a new Invariant is found: ${newInvariant}")
            return Set(newInvariant)
        }
    }
    // println(s"${candidate} is not a loop invariant because its atoms are not constant or valid Temp")
    Set()
}


private def isConstantOrValidTemp(
    atom: IRAtom, 
    currentbb: CFGNodeID,
    reachingDefs: Map[CFGNodeID, ReachingDefinitions],
    loopBB: Set[CFGNodeID],
    cfg: ControlFlowGraph,
    currentInvariants: Set[Invariant]
):Boolean = atom match {

    case IRInt(_) | IRBool(_) | IRChar(_) | IRNull | IRParam(_) => 
        // println(s"the IRAtom ${atom} is a constant.")
        true
    case temp@IRTemp(_) => 
        // println(s"the IRAtom ${atom} is a temp.")
        fromOutsideOrInvariant(temp, currentbb, reachingDefs, loopBB, cfg, currentInvariants)
}


private def fromOutsideOrInvariant(
    candidate: IRTemp,
    currentbb: CFGNodeID,
    reachingDefs: Map[CFGNodeID, ReachingDefinitions],
    loopBB: Set[CFGNodeID],
    cfg: ControlFlowGraph,
    currentInvariants: Set[Invariant]
): Boolean = {
    // if candidate is an invariant then it is from outside
    if currentInvariants.map(_.temp).contains(candidate) then return true 
    // find the src of this temp
    val currentSrc = reachingDefs(currentbb).reachIn.flatMap { 
        case (bb, defs) => defs.filter(_.variable == candidate).map(_ => bb) }
    // println(s"source of the temp ${candidate} is ${currentSrc.head}")
    // checks if this src is from outside
    if (currentSrc.isEmpty || currentSrc.size != 1) then return false
    val src = currentSrc.head
    if (!loopBB.contains(src)) {
        val allReachIns = loopBB.flatMap(block => reachingDefs(block).reachIn .flatMap { 
            case (bb, defs) => defs.filter(_.variable == candidate).map(_ => bb) })
        // println(s"finding all the reachIns of ${candidate} in loopBB ${loopBB}: ${allReachIns}")
        // if (allReachIns.size != loopBB.size) then return false
        // val srcSet = allReachIns.toSet
        if (allReachIns.size != 1) then return false
        //check if all src are the same 
        // println(s"check if allReachIns.head ${allReachIns.head} == src ${src}")
        return (allReachIns.head == src)
    }
    false
    }

private def isRedefinedInLoop(
    candidate: IRTemp, 
    loopBB: Set[CFGNodeID], 
    currentbb: CFGNodeID,
    reachingDefs: Map[CFGNodeID, ReachingDefinitions]) = {
    (loopBB - currentbb).exists(blockId =>
        reachingDefs(blockId).dataFlowSets.genSet.exists(_.variable == candidate)
    )
}