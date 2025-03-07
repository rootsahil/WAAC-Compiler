package wacc
import scala.collection.mutable

case class Invariant(temp: IRTemp, bb: CFGNodeID, index: Int)

def findLoopInvariants(
    loopBB: Set[CFGNodeID], 
    reachingDefs: Map[CFGNodeID, ReachingDefinitions], 
    cfg: ControlFlowGraph
): Set[Invariant] = {
    
    var loopInvariants: mutable.Set[Invariant] = mutable.Set()
    var changed = true

    while (changed) {
        changed = false
        for (bb <- loopBB; node <- cfg.nodes.find(_.blockId == bb)) {
            node.block.instructions.zipWithIndex.foreach { case (instr, idx) =>
                val (updatedInvariants, updatedChange) = instr match {
                    case IRAssign(candidate, IRBinOp(_, src1, src2)) =>
                        insertValidInvariantOperand(candidate, List(src1, src2), bb, reachingDefs, loopBB, cfg, loopInvariants.toSet, idx, changed)
                    case IRAssign(candidate, IRUnOp(_, src1)) =>
                        insertValidInvariantOperand(candidate, List(src1), bb, reachingDefs, loopBB, cfg, loopInvariants.toSet, idx, changed)
                    case IRAssign(candidate, operand) => 
                        operand match {
                            case atom: IRAtom => 
                                insertValidInvariantOperand(candidate, List(atom), bb, reachingDefs, loopBB, cfg, loopInvariants.toSet, idx, changed)
                            case _ => (loopInvariants, changed)
                        }
                        
                    case _ => (loopInvariants, changed)
                }
                changed = updatedChange
                loopInvariants ++ updatedInvariants
        }
    }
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
    idx: Int,
    changed: Boolean
): (Set[Invariant], Boolean) = {
    
    if (isRedefinedInLoop(candidate, loopBB, reachingDefs)) then return (Set(), changed)

    //  Check if ALL sources are either constants or already invariant
    if (srcs.forall (atom => isConstantOrValidTemp(atom, currentbb, reachingDefs, loopBB, cfg, currentInvariants))) {
        val newInvariant = Invariant(candidate, currentbb, idx)
        if (!currentInvariants.contains(newInvariant)) {
            return (Set(newInvariant), true)
        }
    }
    (Set(), changed)
}


private def isConstantOrValidTemp(
    atom: IRAtom, 
    currentbb: CFGNodeID,
    reachingDefs: Map[CFGNodeID, ReachingDefinitions],
    loopBB: Set[CFGNodeID],
    cfg: ControlFlowGraph,
    currentInvariants: Set[Invariant]
):Boolean = atom match {
    case IRInt(_) | IRBool(_) | IRChar(_) | IRNull | IRParam(_) => true
    case temp@IRTemp(_) => fromOutsideOrInvariant(temp, currentbb, reachingDefs, loopBB, cfg, currentInvariants)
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
    val currentSrc = reachingDefs(currentbb).reachIn.filter(_.variable == candidate).map(_.basicBlockid)
    // checks if this src is from outside
    if (currentSrc.isEmpty || currentSrc.size != 1) then return false
    val src = currentSrc.head
    if (!loopBB.contains(src)) {
        val allReachIns = loopBB.flatMap(block => reachingDefs(block).reachIn.filter(_.variable == candidate).map(_.basicBlockid))
        if (allReachIns.size != loopBB.size) then return false
        val srcSet = allReachIns.toSet
        if (srcSet.size != 1) then return false
        //check if all src are the same 
        return (srcSet.head == src)
    }
    false
    }
private def isRedefinedInLoop(candidate: IRTemp, loopBB: Set[CFGNodeID], reachingDefs: Map[CFGNodeID, ReachingDefinitions]) = {
    loopBB.exists(blockId =>
        reachingDefs(blockId).reachOut.exists(_.variable == candidate)
    )
}