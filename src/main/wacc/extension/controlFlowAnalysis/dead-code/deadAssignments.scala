package wacc

def removeDeadAssignments(
    cfg: ControlFlowGraph,
    blockLiveness: Map[Int, (Set[IRTemp], Set[IRTemp])]
): ControlFlowGraph = {

  val newNodes = cfg.nodes.map { node =>
    val bID = node.block.id
    val (inB, outB) = blockLiveness(bID) 
    val origInstrs = node.block.instructions

    var liveSet = outB
    val reversedKeptInstrs = scala.collection.mutable.ListBuffer[IRInstr]()

    for (instr <- origInstrs.reverse) {
      instr match {
        case IRAssign(dst, src) =>
          if (!liveSet.contains(dst)) {
            // Dead assignment: skip
          } else {
            reversedKeptInstrs.prepend(instr)
            liveSet -= dst
            liveSet ++= varsInOperand(src)
          }

        case IRAssignment(dst @ IRTemp(_), src) =>
          if (!liveSet.contains(dst)) {
            // Dead assignment: skip
          } else {
            reversedKeptInstrs.prepend(instr)
            liveSet -= dst
            liveSet ++= varsInOperand(src)
          }

        // Keep all label definitions regardless of liveness
        case _: IRLabelDef =>
          reversedKeptInstrs.prepend(instr)

        case other =>
          val used = usedVars(other)
          if (hasSideEffect(other) || used.nonEmpty) {
            reversedKeptInstrs.prepend(instr)
            liveSet ++= used
          }
      }
    }

    node.copy(block = node.block.copy(instructions = reversedKeptInstrs.toList))
  }

  cfg.copy(nodes = newNodes)
}
