package wacc 
import scala.collection.mutable

case class Definition (basicBlockid: Int, variable: IRTemp)
case class DataFlowSets(
    genSet: Set[Definition],
    killSet: Set[IRTemp]
)
case class ReachingDefinitions(
    reachIn: Set[Definition],
    reachOut: Set[Definition]
)

// compute the gen set and kill set for each basic block 
// and output a map of BasicBlockId -> DataFlowSets
def computeGenKill(cfg: ControlFlowGraph): Map[Int, DataFlowSets] = {
    // mutable set to keep track of previous definitions
    val allDefs: mutable.Set[IRTemp] = mutable.Set()
    // output map
    val genKillMap: mutable.Map[Int, DataFlowSets] = mutable.Map()

    cfg.nodes.foreach { node =>
      val genSet: mutable.Set[Definition] = mutable.Set()
      val killSet: mutable.Set[IRTemp]    = mutable.Set()
      node.block.instructions.zipWithIndex.foreach { case (instr, index) =>
        instr match {
        case IRAssign(target, _)     => 
            val newDef = Definition(index, target)
            allDefs.filter(_ == target).foreach(d => killSet += target)
            genSet += newDef
            allDefs += target
        case _ => 
      }}
        // add the sets of this block to the output map
        genKillMap(node.block.id) = DataFlowSets(genSet.toSet, killSet.toSet) 
    }

    genKillMap.toMap
}

def computeReachingDefinitions(
  cfg: ControlFlowGraph,
  genKill: Map[Int, DataFlowSets]
): Map[Int, ReachingDefinitions] = {

  val reachIn: mutable.Map[Int, Set[Definition]] = mutable.Map().withDefaultValue(Set())
  val reachOut: mutable.Map[Int, Set[Definition]] = mutable.Map()
  
  genKill.foreach { case (blockId, data) => reachOut(blockId) = data.genSet}

  var changed = true

  while (changed) {
    changed = false

    for (node <- cfg.nodes) {
      val blockId = node.block.id
      // filter out the list of immediate predecessor 
      val predecessors = cfg.edges.filter(_.to == blockId).map(_.from)

      // Compute new ReachIn(BB) = union of ReachOut(P) for all predecessors
      val newReachIn = Set() ++ predecessors.flatMap(p => reachOut.getOrElse(p, Set()))

      // Compute new ReachOut(BB) = GEN(BB) ∪ (ReachIn(BB) - KILL(BB))
      val (gen, kill) = (genKill(blockId).genSet, genKill(blockId).killSet)
      val newReachOut = Set() ++ (gen ++ newReachIn.filterNot(d => kill.contains(d.variable)))

      // Check if IN or OUT sets have changed
      if (newReachIn != reachIn(blockId) || newReachOut != reachOut(blockId)) {
        reachIn(blockId) = newReachIn
        reachOut(blockId) = newReachOut
        changed = true
      }
    }
  }

  // Convert mutable sets to immutable before returning
  cfg.nodes.map { node =>
    node.block.id -> ReachingDefinitions(reachIn(node.block.id).toSet, reachOut(node.block.id).toSet)
  }.toMap
}
