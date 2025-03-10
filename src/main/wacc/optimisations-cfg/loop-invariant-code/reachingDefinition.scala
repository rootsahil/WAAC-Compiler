package wacc 
import scala.collection.mutable

// instrIndx is the index of the instruction where variable assigned
case class Definition (instrIdx: Int, variable: IRTemp)

// CFGNodeId is the ID of a basic block, and then we have a set of variable definitons that reach this block
type ReachingDef = Set[(CFGNodeID, Set[Definition])]

// each basic block has two sets: a gen set (what new assignemnts are created in this block), and a killSet (what previous assignments are invalidated)
case class DataFlowSets(
    genSet: Set[Definition],
    killSet: Set[IRTemp]
)

// for each basic block - we track what definions are genered / killed in dataFlowSets - as well as what definitons reach the block before it runs - and what definitons leave the block after it executes
case class ReachingDefinitions(
    dataFlowSets: DataFlowSets,
    reachIn: ReachingDef, 
    reachOut: ReachingDef
)

// compute the gen set and kill set for each basic block 
// and output a map of BasicBlockId -> DataFlowSets
def computeGenKill(cfg: ControlFlowGraph): Map[CFGNodeID, DataFlowSets] = {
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
  genKill: Map[CFGNodeID, DataFlowSets]
): Map[CFGNodeID, ReachingDefinitions] = {

  val reachIn: mutable.Map[CFGNodeID, ReachingDef] = mutable.Map()
  val reachOut: mutable.Map[CFGNodeID, ReachingDef] = mutable.Map()
  
  genKill.foreach { case (blockId, data) => reachOut(blockId) = Set(blockId -> data.genSet)}

  var changed = true

  while (changed) {
    changed = false

    for (node <- cfg.nodes) {
      val blockId = node.block.id
      // filter out the list of immediate predecessor 
      val predecessors = getPredeccesors(node.blockId, cfg)

      // Compute new ReachIn(BB) = union of ReachOut(P) for all predecessors
      val newReachIn = Set() ++ predecessors.flatMap(p => reachOut.getOrElse(p, Set()))

      // Compute new ReachOut(BB) = GEN(BB) ∪ (ReachIn(BB) - KILL(BB))
      val (gen, kill) = (Set(blockId -> genKill(blockId).genSet), genKill(blockId).killSet)
      val newReachOut = Set() ++ (gen ++  newReachIn.map { case (bb, defs) =>
                (bb, defs.filterNot(d => kill.contains(d.variable))) //  Remove only killed definitions
            })

      // Check if IN or OUT sets have changed
      if (newReachIn != reachIn.getOrElse(blockId, Set()) || 
          newReachOut != reachOut.getOrElse(blockId, Set())) {
        reachIn(blockId) = newReachIn
        reachOut(blockId) = newReachOut
        changed = true
      }
    }
  }

  // Convert mutable sets to immutable before returning
  cfg.nodes.map { node =>
    node.block.id -> ReachingDefinitions(genKill(node.blockId), reachIn.getOrElse(node.block.id, Set()).toSet,
            reachOut.getOrElse(node.block.id, Set()).toSet)
  }.toMap
}

// def removeDeadAssignments(cfg: ControlFlowGraph, reachingDefs: Map[CFGNodeID, ReachingDefinitions]): ControlFlowGraph = {
//   // For each basic block in the CFG:
//   val newNodes = cfg.nodes.map { node =>
//     // Filter the instructions of the block:
//     val liveInstrs = node.block.instructions.filter {
//       case IRAssign(dst, _) =>
//         // Check across all blocks if the assignment's variable (dst) ever appears in a reaching definition.
//         reachingDefs.exists { case (_, rd) =>
//           rd.reachOut.exists { case (_, defs) =>
//             defs.exists(_.variable == dst) // If found, then this assignment is needed.
//           }
//         }
//       case _ => true  // All non-assignment instructions are kept.
//     }
//     // Create a new block with only the "live" instructions.
//     node.copy(block = node.block.copy(instructions = liveInstrs))
//   }
//   // Return a new CFG with the cleaned-up blocks.
//   cfg.copy(nodes = newNodes)
// }
