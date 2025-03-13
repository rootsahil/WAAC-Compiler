package wacc
import scala.collection.mutable

def findBackEdges(cfg: ControlFlowGraph, dominators: DomMap): Set[CFGEdge] = {
  cfg.edges.collect {
    case edge @ CFGEdge(from, to, _)
        if from != cfg.entryNode && dominators(from).contains(to) =>
      edge
  }.toSet
}

// returns a list of header node ID -> loopBBs
def findNaturalLoops(
    cfg: ControlFlowGraph,
    backEdges: Set[CFGEdge]
): List[(CFGNodeID, Set[CFGNodeID])] = {
  backEdges.map { case CFGEdge(from, to, _) => // `to` is the loop header
    val loopNodes =
      mutable.Set(to, from) // Start with the header and back edge source
    var worklist = List(from)

    while (worklist.nonEmpty) {
      val node = worklist.head
      worklist = worklist.drop(1)

      for (pred <- getPredeccesors(node, cfg) if !loopNodes.contains(pred)) {
        loopNodes += pred
        worklist ::= pred
      }
    }
    (to, loopNodes.toSet)
  }.toList
}

// merge the loops with the same header and return a map of header id -> loopBBs
def mergeLoops(
    naturalLoops: List[(CFGNodeID, Set[CFGNodeID])]
): Map[CFGNodeID, Set[CFGNodeID]] = {
  naturalLoops
    .groupBy(_._1) // Group by loop header
    .view
    .mapValues(_.map(_._2).reduce(_ ++ _)) // Merge loop bodies
    .toMap
}
