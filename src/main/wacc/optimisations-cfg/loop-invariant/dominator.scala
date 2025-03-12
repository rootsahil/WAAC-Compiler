package wacc

import scala.collection.mutable


def computeDominator(cfg: ControlFlowGraph): DomMap = {
  // Define the virtual start node. Adjust this if your CFG uses a different start.
  val startNodeId = -1
  println(s"Start Node: $startNodeId")

  // Initialize the dominator map.
  // The start node is only dominated by itself.
  val domMap: MutableDomMap = mutable.Map()
  domMap(startNodeId) = Set(startNodeId)

  // Gather all block IDs (include the start node)
  val allBlockIds: Set[Int] = cfg.nodes.map(_.blockId).toSet + startNodeId

  // Initialize all nodes (except the start node) with the full set of nodes as dominators.
  for (node <- cfg.nodes if node.blockId != startNodeId) {
    domMap(node.blockId) = allBlockIds
  }

  // Iteratively refine the dominator sets until a fixed point is reached.
  var changed = true
  while (changed) {
    changed = false
    for (node <- cfg.nodes if node.blockId != startNodeId) {
      // Convert the list of predecessors to a Set[Int]
      val preds: Set[Int] = getPredeccesors(node.blockId, cfg).toSet
      println(s"Node: ${node.blockId}, Predecessors: $preds")

      // If there are no predecessors, then the node is only dominated by itself.
      // Otherwise, take the intersection of the dominators for all predecessors.
      val intersectDoms: Set[Int] =
        if (preds.isEmpty) Set.empty[Int]
        else preds
          .map(p => domMap.getOrElse(p, allBlockIds))
          .reduceOption(_ intersect _)
          .getOrElse(allBlockIds)

      val newDom = intersectDoms + node.blockId

      if (newDom != domMap(node.blockId)) {
        changed = true
        domMap(node.blockId) = newDom
      }
    }
  }
  domMap.toMap
}
