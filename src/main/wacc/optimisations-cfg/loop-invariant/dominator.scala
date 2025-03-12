package wacc 
import scala.collection.mutable

// returns a map of node id -> set of node id of dominators
def computeDominator(cfg: ControlFlowGraph): DomMap = {
    val startNodeId = cfg.entryNode
    println(s"Start Node: ${startNodeId}")
    // result dominators map 
    val domMap: MutableDomMap = mutable.Map()

    // initialise: D(n0) = {n0}
    domMap(startNodeId) =  Set(startNodeId)
    val allBlockIds = cfg.nodes.map(_.blockId).toSet

    // initialise: D(n) = N if n != n0, N = all nodes
    for (node <- cfg.nodes if node.blockId != startNodeId) {
        domMap(node.blockId) = allBlockIds
    }

    var changed = true 

    while (changed) {
        changed = false 
        for (node <- cfg.nodes if node.blockId != startNodeId) {
            val predecessors = getPredeccesors(node.blockId, cfg)
            println(s"Node: ${node.blockId}, Predecessors: ${predecessors}")
            // new dominators = {n} U D(p) for all immediate predecessor of n
            val newDom = mutable.Set(node.blockId) ++ predecessors.map(p => domMap(p)).reduce(_ & _)
            // check if the calculated domintor has changed
            if (newDom != domMap(node.blockId)) {
                changed = true
                domMap(node.blockId) = newDom.toSet
            }
        }
    }
    domMap.toMap
}