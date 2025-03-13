package wacc
import scala.collection.mutable

type CFGNodeID = Int
type DomMap = Map[CFGNodeID, Set[CFGNodeID]]
type MutableDomMap = mutable.Map[CFGNodeID, Set[CFGNodeID]]

// helper function that gets the starting node
def getFirstNode(cfg: ControlFlowGraph): Option[CFGNode] = {
  cfg.edges.find(_.from == cfg.entryNode) match {
    case Some(CFGEdge(_, to, _)) => cfg.nodes.find(_.blockId == to)
    case None                    => None
  }
}

def getPredeccesors(
    nodeId: CFGNodeID,
    cfg: ControlFlowGraph
): List[CFGNodeID] = {
  cfg.edges.filter(_.to == nodeId).map(_.from)
}
