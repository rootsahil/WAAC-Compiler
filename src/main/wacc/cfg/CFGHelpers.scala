// package wacc

// import scala.Console._

// class CFGPrettyPrinter(cfg: ControlFlowGraph) {

//   def printCFG(): Unit = {
//     println(s"${BOLD}${CYAN}Control Flow Graph:${RESET}\n")

//     // Print Basic Blocks (Nodes)
//     println(s"${BOLD}${YELLOW}Basic Blocks:${RESET}")
//     cfg.nodes.foreach { node =>
//       println(s"${BOLD}Block ${node.blockId}:${RESET}")
//       node.block.instructions.zipWithIndex.foreach { case (instr, idx) =>
//         println(s"  [$idx] $instr")
//       }
//       println()
//     }

//     // Print CFG Edges
//     println(s"${BOLD}${GREEN}Edges (Control Flow):${RESET}")
//     cfg.edges.foreach { edge =>
//       val labelStr = edge.label.map(l => s" (${BOLD}${RED}$l${RESET})").getOrElse("")
//       println(s"${BOLD}${BLUE}${edge.from}${RESET} → ${BOLD}${MAGENTA}${edge.to}${RESET}$labelStr")
//     }

//     // Print Entry and Exit Points
//     println(s"\n${BOLD}${CYAN}Entry Node:${RESET} ${cfg.entryNode}")
//     println(s"${BOLD}${CYAN}Exit Node:${RESET} ${cfg.exitNode}")
//   }
// }



























// // package wacc

// // case class CFGNode(
// // 	id: Int,                      // Unique ID (could be block start index or incremental)
// // 	instructions: List[IRInstr]   // All IR instructions in this basic block
// //   )
  
// //   // We label edges with optional string, e.g. "T"/"F" for condition branches
// //   case class CFGEdge(
// // 	from: Int,
// // 	to: Int,
// // 	label: Option[String]
// //   )
  
// //   case class ControlFlowGraph(
// // 	entryNode: Int,          // The ID of the entry block (or separate special node)
// // 	exitNode: Int,           // The ID of the exit block (or separate special node)
// // 	nodes: List[CFGNode],
// // 	edges: List[CFGEdge]
// //   )