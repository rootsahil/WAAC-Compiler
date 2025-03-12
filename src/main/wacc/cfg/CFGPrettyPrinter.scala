// package wacc

// import scala.Console._

// /**
//   * A pretty printer for our InterproceduralCFG structure.
//   * It prints:
//   *   1) The main CFG
//   *   2) Each function CFG
//   *   3) Interprocedural call edges
//   *   4) Interprocedural return edges
//   */
// class InterproceduralCFGPrettyPrinter(icfg: InterproceduralCFG) {

//   /**
//     * Print the entire interprocedural CFG in a human-readable format.
//     */
//   def printICFG(): Unit = {
//     println(s"${BOLD}${CYAN}Interprocedural CFG:${RESET}\n")

//     // 1) Print the main CFG
//     println(s"${BOLD}${YELLOW}Main CFG:${RESET}")
//     new CFGPrettyPrinter(icfg.mainCFG).printCFG()
//     println()

//     // 2) Print each function's CFG
//     println(s"${BOLD}${YELLOW}Function CFGs:${RESET}")
//     icfg.functionCFGs.foreach { case (labelName, fnCFG) =>
//       println(s"${BOLD}Function: $labelName${RESET}")
//       new CFGPrettyPrinter(fnCFG).printCFG()
//       println()
//     }

//     // 3) Print Interprocedural Call Edges
//     println(s"${BOLD}${GREEN}Interprocedural Call Edges:${RESET}")
//     icfg.callEdges.foreach { ce =>
//       println(
//         s"  - Call from CFG '${ce.callerCFG}', block ${BOLD}${ce.callerBlock}${RESET} " +
//           s"→ function '${ce.calleeLabel.label}' entry block ${BOLD}${ce.calleeEntryBlock}${RESET}"
//       )
//     }
//     println()

//     // 4) Print Interprocedural Return Edges
//     println(s"${BOLD}${GREEN}Interprocedural Return Edges:${RESET}")
//     icfg.returnEdges.foreach { re =>
//       println(
//         s"  - Return from function '${re.calleeCFG}', returnBlock ${BOLD}${re.returnBlock}${RESET} " +
//           s"→ caller CFG '${re.callerCFG}' block ${BOLD}${re.fallThroughBlock}${RESET}"
//       )
//     }
//     println()
//   }
// }


// // package wacc

// // import scala.Console._

// class CFGPrettyPrinter(cfg: ControlFlowGraph) {

//   def printCFG(): Unit = {
//     println(s"${BOLD}${CYAN}Control Flow Graph:${RESET}\n")

//     // Print Nodes (Basic Blocks)
//     println(s"${BOLD}${YELLOW}Basic Blocks:${RESET}")
//     cfg.nodes.foreach { node =>
//       println(s"${BOLD}Block ${node.blockId}:${RESET}")
//       node.block.instructions.zipWithIndex.foreach { case (instr, idx) =>
//         println(s"  [$idx] $instr")
//       }
//       println()
//     }

//     // Print Edges (Control Flow)
//     println(s"${BOLD}${GREEN}Edges (Control Flow):${RESET}")
//     cfg.edges.foreach { edge =>
//       val label = edge.label.map(l => s" (${BOLD}${RED}$l${RESET})").getOrElse("")
//       println(s"${BOLD}${BLUE}${edge.from}${RESET} → ${BOLD}${MAGENTA}${edge.to}${RESET}$label")
//     }

//     // Entry & Exit Points
//     println(s"\n${BOLD}${CYAN}Entry Node:${RESET} ${cfg.entryNode}")
//     println(s"${BOLD}${CYAN}Exit Node:${RESET} ${cfg.exitNode}")
//   }
// }



// // package wacc

// // object CFGPrettyPrinter {
// //   /**
// //    * toDot generates a Graphviz DOT string for visualization.
// //    * Each block is shown as a node with the instructions in a label.
// //    * Edges are labeled with T/F if applicable.
// //    */
// //   def toDot(cfg: ControlFlowGraph): String = {
// //     val sb = new StringBuilder
// //     sb.append("digraph CFG {\n")
// //     sb.append("  node [shape=box];\n")

// //     // We can represent entry/exit as special nodes
// //     sb.append(s"""  ${cfg.entryNode} [label="ENTRY", shape=oval];\n""")
// //     sb.append(s"""  ${cfg.exitNode} [label="EXIT", shape=oval];\n""")

// //     // Add block nodes
// //     for (node <- cfg.nodes) {
// //       // escaped instructions for label
// //       val instrStrings = node.instructions.map(i => s"${escapeString(i.toString)}")
// //       val labelStr = s"Block ${node.id}\\n" + instrStrings.mkString("\\n")
// //       sb.append(s"""  ${node.id} [label="$labelStr"];\n""")
// //     }

// //     // Add edges
// //     // We'll link entry-> first block if it exists
// //     if (cfg.nodes.nonEmpty) {
// //       sb.append(s"  ${cfg.entryNode} -> ${cfg.nodes.head.id};\n")
// //     }

// //     // For actual CFG edges
// //     for (edge <- cfg.edges) {
// //       val lbl = edge.label.map(x => s""" [label="$x"]""").getOrElse("")
// //       sb.append(s"  ${edge.from} -> ${edge.to}$lbl;\n")
// //     }

// //     // We can link all return-blocks to exit
// //     val returnBlockIds = cfg.nodes.filter { n =>
// //       n.instructions.lastOption match {
// //         case Some(_: IRReturn) | Some(_: IRExit) => true
// //         case _ => false
// //       }
// //     }.map(_.id)

// //     for (rb <- returnBlockIds) {
// //       sb.append(s"  $rb -> ${cfg.exitNode};\n")
// //     }

// //     sb.append("}\n")
// //     sb.toString()
// //   }

// //   private def escapeString(str: String): String =
// //     str.replace("\"", "\\\"").replace("\n", "\\n")
// // }
