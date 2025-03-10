package wacc

// ANSI Escape Codes for Colors
val RESET = "\u001B[0m"
val BOLD = "\u001B[1m"
val UNDERLINE = "\u001B[4m"

val BLUE = "\u001B[34m"
val GREEN = "\u001B[32m"
val YELLOW = "\u001B[33m"
val RED = "\u001B[31m"
val PURPLE = "\u001B[35m"
val CYAN = "\u001B[36m"
val WHITE = "\u001B[37m"

def prettyPrintCFG(cfg: ControlFlowGraph): Unit = {
    println(s"\n${BOLD}${BLUE}==== Control Flow Graph (CFG) ==== ${RESET}")
    println(String.format(s"${BOLD}%-8s | %-30s${RESET}", "BB ID", "Instructions"))
    println(s"${BLUE}=" * 50 + RESET)

    cfg.nodes.foreach { node =>
      val instrs = node.block.instructions.map(instr => s"${YELLOW}${instr}${RESET}").mkString("\n             ")
      println(String.format(s"${GREEN}BB%-6d${RESET} | %s", node.block.id, instrs))
    }

    println(s"\n${BOLD}${CYAN}==== CFG Edges ==== ${RESET}")
    println(String.format(s"${BOLD}%-8s -> %-8s %s${RESET}", "From", "To", "Label"))
    println(s"${CYAN}=" * 50 + RESET)

    cfg.edges.foreach { edge =>
      val labelStr = edge.label.map(l => s"${WHITE}$l${RESET}").getOrElse("")
      println(String.format(s"${WHITE}BB%-6d -> BB%-6d %s${RESET}", edge.from, edge.to, labelStr))
    }
}

def prettyPrintGenKillSets(genKill: Map[CFGNodeID, DataFlowSets]): Unit = {
    println(s"\n${BOLD}${BLUE}==== GEN and KILL Sets ==== ${RESET}")

    genKill.foreach { case (bb, data) =>
        println(s"${BOLD}${GREEN}Basic Block: BB$bb${RESET}")
        println(s"  ${RED}GEN:${RESET} ${data.genSet.map(d => s"(${d.instrIdx}, ${d.variable})")}")
        println(s"  ${RED}KILL:${RESET} ${data.killSet.map(k => k.toString)}\n")
    }
}

def prettyPrintReachingDefinitions(reachingDefs: Map[CFGNodeID, ReachingDefinitions]): Unit = {
    println(s"\n${BOLD}${BLUE}==== ReachIn and ReachOut Sets ==== ${RESET}")

    if (reachingDefs.isEmpty) {
        println(s"${RED}No reaching definitions found.${RESET}")
    } else {
        reachingDefs.foreach { case (bb, data) =>
            println(s"${BOLD}${GREEN}Basic Block: BB$bb${RESET}")

            val reachInStr = data.reachIn
                .groupBy(_._1) 
                .map { case (blockId, defs) =>
                    s"  ${PURPLE}From BB$blockId -> { ${defs.flatMap(_._2).map(d => s"(${d.instrIdx}, ${d.variable})").toSet.mkString(", ")} }${RESET}"
                }
                .toList.sorted.mkString("\n")

            val reachOutStr = data.reachOut
                .groupBy(_._1)
                .map { case (blockId, defs) =>
                    s"  ${PURPLE}To BB$blockId -> { ${defs.flatMap(_._2).map(d => s"(${d.instrIdx}, ${d.variable})").toSet.mkString(", ")} }${RESET}"
                }
                .toList.sorted.mkString("\n")

            println(s"  ${PURPLE}ReachIn:${RESET}\n$reachInStr")
            println(s"  ${PURPLE}ReachOut:${RESET}\n$reachOutStr")
            println("-" * 50)
        }
    }
}

def prettyPrintDominators(dominators: DomMap): Unit = {
    println(s"\n${BOLD}${BLUE}==== Dominator Map ==== ${RESET}")
    println(String.format(s"${BOLD}%-8s | %-20s${RESET}", "BB ID", "Dominated By"))
    println(s"${BLUE}=" * 40 + RESET)

    dominators.toSeq.sortBy(_._1).foreach { case (blockId, domSet) =>
        val domStr = domSet.toList.sorted.mkString(", ")
        println(String.format(s"${GREEN}BB%-6d${RESET} | %s", blockId, domStr))
    }
}

def prettyPrintMergedLoops(mergedLoops: Map[CFGNodeID, Set[CFGNodeID]]): Unit = {
    println(s"\n${BOLD}${BLUE}==== Merged Loops ==== ${RESET}")
    println(String.format(s"${BOLD}%-8s | %-20s${RESET}", "Loop Header", "Loop Blocks"))
    println(s"${BLUE}=" * 40 + RESET)

    mergedLoops.foreach { case (header, loopBB) =>
        println(String.format(s"${WHITE}BB%-8s${RESET} | %s", s"$header", loopBB.toList.sorted.mkString(", ")))
    }
}

def prettyPrintLoopInvariants(allLoopInvariants: Map[CFGNodeID, Set[Invariant]]): Unit = {
    println(s"\n${BOLD}${BLUE}==== Loop Invariants ==== ${RESET}")

    if (allLoopInvariants.isEmpty) {
        println(s"${RED}No loop invariants found.${RESET}")
    } else {
        println(String.format(s"${BOLD}%-10s | %-10s | %-10s | %-15s${RESET}", "Loop", "BB ID", "Line #", "Invariant Temp Var"))
        println(s"${BLUE}=" * 50 + RESET)

        allLoopInvariants.foreach { case (header, invariants) =>
            println(s"${BOLD}${WHITE}Loop Header: BB$header${RESET}")
            if (invariants.isEmpty) {
                println(s"  ${RED}No invariants in this loop.${RESET}")
            } else {
                invariants.foreach { invariant =>
                    println(String.format(s"  %-10s | ${GREEN}BB%-8d${RESET} | %-10d | ${YELLOW}%-15s${RESET}", "", invariant.bb, invariant.index, invariant.temp))
                }
            }
            println("-" * 50)
        }
    }
    println("=" * 50)
}



// def prettyPrintCFG(cfg: ControlFlowGraph): Unit = {
//     println("\n==== Control Flow Graph (CFG) ====")
//     println(String.format("%-8s | %-30s", "BB ID", "Instructions"))
//     println("=" * 50)

//     cfg.nodes.foreach { node =>
//       val instrs = node.block.instructions.map(_.toString).mkString("\n             ")
//       println(String.format("BB%-6d | %s", node.blockId, instrs))
//     }

//     println("\n==== CFG Edges ====")
//     println(String.format("%-8s -> %-8s %s", "From", "To", "Label"))
//     println("=" * 50)

//     cfg.edges.foreach { edge =>
//       val labelStr = edge.label.getOrElse("")
//       println(String.format("BB%-6d -> BB%-6d %s", edge.from, edge.to, labelStr))
//     }
// }

// def prettyPrintGenKillSets(genKill: Map[CFGNodeID, DataFlowSets]): Unit = {
//     println("\n==== GEN and KILL Sets ====")
//     genKill.foreach { case (bb, data) =>
//     println(s"Basic Block: BB$bb")
//     println(s"  GEN: ${data.genSet.map(d => s"(${d.instrIdx}, ${d.variable})")}")
//     println(s"  KILL: ${data.killSet.map(k => k.toString)}\n")
//     }
// }

// def prettyPrintReachingDefinitions(reachingDefs: Map[CFGNodeID, ReachingDefinitions]): Unit = {
//     println("\n==== ReachIn and ReachOut Sets ====")
//     if (reachingDefs.isEmpty) {
//         println("No reaching definitions found.")
//     } else {
//         reachingDefs.foreach { case (bb, data) =>
//             println(s"Basic Block: BB$bb")

//             val reachInStr = data.reachIn
//                 .groupBy(_._1) // Group by originating block
//                 .map { case (blockId, defs) =>
//                     s"  From BB$blockId -> { ${defs.flatMap(_._2).map(d => s"(${d.instrIdx}, ${d.variable})").toSet.mkString(", ")} }"
//                 }
//                 .toList.sorted.mkString("\n")

//             val reachOutStr = data.reachOut
//                 .groupBy(_._1)
//                 .map { case (blockId, defs) =>
//                     s"  To BB$blockId -> { ${defs.flatMap(_._2).map(d => s"(${d.instrIdx}, ${d.variable})").toSet.mkString(", ")} }"
//                 }
//                 .toList.sorted.mkString("\n")

//             println(s"  ReachIn:\n$reachInStr")
//             println(s"  ReachOut:\n$reachOutStr")
//             println("-" * 50)
//         }
//     }
// }

// def prettyPrintDominators(dominators: DomMap): Unit = {
//     println("\n==== Dominator Map ====")
//     println(String.format("%-8s | %-20s", "BB ID", "Dominated By"))
//     println("=" * 40)

//     dominators.toSeq.sortBy(_._1).foreach { case (blockId, domSet) =>
//       val domStr = domSet.toList.sorted.mkString(", ")
//       println(String.format("BB%-6d | %s", blockId, domStr))
//     }
// }

// def prettyPrintMergedLoops(mergedLoops: Map[CFGNodeID, Set[CFGNodeID]]): Unit = {
//     println("\n==== Merged Loops ====")
//     println(String.format("%-8s | %-20s", "Loop Header", "Loop Blocks"))
//     println("=" * 40)

//     mergedLoops.foreach { case (header, loopBB) =>
//     println(String.format("BB%-8s | %s", s"$header", loopBB.toList.sorted.mkString(", ")))
//     }
// }

// def prettyPrintLoopInvariants(allLoopInvariants: Map[CFGNodeID, Set[Invariant]]): Unit = {
//     println("\n==== Loop Invariants ====")

//     if (allLoopInvariants.isEmpty) {
//         println("No loop invariants found.")
//     } else {
//         println(String.format("%-10s | %-10s | %-10s | %-15s", "Loop", "BB ID", "Line #", "Invariant Temp Var"))
//         println("=" * 50)

//         allLoopInvariants.foreach { case (header, invariants) =>
//             println(s"Loop Header: BB$header") // ✅ Print which loop these invariants belong to
//             if (invariants.isEmpty) {
//                 println("  No invariants in this loop.")
//             } else {
//                 invariants.foreach { invariant =>
//                     println(String.format("  %-10s | BB%-8d | %-10d | %-15s", "", invariant.bb, invariant.index, invariant.temp))
//                 }
//             }
//             println("-" * 50)
//         }
//     }

//     println("=" * 50)
// }
