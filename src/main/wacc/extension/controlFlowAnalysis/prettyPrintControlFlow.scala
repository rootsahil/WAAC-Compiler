package wacc

// helper function printing controlFlowGraph
def prettyPrintCFG(cfg: ControlFlowGraph): Unit = {
  println("\n==== Control Flow Graph (CFG) ====")
  println(String.format("%-8s | %-30s", "BB ID", "Instructions"))
  println("=" * 50)

  cfg.nodes.foreach { node =>
    val instrs =
      node.block.instructions.map(_.toString).mkString("\n             ")
    println(String.format("BB%-6d | %s", node.blockId, instrs))
  }

  println("\n==== CFG Edges ====")
  println(String.format("%-8s -> %-8s %s", "From", "To", "Label"))
  println("=" * 50)

  cfg.edges.foreach { edge =>
    val labelStr = edge.label.getOrElse("")
    println(String.format("BB%-6d -> BB%-6d %s", edge.from, edge.to, labelStr))
  }
}

// helper function printing the Gen and Kill sets
def prettyPrintGenKillSets(genKill: Map[CFGNodeID, DataFlowSets]): Unit = {
  println("\n==== GEN and KILL Sets ====")
  genKill.foreach { case (bb, data) =>
    println(s"Basic Block: BB$bb")
    println(
      s"  GEN: ${data.genSet.map(d => s"(${d.instrIdx}, ${d.variable})")}"
    )
    println(s"  KILL: ${data.killSet.map(k => k.toString)}\n")
  }
}

// helper function printing reaching definitions
def prettyPrintReachingDefinitions(
    reachingDefs: Map[CFGNodeID, ReachingDefinitions]
): Unit = {
  println("\n==== ReachIn and ReachOut Sets ====")
  if (reachingDefs.isEmpty) {
    println("No reaching definitions found.")
  } else {
    reachingDefs.foreach { case (bb, data) =>
      println(s"Basic Block: BB$bb")

      val reachInStr = data.reachIn
        .groupBy(_._1) // Group by originating block
        .map { case (blockId, defs) =>
          s"  From BB$blockId -> { ${defs.flatMap(_._2).map(d => s"(${d.instrIdx}, ${d.variable})").toSet.mkString(", ")} }"
        }
        .toList
        .sorted
        .mkString("\n")

      val reachOutStr = data.reachOut
        .groupBy(_._1)
        .map { case (blockId, defs) =>
          s"  To BB$blockId -> { ${defs.flatMap(_._2).map(d => s"(${d.instrIdx}, ${d.variable})").toSet.mkString(", ")} }"
        }
        .toList
        .sorted
        .mkString("\n")

      println(s"  ReachIn:\n$reachInStr")
      println(s"  ReachOut:\n$reachOutStr")
      println("-" * 50)
    }
  }
}

// helper function printing dominators
def prettyPrintDominators(dominators: DomMap): Unit = {
  println("\n==== Dominator Map ====")
  println(String.format("%-8s | %-20s", "BB ID", "Dominated By"))
  println("=" * 40)

  dominators.toSeq.sortBy(_._1).foreach { case (blockId, domSet) =>
    val domStr = domSet.toList.sorted.mkString(", ")
    println(String.format("BB%-6d | %s", blockId, domStr))
  }
}

// helper function printing merged loops
def prettyPrintMergedLoops(
    mergedLoops: Map[CFGNodeID, Set[CFGNodeID]]
): Unit = {
  println("\n==== Merged Loops ====")
  println(String.format("%-8s | %-20s", "Loop Header", "Loop Blocks"))
  println("=" * 40)

  mergedLoops.foreach { case (header, loopBB) =>
    println(
      String.format(
        "BB%-8s | %s",
        s"$header",
        loopBB.toList.sorted.mkString(", ")
      )
    )
  }
}

// helper function printing loop invariants
def prettyPrintLoopInvariants(
    allLoopInvariants: Map[CFGNodeID, Set[Invariant]]
): Unit = {
  println("\n==== Loop Invariants ====")

  if (allLoopInvariants.isEmpty) {
    println("No loop invariants found.")
  } else {
    println(
      String.format(
        "%-10s | %-10s | %-10s | %-15s",
        "Loop",
        "BB ID",
        "Line #",
        "Invariant Temp Var"
      )
    )
    println("=" * 50)

    allLoopInvariants.foreach { case (header, invariants) =>
      println(
        s"Loop Header: BB$header"
      ) // ✅ Print which loop these invariants belong to
      if (invariants.isEmpty) {
        println("  No invariants in this loop.")
      } else {
        invariants.foreach { invariant =>
          println(
            String.format(
              "  %-10s | BB%-8d | %-10d | %-15s",
              "",
              invariant.bb,
              invariant.index,
              invariant.temp
            )
          )
        }
      }
      println("-" * 50)
    }
  }

  println("=" * 50)
}
