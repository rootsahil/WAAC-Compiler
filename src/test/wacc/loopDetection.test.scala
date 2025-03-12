// package loopDetectionTest

// import org.scalatest.flatspec.AnyFlatSpec
// import org.scalatest.matchers.should.Matchers.*
// import wacc._

// class LoopDetectionSpec extends AnyFlatSpec {
//     val bb1 = BasicBlock(1, List())
//     val bb2 = BasicBlock(2, List())
//     val bb3 = BasicBlock(3, List())
//     val bb4 = BasicBlock(4, List())
//     val bb5 = BasicBlock(5, List())
//     val bb6 = BasicBlock(6, List())

//     val cfg = ControlFlowGraph(
//     entryNode = -1,
//     exitNode = -2,
//     nodes = List(bb1, bb2, bb3, bb4, bb5, bb6).map(bb => CFGNode(bb.id, bb)),
//     edges = List(
//         CFGEdge(-1, 1, None),
//         CFGEdge(1, 2, None),
//         CFGEdge(2, 3, None),
//         CFGEdge(2, 6, None),
//         CFGEdge(3, 4, None),
//         CFGEdge(3, 5, None),
//         CFGEdge(4, 3, Some("Back")), // Loop 2 (Backedge: 4 → 3)
//         CFGEdge(4, 5, None),
//         CFGEdge(5, 3, Some("Back")), // Loop 3 (Backedge: 5 → 3)
//         CFGEdge(5, 6, None),
//         CFGEdge(6, 2, Some("Back")), // Loop 1 (Backedge: 6 → 2)
//         CFGEdge(6, -2, None) // Exit
//     ))
//     val dominators = computeDominator(cfg)
//     val backEdges = findBackEdges(cfg, dominators)
//     val naturalLoops = findNaturalLoops(cfg, backEdges)
//     val mergedLoops = mergeLoops(naturalLoops)
        
//     println("\n==== Dominator Map ====")
//     println(String.format("%-8s | %-20s", "BB ID", "Dominated By"))
//     println("=" * 40)

//     dominators.toSeq.sortBy(_._1).foreach { case (blockId, domSet) =>
//     val domStr = domSet.toList.sorted.mkString(", ")
//     println(String.format("BB%-6d | %s", blockId, domStr))
//     }
    
//     println("\n==== Back Edges ====")
//     println(String.format("%-10s -> %-10s %s", "From", "To", "Label"))
//     println("=" * 40)
//     backEdges.foreach { case CFGEdge(from, to, label) =>
//     println(String.format("BB%-8s -> BB%-8s %s", s"$from", s"$to", label.getOrElse("")))
//     }
    
    
//     println("\n==== Natural Loops ====")
//     println(String.format("%-8s | %-20s", "Loop Header", "Loop Blocks"))
//     println("=" * 40)

//     naturalLoops.foreach { case (header, loopBB) =>
//     println(String.format("BB%-8s | %s", s"$header", loopBB.toList.sorted.mkString(", ")))
//     }

//     println("\n==== Merged Loops ====")
//     println(String.format("%-8s | %-20s", "Loop Header", "Loop Blocks"))
//     println("=" * 40)

//     mergedLoops.foreach { case (header, loopBB) =>
//     println(String.format("BB%-8s | %s", s"$header", loopBB.toList.sorted.mkString(", ")))
//     }

// }
