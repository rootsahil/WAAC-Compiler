// package reachingDefTest

// import org.scalatest.flatspec.AnyFlatSpec
// import org.scalatest.matchers.should.Matchers.*
// import wacc._

// class ReachingDefinitionsSpec extends AnyFlatSpec {
//     // int a = 1;
//     // int b = 2;
//     // int i = 0;
//     // while i < 3 do 
//     // int c = a + b;
//     // i =  i + 1
//     // done
//     val ir = List(
//       IRAssign(IRTemp(1),IRInt(1)), 
//       IRAssign(IRTemp(2),IRInt(2)), 
//       IRAssign(IRTemp(3),IRInt(0)), 
//       IRJump(IRLabel("while_cond_1")), 
//       IRLabelDef(IRLabel("while_body_2")), 
//       IRAssign(IRTemp(5),IRBinOp(IROp.Add,IRTemp(1),IRTemp(2))), 
//       IRAssign(IRTemp(6),IRTemp(5)), 
//       IRAssign(IRTemp(7),IRBinOp(IROp.Add,IRTemp(3),IRInt(1))), 
//       IRAssign(IRTemp(3),IRTemp(7)), 
//       IRLabelDef(IRLabel("while_cond_1")), 
//       IRAssign(IRTemp(4),IRBinOp(IROp.Lt,IRTemp(3),IRInt(3))), 
//       IRJumpTrue(IRTemp(4),IRLabel("while_body_2")))
    
//     val cfg = constructCFG(ir)
//     val genKill = computeGenKill(cfg)
//     val reachingDefs = computeReachingDefinitions(cfg, genKill)
//     val dominators = computeDominator(cfg)
//     val backEdges = findBackEdges(cfg, dominators)
//     val naturalLoops = findNaturalLoops(cfg, backEdges)
//     val mergedLoops = mergeLoops(naturalLoops)
//     val allLoopInvariants = mergedLoops.flatMap { 
//       case (header, loopBB) => findLoopInvariants(loopBB, reachingDefs, cfg)
//     }
//   "constructCFG" should "produce a correct intraprocedural CFG" in {
          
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

    
//   }
//   "getFirstNode" should "correctly get the first node from the CFG" in {
//     val firstNode = getFirstNode(cfg)
//     println(firstNode)
//   }

//   "computeGenKill" should "correctly compute GEN and KILL sets for loop example" in {
    
//     // Compute GEN and KILL
//     val genKill = computeGenKill(cfg)

//     println("\n==== GEN and KILL Sets ====")
//     genKill.foreach { case (bb, data) =>
//     println(s"Basic Block: BB$bb")
//     println(s"  GEN: ${data.genSet.map(d => s"(${d.instrIdx}, ${d.variable})")}")
//     println(s"  KILL: ${data.killSet.map(k => k.toString)}\n")
//   }
//   }

//   "computeReachingDefinitions" should "correctly propagate definitions in loop example" in {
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
//   }
  

//   "computeDominators" should "correctly compute the dominators for each basic block" in {
//     println("\n==== Dominator Map ====")
//     println(String.format("%-8s | %-20s", "BB ID", "Dominated By"))
//     println("=" * 40)

//     dominators.toSeq.sortBy(_._1).foreach { case (blockId, domSet) =>
//       val domStr = domSet.toList.sorted.mkString(", ")
//       println(String.format("BB%-6d | %s", blockId, domStr))
//     }
//     println("\n==== Merged Loops ====")
//     println(String.format("%-8s | %-20s", "Loop Header", "Loop Blocks"))
//     println("=" * 40)

//     mergedLoops.foreach { case (header, loopBB) =>
//     println(String.format("BB%-8s | %s", s"$header", loopBB.toList.sorted.mkString(", ")))
//     }

//     println("\n==== Loop Invariants ====")

//     if (allLoopInvariants.isEmpty) {
//         println("No loop invariants found.")
//     } else {
//         println(String.format("%-10s | %-10s | %-15s", "BB ID", "Line #", "Invariant Temp Var"))
//         println("=" * 40)

//         allLoopInvariants.foreach { invariant =>
//             println(String.format("BB%-8d | %-10d | %-15s", invariant.bb, invariant.index, invariant.temp))
//         }
//     }

//     println("=" * 40)
//   }
// }

