// package wacc

// def prettyPrintCFG(cfg: ControlFlowGraph): String = {
//   val sb = new StringBuilder()

//   // Step 1: Print each Basic Block in the format [BBX] (instructions)
//   val blockStrings = cfg.nodes.map { case CFGNode(blockId, block) =>
//     s"[BB$blockId] \n  (${block.instructions.mkString("; ")})"
//   }.toMap  // Convert to Map[blockId -> formatted string] for easy lookup

//   // Step 2: Print edges using | and v for flow
//   val edgeMap = cfg.edges.groupBy(_.from)  // Group edges by source block

//   def formatEdges(from: Int, indent: String = ""): Unit = {
//     edgeMap.get(from) match {
//       case Some(edges) if edges.nonEmpty =>
//         if (edges.length == 1) {
//           val target = edges.head.to
//           sb.append(s"$indent  |\n$indent  v\n$indent${blockStrings(target)}\n")
//           formatEdges(target, indent)  // Recursively format the next edge
//         } else {
//           // Handle branches (e.g., if-else)
//           val (trueBranch, falseBranch) = edges.partition(_.label.contains("T"))
//           sb.append(s"$indent  |\n$indent  v\n$indent${blockStrings(from)}\n")

//           if (trueBranch.nonEmpty && falseBranch.nonEmpty) {
//             sb.append(s"$indent     /   \\\n")
//             sb.append(s"$indent    v     v\n")
//             sb.append(s"$indent${blockStrings(trueBranch.head.to)}      ${blockStrings(falseBranch.head.to)}\n")
//             formatEdges(trueBranch.head.to, indent + "  ")
//             formatEdges(falseBranch.head.to, indent + "  ")
//           }
//         }
//       case _ => // No edges, reached exit
//     }
//   }

//   // Step 3: Start from Entry Node and recursively print edges
//   sb.append(s"[Entry]\n  |\n  v\n")
//   formatEdges(cfg.entryNode)

//   sb.append(s"[Exit]\n")
//   sb.toString
// }

// // Example usage:
// // println(prettyPrintCFG(yourConstructedCFG))
