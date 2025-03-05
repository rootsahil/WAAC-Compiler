// def buildIntraproceduralCFG(blocks: List[BasicBlock]): (List[CFGNode], List[CFGEdge]) = {
//   val labelToBlockId: Map[String, Int] = blocks.flatMap { block =>
//     block.instructions.headOption.collect {
//       case IRLabelDef(IRLabel(lbl)) => (lbl, block.id)
//     }
//   }.toMap

//   val edges = scala.collection.mutable.ListBuffer[CFGEdge]()
//   val nodes = blocks.map(b => CFGNode(b.id, b))

//   // In an intraprocedural-only pass, we skip linking calls or returns
//   // We handle:  Jump, JumpTrue, fallthrough, Exit, etc.
//   for (i <- blocks.indices) {
//     val b     = blocks(i)
//     val bId   = b.id
//     val instr = b.instructions
//     if (instr.nonEmpty) {
//       val last = instr.last
//       last match {
//         case IRJump(IRLabel(lbl)) =>
//           labelToBlockId.get(lbl).foreach { tgtId =>
//             edges += CFGEdge(bId, tgtId, None)
//           }

//         case IRJumpTrue(_, IRLabel(lbl)) =>
//           labelToBlockId.get(lbl).foreach { tgtId =>
//             edges += CFGEdge(bId, tgtId, Some("T"))
//           }
//           // fallthrough if (i+1 < blocks.size)
//           if (i + 1 < blocks.size) {
//             edges += CFGEdge(bId, blocks(i+1).id, Some("F"))
//           }

//         case IRExit(_) =>
//           // could link to a global exit node or do nothing
//           ()

//         case IRCall(_, IRLabel(_)) =>
//           // do nothing here
//           // (we'll add edges to the callee in an interprocedural step)

//         case IRReturn(_) =>
//           // do nothing here
//           // (we'll link returns to the caller in an interprocedural step)

//         // everything else: fallthrough
//         case _ =>
//           if (i + 1 < blocks.size) {
//             edges += CFGEdge(bId, blocks(i+1).id, None)
//           }
//       }
//     } else {
//       // empty block => just link to next
//       if (i + 1 < blocks.size) {
//         edges += CFGEdge(bId, blocks(i+1).id, None)
//       }
//     }
//   }

//   (nodes, edges.toList)
// }
