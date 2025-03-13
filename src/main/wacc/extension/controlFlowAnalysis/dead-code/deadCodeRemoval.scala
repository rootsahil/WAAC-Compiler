package wacc

import scala.collection.mutable

def hasSideEffect(instr: IRInstr): Boolean = instr match {
  case IRPrint(_) | IRPrintln(_) | IRRead(_) | IRExit(_) | IRStoreFst(_, _) |
      IRStoreSnd(_, _) | IRFreePair(_) | IRCall(_, _) | IRJump(_) |
      IRJumpTrue(_, _) | IRLoadArgs(_, _) =>
    true
  case _ => false
}

/** Removes the T-edge if condition is always false, or the F-edge if condition
  * is always true.
  *
  * It does not remove the instructions in other blocks; that is done by BFS if
  * they become orphaned.
  */
def removeDeadIfBlocks(cfg: ControlFlowGraph): ControlFlowGraph = {
  val newEdges = scala.collection.mutable.ListBuffer[CFGEdge]()
  val newNodes = scala.collection.mutable.ListBuffer[CFGNode]()

  cfg.nodes.foreach { node =>
    val blockInstrs = node.block.instructions

    blockInstrs.lastOption match {
      // Always True => remove "F" edge & eliminate jump instruction
      case Some(IRJumpTrue(IRBool(true), lbl)) =>
        val keepEdges = cfg.edges.filterNot(e =>
          e.from == node.blockId && e.label.contains("F")
        )
        newEdges ++= keepEdges.filterNot(e => newEdges.contains(e))

        // Remove the last instruction (dead jump)
        val newInstrs = blockInstrs.dropRight(1)
        newNodes += node.copy(block = node.block.copy(instructions = newInstrs))

      // Always False => remove "T" edge & eliminate jump instruction
      case Some(IRJumpTrue(IRBool(false), lbl)) =>
        val keepEdges = cfg.edges.filterNot(e =>
          e.from == node.blockId && e.label.contains("T")
        )
        newEdges ++= keepEdges.filterNot(e => newEdges.contains(e))

        // Remove the last instruction (dead jump)
        val newInstrs = blockInstrs.dropRight(1)
        newNodes += node.copy(block = node.block.copy(instructions = newInstrs))

      // Unknown condition or not an IRJumpTrue => keep as is
      case _ =>
        val blockEdges = cfg.edges.filter(e => e.from == node.blockId)
        newEdges ++= blockEdges.filterNot(e => newEdges.contains(e))
        newNodes += node
    }
  }

  // Build a new CFG with updated nodes and edges
  cfg.copy(
    nodes = newNodes.distinct.toList,
    edges = newEdges.distinct.toList
  )
}

/** Removes any blocks that are no longer reachable from the entry node.
  */
def removeUnreachableBlocks(cfg: ControlFlowGraph): ControlFlowGraph = {
  val visited = scala.collection.mutable.Set[CFGNodeID]()
  // Start from the first real block (BB0) instead of the dummy entry node 
  val realEntry = cfg.nodes.find(_.blockId == cfg.entryNode) match {
    case Some(node) => node
    case None       => return cfg // Warning: Avoid return, handle differently
  }

  val worklist = scala.collection.mutable.Queue[CFGNodeID](realEntry.blockId)

  while (worklist.nonEmpty) {
    val current = worklist.dequeue()
    if (!visited.contains(current)) {
      visited += current
      // Add successors
      val successors = cfg.edges.filter(_.from == current).map(_.to)
      worklist ++= successors
    }
  }

  // Filter out anything that wasn't visited
  val newNodes = cfg.nodes.filter(n => visited.contains(n.blockId))
  val newEdges =
    cfg.edges.filter(e => visited.contains(e.from) && visited.contains(e.to))

  cfg.copy(nodes = newNodes, edges = newEdges)
}
def mergeEmptyBlocks(cfg: ControlFlowGraph): ControlFlowGraph = {
  // Repeatedly merge until no more merges happen (fixpoint).
  var changed = true
  var currentCFG = cfg

  while (changed) {
    val (newCFG, didMerge) = mergeEmptyBlocksOnce(currentCFG)
    changed = didMerge
    currentCFG = newCFG
  }

  currentCFG
}

/** Perform one pass of merging empty blocks.
  * @return
  *   (updatedCFG, didMerge) where updatedCFG is the new CFG, and didMerge
  *   indicates whether we actually removed anything this pass.
  */
private def mergeEmptyBlocksOnce(
    cfg: ControlFlowGraph
): (ControlFlowGraph, Boolean) = {
  // We'll gather a mapping:  blockID -> jumpTarget
  // for blocks that we decide are "trivial" and removable
  val emptyBlockToTarget = scala.collection.mutable.Map[Int, Int]()

  // 1. Identify trivial jump blocks
  for (node <- cfg.nodes) {
    val block = node.block
    isTrivialJumpBlock(block, cfg) match {
      case Some(targetID) =>
        emptyBlockToTarget(block.id) = targetID
      case None =>
      // not trivial
    }
  }

  if (emptyBlockToTarget.isEmpty) {
    // Nothing to merge
    return (cfg, false)
  }

  // 2. Build new edge set. We'll redirect edges that go to a removable block B
  //    so that they go instead to the block B unconditionally jumps to.
  val newEdges = scala.collection.mutable.ListBuffer[CFGEdge]()
  val removableBlocks =
    emptyBlockToTarget.keySet // all block IDs that are trivial

  for (edge <- cfg.edges) {
    if (removableBlocks.contains(edge.from)) {
      // skip edges that originate in a removable block
      // (that block is going away entirely)
    } else if (removableBlocks.contains(edge.to)) {
      // This edge leads *into* a removable block; redirect to block's target
      val newDest = emptyBlockToTarget(edge.to)
      newEdges += edge.copy(to = newDest)
    } else {
      // normal edge, keep as-is
      newEdges += edge
    }
  }

  // 3. Filter out the removable blocks from the node list
  val newNodes = cfg.nodes.filterNot(n => removableBlocks.contains(n.blockId))

  // 4. Return updated CFG
  val updatedCFG = cfg.copy(nodes = newNodes, edges = newEdges.toList)
  (updatedCFG, true)
}

/** Decide if a block is "trivial" (i.e., empty except for label + unconditional
  * jump). Returns Some(targetBlockId) if the block meets the criteria,
  * otherwise None.
  */
private def isTrivialJumpBlock(
    block: BasicBlock,
    cfg: ControlFlowGraph
): Option[Int] = {
  // 1. If the block is empty, it can't be trivial jump
  if (block.instructions.isEmpty) return None

  // 2. Check that all but the last instruction are just label definitions
  val allButLast = block.instructions.dropRight(1)
  if (
    !allButLast.forall {
      case IRLabelDef(_) => true
      case _             => false
    }
  ) {
    return None
  }

  // 3. The last instruction must be an unconditional jump AND no side effects in entire block
  block.instructions.last match {
    case IRJump(lbl) =>
      // 3a. Check side effects
      if (block.instructions.exists(hasSideEffect)) {
        return None
      }
      // 3b. Find the block ID we jump to
      val maybeTargetId = labelToBlockId(lbl, cfg)
      // If we can't find the label, or can't get a block ID, fail
      val targetId = maybeTargetId match {
        case Some(tid) => tid
        case None      => return None
      }

      // 4. Make sure no "back-edge" from a higher block ID
      val predecessors = cfg.edges.filter(_.to == block.id).map(_.from)
      if (predecessors.exists(p => p > block.id)) {
        return None
      }

      Some(targetId)

    // If last instruction not IRJump, no dice
    case _ => None
  }
}

/** Find which block ID a label points to, based on the CFG's nodes. We look for
  * a block whose first instruction is IRLabelDef(label).
  */
private def labelToBlockId(
    label: IRLabel,
    cfg: ControlFlowGraph
): Option[Int] = {
  val lblName = label.label
  cfg.nodes
    .find { node =>
      node.block.instructions.headOption match {
        case Some(IRLabelDef(IRLabel(`lblName`))) => true
        case _                                    => false
      }
    }
    .map(_.block.id)
}

/** Removes IRLabelDef(...) instructions for labels that are never used anywhere
  * in the program as a jump/branch target.
  */
def removeUnusedLabels(cfg: ControlFlowGraph): ControlFlowGraph = {
  // 1) Collect the set of label names that *are* used as jump targets.
  val usedLabelNames = collectUsedLabelNames(cfg)

  // 2) For each block, remove IRLabelDef(...) instructions for labels not in usedLabelNames.
  val newNodes = cfg.nodes.map { node =>
    val oldInstrs = node.block.instructions
    val newInstrs = oldInstrs.filter {
      case IRLabelDef(IRLabel(lblName)) =>
        // Keep this label def only if it's actually used
        usedLabelNames.contains(lblName)

      case _ =>
        // Keep all other instructions
        true
    }
    // Rebuild the block with the filtered instruction list
    val updatedBlock = node.block.copy(instructions = newInstrs)
    node.copy(block = updatedBlock)
  }

  // 3) Return the updated CFG
  cfg.copy(nodes = newNodes)
}

/** Scans the CFG's instructions for any references to labels (e.g.
  * IRJump(IRLabel(...)), IRJumpTrue(_, IRLabel(...)), IRCall(_, IRLabel(...)),
  * etc.) and returns them as a Set of label-name Strings.
  */
private def collectUsedLabelNames(cfg: ControlFlowGraph): Set[String] = {
  // Scan every block/instruction and pick out the labels
  val labelRefs = for {
    node <- cfg.nodes
    instr <- node.block.instructions
    lblName <- extractLabelReferences(instr)
  } yield lblName

  labelRefs.toSet
}

/** Given a single IR instruction, return any label-names it references (0 or
  * more).
  */
private def extractLabelReferences(instr: IRInstr): Option[String] =
  instr match {
    // Jumps:
    case IRJump(IRLabel(lblName)) => Some(lblName)

    // Conditional jumps:
    case IRJumpTrue(_, IRLabel(lblName)) => Some(lblName)

    // Calls (if your IR has IRCall(_, IRLabel(...)) meaning function calls by label):
    case IRCall(_, IRLabel(lblName)) => Some(lblName)

    // If you have other instructions that reference IRLabel, handle them similarly:
    // e.g. IRLoadArgs(...)
    // case IRLoadArgs(IRLabel(lblName), ...) => ???

    // Otherwise, no label references:
    case _ => None
  }

/** Removes completely empty blocks (only IRLabelDef instructions), which may
  * have up to two outgoing edges (T and F). We do a fixpoint approach:
  * repeatedly remove any block meeting our criteria.
  */
def removeEmptyBlocksWithMultipleEdges(
    cfg: ControlFlowGraph
): ControlFlowGraph = {
  var changed = true
  var current = cfg
  while (changed) {
    val (newCFG, didChange) = removeEmptyBlocksOnce(current)
    current = newCFG
    changed = didChange
  }
  // Remove any newly unreachable blocks after rewriting edges
  removeUnreachableBlocks(current)
}

/** Removes completely empty blocks (i.e. those with only IRLabelDef
  * instructions) while preserving the special entry and exit nodes.
  */
def removeEmptyBlocks(cfg: ControlFlowGraph): ControlFlowGraph = {
  var changed = true
  var currentCFG = cfg

  while (changed) {
    val (newCFG, didMerge) = removeEmptyBlocksOnce(currentCFG)
    changed = didMerge
    currentCFG = newCFG
  }
  // After removal, also remove any unreachable blocks.
  removeUnreachableBlocks(currentCFG)
}

/** Performs one pass of removing empty blocks. Returns a tuple: (updatedCFG,
  * didMerge)
  */
private def removeEmptyBlocksOnce(
    cfg: ControlFlowGraph
): (ControlFlowGraph, Boolean) = {
  // Define entry and exit IDs (these should be preserved)
  val entryId = cfg.entryNode
  val exitId = cfg.exitNode

  // Identify removable blocks: blocks that are completely empty
  // AND are not the designated entry or exit nodes.
  val removableIDs = mutable.Set[Int]()
  val emptyBlockToSuccs = mutable.Map[Int, List[CFGEdge]]()

  for (node <- cfg.nodes) {
    val block = node.block
    if (isCompletelyEmpty(block) && block.id != entryId && block.id != exitId) {
      removableIDs += block.id
      emptyBlockToSuccs(block.id) = cfg.edges.filter(_.from == block.id).toList
    }
  }

  if (removableIDs.isEmpty) return (cfg, false)

  // Build new edge set.
  val newEdges = mutable.ListBuffer[CFGEdge]()
  // Keep nodes that are not removed.
  val keepNodes =
    cfg.nodes.filterNot(n => removableIDs.contains(n.blockId)).toBuffer

  // 1. Keep all edges that neither originate nor target a removable block.
  for (edge <- cfg.edges) {
    if (!removableIDs.contains(edge.from) && !removableIDs.contains(edge.to))
      newEdges += edge
  }

  // 2. For each edge that targets a removable block, try to rechain it.
  def finalSuccessor(
      blockId: Int,
      visited: Set[Int] = Set.empty
  ): Option[Int] = {
    if (visited.contains(blockId)) None // cycle detected
    else if (!removableIDs.contains(blockId)) Some(blockId)
    else {
      val succEdges = emptyBlockToSuccs.getOrElse(blockId, Nil)
      // If there's exactly one successor, follow that chain.
      if (succEdges.size == 1)
        finalSuccessor(succEdges.head.to, visited + blockId)
      else
        // If there are multiple successors (e.g., T and F edges), we cannot thread to a single block.
        None
    }
  }

  for (edge <- cfg.edges if removableIDs.contains(edge.to)) {
    finalSuccessor(edge.to) match {
      case Some(newTarget) =>
        newEdges += edge.copy(to = newTarget)
      case None =>
        newEdges += edge
    }
  }

  // 3. Remove any edge that still points to a removed block.
  val finalEdges = newEdges.filter(e =>
    keepNodes.exists(_.blockId == e.from) && keepNodes.exists(_.blockId == e.to)
  )

  val newCFG = cfg.copy(
    nodes = keepNodes.toList,
    edges = finalEdges.toList
  )
  (newCFG, true)
}

/** A block is considered completely empty if all its instructions are
  * IRLabelDef.
  */
private def isCompletelyEmpty(block: BasicBlock): Boolean = {
  block.instructions.forall {
    case IRLabelDef(_) => true
    case _             => false
  }
}
