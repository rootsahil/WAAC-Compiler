package wacc

def removeDeadIfBlocks(cfg: ControlFlowGraph): ControlFlowGraph = {
  val newEdges = scala.collection.mutable.ListBuffer[CFGEdge]()
  val newNodes = scala.collection.mutable.ListBuffer[CFGNode]()

  cfg.nodes.foreach { node =>
    val blockInstrs = node.block.instructions

    blockInstrs.lastOption match {
      // Always True => remove "F" edge
      case Some(IRJumpTrue(IRBool(true), lbl)) =>
        // Filter out the F-edge from this block (is this edge from current node and is it labelled F)
        val keepEdges = cfg.edges.filterNot(e => e.from == node.blockId && e.label.contains("F"))
        // avoid duplicates 
        newEdges ++= keepEdges.filterNot(e => newEdges.contains(e))
        newNodes += node

      // Always False => remove "T" edge
      case Some(IRJumpTrue(IRBool(false), lbl)) =>
        // Filter out the T-edge
        val keepEdges = cfg.edges.filterNot(e => e.from == node.blockId && e.label.contains("T"))
        newEdges ++= keepEdges.filterNot(e => newEdges.contains(e))
        newNodes += node

      // If it’s an unknown condition or not IRJumpTrue => keep as is
      case _ =>
        // Keep all edges from this block
        val blockEdges = cfg.edges.filter(e => e.from == node.blockId)
        newEdges ++= blockEdges.filterNot(e => newEdges.contains(e))
        newNodes += node
    }
  }

  // Build a new CFG
  cfg.copy(
    nodes = newNodes.distinct.toList,
    edges = newEdges.distinct.toList
  )
}

def removeUnreachableBlocks(cfg: ControlFlowGraph): ControlFlowGraph = {
  val visited = scala.collection.mutable.Set[CFGNodeID]()
  val worklist = scala.collection.mutable.Queue[CFGNodeID](cfg.entryNode)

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
  val newEdges = cfg.edges.filter(e => visited.contains(e.from) && visited.contains(e.to))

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

/**
 * Perform one pass of merging empty blocks.
 * @return (updatedCFG, didMerge) 
 *         where updatedCFG is the new CFG, and 
 *         didMerge indicates whether we actually removed anything this pass.
 */
private def mergeEmptyBlocksOnce(cfg: ControlFlowGraph): (ControlFlowGraph, Boolean) = {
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
  val removableBlocks = emptyBlockToTarget.keySet  // all block IDs that are trivial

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

/**
 * Decide if a block is "trivial" (i.e., empty except for label + unconditional jump),
 * and if so, return the ID of the block to which it jumps.
 */
private def isTrivialJumpBlock(block: BasicBlock, cfg: ControlFlowGraph): Option[Int] = {
  // If block has no instructions, can't do anything; or if it has side effects, can't remove it.
  if (block.instructions.isEmpty) return None

  // We'll allow zero or more label defs, and then exactly one IRJump(...) as the last instruction.
  // Nothing else is permitted.  If that pattern holds, we map that IRJump to its target block ID.
  // If we can't find that label's block ID, we can't do the merge.

  // 1) All but the last must be IRLabelDef
  val allButLast = block.instructions.dropRight(1)
  if (!allButLast.forall {
        case IRLabelDef(_) => true
        case _ => false
      }) {
    return None
  }

  // 2) The last must be IRJump(Label)
  block.instructions.last match {
    case IRJump(lbl) =>
      // 2a) Make sure there's no side effect anywhere in the block
      if (hasSideEffect(block.instructions)) {
        return None
      }
      // 2b) Find the block ID for `lbl`
      labelToBlockId(lbl, cfg) match {
        case Some(targetID) => Some(targetID)
        case None           => None
      }

    case _ => None
  }
}

/**
 * Quick check to see if any instruction in the block has side effects.
 * We define side effects as: IRPrint, IRPrintln, IRStoreFst, IRStoreSnd, IRFreePair,
 * or anything else you consider "side-effecting" or "observable."
 */
private def hasSideEffect(instrs: List[IRInstr]): Boolean = {
  // If you want, you can skip the final IRJump in your check,
  // but it's simpler just to check them all except IRLabelDef / IRJump.
  instrs.exists {
    case IRLabelDef(_) => false
    case IRJump(_)     => false
    case IRPrint(_)    => true
    case IRPrintln(_)  => true
    case IRStoreFst(_,_) => true
    case IRStoreSnd(_,_) => true
    case IRFreePair(_) => true
    // Possibly other instructions that do something externally visible
    case _ => false
  }
}

/**
 * Find which block ID a label points to, based on the CFG's nodes.
 * We look for a block whose first instruction is IRLabelDef(label).
 */
private def labelToBlockId(label: IRLabel, cfg: ControlFlowGraph): Option[Int] = {
  val lblName = label.label
  cfg.nodes.find { node =>
    node.block.instructions.headOption match {
      case Some(IRLabelDef(IRLabel(`lblName`))) => true
      case _ => false
    }
  }.map(_.block.id)
}

/**
 * Removes IRLabelDef(...) instructions for labels that are never used
 * anywhere in the program as a jump/branch target.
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

/**
 * Scans the CFG's instructions for any references to labels
 * (e.g. IRJump(IRLabel(...)), IRJumpTrue(_, IRLabel(...)), IRCall(_, IRLabel(...)), etc.)
 * and returns them as a Set of label-name Strings.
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

/**
 * Given a single IR instruction, return any label-names it references (0 or more).
 */
private def extractLabelReferences(instr: IRInstr): Option[String] = instr match {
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
