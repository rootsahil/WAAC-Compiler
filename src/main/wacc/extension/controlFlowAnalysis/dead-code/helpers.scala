package wacc

def usedVars(instr: IRInstr): Set[IRTemp] = instr match {
  // For an assignment tX = something
  case IRAssign(_, src) =>
    varsInOperand(src)

  case IRExit(code) =>
    varsInOperand(code)
  // Pair creation/access
  case IRNewPair(_, fstOp, sndOp) =>
    varsInOperand(fstOp) ++ varsInOperand(sndOp)

  case IRLoadFst(_, pairOp) =>
    varsInOperand(pairOp)

  case IRLoadSnd(_, pairOp) =>
    varsInOperand(pairOp)

  case IRStoreFst(pairOp, value) =>
    varsInOperand(pairOp) ++ varsInOperand(value)

  case IRStoreSnd(pairOp, value) =>
    varsInOperand(pairOp) ++ varsInOperand(value)

  // Array instructions, etc...
  // You'd do similarly for each type

  // Jumps
  case IRJumpTrue(cond, _) =>
    varsInOperand(cond)

  // Function calls
  case IRLoadArgs(_, args) =>
    args.flatMap(varsInOperand).toSet

  case IRCall(_, fnLabel) => Set.empty[IRTemp]
  // no variable used if fnLabel is just a label, but if it's a variable, handle that

  case IRReturn(value) =>
    varsInOperand(value)

  // I/O
  case IRPrint(value) =>
    varsInOperand(value)

  case IRPrintln(value) =>
    varsInOperand(value)

  case IRRead(dst) =>
    // reading into 'dst' means 'dst' is written, not read
    Set.empty

  // ... handle others as needed

  case _ =>
    Set.empty
}

/** Helper that extracts any IRTemp variables from an Operand. */
def varsInOperand(op: Operand): Set[IRTemp] = op match {
  case IRTemp(id) => Set(IRTemp(id))
  case IRBinOp(_, left, right) =>
    varsInOperand(left) ++ varsInOperand(right)
  case IRUnOp(_, exp) =>
    varsInOperand(exp)
  // For constants, or other non-variable operands:
  case IRInt(_) | IRBool(_) | IRChar(_) | IRNull | IRLabel(_) |
      IRStringLabel(_) | IRParam(_) =>
    Set.empty
  // If you have more Atom/Expr variants, handle them here
}

def computeBlockUseDef(
    cfg: ControlFlowGraph
): Map[Int, (Set[IRTemp], Set[IRTemp])] = {
  // This will store blockId -> (USE[b], DEF[b])
  val useDefMap =
    scala.collection.mutable.Map[Int, (Set[IRTemp], Set[IRTemp])]()

  for (node <- cfg.nodes) {
    val block = node.block
    val bID = block.id

    // We'll build up these sets:
    var useSet = Set.empty[IRTemp]
    var defSet = Set.empty[IRTemp]

    // A variable appears in USE[b] if it is read "before" any assignment to that variable in this block.
    // We'll track that by scanning instructions in order:
    block.instructions.foreach { instr =>
      instr match {
        case IRAssign(dst, src) =>
          // If the variable 'dst' is not yet in defSet,
          // then any usage of 'dst' in src doesn't mean we add 'dst' to USE (since it's about the RHS).
          // We add to USE only the variables used in 'src' if they haven't been defined yet in this block.
          val used = usedVars(instr)
            // BUT we only add them to USE if they haven't been overshadowed by a local def.
            .filterNot(defSet.contains)
          useSet = useSet ++ used

          // Now 'dst' is defined, so put it in defSet
          defSet = defSet + dst

        case other =>
          // For instructions that don't define a new variable, just add used variables to the USE set
          // if they haven't been overshadowed.
          val used = usedVars(other).filterNot(defSet.contains)
          useSet = useSet ++ used
      }
    }

    // Save results
    useDefMap(bID) = (useSet, defSet)
  }

  useDefMap.toMap
}

def computeBlockLiveness(
    cfg: ControlFlowGraph
): Map[Int, (Set[IRTemp], Set[IRTemp])] = {
  // 1) Compute the block-level USE and DEF sets
  val useDefMap = computeBlockUseDef(cfg) // blockId -> (USE[b], DEF[b])

  // 2) Initialize inMap, outMap
  val inMap = scala.collection.mutable.Map[Int, Set[IRTemp]]()
  val outMap = scala.collection.mutable.Map[Int, Set[IRTemp]]()

  // Start them all empty
  cfg.nodes.foreach { node =>
    inMap(node.block.id) = Set.empty
    outMap(node.block.id) = Set.empty
  }

  var changed = true

  while (changed) {
    changed = false

    // We can iterate over the blocks in any order repeatedly.
    // Some algorithms choose reverse postorder, but for simplicity, just do in normal order:
    for (node <- cfg.nodes) {
      val bID = node.block.id
      val successors = cfg.edges.filter(_.from == bID).map(_.to)

      // old in/out sets for comparison
      val oldIn = inMap(bID)
      val oldOut = outMap(bID)

      // 1) OUT[b] = union of IN[s] for all successors s
      val newOut = successors
        .flatMap(s => inMap.getOrElse(s, Set.empty[IRTemp]))
        .toSet

      // 2) IN[b] = USE[b] union (OUT[b] - DEF[b])
      val (useB, defB) = useDefMap(bID)
      val newIn = useB union (newOut -- defB)

      // check if changed
      if (newIn != oldIn || newOut != oldOut) {
        inMap(bID) = newIn
        outMap(bID) = newOut
        changed = true
      }
    }
  }

  // Convert to an immutable map of blockID -> (inSet, outSet)
  inMap.keys.map { bID =>
    bID -> (inMap(bID), outMap(bID))
  }.toMap
}
