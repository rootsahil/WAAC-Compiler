package wacc

import scala.collection.mutable // Import mutable collections for dynamic update capabilities

// Case class to represent invariants in the control flow graph
case class Invariant(temp: IRTemp, bb: CFGNodeID, index: Int)

// Function to find loop invariants within a given set of basic blocks (BB)
def findLoopInvariants(
    loopBB: Set[CFGNodeID], // Set of basic blocks that make up the loop
    reachingDefs: Map[
      CFGNodeID,
      ReachingDefinitions
    ], // Definition of reaching variables for blocks
    cfg: ControlFlowGraph // Control flow graph of the program
): Set[Invariant] = {
  // Set to hold discovered loop invariants
  val loopInvariants: mutable.Set[Invariant] = mutable.Set()
  var changed = true // Flag to track changes in the invariants

  // Loop until no new invariants are found
  while (changed) {
    changed = false // Reset change flag
    val newInvariants: mutable.Set[Invariant] =
      mutable.Set() // Set to store new invariants

    // Iterate over each basic block in the loop
    for (bb <- loopBB; node <- cfg.nodes.find(_.blockId == bb)) {
      // For each instruction in the block, check if it can contribute new invariants
      node.block.instructions.zipWithIndex.foreach { case (instr, idx) =>
        // Match instruction type to process accordingly
        val updatedInvariants = instr match {
          case IRAssign(candidate, IRBinOp(_, src1, src2)) =>
            // Check binary operations for potential invariants
            insertValidInvariantOperand(
              candidate,
              List(src1, src2),
              bb,
              reachingDefs,
              loopBB,
              cfg,
              loopInvariants.toSet,
              idx
            )

          case IRAssign(candidate, IRUnOp(_, src1)) =>
            // Handle unary operations
            insertValidInvariantOperand(
              candidate,
              List(src1),
              bb,
              reachingDefs,
              loopBB,
              cfg,
              loopInvariants.toSet,
              idx
            )

          case IRAssign(candidate, operand) =>
            operand match {
              case atom: IRAtom =>
                // For atomic operations, check if it can become an invariant
                insertValidInvariantOperand(
                  candidate,
                  List(atom),
                  bb,
                  reachingDefs,
                  loopBB,
                  cfg,
                  loopInvariants.toSet,
                  idx
                )
              case _ => Set() // Handle unsupported operand types
            }

          case _ => Set() // Default case for unhandled instruction types
        }
        // Add newly found invariants to the new set
        newInvariants ++= updatedInvariants
      }
    }
    // Check if any new invariants were found compared to the existing set
    changed = newInvariants.exists(i => !loopInvariants.contains(i))
    // Update the set of loop invariants with the new discoveries
    loopInvariants ++= newInvariants
  }

  // Return a fixed set of loop invariants found in the analysis
  loopInvariants.toSet
}

// Function to check if an operand can be marked as invariant
private def insertValidInvariantOperand(
    candidate: IRTemp, // The candidate variable for invariant checking
    srcs: List[IRAtom], // List of source operands used in the instruction
    currentbb: CFGNodeID, // The current basic block ID
    reachingDefs: Map[
      CFGNodeID,
      ReachingDefinitions
    ], // Map for reaching definitions
    loopBB: Set[CFGNodeID], // Set of basic blocks that are part of the loop
    cfg: ControlFlowGraph, // The control flow graph for the program
    currentInvariants: Set[Invariant], // Existing invariants found so far
    idx: Int // The index of the current instruction within the block
): Set[Invariant] = {

  // Check if the candidate is redefined within the loop, which disqualifies it as invariant
  if (isRedefinedInLoop(candidate, loopBB, currentbb, reachingDefs)) {
    return Set() // If redefined, return empty set as it cannot be invariant
  }

  // Check if all source operands are constants or already marked as invariant
  if (
    srcs.forall(atom =>
      isConstantOrValidTemp(
        atom,
        currentbb,
        reachingDefs,
        loopBB,
        cfg,
        currentInvariants
      )
    )
  ) {
    // Create a new invariant if conditions are met
    val newInvariant = Invariant(candidate, currentbb, idx)
    if (!currentInvariants.contains(newInvariant)) {
      return Set(newInvariant) // Return the new invariant wrapped in a set
    }
  }
  Set() // Return an empty set if no new invariant is found
}

// Function to determine if an atom is a constant or a valid temporary variable
private def isConstantOrValidTemp(
    atom: IRAtom,
    currentbb: CFGNodeID, // Current basic block ID
    reachingDefs: Map[
      CFGNodeID,
      ReachingDefinitions
    ], // Mapping of reaching definitions
    loopBB: Set[CFGNodeID], // Basic blocks that belong to the loop
    cfg: ControlFlowGraph, // Control flow graph of the program
    currentInvariants: Set[Invariant] // Set of current invariants
): Boolean = atom match {
  // Check for constant types and null parameters
  case IRInt(_) | IRBool(_) | IRChar(_) | IRNull | IRParam(_) =>
    true // All constant types are considered valid

  case temp @ IRTemp(_) =>
    // Temporary variables are valid if they are from outside the loop or marked as invariant
    fromOutsideOrInvariant(
      temp,
      currentbb,
      reachingDefs,
      loopBB,
      cfg,
      currentInvariants
    )

  case _ => false // Any other type is invalid
}

// Check if a temporary variable is from outside the loop or currently invariant
private def fromOutsideOrInvariant(
    candidate: IRTemp, // The variable to check
    currentbb: CFGNodeID, // Current basic block ID
    reachingDefs: Map[
      CFGNodeID,
      ReachingDefinitions
    ], // Mapping of reaching definitions
    loopBB: Set[CFGNodeID], // Basic blocks in the loop
    cfg: ControlFlowGraph, // Control flow graph
    currentInvariants: Set[Invariant] // Set of current invariants
): Boolean = {
  // If candidate is already marked as invariant, it is valid to use
  if currentInvariants.map(_.temp).contains(candidate) then return true

  // Find the source of this temporary variable in reaching definitions
  val currentSrc = reachingDefs(currentbb).reachIn.flatMap { case (bb, defs) =>
    defs.filter(_.variable == candidate).map(_ => bb)
  }

  // Check if the candidate is redefined in the loop
  if (currentSrc.isEmpty || currentSrc.size != 1) then
    return false // Invalid if multiple sources

  // Extract the single source block
  val src = currentSrc.head
  if (!loopBB.contains(src)) {
    // If the source is not in the current loop blocks, check all reach-in definitions
    val allReachIns = loopBB.flatMap(block =>
      reachingDefs(block).reachIn.flatMap { case (bb, defs) =>
        defs.filter(_.variable == candidate).map(_ => bb)
      }
    )
    if (allReachIns.size != 1) then
      return false // Ensure uniqueness of reach-ins

    // Check if all sources are the same
    return (allReachIns.head == src)
  }
  false // Candidate does not meet the conditions to be invariant
}

// Check if a variable is redefined within the loop, disqualifying it as invariant
private def isRedefinedInLoop(
    candidate: IRTemp,
    loopBB: Set[CFGNodeID],
    currentbb: CFGNodeID,
    reachingDefs: Map[CFGNodeID, ReachingDefinitions]
) = {
  // Check each block in the loop to see if the variable has been redefined
  (loopBB - currentbb).exists(blockId =>
    reachingDefs(blockId).dataFlowSets.genSet.exists(_.variable == candidate)
  )
}
