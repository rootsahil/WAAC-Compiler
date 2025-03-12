package wacc
import scala.collection.mutable

def peepholeOptOnIR(
    ir: List[IRInstr], table: TempVarTable
    ): (List[IRInstr], TempVarTable) = {
  
  val replacements: mutable.Map[Int, Int] = mutable.Map()
  val unusedTemps: mutable.Set[Int] = mutable.Set()
  
  val newIR = ir.flatMap {
    case IRAssign(d@IRTemp(dest), s@IRTemp(src)) =>
      // Check if this is a redundant copy
      val originalSrc = replacements.getOrElse(src, src)
      if (dest == originalSrc) {
        // Redundant self-assignment, skip it
        None
      } else if (replacements.contains(dest)) {
        replacements += (src -> replacements(dest))
        println(s"replacement add $src -> ${replacements(dest)}")
        unusedTemps += src
        None
      } else {
        // Record the replacement for future references
        replacements += (dest -> originalSrc)
        println(s"replacement add $dest -> $originalSrc")
        unusedTemps += dest
        val srcType = table.lookupType(s).get
        val destType = table.lookupType(d).get

        if (srcType != ?) {
          table.unifyTempType(s, d)
        } else if (srcType == ? && destType != ?) {
          table.unifyTempType(d, s)
        }
        None  // Skip redundant assignments
      }

    case instr => Some(instr)
      // Replace temps in the instruction if they have been optimized
      // val optimizedInstr = replaceTemps(instr, replacements.toMap)
      // Some(optimizedInstr)
  }
  val finalIR = newIR.map{
    case instr => replaceTemps(instr, replacements.toMap)
  }
  val finalTemps: mutable.Set[Int] = mutable.Set()
  finalIR.foreach{instr =>
    val (temps, _) = extractTempFromIRInstr(instr)
    finalTemps ++= temps}
  table.cleanTableWithUsedTemps(finalTemps.toSet)
  (finalIR, table)

}

def replaceTemps(instr: IRInstr, replacements: Map[Int, Int]): IRInstr = {

  // Helper function to replace IRTemp within Operand or IRAtom
  def replaceOperand(op: Operand): Operand = op match {
    case IRTemp(id) => IRTemp(replacements.getOrElse(id, id))
    case IRBinOp(op, left, right) =>
      IRBinOp(op, replaceAtom(left), replaceAtom(right))
    case IRUnOp(op, exp) =>
      IRUnOp(op, replaceAtom(exp))
    case other => other
  }

  def replaceAtom(atom: IRAtom): IRAtom = atom match {
    case IRTemp(id) => IRTemp(replacements.getOrElse(id, id))
    case other => other
  }

  def replaceTemp(temp: IRTemp): IRTemp = temp match {
    case IRTemp(id) => IRTemp(replacements.getOrElse(id, id))
  }

  // Now handle replacement for each instruction type
  instr match {
    
    // Assignment instruction
    case IRAssign(dst, src) =>
      IRAssign(replaceTemp(dst), replaceOperand(src))
    
    case IRAssignment(dst, src) => 
      IRAssignment(replaceAtom(dst), replaceOperand(src))

    // Pair operations
    case IRNewPair(dst, fstOp, sndOp) =>
      IRNewPair(replaceTemp(dst), replaceAtom(fstOp), replaceAtom(sndOp))
      
    case IRLoadFst(dst, pairOp) =>
      IRLoadFst(replaceTemp(dst), replaceAtom(pairOp))

    case IRLoadSnd(dst, pairOp) =>
      IRLoadSnd(replaceTemp(dst), replaceAtom(pairOp))

    case IRStoreFst(pairOp, value) =>
      IRStoreFst(replaceAtom(pairOp), replaceAtom(value))

    case IRStoreSnd(pairOp, value) =>
      IRStoreSnd(replaceAtom(pairOp), replaceAtom(value))

    // Array operations
    case IREmptyArrayAllocation(dst) =>
      IREmptyArrayAllocation(replaceTemp(dst))

    case IRArrayAlloc1D(dst, size) =>
      IRArrayAlloc1D(replaceTemp(dst), size)

    case IRArrayAllocMD(dst, size) =>
      IRArrayAllocMD(replaceTemp(dst), size)

    case IRArrayInit1D(arr, index, srcVal) =>
      IRArrayInit1D(replaceTemp(arr), index, replaceAtom(srcVal))

    case IRArrayInitMD(arr, index, srcVal) =>
      IRArrayInitMD(replaceTemp(arr), index, replaceAtom(srcVal))

    case IRArrayInitChar(arr, index, srcVal) =>
      IRArrayInitChar(replaceTemp(arr), index, replaceAtom(srcVal))

    case IRLoadArray(atom, table) =>
      IRLoadArray(replaceAtom(atom), table)

    case IRArrLoad1(indexAtom) =>
      IRArrLoad1(replaceAtom(indexAtom))

    case IRArrStore1(indexAtom, tempVar) =>
      IRArrStore1(replaceAtom(indexAtom), replaceAtom(tempVar))

    case IRArrayPointerToStack(tempVar) =>
      IRArrayPointerToStack(replaceTemp(tempVar))

    case IRArrayElementToStack(tempVar) =>
      IRArrayElementToStack(replaceTemp(tempVar))

    case IRCharToStack(tempVar) =>
      IRCharToStack(replaceTemp(tempVar))

    // Function-related instructions
    case IRLoadArgs(funcName, args) =>
      IRLoadArgs(funcName, args.map(replaceAtom))

    case IRCall(dst, name) =>
      IRCall(replaceTemp(dst), name)

    case IRReturn(value) =>
      IRReturn(replaceAtom(value))

    // I/O instructions
    case IRPrint(value) =>
      IRPrint(replaceOperand(value))

    case IRPrintln(value) =>
      IRPrintln(replaceOperand(value))

    case IRRead(dst) =>
      IRRead(replaceOperand(dst))

    // Exit and Free instructions
    case IRExit(code) =>
      IRExit(replaceOperand(code))

    case IRFreeArray(arrayTemp) =>
      IRFreeArray(replaceTemp(arrayTemp))

    case IRFreePair(pairTemp) =>
      IRFreePair(replaceAtom(pairTemp))

    case IRJumpTrue(cond, label) =>
      IRJumpTrue(replaceOperand(cond), label)

    // Default case: if it doesn't match, return as-is
    case other => other
  }
}
