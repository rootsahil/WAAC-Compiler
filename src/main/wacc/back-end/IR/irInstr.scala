package wacc

// Our IR instructions
sealed trait IRInstr

// Generic assignment (like t1 := t2)
case class IRAssign(dst: IRTemp, src: Operand) extends IRInstr
//temporarily here
case class IRAssignment(dst: IRAtom, src: Operand) extends IRInstr



// Pair creation and access
case class IRNewPair(dst: IRTemp, fstOp: IRAtom, sndOp: IRAtom) extends IRInstr
case class IRLoadFst(dst: IRTemp, pairOp: IRAtom)                extends IRInstr
case class IRLoadSnd(dst: IRTemp, pairOp: IRAtom)                extends IRInstr

// For storing into pair’s fst or snd:
case class IRStoreFst(pairOp: IRAtom, value: IRAtom) extends IRInstr
case class IRStoreSnd(pairOp: IRAtom, value: IRAtom) extends IRInstr

// For array instructions:
case class IREmptyArrayAllocation(temp: IRTemp)      extends IRInstr   
case class IRArrayAllocString(dst: IRTemp, size: Int)    extends IRInstr             
case class IRArrayAlloc1D(dst: IRTemp, size: Int)    extends IRInstr
case class IRArrayAllocMD(dst: IRTemp, size: Int)    extends IRInstr
case class IRArrayInit1D(arr: IRTemp, index: Int, srcVal: IRAtom)    extends IRInstr
case class IRArrayInitMD(arr: IRTemp, index: Int, srcVal: IRAtom)    extends IRInstr
case class IRArrayInitString(arr: IRTemp, index: Int, srcVal: IRAtom)    extends IRInstr
case class IRLoadArray(irAtom: IRAtom, table: TempVarTable)          extends IRInstr
case class IRArrLoad1(indexAtom: IRAtom)                      extends IRInstr
case class IRArrLoad4(indexAtom: IRAtom)                      extends IRInstr
case class IRArrLoad8(indexAtom: IRAtom)                      extends IRInstr
case class IRArrStore1(indexAtom: IRAtom, tempVar: IRAtom)    extends IRInstr
case class IRArrStore4(indexAtom: IRAtom, tempVar: IRAtom)    extends IRInstr
case class IRArrStore8(indexAtom: IRAtom, tempVar: IRAtom)    extends IRInstr
case class IRArrayPointerToStack(tempVar: IRTemp) extends IRInstr
case class IRArrayElementToStack(tempVar: IRTemp) extends IRInstr
case class IRCharToStack(tempVar: IRTemp) extends IRInstr

// Labels and jumps
case class IRLabelDef(label: IRLabel)      extends IRInstr
case class IRJump(label: IRLabel)       extends IRInstr
case class IRJumpTrue(cond: Operand, label: IRLabel) extends IRInstr

// Function-related

// IRAtom as we are evaluating all parameters
case class IRLoadArgs(funcName: IRLabel, args: List[IRAtom])               extends IRInstr 
case class IRCall(dst: IRTemp, name: IRLabel)           extends IRInstr
case class IRReturn(value: IRAtom)                     extends IRInstr

// I/O
case class IRExit(code: Operand)  extends IRInstr
case class IRPrint(value: Operand)extends IRInstr
case class IRPrintln(value: Operand) extends IRInstr
case class IRRead(dst: Operand)   extends IRInstr

// Free statement
case class IRFreeArray(arrayTemp: IRTemp) extends IRInstr
case class IRFreePair(pairTemp: IRAtom) extends IRInstr

