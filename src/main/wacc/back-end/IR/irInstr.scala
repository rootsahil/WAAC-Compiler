package wacc

// Our IR instructions
sealed trait IRInstr

// Generic assignment (like t1 := t2)
case class IRAssign(dst: IRTemp, src: Operand) extends IRInstr
//temporarily here
case class IRAssignment(dst: IRTemp, src: Operand) extends IRInstr

// Binary operations
case class IRMul(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRDiv(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRMod(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRAdd(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRSub(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRGt (dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRGte(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRLt (dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRLte(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IREq (dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRNeq(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRAnd(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IROr (dst: Operand, left: Operand, right: Operand) extends IRInstr

// Unary operations
case class IRNot(dst: Operand, src: Operand) extends IRInstr
case class IRNeg(dst: Operand, src: Operand) extends IRInstr
case class IRLen(dst: Operand, src: Operand) extends IRInstr
case class IROrd(dst: Operand, src: Operand) extends IRInstr
case class IRChr(dst: Operand, src: Operand) extends IRInstr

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
case class IRFuncDef(name: String, params: List[IRVar], body: List[IRInstr]) extends IRInstr
case class IRCall(dst: Operand, name: String, args: List[Operand])           extends IRInstr
case class IRReturn(value: Operand)  extends IRInstr

// I/O
case class IRExit(code: Operand)  extends IRInstr
case class IRPrint(value: Operand)extends IRInstr
case class IRPrintln(value: Operand) extends IRInstr
case class IRRead(dst: Operand)   extends IRInstr

// Free statement
case class IRFreeArray(arrayTemp: IRTemp) extends IRInstr
case class IRFreePair(pairTemp: IRAtom) extends IRInstr

