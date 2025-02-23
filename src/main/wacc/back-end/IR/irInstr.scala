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
case class IRNewPair(dst: Operand, fstOp: Operand, sndOp: Operand) extends IRInstr
case class IRLoadFst(dst: Operand, pairOp: Operand)                extends IRInstr
case class IRLoadSnd(dst: Operand, pairOp: Operand)                extends IRInstr

// For storing into pair’s fst or snd:
case class IRStoreFst(pairOp: Operand, value: Operand) extends IRInstr
case class IRStoreSnd(pairOp: Operand, value: Operand) extends IRInstr

// For array instructions
// IREmptyArrayAllocation: allocate a space for empty array in the heap
// 4 bytes for the length, store 0 in it, another space for alignment
// return the address (right after represented by this temp 
case class IREmptyArrayAllocation(temp: IRTemp) extends IRInstr
// IRAccessArray: take the addr from RegX(7), load irAtom (the index) 
// check bounds of whether irAtom(the index) is < 0 or over the length 
// then return the pointer/element? in this index to RegX(7)
// refer to arraysHelper 
case class IRAccessArray(irAtom: IRAtom)                             extends IRInstr
// IRArrayAlloc1D: allocate space for the 1D array
// refer to arraysHelper
case class IRArrayAlloc1D(dst: IRTemp, size: Int)                    extends IRInstr
// IRArrayAlloc1D: allocate space for the 1D array
// remember to include the length, and each element should be a pointer
case class IRArrayAllocMD(dst: IRTemp, size: Int)                    extends IRInstr
// load the arr (should return an addr in the heap representing the array
// calculate the correct index, then store each expr(srcVal) into the correct place
// dont need to check bounds
case class IRArrayInit1D(arr: IRTemp, index: Int, srcVal: IRAtom)    extends IRInstr

// case class IRArrayStore(arr: IRAtom, index: IRAtom, srcVal: Operand) extends IRInstr
// case class IRArrayAlloc(dest: IRTemp, size: Int)
// case class IRArrayLoad1D(dst: Operand, arr: IRTemp, index: IRAtom)      extends IRInstr

// first load the element (should be a pointer?), then load the dst which should be an address to the arr
// calculate the correct place then store it inside the arr
case class IRLoadAndStore(dst: IRTemp, element: IRTemp, index: Int )      extends IRInstr
// this is used after IRAccessArray, so take the addr from RegX(7), and 
// load tempVar, which should be a pointer, store this pointer at the addr of RegX(7)
case class IRStoreArrayPointer(regForArrayElem: IRAtom, tempVar: IRTemp)  extends IRInstr
//IRLoadArray: load the irAtom which I think should be an IRTemp which stores the addr of an array,
// maybe store this addr at the RegX(7)
case class IRLoadArray(irAtom: IRAtom, table: TempVarTable)               extends IRInstr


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
case class IRFree(value: Operand) extends IRInstr

