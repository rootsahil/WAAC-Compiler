// package wacc

// import scala.collection.mutable
// import scala.collection.mutable.ListBuffer

// object IRToAArch64 {

// // Generates AArch64 assembly for an entire IR program
// def generateASM(
// irInstrs: List[IRInstr],
// tempTable: TempVarTable
// ): List[String] = {
// // Prologue
// val prologue = List(
// " // Prologue",
// " stp x29, x30, [sp, -16]!!", // push old FP + LR
// " mov x29, sp"
// )

// // Body
// val body = irInstrs.flatMap(instr => genInstr(instr, tempTable))

// // Epilogue (for the "main" function)
// val epilogue = List(
// " // Epilogue",
// " mov sp, x29",
// " ldp x29, x30, [sp], 16", // pop old FP + LR
// " ret"
// )

// prologue ++ body ++ epilogue
// }

// // Generate code for a single IR instruction
// private def genInstr(instr: IRInstr, table: TempVarTable): List[String] = instr match {

// // ----- Generic/Assignment -----
// case IRAssign(dst, src) =>
// // 1) load `src` -> x0
// // 2) store x0 -> dstTemp
// val loadSrc = loadOperand(src, "x0", table)
// val storeDst = storeTemp(dst, "x0", table)
// loadSrc ::: storeDst

// case IRAssignment(dst, src) =>
// val loadSrc = loadOperand(src, "x0", table)
// dst match {
// case IRTemp(_) | IRVar(_) =>
// val storeDst = storeOperand(dst, "x0", table)
// loadSrc ::: storeDst
// case IRArrayLocation(base, idx) =>
// loadSrc ::: storeIntoArray(base, idx, "x0", table)
// case other =>
// sys.error(s"Unsupported IRAssignment LHS: $other")
// }

// // ----------------------------------------------------------------
// // B I N A R Y O P S
// // ----------------------------------------------------------------

// // Pattern:
// // load left -> x0, push x0
// // load right -> x0
// // pop x1
// // OP x0, x1, x0
// // store x0 => dst
// // Where "OP" can be add, sub, mul, etc.

// case IRAdd(dst, l, r) =>
// codeForBinaryOp(" add x0, x1, x0", dst, l, r, table)

// case IRSub(dst, l, r) =>
// // " sub x0, x1, x0" means x0 = x1 - x0
// codeForBinaryOp(" sub x0, x1, x0", dst, l, r, table)

// case IRMul(dst, l, r) =>
// // 64-bit multiply: "mul x0, x1, x0"
// codeForBinaryOp(" mul x0, x1, x0", dst, l, r, table)

// case IRDiv(dst, l, r) =>
// // 64-bit signed division is "sdiv x0, x1, x0"
// codeForBinaryOp(" sdiv x0, x1, x0", dst, l, r, table)

// case IRMod(dst, l, r) =>
// // mod x0 = x1 % x0
// // A trick: sdiv x9, x1, x0 => msub x0, x9, x0, x1 => x0 = x1 - (x9 * x0)
// // We'll do it in multiple lines
// val loadLeft = loadOperand(l, "x0", table)
// val pushLeft = pushSingle("x0")
// val loadRight = loadOperand(r, "x0", table)
// val popLeft = pop("x1") // x1 = left
// // x2 = x1 / x0
// val doDiv = List(" sdiv x2, x1, x0")
// // x0 = x1 - (x2 * x0)
// val doMsub = List(" msub x0, x2, x0, x1")
// val storeRes = storeOperand(dst, "x0", table)

// loadLeft ::: pushLeft :::
// loadRight ::: popLeft :::
// doDiv ::: doMsub ::: storeRes

// case IRAnd(dst, l, r) =>
// // x0 = x1 & x0
// codeForBinaryOp(" and x0, x1, x0", dst, l, r, table)

// case IROr(dst, l, r) =>
// // x0 = x1 | x0
// codeForBinaryOp(" orr x0, x1, x0", dst, l, r, table)

// // For comparisons, we do:
// // load left -> x0, push, load right -> x0, pop -> x1
// // cmp x1, x0
// // cset x0, {cond}
// // store x0 => dst

// case IREq(dst, l, r) =>
// codeForCompare("eq", dst, l, r, table)
// case IRNeq(dst, l, r) =>
// codeForCompare("ne", dst, l, r, table)
// case IRGt(dst, l, r) =>
// codeForCompare("gt", dst, l, r, table)
// case IRGte(dst, l, r) =>
// codeForCompare("ge", dst, l, r, table)
// case IRLt(dst, l, r) =>
// codeForCompare("lt", dst, l, r, table)
// case IRLte(dst, l, r) =>
// codeForCompare("le", dst, l, r, table)

// // ----------------------------------------------------------------
// // U N A R Y O P S
// // ----------------------------------------------------------------

// case IRNot(dst, src) =>
// // EOR x0, x0, #1 is the simpler way in your code,
// // but let's do "cmp x0,#1 + cset x0,ne" for variety
// val loadS = loadOperand(src, "x0", table)
// val cmp = List(" cmp x0, #1")
// val cset = List(" cset x0, ne")
// val st = storeOperand(dst, "x0", table)
// loadS ::: cmp ::: cset ::: st

// case IRNeg(dst, src) =>
// val loadS = loadOperand(src, "x0", table)
// val op = List(" neg x0, x0")
// val st = storeOperand(dst, "x0", table)
// loadS ::: op ::: st

// case IRLen(dst, src) =>
// // Placeholder approach:
// // 1) load array ptr -> x0
// // 2) in your design, maybe length is stored at [x0 - 8], or your IR doesn't do array-len
// // We'll just do "mov x0, #0" as a stub
// val loadS = loadOperand(src, "x0", table)
// val comment = List(" // IRLen not fully implemented! Setting x0=0 as stub", " mov x0, #0")
// val st = storeOperand(dst, "x0", table)
// loadS ::: comment ::: st

// case IROrd(dst, src) =>
// // If your IRChar is an int in x0, then "ord" is basically a no-op. We just pass it along
// // We'll do a stub: x0 remains what it was
// val loadS = loadOperand(src, "x0", table)
// val comment = List(" // IROrd stub: x0 is char code already, no change")
// val st = storeOperand(dst, "x0", table)
// loadS ::: comment ::: st

// case IRChr(dst, src) =>
// // Opposite of ord: a no-op if we store chars as an int in the register
// val loadS = loadOperand(src, "x0", table)
// val comment = List(" // IRChr stub: x0 is int => treated as char in WACC, no change")
// val st = storeOperand(dst, "x0", table)
// loadS ::: comment ::: st

// // ----------------------------------------------------------------
// // Pair, Array, Function, etc.
// // ----------------------------------------------------------------

// case IRNewPair(dst, fstOp, sndOp) =>
// // 1) allocate 16 bytes
// // 2) store first in [ptr + 0]
// // 3) store second in [ptr + 8]
// val loadFst = loadOperand(fstOp, "x0", table)
// val pushFst = pushSingle("x0")
// val loadSnd = loadOperand(sndOp, "x0", table)
// val pushSnd = pushSingle("x0")
// val doAlloc = List(
// " mov x0, #16",
// " bl malloc"
// )
// val popSnd = pop("x1")
// val popFst = pop("x2")
// val storeFst = List(" str x2, [x0, #0]")
// val storeSnd = List(" str x1, [x0, #8]")
// val storeRes = storeOperand(dst, "x0", table)

// loadFst ::: pushFst ::: loadSnd ::: pushSnd ::: doAlloc ::: popSnd ::: popFst ::: storeFst ::: storeSnd ::: storeRes

// case IRLoadFst(dst, pairOp) =>
// val loadPtr = loadOperand(pairOp, "x0", table)
// val loadVal = List(" ldr x0, [x0, #0]")
// val storeIt = storeOperand(dst, "x0", table)
// loadPtr ::: loadVal ::: storeIt

// case IRLoadSnd(dst, pairOp) =>
// val loadPtr = loadOperand(pairOp, "x0", table)
// val loadVal = List(" ldr x0, [x0, #8]")
// val storeIt = storeOperand(dst, "x0", table)
// loadPtr ::: loadVal ::: storeIt

// case IRStoreFst(pairOp, value) =>
// val loadPair = loadOperand(pairOp, "x1", table)
// val loadVal = loadOperand(value, "x0", table)
// val store = List(" str x0, [x1, #0]")
// loadPair ::: loadVal ::: store

// case IRStoreSnd(pairOp, value) =>
// val loadPair = loadOperand(pairOp, "x1", table)
// val loadVal = loadOperand(value, "x0", table)
// val store = List(" str x0, [x1, #8]")
// loadPair ::: loadVal ::: store

// case IRArrayAlloc(dst, size) =>
// val loadSize = loadOperand(size, "x0", table)
// val doMalloc = List(" // Using a simplistic malloc stub",
// " bl malloc") // result in x0
// val storeInto = storeOperand(dst, "x0", table)
// loadSize ::: doMalloc ::: storeInto

// case IRArrayStore(arr, idx, srcVal) =>
// val loadArr = loadOperand(arr, "x1", table)
// val loadIdx = loadOperand(idx, "x2", table)
// val loadVal = loadOperand(srcVal,"x0", table)
// val compute = List(
// " lsl x2, x2, #3", // multiply index by 8
// " add x3, x1, x2",
// " str x0, [x3]"
// )
// loadArr ::: loadIdx ::: loadVal ::: compute

// case IRArrayLoad(dst, arr, idx) =>
// val loadArr = loadOperand(arr, "x1", table)
// val loadIdx = loadOperand(idx, "x2", table)
// val loadIt = List(
// " lsl x2, x2, #3",
// " add x3, x1, x2",
// " ldr x0, [x3]"
// )
// val storeDst = storeOperand(dst, "x0", table)
// loadArr ::: loadIdx ::: loadIt ::: storeDst

// // ----- Control flow -----
// case IRJump(label) =>
// List(s" b ${label.label}")

// case IRJumpTrue(cond, label) =>
// // load cond->x0, if x0 != 0, jump
// val loadCond = loadOperand(cond, "x0", table)
// loadCond ::: List(s" cbnz x0, ${label.label}")

// case IRLabelDef(label) =>
// List(s"${label.label}:")

// // ----- Function definitions and calls -----
// case IRFuncDef(name, params, body) =>
// val funcLabel = s"${name}_entry:"
// val prologue = List(
// s"$funcLabel",
// " // Function prologue",
// " stp x29, x30, [sp, -16]!!",
// " mov x29, sp"
// )
// val bodyCode = body.flatMap(i => genInstr(i, table))
// val epilogue = List(
// " // Function epilogue",
// " mov sp, x29",
// " ldp x29, x30, [sp], 16",
// " ret"
// )
// prologue ++ bodyCode ++ epilogue

// case IRCall(dst, fnName, args) =>
// // push all args right-to-left, call fnName_entry, pop, store
// val pushArgs = args.reverse.flatMap { arg =>
// loadOperand(arg, "x0", table) ::: List(
// " sub sp, sp, #16",
// " str x0, [sp]"
// )
// }
// val doCall = List(s" bl ${fnName}_entry")
// val store = storeOperand(dst, "x0", table)
// val popArgs = if (args.nonEmpty) List(s" add sp, sp, #${args.size * 16}") else Nil
// pushArgs ::: doCall ::: store ::: popArgs

// case IRReturn(value) =>
// // load value->x0, then inline epilogue
// val loadVal = loadOperand(value, "x0", table)
// loadVal ::: List(
// " mov sp, x29",
// " ldp x29, x30, [sp], 16",
// " ret"
// )

// // ----- I/O -----
// case IRPrint(v) =>
// val loadV = loadOperand(v, "x0", table)
// loadV ::: List(" bl print_int") // or a real print stub

// case IRPrintln(v) =>
// val loadV = loadOperand(v, "x0", table)
// loadV ::: List(" bl print_int_ln") // or a real print stub

// case IRRead(dst) =>
// val doCall = List(" bl read_int")
// val storeRes = storeOperand(dst, "x0", table)
// doCall ::: storeRes

// // ----- Other -----
// case IRExit(code) =>
// val loadC = loadOperand(code, "x0", table)
// loadC ::: List(" bl exit")

// case IRFree(value) =>
// val loadP = loadOperand(value, "x0", table)
// loadP ::: List(" bl free")
// }

// // ----------------------------------------------------------------
// // H E L P E R F U N C T I O N S
// // ----------------------------------------------------------------

// /**
// * codeForBinaryOp(asmOp, dst, left, right, table):
// * A helper for IRAdd, IRSub, IRMul, IRDiv, IRAnd, IROr, etc.
// * Steps:
// * 1) load left -> x0
// * 2) push x0
// * 3) load right -> x0
// * 4) pop x1
// * 5) asmOp (some string like " mul x0, x1, x0")
// * 6) storeOperand(dst, x0)
// */
// private def codeForBinaryOp(
// asmOp: String,
// dst: Operand,
// left: Operand,
// right: Operand,
// table: TempVarTable
// ): List[String] = {
// val loadLeft = loadOperand(left, "x0", table)
// val pushLeft = push("x0")
// val loadRight = loadOperand(right, "x0", table)
// val popLeft = popSingle("x1")
// val op = List(asmOp)
// val storeRes = storeOperand(dst, "x0", table)

// loadLeft ::: pushLeft ::: loadRight ::: popLeft ::: op ::: storeRes
// }

// /**
// * codeForCompare(condName, dst, left, right, table):
// * For IREq, IRNeq, IRGt, IRGte, etc.
// * Steps:
// * 1) load left -> x0
// * 2) push x0
// * 3) load right -> x0
// * 4) pop x1
// * 5) cmp x1, x0
// * 6) cset x0, <condName>
// * 7) store x0 => dst
// */
// private def codeForCompare(
// condName: String,
// dst: Operand,
// left: Operand,
// right: Operand,
// table: TempVarTable
// ): List[String] = {
// val loadLeft = loadOperand(left, "x0", table)
// val pushLeft = push("x0")
// val loadRight = loadOperand(right, "x0", table)
// val popLeft = pop("x1")
// val doCmp = List(" cmp x1, x0")
// val doCset = List(s" cset x0, $condName")
// val storeRes = storeOperand(dst, "x0", table)

// loadLeft ::: pushLeft ::: loadRight ::: popLeft ::: doCmp ::: doCset ::: storeRes
// }

// /**
// * loadOperand(o, targetReg, table):
// * loads the *value* of operand `o` into `targetReg`.
// */
// private def loadOperand(
// op: Operand,
// targetReg: String,
// table: TempVarTable
// ): List[String] = op match {

// case IRInt(value) =>
// List(s" mov $targetReg, #$value")

// case IRBool(boolVal) =>
// val i = if (boolVal) 1 else 0
// List(s" mov $targetReg, #$i")

// case IRChar(c) =>
// List(s" mov $targetReg, #${c.toInt}")

// case IRNull =>
// List(s" mov $targetReg, #0")

// case IRVar(qn) =>
// // Look up the IRTemp for the var name
// table.lookupQualifiedName(qn) match {
// case Some(temp) => loadOperand(temp, targetReg, table)
// case None => sys.error(s"Unknown IRVar($qn) in loadOperand")
// }

// case IRTemp(id) =>
// val off = table.getOffset(id)
// List(s" ldr $targetReg, [x29, #$off]")

// case IRArrayLocation(base, index) =>
// // We do:
// // load base -> x1
// // load index -> x2
// // lsl x2, x2, #3
// // add x1, x1, x2
// // ldr targetReg, [x1]
// val code = ListBuffer[String]()
// code ++= loadOperand(base, "x1", table)
// code ++= loadOperand(index, "x2", table)
// code += " lsl x2, x2, #3"
// code += " add x1, x1, x2"
// code += s" ldr $targetReg, [x1]"
// code.toList
// }

// /**
// * storeOperand(dst, fromReg, table):
// * stores the content of `fromReg` into location `dst`.
// */
// private def storeOperand(
// dst: Operand,
// fromReg: String,
// table: TempVarTable
// ): List[String] = dst match {
// case IRTemp(id) =>
// val off = table.getOffset(id)
// List(s" str $fromReg, [x29, #$off]")

// case IRVar(qn) =>
// table.lookupQualifiedName(qn) match {
// case Some(temp) => storeOperand(temp, fromReg, table)
// case None => sys.error(s"Can't store to unknown var $qn")
// }

// case IRArrayLocation(base, index) =>
// storeIntoArray(base, index, fromReg, table)

// case other =>
// sys.error(s"Unsupported storeOperand to $other")
// List()
// }

// /**
// * storeTemp(dstTemp, fromReg, table):
// * A shortcut if we know the destination is IRTemp
// */
// private def storeTemp(
// dst: IRTemp,
// fromReg: String,
// table: TempVarTable
// ): List[String] = {
// val off = table.getOffset(dst.id)
// List(s" str $fromReg, [x29, #$off]")
// }

// private def pushPair(reg1: String, reg2: String): List[String] = List(
// " sub sp, sp, #16", // Reserve 16 bytes
// s" stp $reg1, $reg2, [sp]" // Store both registers
// )


// private def popPair(reg1: String, reg2: String): List[String] = List(
// s" ldp $reg1, $reg2, [sp]", // Load both registers
// " add sp, sp, #16" // Free 16 bytes
// )

// private def pushSingle(reg: String): List[String] = List(
// " sub sp, sp, #16", // Adjust by 16 to maintain alignment
// s" str $reg, [sp, #8]" // Store the value at the upper 8 bytes
// )

// private def popSingle(reg: String): List[String] = List(
// s" ldr $reg, [sp, #8]", // Load the value from the upper 8 bytes
// " add sp, sp, #16" // Restore the stack pointer
// )

// /**
// * storeIntoArray(base, index, fromReg, table):
// * Expects `fromReg` to have the value to store.
// * We do:
// * load base -> x1
// * load index -> x2
// * lsl x2, x2, #3
// * add x1, x1, x2
// * str fromReg, [x1]
// */
// private def storeIntoArray(
// base: Operand,
// index: Operand,
// fromReg: String,
// table: TempVarTable
// ): List[String] = {
// val loadBase = loadOperand(base, "x1", table)
// val loadIndex = loadOperand(index, "x2", table)
// val ops = List(
// " lsl x2, x2, #3",
// " add x1, x1, x2",
// s" str $fromReg, [x1]"
// )
// loadBase ::: loadIndex ::: ops
// }
// }


