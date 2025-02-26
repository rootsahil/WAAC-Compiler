// package wacc 

// object IRPrettyPrinter {

//   def dumpIR(instrs: List[IRInstr]): Unit = {
//     println(" - IR Dump Starts - ")
//     instrs.foreach { instr =>
//       println(ppInstr(instr))
//     }
//     println(" - IR Dump End - ")
//   }

//   // Convert IRInstr to string
//   private def ppInstr(instr: IRInstr): String = instr match {
//     case IRAssign(dst, src) =>
//       s"$dst := $src"

//     case IRNewPair(d, f, snd) =>
//       s"$d = newpair($f, $snd)"
//     case IRLoadFst(d, p) =>
//       s"$d = fst($p)"
//     case IRLoadSnd(d, p) =>
//       s"$d = snd($p)"
//     case IRStoreFst(p, v) =>
//       s"fst($p) := $v"
//     case IRStoreSnd(p, v) =>
//       s"snd($p) := $v"

//     // Array IRs
//     case IREmptyArrayAllocation(temp) =>
//       s"$temp = empty_array_alloc()"
      
//     case IRArrayAlloc1D(dst, size) =>
//       s"$dst = alloc_array_1D($size)"

//     case IRArrayAllocMD(dst, size) =>
//       s"$dst = alloc_array_MD($size)"

//     case IRArrayElementToStack(tempVar: IRAtom) =>
//       s"storing element at x7 at $tempVar"

//     case IRArrayPointerToStack(tempVar: IRAtom) =>
//       s"storing pointer at x7 at $tempVar"

//     case IRArrayInit1D(arr, index, srcVal) =>
//       s"$arr[$index] := $srcVal"

//     case IRLoadArray(irAtom, table) =>
//       s"load_array($irAtom, table)"

//     case IRLabelDef(lab) =>
//       s"$lab:"
//     case IRJump(lab) =>
//       s"jump $lab"
//     case IRJumpTrue(c, lab) =>
//       s"if ($c is true) jump $lab"

//     case IRCall(d, fn, args) =>
//       s"$d = call $fn(${args.mkString(", ")})"

//     case IRReturn(v) =>
//       s"return $v"
//     case IRExit(c) =>
//       s"exit $c"
//     case IRPrint(v) =>
//       s"print $v"
//     case IRPrintln(v) =>
//       s"println $v"
//     case IRRead(dst) =>
//       s"read $dst"
//     case IRFreeArray(v) =>
//       s"free array $v"
//     case IRFreePair(v) =>
//       s"free pair $v"
//   }

//   // Utility to show an operand
//   private def ppOperand(op: Operand): String = op match {
//     case IRInt(v)      => v.toString
//     case IRBool(b)     => b.toString
//     case IRChar(c)     => s"'$c'"
//     case IRStringLabel(s)   => s"stringLabel$s"
//     case IRLabel(s)    => s""""$s""""
//     case IRNull        => "null"
//     case IRVar(qn)     => s"var$qn"
//     case IRTemp(id)    => s"t$id"
//     case IRArrayLocation(base, index) =>
//       s"($base[$index])"
//   }

//   implicit private class OperandStringify(op: Operand) {
//     override def toString: String = ppOperand(op)
//   }
// }
