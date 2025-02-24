package wacc 

object IRPrettyPrinter {

  def dumpIR(instrs: List[IRInstr]): Unit = {
    println(" - IR Dump Starts - ")
    instrs.foreach { instr =>
      println(ppInstr(instr))
    }
    println(" - IR Dump End - ")
  }

  // Convert IRInstr to string
  private def ppInstr(instr: IRInstr): String = instr match {
    case IRAssign(dst, src) =>
      s"$dst := $src"
    case IRAdd(d, l, r) =>
      s"$d = $l + $r"
    case IRSub(d, l, r) =>
      s"$d = $l - $r"
    case IRMul(d, l, r) =>
      s"$d = $l * $r"
    case IRDiv(d, l, r) =>
      s"$d = $l / $r"
    case IRMod(d, l, r) =>
      s"$d = $l % $r"
    case IRGt(d, l, r)  =>
      s"$d = ($l > $r)"
    case IRGte(d, l, r) =>
      s"$d = ($l >= $r)"
    case IRLt(d, l, r)  =>
      s"$d = ($l < $r)"
    case IRLte(d, l, r) =>
      s"$d = ($l <= $r)"
    case IREq(d, l, r)  =>
      s"$d = ($l == $r)"
    case IRNeq(d, l, r) =>
      s"$d = ($l != $r)"
    case IRAnd(d, l, r) =>
      s"$d = ($l && $r)"
    case IROr(d, l, r)  =>
      s"$d = ($l || $r)"
    case IRNot(d, s)    =>
      s"$d = !($s)"
    case IRNeg(d, s)    =>
      s"$d = -($s)"
    case IRLen(d, s)    =>
      s"$d = len($s)"
    case IROrd(d, s)    =>
      s"$d = ord($s)"
    case IRChr(d, s)    =>
      s"$d = chr($s)"

    case IRNewPair(d, f, snd) =>
      s"$d = newpair($f, $snd)"
    case IRLoadFst(d, p) =>
      s"$d = fst($p)"
    case IRLoadSnd(d, p) =>
      s"$d = snd($p)"
    case IRStoreFst(p, v) =>
      s"fst($p) := $v"
    case IRStoreSnd(p, v) =>
      s"snd($p) := $v"

    // case IRArrayAlloc(d, sz) =>
    //   s"$d = alloc_array($sz)"
    // case IRArrayStore(a, i, v) =>
    //   s"$a[$i] := $v"
    // case IRArrayLoad(d, a, i) =>
    //   s"$d = $a[$i]"

    // Array IRs
    case IREmptyArrayAllocation(temp) =>
      s"$temp = empty_array_alloc()"
      
    case IRArrayAlloc1D(dst, size) =>
      s"$dst = alloc_array_1D($size)"

    case IRArrayAllocMD(dst, size) =>
      s"$dst = alloc_array_MD($size)"


    case IRCheckBounds(index: IRAtom) =>
      s"checking bounds at $index"
    case IRAccessIndex()    =>
      s"storing the calculated addr at x8"
    case IRUpdateArrayReg() =>
      s"updating x7 to value at addr in x8"
    case IRStoreArray(tempVar: IRAtom) =>
      s"storing $tempVar at addr in"
    case IRArrayElementToStack(tempVar: IRAtom) =>
      s"storing element at addr in x8 at $tempVar"

    case IRArrayInit1D(arr, index, srcVal) =>
      s"$arr[$index] := $srcVal"

    case IRLoadAndStore(dst, element, index) =>
      s"$dst = loadAndStore($element, $index)"

    case IRLoadArray(irAtom, table) =>
      s"load_array($irAtom, table)"



    case IRLabelDef(lab) =>
      s"$lab:"
    case IRJump(lab) =>
      s"jump $lab"
    case IRJumpTrue(c, lab) =>
      s"if ($c is true) jump $lab"

    case IRFuncDef(name, params, body) =>
      val pStr = params.map(ppOperand).mkString(", ")
      val bodyStr = body.map(ppInstr).mkString("\n    ")
      s"""func $name($pStr) {
         |    $bodyStr
         |}""".stripMargin

    case IRCall(d, fn, args) =>
      s"$d = call $fn(${args.mkString(", ")})"

    case IRReturn(v) =>
      s"return $v"
    case IRExit(c) =>
      s"exit $c"
    case IRPrint(v) =>
      s"print $v"
    case IRPrintln(v) =>
      s"println $v"
    case IRRead(dst) =>
      s"read $dst"
    case IRFree(v) =>
      s"free $v"
  }

  // Utility to show an operand
  private def ppOperand(op: Operand): String = op match {
    case IRInt(v)      => v.toString
    case IRBool(b)     => b.toString
    case IRChar(c)     => s"'$c'"
    case IRStringLabel(s)   => s"stringLabel$s"
    case IRLabel(s)    => s""""$s""""
    case IRNull        => "null"
    case IRVar(qn)     => s"var$qn"
    case IRTemp(id)    => s"t$id"
    case IRArrayLocation(base, index) =>
      s"($base[$index])"
  }

  implicit private class OperandStringify(op: Operand) {
    override def toString: String = ppOperand(op)
  }
}
