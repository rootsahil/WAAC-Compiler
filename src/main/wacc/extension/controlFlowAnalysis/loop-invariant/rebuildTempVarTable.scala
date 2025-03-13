package wacc

// helper function that extracts IRTemp from an IRAtom if it is an IRTemp
def extractFromAtom(atom: IRAtom): List[Int] = atom match {
  case IRTemp(value) => List(value)
  case _             => Nil
}

// helper function that extracts IRTemp from an IROperand if it is an IRTemp
def extractFromOperand(op: Operand): List[Int] = op match {
  case IRTemp(value) => List(value)
  case _             => Nil
}

// helper function that extract IRTemp from IRInstr
def extractTempFromIRInstr(instr: IRInstr): (List[Int], List[IRLabel]) =
  instr match {
    // matches all the IRInstr cases and extract IRTemp if included
    case IRAssign(dst, src) =>
      (List(dst.id) ++ extractFromOperand(src), Nil)

    case IRAssignment(dst, src) =>
      (extractFromAtom(dst) ++ extractFromOperand(src), Nil)

    case IRNewPair(dst, fstOp, sndOp) =>
      (List(dst.id) ++ extractFromAtom(fstOp) ++ extractFromAtom(sndOp), Nil)

    case IRLoadFst(dst, pairOp) =>
      (List(dst.id) ++ extractFromAtom(pairOp), Nil)

    case IRLoadSnd(dst, pairOp) =>
      (List(dst.id) ++ extractFromAtom(pairOp), Nil)

    case IRStoreFst(pairOp, value) =>
      (extractFromAtom(pairOp) ++ extractFromAtom(value), Nil)

    case IRStoreSnd(pairOp, value) =>
      (extractFromAtom(pairOp) ++ extractFromAtom(value), Nil)

    case IREmptyArrayAllocation(temp) =>
      (List(temp.id), Nil)

    case IRArrayAllocString(dst, _) =>
      (List(dst.id), Nil)

    case IRArrayAlloc1D(dst, _) =>
      (List(dst.id), Nil)

    case IRArrayAllocMD(dst, _) =>
      (List(dst.id), Nil)

    case IRArrayInit1D(arr, _, srcVal) =>
      (List(arr.id) ++ extractFromAtom(srcVal), Nil)

    case IRArrayInitMD(arr, _, srcVal) =>
      (List(arr.id) ++ extractFromAtom(srcVal), Nil)

    case IRArrayInitChar(arr, _, srcVal) =>
      (List(arr.id) ++ extractFromAtom(srcVal), Nil)

    case IRLoadArray(irAtom, _) =>
      (extractFromAtom(irAtom), Nil)

    case IRArrLoad1(indexAtom) =>
      (extractFromAtom(indexAtom), Nil)

    case IRArrLoad4(indexAtom) =>
      (extractFromAtom(indexAtom), Nil)

    case IRArrLoad8(indexAtom) =>
      (extractFromAtom(indexAtom), Nil)

    case IRArrStore1(indexAtom, tempVar) =>
      (extractFromAtom(indexAtom) ++ extractFromAtom(tempVar), Nil)

    case IRArrStore4(indexAtom, tempVar) =>
      (extractFromAtom(indexAtom) ++ extractFromAtom(tempVar), Nil)

    case IRArrStore8(indexAtom, tempVar) =>
      (extractFromAtom(indexAtom) ++ extractFromAtom(tempVar), Nil)

    case IRArrayPointerToStack(tempVar) =>
      (List(tempVar.id), Nil)

    case IRArrayElementToStack(tempVar) =>
      (List(tempVar.id), Nil)

    case IRCharToStack(tempVar) =>
      (List(tempVar.id), Nil)

    case IRLoadArgs(label, args) =>
      (args.flatMap(extractFromAtom), List(label))

    case IRCall(dst, label) =>
      (List(dst.id), List(label))

    case IRReturn(value) =>
      (extractFromAtom(value), Nil)

    case IRExit(code) =>
      (extractFromOperand(code), Nil)

    case IRPrint(value) =>
      (extractFromOperand(value), Nil)

    case IRPrintln(value) =>
      (extractFromOperand(value), Nil)

    case IRRead(dst) =>
      (extractFromOperand(dst), Nil)

    case IRFreeArray(arrayTemp) =>
      (List(arrayTemp.id), Nil)

    case IRFreePair(pairTemp) =>
      (extractFromAtom(pairTemp), Nil)

    case IRJumpTrue(cond, label) =>
      (extractFromOperand(cond), List(label))

    case IRLabelDef(label) =>
      (Nil, List(label))

    case IRJump(label) =>
      (Nil, List(label))
  }
