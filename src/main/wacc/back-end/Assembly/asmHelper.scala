package wacc

def loadOperand(atom: IRAtom, dst: Reg, table: TempVarTable): List[AsmInstr] = atom match {
  case IRBool(value) => if(value) List(MOV(dst, Imm(1))) else List(MOV(dst, Imm(0)))
  case IRChar(value) => List(MOV(dst, Imm(value.toInt)))
  case IRInt(value) => List(MOV(dst, Imm(value)))
  case IRStringLabel(label) => List(ADRP(dst, Label(label)),
                                    ADDLabelLo(dst, dst, Label(label)))
  case IRTemp(id) => List(LDR(dst, StackAddr(table.getOffset(id))))
}

// def asmExprGenerator(op: Operand, dst: Reg): List[AsmInstr] = op match {
//   case IRBool(value) => if(value) List(MOV(dst, Imm(1))) else List(MOV(dst, Imm(0)))
//   case IRChar(value) => List(MOV(dst, Imm(value.toInt)))
//   case IRInt(value) => List(MOV(dst, Imm(value)))
//   // case IRString(value) => ???
//   case IRTemp(id) => List(MOV(dst, RegW(19))) // to be fixed later 
//   case IRVar(qn) => ??? 
//   case IRArrayLocation(base, index) => ???
//   case IRNull => List(MOV(dst, Imm(0)))
//   // case IRBinOp(IROp.Add, left, right) =>
//   //   val (asmRight, dst2) = asmExprGenerator(right, dst)
//   //   asmExprGenerator(left, dst) ++ asmRight ++ List(MOV(temp, l), ADDS(dst, temp, dst2))
//   case IRUnOp(op, exp) => ???
//   case _ => ???
// }

// def opToasmOp(op: Operand): AsmOperand = op match {
//   case IRBool(value) => if(value) Imm(1) else Imm(0)
//   case IRChar(value) => Imm(value.toInt)
//   case IRInt(value) => Imm(value)
//   // case IRString(value) => ???
//   case IRTemp(id) => RegW(19) // to be fixed later 
//   case IRVar(qn) => ??? 
//   case IRArrayLocation(base, index) => ???
//   case IRNull => Imm(0)
//   case _ => ???
// }