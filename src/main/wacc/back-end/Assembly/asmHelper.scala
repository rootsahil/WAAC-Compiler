package wacc
import SpecialReg.*

object AsmHelper {
  def loadOperand(atom: IRAtom, dst: Reg, table: TempVarTable, paramTable: Option[IRParamTable]
  ): List[AsmInstr] = atom match {
    case IRBool(value) => if(value) List(MOV(dst, Imm(1))) else List(MOV(dst, Imm(0))) 
    case IRChar(value) => List(MOV(dst, Imm(value.toInt)))
    case IRInt(value) =>
      if value < LARGE_IMM_BOUND && value > -LARGE_IMM_BOUND then
        List(MOV(dst, Imm(value)))
      else
        val lower16 = value & 0xFFFF  // Extract lower 16 bits
        val upper16 = (value >> 16) & 0xFFFF // Extract upper 16 bits

        List(
          MOV(dst, Imm(lower16)),  // Move lower 16 bits first
          MOVK(dst, Imm(upper16), LslImm(LSL_SHIFT)) // Insert upper 16 bits at LSL 16
        )

    case IRStringLabel(label) => List(ADRP(dst, Label(label)),
                                      ADDLabelLo(dst, dst, Label(label)))
    case IRNull => List(MOV(dst, Imm(NULL_CODE)))
    case t@IRTemp(_) => loadTemp(t, dst, table)
    case p@IRParam(_) =>
      val tempReg = RegX(19)
      loadParam(p, dst, tempReg, paramTable.get)
    case _ => 
      throw new RuntimeException(s"Unsupported load of atom: $atom")
  }

  def allocateStack(table: TempVarTable): List[AsmInstr] = {
    val ofs = table.getStackSize()
    List(ASM_ADD(SP, SP, Imm(ofs)))
  }

  def decrementSP(elementNum: Int): List[AsmInstr] = {
    val ofs = elementNum * BYTES_PER_POINTER
    List(ASM_SUB(SP, SP, Imm(ofs)))
  }

  def restoreStack(table: TempVarTable): List[AsmInstr] = {
    val ofs = table.getStackSize()
    List(ASM_SUB(SP, SP, Imm(ofs)))
  }

  def incrementSP(elementNum: Int): List[AsmInstr] = {
    val ofs = elementNum * BYTES_PER_POINTER
    List(ASM_ADD(SP, SP, Imm(ofs)))
  }
  
  def allocateStackByBytes(size: Int): List[AsmInstr] = {
    List(ASM_SUB(SP, SP, Imm(size)))
  }

  def restoreStackByBytes(size: Int): List[AsmInstr] = {
    List(ASM_ADD(SP, SP, Imm(size)))
  }

  def loadTemp(tempVar: IRTemp, dest: Reg, table: TempVarTable) = {
    val ofs = table.getOffsetFromTemp(tempVar)
    loadHelper(dest, ofs)
  }

  def loadParam(param: IRParam, dest: Reg, tempReg: Reg, table: IRParamTable) = {
    val ofs = table.getOffsetFromIRParam(param)
    List(LDR(tempReg, Imm(-16)), LDR_GENERAL(dest, tempReg, Some(Imm(-ofs)), Some(OfsMode.SignedOffset)))
  }


  def storeTemp(tempVar: IRTemp, src: Reg, table: TempVarTable) = {
    val ofs = table.getOffsetFromTemp(tempVar)
    storeHelper(src, ofs)
  }

  def storeParam(param: IRParam, src: Reg, paramTable: IRParamTable) = {
    val ofs = paramTable.getOffsetFromIRParam(param)
    val tempReg = RegX(17)
    List(LDR(tempReg, Imm(-16)), STORE(src, tempReg, Some(Imm(-ofs)), Some(OfsMode.SignedOffset)))
  }
    
    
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