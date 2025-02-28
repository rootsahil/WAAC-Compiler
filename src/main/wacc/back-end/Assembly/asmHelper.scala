package wacc
import SpecialReg.*

object AsmHelper {

  // Load operand into destination register
  def loadOperand(atom: IRAtom, dst: Reg, table: TempVarTable, paramTable: Option[IRParamTable]
  ): List[AsmInstr] = atom match {
    case IRBool(value) => if(value) List(MOV(dst, Imm(1))) else List(MOV(dst, Imm(0))) 
    case IRChar(value) => List(MOV(dst, Imm(value.toInt)))
    case IRInt(value) =>
      if value < LARGE_IMM_BOUND && value > -LARGE_IMM_BOUND then
        List(MOV(dst, Imm(value)))
      else
        // Split large immediate into lower and upper 16 bits
        val lower16 = value & 0xFFFF  
        val upper16 = (value >> 16) & 0xFFFF 
        List(
          MOV(dst, Imm(lower16)), 
          MOVK(dst, Imm(upper16), LslImm(LSL_SHIFT))
        )

    case IRStringLabel(label) => List(ADRP(dst, Label(label)),
                                      ADDLabelLo(dst, dst, Label(label)))
    case IRNull => List(MOV(dst, Imm(NULL_CODE)))
    case t@IRTemp(_) => loadTemp(t, dst, table)
    case p@IRParam(_) =>
      val tempReg = calleeReg
      loadParam(p, dst, tempReg, paramTable.get)
    case _ => 
      throw new RuntimeException(s"Unsupported load of atom: $atom")
  }

  // Allocate stack space based on table size
  def allocateStack(table: TempVarTable): List[AsmInstr] = {
    val ofs = table.getStackSize()
    List(ASM_ADD(SP, SP, Imm(ofs)))
  }

  // Decrement stack pointer for multiple elements
  def decrementSP(elementNum: Int): List[AsmInstr] = {
    val ofs = elementNum * BYTES_PER_POINTER
    List(ASM_SUB(SP, SP, Imm(ofs)))
  }

  // Restore stack pointer after allocation
  def restoreStack(table: TempVarTable): List[AsmInstr] = {
    val ofs = table.getStackSize()
    List(ASM_SUB(SP, SP, Imm(ofs)))
  }

  // Increment stack pointer for multiple elements
  def incrementSP(elementNum: Int): List[AsmInstr] = {
    val ofs = elementNum * BYTES_PER_POINTER
    List(ASM_ADD(SP, SP, Imm(ofs)))
  }
  
  // Allocate stack by specific byte size 
  def allocateStackByBytes(size: Int): List[AsmInstr] = {
    List(ASM_SUB(SP, SP, Imm(size)))
  }

  // Restore stack by specific byte size
  def restoreStackByBytes(size: Int): List[AsmInstr] = {
    List(ASM_ADD(SP, SP, Imm(size)))
  }

  // Load temporary variable from stack
  def loadTemp(tempVar: IRTemp, dest: Reg, table: TempVarTable) = {
    val ofs = table.getOffsetFromTemp(tempVar)
    loadHelper(dest, ofs)
  }

  // Load parameter from stack
  def loadParam(param: IRParam, dest: Reg, tempReg: Reg, table: IRParamTable) = {
    val ofs = table.getOffsetFromIRParam(param)
    List(LDR(tempReg, STACK_SIXTEEN_IMMEDIATE), 
         LDR_GENERAL(dest, tempReg, Some(Imm(-ofs)), 
         Some(OfsMode.SignedOffset)))
  }

  // Store temporary variable on stack
  def storeTemp(tempVar: IRTemp, src: Reg, table: TempVarTable) = {
    val ofs = table.getOffsetFromTemp(tempVar)
    storeHelper(src, ofs)
  }

  // Store parameter on stack
  def storeParam(param: IRParam, src: Reg, paramTable: IRParamTable) = {
    val ofs = paramTable.getOffsetFromIRParam(param)
    val tempReg = arrayIndexRegX
    List(LDR(tempReg, STACK_SIXTEEN_IMMEDIATE), 
         STORE(src, tempReg, Some(Imm(-ofs)), 
         Some(OfsMode.SignedOffset)))
  }
}