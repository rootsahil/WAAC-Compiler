package wacc
import SpecialReg.*

object AsmHelper {
  def loadOperand(atom: IRAtom, dst: Reg, table: TempVarTable): List[AsmInstr] = atom match {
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
    case IRPairReg => List(MOV(dst, pairAddrReg))
    case t@IRTemp(_) => loadTemp(t, dst, table)
  }

  // Save FP and LR, adjust SP, then Set up new FP
  def commonPrologue(): List[AsmInstr] = {
    List(
    STP(FP, LR, SP, Some(Imm(-16)), Some(OfsMode.PreIndex)),  
    MOV(FP, SP)                                      
  )
  }

  // Restore FP and LR, adjust SP, Return 
  def commonEpilogue(): List[AsmInstr] = {
    List(
    MOV(RegX(0), Imm(0)),            // i suspect should take away later on
    LDP(SpecialReg.FP, SpecialReg.LR, SpecialReg.SP, Some(Imm(16)), Some(OfsMode.PostIndex)),  
    RET()                     
  )}

  def allocateStack(table: TempVarTable): List[AsmInstr] = {
    val ofs = table.getStackSize()
    List(ADD(SP, SP, Imm(ofs)))
  }

  def restoreStack(table: TempVarTable): List[AsmInstr] = {
    val ofs = table.getStackSize()
    List(SUB(SP, SP, Imm(ofs)))
  }

  def loadTemp(tempVar: IRTemp, dest: Reg, table: TempVarTable) = {
    val ofs = table.getOffsetFromTemp(tempVar)
    List(LDR(dest, StackAddr(ofs)))
  }

  def storeTemp(tempVar: IRTemp, src: Reg, table: TempVarTable) = {
    val ofs = table.getOffsetFromTemp(tempVar)
    List(STR(src, Imm(ofs))) 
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