package wacc

sealed trait AsmInstr

case class STP(reg1: Reg, reg2: Reg, base: Reg, 
               offset: Option[Imm] = None, mode: OfsMode) extends AsmInstr 

case class MOV(dest: AsmOperand, src: AsmOperand) extends AsmInstr 

// branch 
case class BL(label: Label) extends AsmInstr 

// load pair 
case class LDP(reg1: Reg, reg2: Reg, base: Reg, 
               offset: Option[Imm] = None, mode: OfsMode) extends AsmInstr 

// add
case class ADDS(dst: AsmOperand, src: AsmOperand, imm: AsmOperand) extends AsmInstr

// sub
case class SUBS(dst: AsmOperand, src: AsmOperand, imm: AsmOperand) extends AsmInstr

// branch overflow (b.vs)
case class BVS(label: Label) extends AsmInstr 

// return 
case class RET() extends AsmInstr