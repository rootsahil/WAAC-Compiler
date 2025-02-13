package wacc

sealed trait AsmOperand

sealed trait Reg extends AsmOperand

enum SepcialReg extends AsmOperand {
    case FP 
    case SP
}
case class Label(labelName: String) extends AsmOperand
case class Imm(value: Int) extends AsmOperand


sealed trait OfsMode
object OfsMode {
  case object PostIndex extends OfsMode  // [Xn], #imm
  case object PreIndex extends OfsMode   // [Xn, #imm]!
  case object SignedOffset extends OfsMode // [Xn{, #imm}]
}