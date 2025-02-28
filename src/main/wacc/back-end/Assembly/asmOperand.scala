package wacc

sealed trait AsmOperand

sealed trait Reg extends AsmOperand

case class RegX(num: BigInt) extends Reg {
  require(num >= MIN_REG && num <= MAX_REG, "XReg must be between X0 and X30")
}
case class RegW(num: BigInt) extends Reg {
  require(num >= MIN_REG && num <= MAX_REG, "WReg must be between W0 and W30")
}

enum SpecialReg extends Reg {
    case FP 
    case SP
    case LR
    case XZR
}
case class Label(labelName: String) extends AsmOperand
case object ERROR_OVERFLOW extends AsmOperand {
  val label: Label = Label("_errorOverflow")
}

enum CF extends AsmOperand {
  case EQ, NE, GT, LT, GE, LE
}

case class StackAddr(ofs: Int) extends AsmOperand
case class MemoryAddr(reg: Reg) extends AsmOperand
case class Imm(value: BigInt) extends AsmOperand
case class LslImm(value: BigInt) extends AsmOperand

case object SXTW extends AsmOperand

sealed trait OfsMode
object OfsMode {
  case object PostIndex extends OfsMode  // [Xn], #imm
  case object PreIndex extends OfsMode   // [Xn, #imm]!
  case object SignedOffset extends OfsMode // [Xn{, #imm}]
}
