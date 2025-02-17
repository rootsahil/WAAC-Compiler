package wacc

sealed trait AsmOperand

sealed trait Reg extends AsmOperand

case class RegX(num: BigInt) extends Reg {
  require(num >= 0 && num <= 30, "XReg must be between X0 and X30")
}
case class RegW(num: BigInt) extends Reg {
  require(num >= 0 && num <= 30, "WReg must be between W0 and W30")
}

enum SpecialReg extends Reg {
    case FP 
    case SP
    case LR
}
case class Label(labelName: String) extends AsmOperand
case object ERROR_OVERFLOW extends AsmOperand {
  val label: Label = Label("_errorOverflow")
}
case class Imm(value: BigInt) extends AsmOperand

sealed trait OfsMode
object OfsMode {
  case object PostIndex extends OfsMode  // [Xn], #imm
  case object PreIndex extends OfsMode   // [Xn, #imm]!
  case object SignedOffset extends OfsMode // [Xn{, #imm}]
}

def opToasmOp(op: Operand): AsmOperand = op match {
  case IRBool(value) => if(value) Imm(1) else Imm(0)
  case IRChar(value) => Imm(value.toInt)
  case IRInt(value) => Imm(value)
  case IRString(value) => ???
  case IRTemp(id) => RegW(19) // to be fixed later 
  case IRVar(qn) => ??? 
  case IRArrayLocation(base, index) => ???
  case IRNull => Imm(0)
  case _ => ???
}