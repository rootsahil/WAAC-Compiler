package wacc
import SpecialReg.*

def operandToString(op: AsmOperand): String = op match {

  // General-purpose registers
  case RegX(n) => s"x$n"
  case RegW(n) => s"w$n"

  // Special registers
  case FP  => "fp"
  case SP  => "sp"
  case LR  => "lr"
  case XZR => "xzr"

  // Immediate values
  case Imm(value)    => s"#$value"
  case LslImm(value) => s"lsl #$value"

  case SXTW => "sxtw"

  // addresses
  case StackAddr(ofs)  => s"#${ofs}"
  case MemoryAddr(reg) => s"[${operandToString(reg)}]"

  // Labels (used in branch instructions)
  case Label(name) => name

  case CF.EQ => "eq"
  case CF.NE => "ne"
  case CF.GT => "gt"
  case CF.LT => "lt"
  case CF.GE => "ge"
  case CF.LE => "le"

  // Default case (if new operand types are added later)
  case _ => throw new NotImplementedError(s"Unknown operand: $op")
}
