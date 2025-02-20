package wacc 
import SpecialReg.*

def operandToString(op: AsmOperand): String = op match {
  
  // General-purpose registers
  case RegX(n) => s"x$n"
  case RegW(n) => s"w$n"

  // Special registers
  case FP => "fp"  
  case SP => "sp"
  case LR => "lr"
  case XZR => "xzr"


  // Immediate values
  case Imm(value) => s"#$value"
  case StackAddr(ofs) => s"#${-ofs}"

  // Labels (used in branch instructions)
  case Label(name) => name

  // Default case (if new operand types are added later)
  case _ => throw new NotImplementedError(s"Unknown operand: $op")
}