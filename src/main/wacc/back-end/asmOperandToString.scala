package wacc 

def operandToString(op: AsmOperand): String = op match {
  
  // General-purpose registers
  case RegX(n) => s"x$n"
  case RegW(n) => s"w$n"

  // Special registers
  case SpecialReg.FP => "fp"  
  case SpecialReg.SP => "sp"
  case SpecialReg.LR => "lr"   

  // Immediate values
  case Imm(value) => s"#$value"
  case StackAddr(ofs) => s"#${-ofs}"

  // Labels (used in branch instructions)
  case Label(name) => name

  // Default case (if new operand types are added later)
  case _ => throw new NotImplementedError(s"Unknown operand: $op")
}