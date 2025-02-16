package wacc  

def asmInstrToString(instr: AsmInstr): String = instr match {
  case MOV(dest, src) => s"mov ${operandToString(dest)}, ${operandToString(src)}"
  case BL(label) => s"bl ${operandToString(label)}"
  case RET() => "ret"
  // STP (Store Pair)
  case STP(reg1, reg2, base, offset, mode) =>
    s"stp ${operandToString(reg1)}, ${operandToString(reg2)}, [${operandToString(base)}${formatOffsetMode(offset, mode)}"

  // LDP (Load Pair)
  case LDP(reg1, reg2, base, offset, mode) =>
    s"ldp ${operandToString(reg1)}, ${operandToString(reg2)}, [${operandToString(base)}${formatOffsetMode(offset, mode)}"
  case _ => ""
}

// def formatOffsetMode(offset: Option[Imm], mode: OfsMode): String = {
//   val offsetStr = offset.map(o => s", ${operandToString(o)}").getOrElse("")
//   val modeStr = mode match {
//     case OfsMode.PreIndex     => s"$offsetStr]!"
//     case OfsMode.PostIndex    => s"], #${offsetStr}"
//     case OfsMode.SignedOffset => s"$offsetStr]"
//   }
//   modeStr
// }

def formatOffsetMode(offset: Option[Imm], mode: OfsMode): String = {
  val offsetStr = offset.map(o => s", ${operandToString(o)}").getOrElse("") // Print actual imm if present
  mode match {
    case OfsMode.PreIndex     => s"$offsetStr]!"
    case OfsMode.PostIndex    => if (offset.isDefined) s"], ${operandToString(offset.get)}" else "]"
    case OfsMode.SignedOffset => s"$offsetStr]"
  }
}