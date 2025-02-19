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
  case ADDS(dst, src, imm) => 
    s"adds ${operandToString(dst)}, ${operandToString(src)}, ${operandToString(imm)}"
  case SMULL(dest, src1, src2) =>
    s"smull ${operandToString(dest)}, ${operandToString(src1)}, ${operandToString(src2)}"
  case LDR(dest, addr) => 
    s"ldr ${operandToString(dest)}, [sp, ${operandToString(addr)}]"
  case STR(src, addr) => 
    s"str ${operandToString(src)}, [sp, ${operandToString(addr)}]"

  case ADRP(reg, label) =>
    s"adrp ${operandToString(reg)}, ${operandToString(label)}"

  case ADDLabelLo(dest, src, label) =>
    s"add ${operandToString(dest)}, ${operandToString(src)}, :lo12:${operandToString(label)}"

  // case DataWord(v) =>
  //   s".word $v"

  case LabelDef(lbl) =>
    // Just print the label name + colon
    s"${lbl.labelName}:"

  // case Asciz(str) =>
  //   s""".asciz "$str""""

  // case Align(n) =>
  //   s".align $n"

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