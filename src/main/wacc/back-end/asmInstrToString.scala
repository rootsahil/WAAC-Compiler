package wacc  

def asmInstrToString(instr: AsmInstr): String = instr match {
  case MOV(dest, src) => s"mov ${operandToString(dest)}, ${operandToString(src)}"
  case BL(label) => s"bl ${operandToString(label)}"
  case BEQ(label) => s"b.eq ${operandToString(label)}"
  case BNE(label) => s"b.ne ${operandToString(label)}"
  case LabelDef(label) => s"${{operandToString(label)}}:"
  case RET() => "ret"
  // STP (Store Pair)
  case STP(reg1, reg2, base, offset, mode) =>
    s"stp ${operandToString(reg1)}, ${operandToString(reg2)}, [${operandToString(base)}${formatOffsetMode(offset, mode)}"

  // LDP (Load Pair)
  case LDP(reg1, reg2, base, offset, mode) =>
    s"ldp ${operandToString(reg1)}, ${operandToString(reg2)}, [${operandToString(base)}${formatOffsetMode(offset, mode)}"
  case ADDS(dst, src, imm) => 
    s"adds ${operandToString(dst)}, ${operandToString(src)}, ${operandToString(imm)}"
  case SUBS(dst, src, imm) => 
    s"subs ${operandToString(dst)}, ${operandToString(src)}, ${operandToString(imm)}"
  case SMULL(dest, src1, src2) =>
    s"smull ${operandToString(dest)}, ${operandToString(src1)}, ${operandToString(src2)}"
  case SDIV(dest, src1, src2) =>
    s"sdiv ${operandToString(dest)}, ${operandToString(src1)}, ${operandToString(src2)}"
  case MSUB(dest, src1, src2, src3) =>
    s"msub ${operandToString(dest)}, ${operandToString(src1)}, ${operandToString(src2)}, ${{operandToString(src3)}}"
  case NEGS(dest, src) => 
    s"negs ${operandToString(dest)}, ${operandToString(src)}"

  case LDR(dest, addr) => 
    s"ldr ${operandToString(dest)}, [sp, ${operandToString(addr)}]"
  case STR(src, addr) => 
    s"str ${operandToString(src)}, [sp, ${operandToString(addr)}]"

  case CMP(src1, src2) =>
    s"cmp ${operandToString(src1)}, ${operandToString(src2)}"
  case CSET(dest, src2) =>
    s"cset ${operandToString(dest)}, ${operandToString(src2)}"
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