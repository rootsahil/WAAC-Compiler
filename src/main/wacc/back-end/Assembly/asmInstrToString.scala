package wacc

def asmInstrToString(instr: AsmInstr): String = instr match {
  case MOV(dest, src) =>
    s"mov ${operandToString(dest)}, ${operandToString(src)}"
  case MOVK(dest, imm, lslImm) =>
    s"movk ${operandToString(dest)}, ${operandToString(imm)}, ${operandToString(lslImm)}"
  case MVN(dest, src) =>
    s"mvn ${operandToString(dest)}, ${operandToString(src)}"

  // branch
  case BL(label)  => s"bl ${operandToString(label)}"
  case BEQ(label) => s"b.eq ${operandToString(label)}"
  case BNE(label) => s"b.ne ${operandToString(label)}"
  case BLT(label) => s"b.lt ${operandToString(label)}"
  case BGE(label) => s"b.ge ${operandToString(label)}"
  case B(label)   => s"b ${operandToString(label)}"
  case BVS(label) => s"b.vs ${operandToString(label)}"
  case CBZ(reg, label) =>
    s"cbz ${operandToString(reg)}, ${operandToString(label)}"

  case LabelDef(label) => s"${{ operandToString(label) }}:"
  case RET()           => "ret"
  // STP (Store Pair)
  case STP(reg1, reg2, base, offset, mode) =>
    s"stp ${operandToString(reg1)}, ${operandToString(reg2)}, [${operandToString(base)}${formatOffsetMode(offset, mode)}"

  case ASM_SUB(dst, src1, src2) =>
    s"sub ${operandToString(dst)},  ${operandToString(src1)}, ${operandToString(src2)}"
  case ASM_ADD(dst, src1, src2) =>
    s"add ${operandToString(dst)},  ${operandToString(src1)}, ${operandToString(src2)}"
  case ADDS(dst, src, imm) =>
    s"adds ${operandToString(dst)}, ${operandToString(src)}, ${operandToString(imm)}"
  case SUBS(dst, src, imm) =>
    s"subs ${operandToString(dst)}, ${operandToString(src)}, ${operandToString(imm)}"
  case SMULL(dest, src1, src2) =>
    s"smull ${operandToString(dest)}, ${operandToString(src1)}, ${operandToString(src2)}"
  case SDIV(dest, src1, src2) =>
    s"sdiv ${operandToString(dest)}, ${operandToString(src1)}, ${operandToString(src2)}"
  case MSUB(dest, src1, src2, src3) =>
    s"msub ${operandToString(dest)}, ${operandToString(src1)}, ${operandToString(src2)}, ${{ operandToString(src3) }}"
  case NEGS(dest, src) =>
    s"negs ${operandToString(dest)}, ${operandToString(src)}"
  case ASM_AND(dest, src1, src2) => 
    s"and ${operandToString(dest)}, ${operandToString(src1)}, ${operandToString(src2)}"
  case ORR(dest, src1, src2) => 
    s"orr ${operandToString(dest)}, ${operandToString(src1)}, ${operandToString(src2)}"
  case EOR(dest, src1, src2) => 
    s"eor ${operandToString(dest)}, ${operandToString(src1)}, ${operandToString(src2)}"

  case LSL(dest, src, scale) =>
    s"lsl ${operandToString(dest)}, ${operandToString(src)}, ${operandToString(scale)}"
  case LSR(dest, src, scale) =>
    s"lsr ${operandToString(dest)}, ${operandToString(src)}, ${operandToString(scale)}"

  // loading and storing
  case LDR(dest, addr) =>
    s"ldr ${operandToString(dest)}, [fp, ${operandToString(addr)}]"
  case LDR_GENERAL(dest, addr, offset, mode) =>
    s"ldr ${operandToString(dest)}, [${operandToString(addr)}${formatOffsetMode(offset, mode)}"
  case LDR_WITH_SHIFT(dest, r1, r2, ofs) =>
    s"ldr ${operandToString(dest)}, [${operandToString(r1)}, ${operandToString(r2)}, lsl ${operandToString(ofs)}]"
  case ASM_STR(src, ofs) =>
    s"str ${operandToString(src)}, [fp, ${operandToString(ofs)}]"
  case STR_REG_OFFSET(src, reg) =>
    s"str ${operandToString(src)}, [fp, ${operandToString(reg)}]"
  case STORE(dest, src, ofs, mode) =>
    s"str ${operandToString(dest)}, [${operandToString(src)}${formatOffsetMode(ofs, mode)}"
  case STRB(dest, src, ofs, mode) =>
    s"strb ${operandToString(dest)}, [${operandToString(src)}${formatOffsetMode(ofs, mode)}"
  case STRB_STACK(src, ofs) =>
    s"strb ${operandToString(src)}, [fp, ${operandToString(ofs)}]"
  case STRB_REG_STACK(src, reg) =>
    s"strb ${operandToString(src)}, [fp, ${operandToString(reg)}]"
  case STR_WITH_SHIFT(dest, r1, r2, ofs) =>
    s"str ${operandToString(dest)}, [${operandToString(r1)}, ${operandToString(r2)}, lsl ${operandToString(ofs)}]"
  case STRB_WITH_SHIFT(dest, r1, r2) =>
    s"strb ${operandToString(dest)}, [${operandToString(r1)}, ${operandToString(r2)}]"
  case LDRB_WITH_SHIFT(dest, r1, r2) =>
    s"ldrb ${operandToString(dest)}, [${operandToString(r1)}, ${operandToString(r2)}]"
  case STUR(src, target, ofs) =>
    s"stur ${operandToString(src)}, [${operandToString(target)}, ${operandToString(ofs)}]"

  case CMP(src1, src2) =>
    s"cmp ${operandToString(src1)}, ${operandToString(src2)}"
  case CMPE(src1, src2, extension) =>
    s"cmp ${operandToString(src1)}, ${operandToString(src2)}, ${operandToString(extension)}"
  case CSET(dest, src2) =>
    s"cset ${operandToString(dest)}, ${operandToString(src2)}"

  case CSEL(r1, r2, r3, cf) =>
    s"csel ${operandToString(r1)}, ${operandToString(r2)}, ${operandToString(r3)}, ${operandToString(cf)}"

  case TST(src1, src2) =>
    s"tst ${operandToString(src1)}, ${operandToString(src2)}"

  case LDP(reg1, reg2, base, offset, mode) =>
    s"ldp ${operandToString(reg1)}, ${operandToString(reg2)}, [${operandToString(base)}${formatOffsetMode(offset, mode)}"

  case LDUR(dest, base, ofs, mode) =>
    s"ldur ${operandToString(dest)}, [${operandToString(base)}${formatOffsetMode(ofs, mode)}"

  case ADDLabelLo(dest, src, label) =>
    s"add ${operandToString(dest)}, ${operandToString(src)}, :lo12:${operandToString(label)}"

  // Address Registers
  case ADRP(reg, label) =>
    s"adrp ${operandToString(regWToRegX(reg))}, ${operandToString(label)}"
  case ADR(reg, label) =>
    s"adr ${operandToString(reg)}, ${operandToString(label)}"

  // words 
  case DataWord(v) =>
    s".word $v"
  case Asciz(str) =>
    s""".asciz "$str""""
  case Align(n) =>
    s".align $n"

  case _ => ""
}

def formatOffsetMode(offset: Option[Imm], mode: Option[OfsMode]): String = {
  val offsetStr = offset
    .map(o => s", ${operandToString(o)}")
    .getOrElse("") // Print actual imm if present
  mode match {
    case Some(OfsMode.PreIndex) => s"$offsetStr]!"
    case Some(OfsMode.PostIndex) =>
      if (offset.isDefined) s"], ${operandToString(offset.get)}" else "]"
    case Some(OfsMode.SignedOffset) => s"$offsetStr]"
    case None                       => s"]"
    case _                          => ""
  }
}
