package wacc

sealed trait AsmInstr

case class STP(
    reg1: Reg,
    reg2: Reg,
    base: Reg,
    offset: Option[Imm] = None,
    mode: Option[OfsMode]
) extends AsmInstr

case class MOV(dest: AsmOperand, src: AsmOperand) extends AsmInstr
case class MOVK(dest: AsmOperand, imm: AsmOperand, lslImm: AsmOperand)
    extends AsmInstr
case class MVN(dest: AsmOperand, src: AsmOperand) extends AsmInstr

// branch
case class BL(label: Label) extends AsmInstr

// add
case class ADDS(dst: AsmOperand, src: AsmOperand, imm: AsmOperand)
    extends AsmInstr
// sub
case class SUBS(dst: AsmOperand, src: AsmOperand, imm: AsmOperand)
    extends AsmInstr
case class SMULL(dest: Reg, src1: Reg, src2: Reg)
    extends AsmInstr // dest = src1 * src2
case class SDIV(dest: Reg, src1: Reg, src2: Reg)
    extends AsmInstr // dest = src1 / src2
case class MSUB(dest: Reg, src1: Reg, src2: Reg, src3: Reg)
    extends AsmInstr // dest = src3 - (src1 * src2)

// Binary Arithmetic Instructions
case class ASM_ADD(dest: Reg, src1: Reg, src2: AsmOperand)
    extends AsmInstr // dest = src1 + src2
case class ASM_SUB(dest: Reg, src1: Reg, src2: AsmOperand)
    extends AsmInstr // dest = src1 - src2
case class LSL(dest: Reg, src: Reg, scale: Imm) extends AsmInstr
case class LSR(dest: Reg, src: Reg, scale: Imm) extends AsmInstr

// Logical Operations
case class ASM_AND(dest: Reg, src1: Reg, src2: Reg)
    extends AsmInstr // dest = src1 & src2
case class ORR(dest: Reg, src1: Reg, src2: Reg)
    extends AsmInstr // dest = src1 | src2
case class EOR(dest: Reg, src1: Reg, src2: Reg)
    extends AsmInstr // dest = src1 ^ src2

case class NEGS(dest: Reg, src: Reg) extends AsmInstr

// Comparison and Branching
case class CMP(src1: AsmOperand, src2: AsmOperand)
    extends AsmInstr // CMP Xn, Xm
case class CMPE(src1: AsmOperand, src2: AsmOperand, extension: AsmOperand)
    extends AsmInstr // CMP Xn, Xm
case class CSET(dest: Reg, src2: CF) extends AsmInstr // CSET Xn, cf
case class B(label: Label) extends AsmInstr // B label (Unconditional Branch)
case class BVS(label: Label)
    extends AsmInstr // B.VS (Branch if overflow bit set)
case class BEQ(label: Label) extends AsmInstr // BEQ label (Branch if Equal)
case class BNE(label: Label) extends AsmInstr // BNE label (Branch if Not Equal)
case class BLT(label: Label) extends AsmInstr // BLT label (Branch if Less Than)
case class BLE(label: Label)
    extends AsmInstr // BLE label (Branch if Less or Equal)
case class BGT(label: Label)
    extends AsmInstr // BGT label (Branch if Greater Than)
case class BGE(label: Label)
    extends AsmInstr // BGE label (Branch if Greater or Equal)

case class CSEL(reg1: Reg, reg2: Reg, reg3: Reg, compare: CF) extends AsmInstr

case class TST(src1: AsmOperand, src2: AsmOperand) extends AsmInstr

// Load and Store
case class LDR(dest: Reg, addr: AsmOperand) extends AsmInstr 
// Load from memory
case class LDR_GENERAL(
    dest: Reg,
    addr: AsmOperand,
    ofs: Option[Imm],
    ofsMods: Option[OfsMode]
) extends AsmInstr 
case class LDR_WITH_SHIFT(dest: Reg, reg1: Reg, reg2: Reg, ofs: Imm)
    extends AsmInstr
case class ASM_STR(src: Reg, ofs: Imm)
    extends AsmInstr // Store to stack (ofs wrt fp)
case class STR_REG_OFFSET(src: Reg, reg: Reg) extends AsmInstr
case class STORE(
    dest: Reg,
    src: Reg,
    ofs: Option[Imm],
    ofsMode: Option[OfsMode]
) extends AsmInstr // Store to memory (addr saved in Reg)
case class STRB(dest: Reg, src: Reg, ofs: Option[Imm], ofsMode: Option[OfsMode])
    extends AsmInstr
case class STRB_STACK(src: Reg, ofs: Imm) extends AsmInstr
case class STRB_REG_STACK(src: Reg, reg: Reg) extends AsmInstr
case class STUR(src: Reg, target: Reg, offset: Imm) extends AsmInstr
case class STR_WITH_SHIFT(dest: Reg, reg1: Reg, reg2: Reg, ofs: Imm)
    extends AsmInstr
case class LDP(
    reg1: Reg,
    reg2: Reg,
    base: Reg,
    offset: Option[Imm] = None,
    mode: Option[OfsMode] = None
) extends AsmInstr // Load Pair
case class LDRB_WITH_SHIFT(dest: Reg, reg1: Reg, reg2: Reg) extends AsmInstr
case class STRB_WITH_SHIFT(dest: Reg, reg1: Reg, reg2: Reg) extends AsmInstr
case class ADDLabelLo(dest: Reg, src: Reg, label: Label) extends AsmInstr
case class LDUR(
    dest: Reg,
    base: Reg,
    offset: Option[Imm] = None,
    mode: Option[OfsMode] = None
) extends AsmInstr

// Address registers
case class ADRP(reg: Reg, label: Label) extends AsmInstr
case class ADR(reg: Reg, label: Label) extends AsmInstr

// Compare and branch on zero
case class CBZ(reg: Reg, label: Label) extends AsmInstr
// Return
case class RET() extends AsmInstr

// Label definition
case class LabelDef(label: Label) extends AsmInstr

// Word
case class DataWord(value: Int) extends AsmInstr
case class Asciz(str: String) extends AsmInstr
case class Align(alignValue: Int) extends AsmInstr
