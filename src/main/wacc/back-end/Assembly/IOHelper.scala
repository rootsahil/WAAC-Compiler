package wacc
import SpecialReg.*

val printsFmtLabel = Label(".L._prints_fmt")
val prints: List[AsmInstr] = List(
  LabelDef(Label("_prints")),
  STP(LR, XZR, SP, Some(Imm(-16)), Some(OfsMode.PreIndex)),
  MOV(RegX(2), RegX(0)),
  LDUR(RegW(1), RegX(0), Some(Imm(-4)), Some(OfsMode.SignedOffset)),
  ADRP(RegX(0), printsFmtLabel),
  BL(Label("printf")),
  MOV(RegX(0), Imm(0)),
  BL(Label("fflush")),
  LDP(LR, XZR, SP, Some(Imm(16)), Some(OfsMode.PostIndex)),
  RET(),
  LabelDef(printsFmtLabel),
  Asciz("%.*s")
)
    