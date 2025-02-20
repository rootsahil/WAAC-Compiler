package wacc
import SpecialReg.*

object IOHelper{

    def genPrintInstr(op: Operand, table: TempVarTable): (List[AsmInstr], Label, List[AsmInstr]) = op match {
        case c@IRChar(_) =>
            val loadAtom = loadOperand(c, RegW(0), table)
            val label = Label("_printc")
            val res = loadAtom ++List(BL(label))
            (res, label, funcPrintc) 

        case s@IRStringLabel(_) =>
            val loadAtom = loadOperand(s, RegX(0), table)
            val label = Label("_prints")
            val res = loadAtom ++ List(BL(label))
            (res, label, funcPrints)

        case i@IRInt(_) =>
            val loadAtom = loadOperand(i, RegW(0), table)
            val label = Label("_printi")
            val res = loadAtom ++ List(BL(label))
            (res, label, funcPrinti)

        case b@IRBool(_) =>
            val loadAtom = loadOperand(b, RegW(0), table)
            val label = Label("_printb")
            val res = loadAtom ++ List(BL(label))
            (res, label, funcPrintb)
        // case t@IRTemp(_) =>
            // need the type for the temp 
        case _ =>
        throw new RuntimeException(s"IRPrint expects an atomic operand, got: $op")
    }

    // _prints
    val printsFmtLabel = Label(".L._prints_fmt")
    val funcPrints: List[AsmInstr] = List(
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
        Asciz("%.*s"))
        
    // _printc
    val funcPrintc: List[AsmInstr] = List()

    // _printb
    val funcPrintb: List[AsmInstr] = List()

    // _printi
    val funcPrinti: List[AsmInstr] = List()

}
    