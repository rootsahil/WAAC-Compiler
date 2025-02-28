package wacc
import SpecialReg.*
import AsmHelper._

object IOHelper{

    def genPrintInstr(op: Operand, table: TempVarTable, paramTable: Option[IRParamTable]
    ): (List[AsmInstr], Label, List[AsmInstr]) = op match {
        case c@IRChar(_) =>
            val loadAtom = loadOperand(c, printArgRegW, table, paramTable)
            val res = loadAtom ++ List(BL(printc))
            (res, printc, funcPrintc) 

        case s@IRStringLabel(_) =>
            val loadAtom = loadOperand(s, printArgRegX, table, paramTable)
            val res = loadAtom ++ List(BL(prints))
            (res, prints, funcPrints)

        case i@IRInt(_) =>
            val loadAtom = loadOperand(i, printArgRegW, table, paramTable)
            val res = loadAtom ++ List(BL(printi))
            (res, printi, funcPrinti)

        case b@IRBool(_) =>
            val loadAtom = loadOperand(b, printArgRegW, table, paramTable)
            val res = loadAtom ++ List(BL(printb))
            (res, printb, funcPrintb)
        case IRNull => 
            val outputZero = List(
                MOV(returnRegX, Imm(0)),
                BL(printp))
            (outputZero, printp, funcPrintp)

        case t@IRTemp(_) =>
            val typ = table.lookupType(t)
            matchKnownTypeToPrint(typ, t, table, paramTable)
        case param@IRParam(_) =>
            paramTable match {
                case Some(pTable) => 
                    val typ = pTable.lookupType(param)
                    return matchKnownTypeToPrint(typ, param, table, paramTable)
                case None => throw new RuntimeException("Invalid IRParam")
            }
            
        case _ =>
        throw new RuntimeException(s"IRPrint expects an atomic operand, got: $op")
    }
    def matchKnownTypeToPrint(
        typ: Option[SemType], 
        atom: IRAtom, 
        table: TempVarTable, 
        paramTable: Option[IRParamTable]
        ):(List[AsmInstr], Label, List[AsmInstr]) = {
        typ match {
            case Some(KnownType.Int) =>
                val loadAtom = loadOperand(atom, printArgRegW, table, paramTable)
                val res = loadAtom ++ List(BL(printi))
                (res, printi, funcPrinti)
            case Some(KnownType.Bool) =>
                val loadAtom = loadOperand(atom, printArgRegW, table, paramTable)
                val res = loadAtom ++ List(BL(printb))
                (res, printb, funcPrintb)
            case Some(KnownType.Char) =>
                val loadAtom = loadOperand(atom, printArgRegW, table, paramTable)
                val res = loadAtom ++ List(BL(printc))
                (res, printc, funcPrintc)
            case Some(KnownType.String) =>
                val res = loadOperand(atom, printArgRegX, table, paramTable) ++ List(BL(prints))
                (res, prints, funcPrints)
            case Some(KnownType.Array(KnownType.Char,1)) => 
                val res = loadOperand(atom, printArgRegX, table, paramTable) ++ List(BL(prints))
                (res, prints, funcPrints)
            case Some(KnownType.Array(_,_)) => 
                val res = loadOperand(atom, printArgRegX, table, paramTable) ++ List(BL(printp))
                (res, printp, funcPrintp)
            case Some(KnownType.Pair(_, _)) =>
                val res = loadOperand(atom, printArgRegX, table, paramTable) ++ List(BL(printp))
                (res, printp, funcPrintp)
            case t => 
                    throw new RuntimeException(s"IRPrint expects KnownType, got: $t")
            }
    }

    // this can be refactored out i think
    val pushlrForPrint: List[AsmInstr] = List(STP(LR, XZR, SP, Some(Imm(-16)), Some(OfsMode.PreIndex)))

    def endForPrint(lab: Label): List[AsmInstr] = List(
        BL(lab),
        MOV(printArgRegX, Imm(0)),
        BL(flushLabel),
        LDP(LR, XZR, SP, Some(Imm(16)), Some(OfsMode.PostIndex)),
        RET()
    )
    //printp
    val printp = Label("_printp")
    val printpFmtLabel = Label(".L._printp_fmt")
    val funcPrintp: List[AsmInstr] = 
        (generateWordsHelper(List((printpFmtLabel, "%p"))) ++
        List(
            LabelDef(printp),
            STP(LR, XZR, SP, Some(Imm(-16)), Some(OfsMode.PreIndex)),
            MOV(printReadTempRegX, printArgRegX),
            ADR(printArgRegX, printpFmtLabel))
        ++ endForPrint(Label("printf")))

    // _prints
    val prints = Label("_prints")
    val printsFmtLabel = Label(".L._prints_fmt")
    val funcPrints: List[AsmInstr] = 
        (generateWordsHelper(List((printsFmtLabel, "%.*s"))) ++
        List(
            LabelDef(prints),
            STP(LR, XZR, SP, Some(Imm(-16)), Some(OfsMode.PreIndex)),
            MOV(RegX(2), printArgRegX),
            LDUR(printReadTempRegW, printArgRegX, Some(Imm(-4)), Some(OfsMode.SignedOffset)),
            ADR(printArgRegX, printsFmtLabel))
        ++ endForPrint(Label("printf")))
    
    // _printc
    val printc = Label("_printc")
    val printcFmtLabel = Label(".L._printc_fmt")
    val funcPrintc: List[AsmInstr] =
        (generateWordsHelper(List((printcFmtLabel, "%c"))) ++
        List(
            LabelDef(printc),
            STP(LR, XZR, SP, Some(Imm(-16)), Some(OfsMode.PreIndex)),
            MOV(printReadTempRegX, printArgRegX),
            ADR(printArgRegX, printcFmtLabel))
        ++ endForPrint(Label("printf")))

    // _printb
    val printb = Label("_printb")
    val printbFmtLabel = Label(".L._printb_fmt")
    val b0Label = Label("_printb0")
    val b1Label = Label("_printb1")
    val falseLabel = Label("_printb_str0")
    val trueLabel = Label("_printb_str1")
    val funcPrintb: List[AsmInstr] = 
        (generateWordsHelper(List(
            (printbFmtLabel, "%.*s"),
            (falseLabel, "false"),
            (trueLabel, "true")
        )) ++
        List(
            LabelDef(printb),
            STP(LR, XZR, SP, Some(Imm(-16)), Some(OfsMode.PreIndex)),
            CMP(printArgRegW, Imm(0)),
            BNE(b0Label),

            // Load "false" into x2
            ADR(RegX(2), falseLabel),
            B(b1Label),

            // Label for "true"
            LabelDef(b0Label),
            ADR(RegX(2), trueLabel),

            // Label .L_printb1
            LabelDef(b1Label),
            LDUR(printReadTempRegW, RegX(2), Some(Imm(-4)), Some(OfsMode.SignedOffset)), // Load string length

            // Load format string "%.*s" into x0
            ADR(printArgRegX, printbFmtLabel),
        ) ++
        endForPrint(Label("printf")))

    // _printi
    val printi = Label("_printi")
    val printiFmtLabel = Label(".L._printi_fmt")
    val funcPrinti: List[AsmInstr] = 
        (generateWordsHelper(List((printiFmtLabel, "%d"))) ++
        List(LabelDef(printi)) ++
        pushlrForPrint ++
        List(
            MOV(printReadTempRegX, printArgRegX),
            ADR(printArgRegX, printiFmtLabel)
        ) ++ 
        endForPrint(Label("printf")))

    def generateWordsHelper(words: List[(Label, String)]): List[AsmInstr] =
        words.flatMap { case (label, str) =>
            List(
                DataWord(str.length),   // .word <length>
                LabelDef(label),        // .L.<label>:
                Asciz(str)              // .asciz "<string>"
            )
        } ++ List(Align(4))

    val println = Label("_println")
    val printlnFmtLabel = Label(".L._println_fmt")
    val putsLabel = Label("puts")
    def genPrintlnConst(): (Label, List[AsmInstr]) = {
        val printlnFunc = generateWordsHelper(List((printlnFmtLabel, ""))) ++
        List(LabelDef(println)) ++
        pushlrForPrint ++
        List(
            ADR(printArgRegX, printlnFmtLabel)
        ) ++
        endForPrint(putsLabel)
        (println, printlnFunc)
    }

    def genReadInstr(op: Operand, table: TempVarTable, paramTable: Option[IRParamTable]
    ): (List[AsmInstr], Label, List[AsmInstr]) = op match {
        case t@IRTemp(_) =>
            val loadAtom = loadOperand(t, readArgRegW, table, paramTable)
            val typ = table.lookupType(t)
            typ match {
                case Some(KnownType.Int) =>
                    val res = loadAtom ++ List(BL(readi))
                    (res, readi, funcReadi)
                case Some(KnownType.Char) =>
                    val res = loadAtom ++ List(BL(readc))
                    (res, readc, funcReadc)
                case t => 
                    throw new RuntimeException(s"IRRead expects an int, char got: $t")
            }
        case _ =>
        throw new RuntimeException(s"IRRead expects an atomic operand, got: $op")
    }

    val pushlrForRead: List[AsmInstr] = List(STP(readArgRegX, LR, SP, Some(Imm(-16)), Some(OfsMode.PreIndex)))

    val endForRead: List[AsmInstr] = List(
        BL(Label("scanf")),
        LDP(readArgRegX, LR, SP, Some(Imm(16)), Some(OfsMode.PostIndex)),
        RET()
    )

    // _readi
    val readi = Label("_readi")
    val readiFmtLabel = Label(".L._readi_fmt")
    val funcReadi: List[AsmInstr] = 
        (generateWordsHelper(List((readiFmtLabel, "%d"))) ++
        List(LabelDef(readi)) ++
        pushlrForRead ++
        List(
            MOV(printReadTempRegX, SP),
            ADR(readArgRegX, readiFmtLabel)
        ) ++ 
        endForRead)

    // _readc
    val readc = Label("_readc")
    val readcFmtLabel = Label(".L._readc_fmt")
    val funcReadc: List[AsmInstr] = 
        (generateWordsHelper(List((readcFmtLabel, " %c"))) ++
        List(LabelDef(readc)) ++
        pushlrForRead ++
        List(
            MOV(printReadTempRegX, SP),
            ADR(readArgRegX, readcFmtLabel)
        ) ++ 
        endForRead)

}
    