package wacc
import IOHelper._

object ErrorHelper{
    // labels
    val outOfBoundsLabel = Label("_errOutOfBounds")
    val outOfMemoryLabel = Label("_errOutOfMemory")
    val nullErrorLabel = Label("_errNull")

    // error instructions
    def outOfBoundsInstr(): ((List[AsmInstr], FuncDefs)) = {
         val errorStringLabel = Label(".L._errOutOfBounds_str0")
         val errorMessage = s"fatal error: array index %d out of bounds\\n"
         val wordData = generateWordsHelper(List((errorStringLabel, errorMessage)))
         val instr = List(
            LabelDef(outOfBoundsLabel),
            BL(prints),
            MOV(RegX(0), Imm(0)),
            BL(flushLabel),
            MOV(returnRegW, Imm(ERROR_EXIT_CODE)),
            BL(exitLabel)
         )
         (instr, List((prints, funcPrintc)))
        }
    def outOfMemoryInstr(): ((List[AsmInstr], FuncDefs) )= {
        val errorStringLabel = Label(".L._errOutOfMemory_str0")
        val errorMessage = s"fatal error: out of memory\\n"
        val wordData = generateWordsHelper(List((errorStringLabel, errorMessage)))
        val instr = List(
            LabelDef(outOfMemoryLabel),
            ADR(mallocReturnReg, errorStringLabel),
            BL(prints),
            MOV(returnRegW, Imm(ERROR_EXIT_CODE)),
            BL(exitLabel)
        )
        (wordData ++ instr, List((prints, funcPrints)))
    }
     def mallocInstr(): (List[AsmInstr], FuncDefs) = {
        val mallocReturnReg = RegX(0)
        val defineLabel = List(LabelDef(mallocLabel))
        val instr = List(
            BL(Label("malloc")),
            CBZ(mallocReturnReg, outOfMemoryLabel)
        )
        val finalInstr = defineLabel ++ storeLR ++ instr ++ restoreLRRet
        val (outOfMemory, funcs) = outOfMemoryInstr()
        val funcUsed = List((outOfMemoryLabel, outOfMemory))
        (finalInstr, funcUsed ++ funcs)

    }
    def nullErrInstr():(List[AsmInstr], FuncDefs) = {
        val errorStringLabel = Label(".L._errNull_str0")
        val errorMessage = s"fatal error: null pair dereferenced or freed\\n"
        val wordData = generateWordsHelper(List((errorStringLabel, errorMessage)))
        val instr = List(
            LabelDef(nullErrorLabel),
            ADR(mallocReturnReg, errorStringLabel),
            BL(prints),
            MOV(returnRegW, Imm(ERROR_EXIT_CODE)),
            BL(exitLabel)
        )
        (wordData ++ instr, List((prints, funcPrints)))
    }
}