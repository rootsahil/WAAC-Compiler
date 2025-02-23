package wacc

import SpecialReg.* 
import IOHelper._

object ArraysHelper {
    // Special calling convention: array ptr passed in X7, index in X17, 
    // value to store in X8
    def arrayStore(): ((List[AsmInstr], FuncDefs)) = {
        val arrayReg = RegX(7)
        val indexReg = RegW(17)
        val valueReg = RegW(8)
        val tempReg1 = RegX(1)
        val tempReg2 = RegW(9)
        val tempReg3 = RegX(10)
        val instr = List(
            LabelDef(arrayStoreLabel),
            // push LR
            STP(LR, XZR, SP, Some(Imm(-16)), Some(OfsMode.PreIndex)),
            // out of bounds error if index < 0 
            CMP(indexReg, Imm(LOWER_BOUND_FOR_ARRAY_INDEX)),
            CSEL(tempReg1, indexReg, tempReg1, CF.LT),
            BLT(outOfBoundsLabel),
            // load length of array to tempReg2, if index > length, out of bounds error
            LDUR(tempReg2, arrayReg, Some(Imm(-BYTES_PER_ARRAY_ELEMENT)), Some(OfsMode.PreIndex)),
            CMP(indexReg, tempReg2),
            CSEL(tempReg1, indexReg, tempReg1, CF.GE),
            BGE(outOfBoundsLabel),
            // calculate address for storing
            MOV(tempReg3, arrayReg),
            LSL(tempReg3, tempReg3, Imm(2)),
            ADD(tempReg3, arrayReg, tempReg3),
            // store the value into the calculated addr
            STORE(valueReg, tempReg3, None, None))
        val (outOfBounds, funcs) = outOfBoundsInstr()
        val funcUsed = List((outOfBoundsLabel, outOfBounds))
        (instr ++ restoreLRRet, funcUsed ++ funcs)
    }
    def outOfBoundsInstr(): ((List[AsmInstr], FuncDefs)) = {
         val errorStringLabel = Label(".L._errOutOfBounds_str0")
         val errorMessage = s"fatal error: array index %d out of bounds\n"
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
        val errorMessage = s"fatal error: out of memory\n"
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
    def getFuncsForArrayStore(): (List[AsmInstr], FuncDefs) = {
        val branchInstr = List(BL(arrayStoreLabel))
        val (arrayStoreInstr, funcs) = arrayStore()
        val funcList = List((arrayStoreLabel, arrayStoreInstr))
        (branchInstr, funcList ++ funcs)
    }

    def arrayAllocHelper(
        dest: IRTemp, 
        size: Int,
        totalSize: Int,
        table: TempVarTable
        ): (List[AsmInstr], FuncDefs)= {
            val tempReg1 = RegX(9)
        val tempReg2 = RegW(8)
        val allocateInstr = List(
            MOV(mallocReturnReg, Imm(totalSize)),
            BL(mallocLabel),
            MOV(tempReg1, mallocReturnReg),
            // adjust the pointer
            ADD(tempReg1, tempReg1, Imm(BYTES_PER_ARRAY_ELEMENT)),
            // Store size = 0 at offset -4
            MOV(tempReg2, Imm(size)),
            STUR(tempReg2, tempReg1, Imm(-BYTES_PER_ARRAY_ELEMENT)),
            // store the addr of the array into stack
            STR(tempReg1, Imm(table.getOffsetFromTemp(dest)))
        )
        val (malloc, funcs) =  mallocInstr()
        val funcUsed = List((mallocLabel, malloc))
        (allocateInstr, funcUsed ++ funcs)
        }

}