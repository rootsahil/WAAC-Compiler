package wacc

import SpecialReg.* 

val BYTES_PER_ARRAY_ELEMENT = 4
val LOWER_BOUND_FOR_ARRAY_INDEX = 0 
object ArraysHelper {
    val outOfBoundsLabel = Label("_errOutOfBounds")
    val mallocLabel = Label("_malloc")
    val arrayStoreLabel = Label("_arrayStore")
    // convention: the address of the array in memory is stored in RegX(9)
    def mallocAndStoreLength(size: Int): (List[AsmInstr], List[(Label, List[AsmInstr])]) = {
        val totalSizeByte = (size + 1) * BYTES_PER_ARRAY_ELEMENT // one extra byte for storing length
        val mallocReturnedReg = RegX(0)
        val tempReg1 = RegX(9)
        val tempReg2 = RegW(8)
        // TODO: needs defining _malloc
        val instr = List(
            MOV(mallocReturnedReg, Imm(totalSizeByte)),
            BL(mallocLabel),
            MOV(tempReg1, mallocReturnedReg),
            ADD(tempReg1, tempReg1, Imm(BYTES_PER_ARRAY_ELEMENT)),
            MOV(tempReg2, Imm(size)),
            STUR(tempReg2, tempReg1, Imm(-BYTES_PER_ARRAY_ELEMENT))
        )
        val funcList = List((mallocLabel, mallocInstr()))
        (instr, funcList) // needs changing
    }
    // Special calling convention: array ptr passed in X7, index in X17, 
    // value to store in X8
    def arrayStore(): List[AsmInstr] = {
        val arrayReg = RegX(7)
        val indexReg = RegW(17)
        val valueReg = RegW(8)
        val tempReg1 = RegX(1)
        val tempReg2 = RegW(9)
        val tempReg3 = RegX(10)
        List(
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
            STR_MEM_ADDR(valueReg, tempReg3)
        )
    }
    def outOfBoundsInstr(): List[AsmInstr] = List() //TODO

    def mallocInstr(): List[AsmInstr] = List() //TODO

    def getFuncsForArrayStore(): (List[AsmInstr], List[(Label, List[AsmInstr])]) = {
        val branchInstr = List(BL(arrayStoreLabel))
        val funcList = List((arrayStoreLabel, arrayStore()), 
                            (outOfBoundsLabel, outOfBoundsInstr()))
        (branchInstr, funcList)
    }

}

// _malloc:
// 	// push {lr}
// 	stp lr, xzr, [sp, #-16]!
// 	bl malloc
// 	cbz x0, _errOutOfMemory
// 	// pop {lr}
// 	ldp lr, xzr, [sp], #16
// 	ret

// / length of .L._errOutOfMemory_str0
// 	.word 27
// .L._errOutOfMemory_str0:
// 	.asciz "fatal error: out of memory\n"
// .align 4
// _errOutOfMemory:
// 	adr x0, .L._errOutOfMemory_str0
// 	bl _prints
// 	mov w0, #-1
// 	bl exit