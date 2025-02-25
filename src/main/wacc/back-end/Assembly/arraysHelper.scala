package wacc

import SpecialReg.* 
import IOHelper._
import LoadOrStore.*


object ArraysHelper {
    
    val arrayStore4Label = Label("_arrayStore4")
    val arrayLoad4Label = Label("_arrayLoad4")
    val arrayStore8Label = Label("_arrayStore8")
    val arrayLoad8Label = Label("_arrayLoad8")
    val arrayStore1Label = Label("_arrayStore1")
    val arrayLoad1Label = Label("_arrayLoad1")

    // Special calling convention: array ptr passed in X7, index in X17, 
    // value to store in X8, address at an index in X18
    def arrayAccessIndex(byteSize: Int): (List[AsmInstr]) = {
        val arrayReg = RegX(7)
        val indexReg = RegW(17)
        val valueReg = RegW(8)
        val indexAddrReg = RegX(18)
        val outOfBoundsOutputReg = RegX(1)
        val tempReg = RegW(9)
        List(
            STP(LR, XZR, SP, Some(Imm(-16)), Some(OfsMode.PreIndex)),
            // out of bounds error if index < 0 
            CMP(indexReg, Imm(LOWER_BOUND_FOR_ARRAY_INDEX)),
            CSEL(outOfBoundsOutputReg,  RegX(17), outOfBoundsOutputReg, CF.LT),
            BLT(outOfBoundsLabel),
            // load length of array to tempReg2, if index > length, out of bounds error
            LDUR(tempReg, arrayReg, Some(Imm(-BYTES_PER_ARRAY_ELEMENT)), Some(OfsMode.SignedOffset)),
            CMP(indexReg, tempReg),
            CSEL(outOfBoundsOutputReg, RegX(17), outOfBoundsOutputReg, CF.GE),
            BGE(outOfBoundsLabel))
        }
    
    // load: pass in false for first argument, 
    // store: pass in true 
    // byteSize: either 4 or 8 
    def arrayLoadOrStore(loadOrStore: LoadOrStore, byteSize: Int): (List[AsmInstr], FuncDefs) = {
        val arrayReg = RegX(7)
        val valueReg = RegW(8)
        val indexAddrReg = RegX(18)
        val labelDef = loadOrStore match {
            case STORE_MODE =>
                byteSize match {
                case 1 => arrayStore1Label
                case 4 => arrayStore4Label
                case 8 => arrayStore8Label
                } 
            case LOAD_MODE => 
                byteSize match {
                case 1 => arrayLoad1Label
                case 4 => arrayLoad4Label
                case 8 => arrayLoad8Label
                }   
            }
        val shiftAmount: Int = byteSize match {
            case BYTES_PER_ARRAY_ELEMENT => 2
            case BYTES_PER_POINTER => 3
            case _ => 0
        }
        val instr = byteSize match {
            case 1 => loadOrStore match {
                case STORE_MODE => List(STRB_WITH_SHIFT(RegW(8), arrayReg, RegX(17)))
                case LOAD_MODE => List(LDRB_WITH_SHIFT(RegW(7), arrayReg, RegX(17)))
            }
            case _ =>  loadOrStore match {
                case STORE_MODE =>  List(STR_WITH_SHIFT(RegW(8), arrayReg, RegX(17), Imm(shiftAmount)))
                case LOAD_MODE => List(LDR_WITH_SHIFT(RegW(7), arrayReg, RegX(17), Imm(shiftAmount)))
            }
        }
        val label = List(
            LabelDef(labelDef)) 
        
        val accessInstr = arrayAccessIndex(byteSize)
            
        val (outOfBounds, funcs) = outOfBoundsInstr()
        val funcUsed = List((outOfBoundsLabel, outOfBounds))

    (label ++ accessInstr ++ instr ++ restoreLRRet, funcUsed ++ funcs)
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
    // def getFuncsForArrayStore(): (List[AsmInstr], FuncDefs) = {
    //     val branchInstr = List(BL(arrayStoreLabel))
    //     val (arrayStoreInstr, funcs) = arrayStore()
    //     val funcList = List((arrayStoreLabel, arrayStoreInstr))
    //     (branchInstr, funcList ++ funcs)
    // }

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