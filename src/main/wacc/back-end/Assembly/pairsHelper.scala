package wacc

import ErrorHelper._
import AsmHelper._

enum PairPosition {
    case FIRST_ELEMENT
    case SECOND_ELEMENT
}

object PairsHelper {
    // convention: move the address of the pair to x16
    def allocateNewPair(): ((List[AsmInstr], FuncDefs)) = {
        val byteSize = PAIR_ELEMENT_NUM * BYTES_PER_POINTER
        val instr = List(
            // malloc to allocate space for 2 pointers 
            MOV(mallocInputReg, Imm(byteSize)),
            BL(mallocLabel),
            MOV(pairAddrReg, mallocReturnReg)
        )
        val (mallocInstrs, func) = mallocInstr()
        val usedFunc = List((mallocLabel, mallocInstrs))
        (instr, usedFunc ++ func)
    }
    // convention: assume address of pair is in x16
    def storeIntoPair(value: IRAtom, ppos: PairPosition, table: TempVarTable): List[AsmInstr] ={
        val byteOffset = ppos match {
            case PairPosition.FIRST_ELEMENT => 0
            case PairPosition.SECOND_ELEMENT => BYTES_PER_POINTER
        }
        val tempReg= RegX(8)
        val loadLeft = loadOperand(value, tempReg, table) 
        val storeInstr = List(STORE(tempReg, pairAddrReg, Some(Imm(byteOffset)), Some(OfsMode.SignedOffset)))
        loadLeft ++ storeInstr
    }
    def checkNull(): ((List[AsmInstr], FuncDefs)) = {
        val instr = List(
            CMP(pairAddrReg, Imm(NULL_CODE)),
            BEQ(nullErrorLabel),
        )
        val (nullErr, funcs) = nullErrInstr()
        (instr, funcs ++ List((nullErrorLabel, nullErr)))
    }
    // convention: assume pair addr at x16
    def loadPairElem(ppos: PairPosition, destTemp: IRTemp, table: TempVarTable): List[AsmInstr] = {
        val byteOffset = ppos match {
            case PairPosition.FIRST_ELEMENT => 0
            case PairPosition.SECOND_ELEMENT => BYTES_PER_POINTER
        }
        val tempReg = RegX(9)
        List(
            LDR_GENERAL(tempReg, pairAddrReg, Some(Imm(byteOffset)), Some(OfsMode.SignedOffset)),
            STR(tempReg, Imm(table.getOffsetFromTemp(destTemp)))
            )
    }
}