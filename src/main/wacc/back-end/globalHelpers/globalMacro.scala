package wacc 
import SpecialReg.*

// Numbers
val BYTES_PER_ARRAY_ELEMENT = 4
val BYTES_PER_POINTER = 8
val LOWER_BOUND_FOR_ARRAY_INDEX = 0 
val STACK_POINTER_ALIGNMENT = 16
val ERROR_EXIT_CODE = -1
val CHR_COMPARE = 0xffffff80
val LARGE_IMM_BOUND = 65536
val LSL_SHIFT = 16
val PAIR_ELEMENT_NUM = 2
val NULL_CODE = 0

// Labels
val exitLabel = Label("exit")
val flushLabel  = Label("fflush")
val errOverflowLabel = Label("_errOverflow") 
val errOverflowStrLabel = Label(".L._errOverflow_str0")
val errBadChrLabel = Label("_errBadChar") 
val errBadChrStrLabel = Label(".L._errBadChar_str0")
val printfLabel = Label("printf")
val errDivZeroLabel = Label("_errDevZero")
val errDivZeroStrLabel = Label(".L._errDivZero_str0")
val mallocLabel = Label("_malloc")
val freeLabel = Label("free")

// Error messages
val errOverflowMsg = "fatal error: integer overflow or underflow occurred\\n"
val errBadCharMsg = "fatal error: int %d is not ascii character 0-127 \\n"
val errDivZeroMsg = "fatal error: division or modulo by zero\n"

// Assembly code
val storeLR = List(STP(LR, XZR, SP, Some(Imm(-16)), Some(OfsMode.PreIndex)))
val restoreLRRet = List(
    LDP(LR, XZR, SP, Some(Imm(STACK_POINTER_ALIGNMENT)), Some(OfsMode.PostIndex)),
    RET())

// Reg
val mallocInputReg = RegW(0)
val mallocReturnReg = RegX(0)
val errorReturnReg = RegX(0)
val returnRegX = RegX(0)
val returnRegW = RegW(0)
val arrayIndexReg = RegW(17)
val arrayValReg = RegX(8)
val arrayReg = RegX(7)
val pairAddrReg = RegX(16)

enum LoadOrStore{
    case LOAD_MODE
    case STORE_MODE
}
