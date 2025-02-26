package wacc 
import SpecialReg.*

// Numbers
val BYTES_PER_ARRAY_ELEMENT = 4
val BYTES_PER_POINTER = 8
val LOWER_BOUND_FOR_ARRAY_INDEX = 0 
val STACK_POINTER_ALIGNMENT = 16
val ERROR_EXIT_CODE = -1
val PAIR_ELEMENT_NUM = 2
val NULL_CODE = 0

// Labels
val exitLabel = Label("exit")
val flushLabel  = Label("fflush")
val mallocLabel = Label("_malloc")
val freeLabel = Label("free")

// Assembly code
val storeLR = List(STP(LR, XZR, SP, Some(Imm(-16)), Some(OfsMode.PreIndex)))
val restoreLRRet = List(
    LDP(LR, XZR, SP, Some(Imm(STACK_POINTER_ALIGNMENT)), Some(OfsMode.PostIndex)),
    RET())

// Reg
val mallocInputReg = RegW(0)
val mallocReturnReg = RegX(0)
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
