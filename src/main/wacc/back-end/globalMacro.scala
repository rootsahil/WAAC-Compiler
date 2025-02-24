package wacc 
import SpecialReg.*

// Numbers
val BYTES_PER_ARRAY_ELEMENT = 4
val BYTES_PER_POINTER = 8
val LOWER_BOUND_FOR_ARRAY_INDEX = 0 
val STACK_POINTER_ALIGNMENT = 16
val ERROR_EXIT_CODE = -1

// Labels
val outOfBoundsLabel = Label("_errOutOfBounds")
val outOfMemoryLabel = Label("_errOutOfMemory")
val mallocLabel = Label("_malloc")
val exitLabel = Label("exit")
val flushLabel  = Label("fflush")

// Assembly code
val storeLR = List(STP(LR, XZR, SP, Some(Imm(-16)), Some(OfsMode.PreIndex)))
val restoreLRRet = List(
    LDP(LR, XZR, SP, Some(Imm(STACK_POINTER_ALIGNMENT)), Some(OfsMode.PostIndex)),
    RET())

// Reg
val mallocReturnReg = RegX(0)
val returnRegW = RegW(0)
val arrayIndexReg = RegW(17)
val arrayValReg = RegX(8)
val arrayReg = RegX(7)

enum LoadOrStore{
    case LOAD_MODE
    case STORE_MODE
}
