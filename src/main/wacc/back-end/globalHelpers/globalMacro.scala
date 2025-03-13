package wacc 
import SpecialReg.*

// Numbers
val BYTES_PER_ARRAY_ELEMENT = 4
val BYTES_PER_POINTER = 8
val BYTE_PER_CHAR = 1
val LOWER_BOUND_FOR_ARRAY_INDEX = 0 
val STACK_POINTER_ALIGNMENT = 16
val ERROR_EXIT_CODE = -1
val CHR_COMPARE = 0xffffff80
val LARGE_IMM_BOUND = 65536
val LSL_SHIFT = 16
val PAIR_ELEMENT_NUM = 2
val NULL_CODE = 0
val EVEN_BYTES = 0
val SHIFT_ZERO = 0
val SHIFT_TWO = 2
val SHIFT_THREE = 3
val MIN_REG = 0
val MAX_REG = 30
val NULL_IMM = Imm(0)
val ZERO_IMMEDIATE = Imm(0)
val TRUE_IMM = Imm(1)
val LOAD_ONE = 1
val STORE_ONE = 1
val STACK_SIXTEEN_IMMEDIATE = Imm(-16)
val ZERO_OFFSET = 0
val EIGHT_BYTES_OFFSET = -8
val ZERO_DIM = 0
val ONE_DIM = 1
val COUNT_INIT = 0
val SIXTEEN_BYTES = 16
val OFFSET_SIXTEEN = -16 
val ONE_BYTE = 1
val FOUR_BYTES = 4
val EIGHT_BYTES = 8
val INIT_FUNC_OFFSET = -24
val MIN_INT = -2147483648
val MAX_INT = 2147483647

// Use -1 for dummy entry and -2 for dummy exit.
val DUMMY_ENTRY = -1
val DUMMY_EXIT = -2

// Labels
val exitLabel = Label("exit")
val flushLabel  = Label("fflush")
val errOverflowLabel = Label("_errOverflow") 
val errOverflowStrLabel = Label(".L._errOverflow_str0")
val errBadChrLabel = Label("_errBadChar") 
val errBadChrStrLabel = Label(".L._errBadChar_str0")
val printfLabel = Label("printf")
val errDivZeroLabel = Label("_errDivZero")
val errDivZeroStrLabel = Label(".L._errDivZero_str0")
val mallocLabel = Label("_malloc")
val freeLabel = Label("free")

// Error messages
val errOverflowMsg = "fatal error: integer overflow or underflow occurred\\n"
val errBadCharMsg = "fatal error: int %d is not ascii character 0-127 \\n"
val errDivZeroMsg = "fatal error: division or modulo by zero\\n"
val DOUBLE_QUOTE_STRING: String = "\""
val SLASH_DOUBLE_QUOTE_STRING: String = "\\\""
val NEW_LINE = "\n"

// Assembly code
val storeLR = List(STP(LR, XZR, SP, Some(STACK_SIXTEEN_IMMEDIATE), Some(OfsMode.PreIndex)))
val restoreLRRet = List(
    LDP(LR, XZR, SP, Some(Imm(STACK_POINTER_ALIGNMENT)), Some(OfsMode.PostIndex)),
    RET())
    // Save FP and LR, adjust SP, then Set up new FP
val pushFPandLR: List[AsmInstr] = List(
    STP(FP, LR, SP, Some(STACK_SIXTEEN_IMMEDIATE), Some(OfsMode.PreIndex)),  
    MOV(FP, SP)                                      
  )

val returnSuccess: List[AsmInstr] = List(MOV(RegX(0), Imm(0)))

  // Restore FP and LR, adjust SP, Return 
val restoreFPandLR: List[AsmInstr] = List(  
    LDP(SpecialReg.FP, SpecialReg.LR, SpecialReg.SP, Some(Imm(16)), Some(OfsMode.PostIndex)),  
    RET()                     
  )

// Reg
def regWToRegX(reg: Reg) = reg match {
  case RegW(r) => RegX(r)
  case r => r
}

// return 
val errorReturnReg = RegX(0)
val returnRegX = RegX(0)
val returnRegW = RegW(0)
// malloc
val mallocInputReg = RegW(0)
val mallocReturnReg = RegX(0)
// array
val arrayValReg = RegX(8)
val arrayValRegW = RegW(8)
val arrayReg = RegX(7)
val arrayRegW = RegW(7)
val outOfBoundsOutputReg = RegX(1)
val arrayIndexReg = RegW(17)
val arrayIndexRegW = RegW(17)
val arrayIndexRegX = RegX(17)
val freeArrayTempReg = RegX(20)
// pair
val pairAddrReg = RegX(19)
// function
val paramAddrReg = RegX(1)
// print/read
val printArgRegX = RegX(0)
val printArgRegW = RegW(0)
val readArgRegX = RegX(0)
val readArgRegW = RegW(0)
val printArgTempRegX = RegX(1)
val printArgTempRegW = RegW(1)
val printReadTempRegX = RegX(1)
val printReadTempRegW = RegW(1)
val IOTempTwo = RegX(2)
// temp
val tempRegExprW = RegW(9)
val tempRegX9 = RegX(9)
val tempRegX10 = RegX(10)
val tempRegExprX = RegX(9)
val tempRegPtr = RegX(9)
val rightOpTempRegX = RegX(10)
val rightOpTempRegW = RegW(10)
val tempDestRegW = RegW(11)
val tempDestRegX = RegX(11)
val calleeReg = RegX(19)

enum LoadOrStore{
    case LOAD_MODE
    case STORE_MODE
}

// offset 
def storeHelper(src: Reg, ofs: Int) = {
  if ofs < -256 then
    List(MOV(arrayIndexRegX, Imm(ofs)), STR_REG_OFFSET(src, arrayIndexRegX))
  else
    List(ASM_STR(src, Imm(ofs))) 
}
def strbHelper(src: Reg, ofs: Int) = {
  if ofs < -256 then
    List(MOV(arrayIndexRegX, Imm(ofs)), STRB_REG_STACK(src, arrayIndexRegX))
  else
    List(STRB_STACK(src, Imm(ofs))) 
}
def loadHelper(src: Reg, ofs: Int) = {
  if ofs < -256 then
    List(MOV(arrayIndexRegX, Imm(ofs)), LDR(src, arrayIndexRegX))
  else
    List(LDR(src, Imm(ofs))) 
}

val prologueToFile = ".align 4\n.text\n.global main\nmain:\n"