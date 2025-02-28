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
val errDivZeroMsg = "fatal error: division or modulo by zero\\n"
val DOUBLE_QUOTE_STRING: String = "\""
val SLASH_DOUBLE_QUOTE_STRING: String = "\\\""

// Assembly code
val storeLR = List(STP(LR, XZR, SP, Some(Imm(-16)), Some(OfsMode.PreIndex)))
val restoreLRRet = List(
    LDP(LR, XZR, SP, Some(Imm(STACK_POINTER_ALIGNMENT)), Some(OfsMode.PostIndex)),
    RET())
    // Save FP and LR, adjust SP, then Set up new FP
val pushFPandLR: List[AsmInstr] = List(
    STP(FP, LR, SP, Some(Imm(-16)), Some(OfsMode.PreIndex)),  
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
val arrayIndexReg = RegW(17)
val arrayValReg = RegX(8)
val arrayReg = RegX(7)
val outOfBoundsOutputReg = RegX(1)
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
// temp
val tempRegExprW = RegW(9)
val tempRegExprX = RegX(9)
val tempRegPtr = RegX(9)

enum LoadOrStore{
    case LOAD_MODE
    case STORE_MODE
}

// offset 
def storeHelper(src: Reg, ofs: Int) = {
  if ofs < -256 then
    List(MOV(RegX(17), Imm(ofs)), STR_REG_OFFSET(src, RegX(17)))
  else
    List(ASM_STR(src, Imm(ofs))) 
}
def strbHelper(src: Reg, ofs: Int) = {
  if ofs < -256 then
    List(MOV(RegX(17), Imm(ofs)), STRB_REG_STACK(src, RegX(17)))
  else
    List(STRB_STACK(src, Imm(ofs))) 
}
def loadHelper(src: Reg, ofs: Int) = {
  if ofs < -256 then
    List(MOV(RegX(17), StackAddr(ofs)), LDR(src, RegX(17)))
  else
    List(LDR(src, StackAddr(ofs))) 
}

val prologueToFile = ".align 4\n.text\n.global main\nmain:\n"