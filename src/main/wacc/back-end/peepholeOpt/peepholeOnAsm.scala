package wacc 

def peepholeOptOnAsm(instrs: List[AsmInstr]): List[AsmInstr] = {

    instrs match {
    // multiplication of power of 2 -- replace with shift left
    case MOV(reg1, Imm(v1)) :: MOV(reg2, Imm(v2)) :: SMULL(destReg, arg1, arg2) :: rest 
      if reg1 == arg1 && reg2 == arg2 =>
      peepholeOptOnAsm(MOV(destReg, Imm(v1*v2)) :: rest)
    
    case MOV(reg2, Imm(v2)) :: SMULL(destReg, arg1, arg2) :: rest 
      if reg2 == arg2 && isPowerOfTwo(v2) =>
      peepholeOptOnAsm(LSL(destReg, toRegX(arg1), Imm(log2(v2))) :: rest)
    
    case MOV(reg1, Imm(v1)) :: loadSecond :: SMULL(destReg, arg1, arg2) :: rest 
      if isPowerOfTwo(v1) && reg1 == arg1=>
      peepholeOptOnAsm(loadSecond :: LSL(destReg, toRegX(arg2), Imm(log2(v1))) :: rest)

    // division of power of 2 -- replace with shift right
    case MOV(reg1, Imm(v1)) :: (loadSecond @ MOV(reg2, Imm(v2))) :: compare :: branch :: SDIV(destReg, arg1, arg2) :: rest 
      if reg1 == arg1 && reg2 == arg2 =>
      peepholeOptOnAsm(loadSecond :: compare :: branch :: MOV(destReg, Imm(v1/v2)) :: rest)

    case (loadSecond @ MOV(reg2, Imm(v2))) :: compare :: branch :: SDIV(destReg, arg1, arg2) :: rest 
      if reg2 == arg2 && isPowerOfTwo(v2) =>
      peepholeOptOnAsm(loadSecond :: compare :: branch :: LSR(destReg, arg1, Imm(log2(v2))) :: rest)

    // direct compare with immediate values -- reduce redundant load of immediate values to registers
    case MOV(destReg, Imm(value)) :: CMP(src1, cmpReg) :: rest if cmpReg == destReg =>
      CMP(src1, Imm(value)) :: peepholeOptOnAsm(rest)

    case MOV(destReg, Imm(value)) :: CMP(cmpReg, src1) :: rest if cmpReg == destReg =>
      CMP(src1, Imm(value)) :: peepholeOptOnAsm(rest)

    // remove redundant load following store 
    case (store @ ASM_STR(reg1, Imm(ofs1))) :: LDR(reg2, Imm(ofs2)) :: rest
        if ofs1 == ofs2 && extractReg(reg1) == extractReg(reg2) => 
            store :: peepholeOptOnAsm(rest)



    case head :: rest =>
      head :: peepholeOptOnAsm(rest)

    case Nil => Nil
  }
}

// helper functions

def extractReg(reg: Reg): BigInt = reg match {
    case RegX(v) => v
    case RegW(v) => v 
    case _ => throw new RuntimeException("extract Reg called on special Reg")
}

def isPowerOfTwo(n: BigInt): Boolean = n > 0 && (n & (n - 1)) == 0
def log2(n: BigInt): Int = (Math.log(n.toDouble) / Math.log(2)).toInt

private def toRegX(reg: Reg): RegX = reg match {
    case r: RegX => r
    case RegW(v) => RegX(v)
    case _ => throw new RuntimeException("toRegX called on special Reg")
}

