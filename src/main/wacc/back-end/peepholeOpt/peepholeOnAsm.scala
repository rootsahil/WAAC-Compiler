package wacc 

def peepholeOptOnAsm(instrs: List[AsmInstr]): List[AsmInstr] = {

    instrs match {
    case MOV(destReg, Imm(value)) :: CMP(src1, cmpReg) :: rest if cmpReg == destReg =>
      CMP(src1, Imm(value)) :: peepholeOptOnAsm(rest)

    case MOV(destReg, Imm(value)) :: CMP(cmpReg, src1) :: rest if cmpReg == destReg =>
      CMP(src1, Imm(value)) :: peepholeOptOnAsm(rest)

    case (store @ ASM_STR(reg1, Imm(ofs1))) :: LDR(reg2, Imm(ofs2)) :: rest
        if ofs1 == ofs2 && extractReg(reg1) == extractReg(reg2) => 
            store :: peepholeOptOnAsm(rest)

    case head :: rest =>
      head :: peepholeOptOnAsm(rest)

    case Nil => Nil
  }
}

def extractReg(reg: Reg): BigInt = reg match {
    case RegX(v) => v
    case RegW(v) => v 
    case _ => throw new RuntimeException("extract Reg called on special Reg")
}
