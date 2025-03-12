package wacc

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

def changeLoadTarget(valueInstrs: List[AsmInstr], targetReg: RegX): List[AsmInstr] = {
  valueInstrs match {
    // For immediate integers
    case MOV(_, Imm(value)) :: ASM_STR(_, Imm(_)) :: Nil =>
      List(MOV(targetReg, Imm(value)))

    // For string literals (ADRP + ADD pattern)
    case ADRP(_, label1) :: ASM_ADD(_, _, label2) :: ASM_STR(_, Imm(_)) :: Nil =>
      List(
        ADRP(targetReg, label1),
        ASM_ADD(targetReg, targetReg, label2)
      )

    // No matching pattern
    case _ =>
      throw new IllegalArgumentException("Unsupported operand pattern for STP optimization")
  }
}