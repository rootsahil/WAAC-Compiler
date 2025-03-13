package wacc
import PeepholeHelper._

object PeepholeOptOnAsm {
  def peepholeOptOnAsm(instrs: List[AsmInstr]): List[AsmInstr] = {

    instrs match {
      // CHECK 1: multiplication of power of 2 -- replace with shift left
      case MOV(reg1, Imm(v1)) :: MOV(reg2, Imm(v2)) :: SMULL(
            destReg,
            arg1,
            arg2
          ) :: rest if reg1 == arg1 && reg2 == arg2 =>
        peepholeOptOnAsm(MOV(destReg, Imm(v1 * v2)) :: rest)

      case MOV(reg2, Imm(v2)) :: SMULL(destReg, arg1, arg2) :: rest
          if reg2 == arg2 && isPowerOfTwo(v2) =>
        peepholeOptOnAsm(LSL(destReg, toRegX(arg1), Imm(log2(v2))) :: rest)

      case MOV(reg1, Imm(v1)) :: loadSecond :: SMULL(
            destReg,
            arg1,
            arg2
          ) :: rest if isPowerOfTwo(v1) && reg1 == arg1 =>
        peepholeOptOnAsm(
          loadSecond :: LSL(destReg, toRegX(arg2), Imm(log2(v1))) :: rest
        )

      // CHECK 2: division of power of 2 -- replace with shift right
      case MOV(reg1, Imm(v1)) :: MOV(reg2, Imm(0)) :: compare :: branch :: SDIV(
            destReg,
            arg1,
            arg2
          ) :: rest =>
        MOV(reg1, Imm(v1)) :: MOV(reg2, Imm(0)) :: compare :: branch :: SDIV(
          destReg,
          arg1,
          arg2
        ) :: peepholeOptOnAsm(rest)

      case MOV(reg1, Imm(v1)) :: (loadSecond @ MOV(
            reg2,
            Imm(v2)
          )) :: compare :: branch :: SDIV(destReg, arg1, arg2) :: rest
          if reg1 == arg1 && reg2 == arg2 =>
        peepholeOptOnAsm(
          loadSecond :: compare :: branch :: MOV(destReg, Imm(v1 / v2)) :: rest
        )

      case (loadSecond @ MOV(reg2, Imm(v2))) :: compare :: branch :: SDIV(
            destReg,
            arg1,
            arg2
          ) :: rest if reg2 == arg2 && isPowerOfTwo(v2) =>
        peepholeOptOnAsm(
          loadSecond :: compare :: branch :: LSR(
            destReg,
            arg1,
            Imm(log2(v2))
          ) :: rest
        )

      // CHECK 3: Optimize consecutive STR into STP
      case ASM_STR(RegX(9), Imm(ofs1)) ::
          MOV(reg2, Imm(v2)) :: ASM_STR(r2, Imm(ofs2)) :: rest
          if ofs2 == ofs1 - 8 =>
        peepholeOptOnAsm(
          List(
            MOV(tempRegX10, Imm(v2)),
            STP(
              tempRegX10,
              tempRegX9,
              SpecialReg.FP,
              Some(Imm(ofs2)),
              Some(OfsMode.SignedOffset)
            )
          )
            ++ rest
        )
      // the second store is a string literal
      case ASM_STR(RegX(9), Imm(ofs1)) ::
          ADRP(RegX(9), label1) :: ADDLabelLo(
            RegX(9),
            RegX(9),
            label2
          ) :: ASM_STR(RegX(9), Imm(ofs2)) :: rest if ofs2 == ofs1 - 8 =>
        // Assign different registers for the values
        peepholeOptOnAsm(
          List(
            ADRP(tempRegX10, label1),
            ADDLabelLo(tempRegX10, tempRegX10, label2),
            STP(
              tempRegX10,
              tempRegX9,
              SpecialReg.FP,
              Some(Imm(ofs2)),
              Some(OfsMode.SignedOffset)
            )
          )
            ++ rest
        )
      // both stores are string literals
      case ADRP(RegX(9), label1) :: ADDLabelLo(
            RegX(9),
            RegX(9),
            label2
          ) :: ASM_STR(RegX(9), Imm(ofs1)) ::
          ADRP(RegX(9), label3) :: ADDLabelLo(
            RegX(9),
            RegX(9),
            label4
          ) :: ASM_STR(RegX(9), Imm(ofs2)) :: rest if ofs2 == ofs1 - 8 =>
        // Assign different registers for the values
        peepholeOptOnAsm(
          List(
            ADRP(tempRegX9, label1),
            ADDLabelLo(tempRegX9, tempRegX9, label2),
            ADRP(tempRegX10, label3),
            ADDLabelLo(tempRegX10, tempRegX10, label4),
            STP(
              tempRegX10,
              tempRegX9,
              SpecialReg.FP,
              Some(Imm(ofs2)),
              Some(OfsMode.SignedOffset)
            )
          )
            ++ rest
        )

      // CHECK 4: Optimize consecutive LDR into LDP
      case LDR(r1, Imm(ofs1)) :: LDR(r2, Imm(ofs2)) :: rest
          if ofs2 == ofs1 - 8 && r1 != r2 =>
        peepholeOptOnAsm(
          List(
            LDP(
              toRegX(r2),
              toRegX(r1),
              SpecialReg.FP,
              Some(Imm(ofs2)),
              Some(OfsMode.SignedOffset)
            )
          )
            ++ rest
        )

      // CHECK 5: remove redundant load following store
      case (store @ ASM_STR(reg1, Imm(ofs1))) :: LDR(reg2, Imm(ofs2)) :: rest
          if ofs1 == ofs2 && extractReg(reg1) == extractReg(reg2) =>
        store :: peepholeOptOnAsm(rest)

      case head :: rest =>
        head :: peepholeOptOnAsm(rest)

      case Nil => Nil
    }
  }

}
