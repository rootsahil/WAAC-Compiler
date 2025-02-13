package wacc

sealed trait AsmInstr

case class STP(reg1: Reg, reg2: Reg, base: Reg, offset: Option[Int] = None, mode: OfsMode) extends AsmInstr {
//   def toAssembly: String = {
//     val offsetStr = offset.map(o => s", #$o").getOrElse("") // Convert optional offset
//     val modeStr = mode match {
//       case OfsMode.PostIndex    => "]"    // Post-index: `[Xn], #imm`
//       case OfsMode.PreIndex     => "]!"   // Pre-index: `[Xn, #imm]!`
//       case OfsMode.SignedOffset => "]"    // Signed Offset: `[Xn{, #imm}]`
//     }
//     s"STP ${reg1.toAssembly}, ${reg2.toAssembly}, [${base.toAssembly}$offsetStr$modeStr"
//   }
}

case class MOV(dest: AsmOperand, src: AsmOperand) 