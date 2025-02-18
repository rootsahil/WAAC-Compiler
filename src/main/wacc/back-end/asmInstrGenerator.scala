package wacc  

import SpecialReg.*

// val pre: List[AsmInstr] = List(
//   DotData,  
//   DotAlignFour,
//   DotText,
//   DotGlobalMain,
//   Main                                     
// )

// Save FP and LR, adjust SP, then Set up new FP
val commonPrologue: List[AsmInstr] = List(
  STP(FP, LR, SP, Some(Imm(-16)), OfsMode.PreIndex),  
  MOV(FP, SP)                                      
)

// Restore FP and LR, adjust SP, Return 
val commonEpilogue: List[AsmInstr] = List(
  MOV(RegX(0), Imm(0)),            // i suspect should take away later on
  LDP(SpecialReg.FP, SpecialReg.LR, SpecialReg.SP, Some(Imm(16)), OfsMode.PostIndex),  
  RET()                     
)

object AsmGenerator {
    def asmInstrGenerator(ir: List[IRInstr]): List[AsmInstr] = {
        val translatedInstr = ir.flatMap {
            case IRExit(IRInt(code)) => List(MOV(RegW(0), Imm(code)), BL(Label("exit")))
            // case IRReturn(value) => asmExprGenerator(value) ++ List(MOV(RegW(0), opToAsmOp(value)))
            case _ => List() // works for skip 
        }
        return commonPrologue ++ translatedInstr ++ commonEpilogue
    }
}