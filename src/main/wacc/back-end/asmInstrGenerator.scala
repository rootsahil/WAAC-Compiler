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
    def asmInstrGenerator(ir: List[IRInstr], table: TempVarTable): List[AsmInstr] = {
        val translatedInstr = ir.flatMap {
            case IRExit(atom : IRAtom) => loadOperand(atom, RegW(0), table) ++ List(BL(Label("exit")))
            // case IRReturn(value) => asmExprGenerator(value) ++ List(MOV(RegW(0), opToAsmOp(value)))
            case IRAssign(dest, expr) => expr match {
              case binOp: IRBinOp => binaryOpAsmGen(dest.asInstanceOf[IRTemp], binOp.op, binOp.left, binOp.right, table)
              case atom: IRAtom => 
                    val loadInstr = loadOperand(atom, RegX(9), table) 
                    val storeInstr = List(STR(RegX(9), StackAddr(table.getOffsetFromTemp(dest))))
                    loadInstr ++ storeInstr
              case _ =>
                    throw new RuntimeException(s"Unsupported assignment expression: $expr")
            }
            case _ => List() // works for skip 
        }
        return commonPrologue ++ translatedInstr ++ commonEpilogue
    }
    def binaryOpAsmGen(dest: IRTemp, op: IROp, left: IRAtom, right: IRAtom, table: TempVarTable): List[AsmInstr] = {
      val leftInstrs  = loadOperand(left, RegX(9), table)  
      val rightInstrs = loadOperand(right, RegX(10), table) 

      val destReg = RegX(11)

      val opInstr = op match {
        case IROp.Add  => List(ADDS(destReg, RegX(9), RegX(10)))
        case IROp.Sub  => List(SUBS(destReg, RegX(9), RegX(10)))
        case IROp.Mul  => List(SMULL(destReg, RegW(9), RegW(10)))
        case IROp.Div  => List(SDIV(destReg, RegX(9), RegX(10)))
        case IROp.Mod  => List(SDIV(RegX(11), RegX(9), RegX(10)), MSUB(destReg, RegX(11), RegX(10), RegX(9)))
        case IROp.And  => List(AND(destReg, RegX(9), RegX(10)))
        case IROp.Or   => List(ORR(destReg, RegX(9), RegX(10)))

        case IROp.Eq | IROp.Neq | IROp.Lt | IROp.Lte | IROp.Gt | IROp.Gte =>
          List(
            CMP( RegX(9), RegX(10))
          ) ++ (op match {
            case IROp.Eq  => List(BEQ(Label("label_true")))
            case IROp.Neq => List(BNE(Label("label_true")))
            case IROp.Lt  => List(BLT(Label("label_true")))
            case IROp.Lte => List(BLE(Label("label_true")))
            case IROp.Gt  => List(BGT(Label("label_true")))
            case IROp.Gte => List(BGE(Label("label_true")))
            case _        => Nil
          })

        case _ => throw new RuntimeException(s"Unsupported binary operation: $op")
      }

      val storeInstr = if (isArithmetic(op)) List(STR(destReg, StackAddr(table.getOffsetFromTemp(dest)))) else Nil

      leftInstrs ++ rightInstrs ++ opInstr ++ storeInstr
  }
  def isArithmetic(op: IROp): Boolean = op match {
    case IROp.Add | IROp.Sub | IROp.Mul | IROp.Div | IROp.Mod => true  
    case _ => false  
  }
}