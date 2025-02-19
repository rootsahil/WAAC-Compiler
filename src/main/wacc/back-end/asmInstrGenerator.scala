package wacc  

import SpecialReg.*
import scala.collection.mutable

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

    private val stringLiterals = mutable.LinkedHashMap[String, Label]()
    
    // Generate or retrieve a label for a given string
    def getStringLabel(str: String): Label = {
      stringLiterals.getOrElseUpdate(str, Label(s".L.str${stringLiterals.size}"))
    }

    def generateDataSection(): List[AsmInstr] = {
      // For each string-literal => label, produce:
      //   .word length
      //   label:
      //   .asciz "the actual string"
      //   .align 4
      stringLiterals.toList.flatMap { case (theString, lbl) =>
        List(
          DataWord(theString.length), // e.g. .word 30
          AsmLabel(lbl),              // .L.str0:
          Asciz(theString),           // .asciz "A simple character example is "
          Align(4)                    // .align 4
        )
      }
    }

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
          case IRPrint(operand) =>
              genPrintInstr(operand, table)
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

  def genPrintInstr(op: Operand, table: TempVarTable): List[AsmInstr] = op match {
    case IRChar(c) =>
      List(
        MOV(RegW(0), Imm(c.toInt)),  // move the ASCII value into w0
        BL(Label("_printc"))
      )
    case IRString(strVal) =>
      val lbl = getStringLabel(strVal)
      List(
        ADRP(RegX(0), lbl),
        ADDLabelLo(RegX(0), RegX(0), lbl),
        BL(Label("_prints"))
      )
    case IRInt(num) =>
      List(
        MOV(RegW(0), Imm(num)),
        BL(Label("_printi"))
      )
    case IRBool(b) =>
      val boolVal = if (b) 1 else 0
      List(
        MOV(RegW(0), Imm(boolVal)),
        BL(Label("_printi"))
      )
    case _ =>
      throw new RuntimeException(s"IRPrint expects an atomic operand, got: $op")
  }

}