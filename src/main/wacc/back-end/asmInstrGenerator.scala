package wacc  

import SpecialReg.*
import scala.collection.mutable
import IOHelper._
import wacc.IOHelper.genReadInstr
import LabelGenerator._

// Save FP and LR, adjust SP, then Set up new FP
val commonPrologue: List[AsmInstr] = List(
  STP(FP, LR, SP, Some(Imm(-16)), Some(OfsMode.PreIndex)),  
  MOV(FP, SP)                                      
)

// Restore FP and LR, adjust SP, Return 
val commonEpilogue: List[AsmInstr] = List(
  MOV(RegX(0), Imm(0)),            // i suspect should take away later on
  LDP(SpecialReg.FP, SpecialReg.LR, SpecialReg.SP, Some(Imm(16)), Some(OfsMode.PostIndex)),  
  RET()                     
)

object AsmGenerator {

    def asmInstrGenerator(ir: List[IRInstr], table: TempVarTable): (List[AsmInstr], FunctionMap) = {
      val funcMap = new FunctionMap()
      val translatedInstr = ir.flatMap {
        case IRExit(atom : IRAtom) => loadOperand(atom, RegW(0), table) ++ List(BL(Label("exit")))
        // case IRReturn(value) => asmExprGenerator(value) ++ List(MOV(RegW(0), opToAsmOp(value)))
        case IRAssign(dest, expr) => getExprAsmInstrs(dest, expr, table)
        case IRAssignment(dest, expr) => getExprAsmInstrs(dest, expr, table)
        case IRPrint(operand) =>
          val (instr, label, func) = genPrintInstr(operand, table)
          funcMap.addFunction(label, func)
          instr

        // needs to add the newline 
        case IRPrintln(operand) => 
          val (instr, label, func) = genPrintInstr(operand, table)
          funcMap.addFunction(label, func)
          val (printlnLabel, printlnFunc) = genPrintlnConst()
          funcMap.addFunction(printlnLabel, printlnFunc)
          instr ++ List(BL(printlnLabel))
        
        case IRRead(operand@IRTemp(x)) =>
          val (instr, label, func) = genReadInstr(operand, table)
          funcMap.addFunction(label, func)
          instr ++ List(STR(RegW(0), StackAddr(table.getOffsetFromTemp(operand))))

        // IfStmts convention: load the condition to RegX(9) and jump 
        case IRJumpTrue(cond: IRAtom, thenLabel: IRLabel) => 
          val tempReg = RegX(9)
          val loadInstr = loadOperand(cond, tempReg, table)
          val cmpJump = List(CMP(tempReg, Imm(1)), BEQ(convertLabel(thenLabel)))
          loadInstr ++ cmpJump 
        
        case IRJump(label: IRLabel) =>
          List(B(convertLabel(label)))
        
        case IRLabelDef(label: IRLabel) =>
          List(LabelDef(convertLabel(label)))
        case _ => List() // works for skip 
      }
      val finalInstr = commonPrologue ++ translatedInstr ++ commonEpilogue
      (finalInstr, funcMap)
    }

    private def getExprAsmInstrs(dest: IRTemp, expr: Operand, table: TempVarTable) =expr match {
      case binOp: IRBinOp => binaryOpAsmGen(dest, binOp.op, binOp.left, binOp.right, table)
      case unOp : IRUnOp => unaryOpAsmGen(dest, unOp.op, unOp.exp, table)
      case atom: IRAtom => 
            val loadInstr = loadOperand(atom, RegX(9), table) 
            val storeInstr = List(STR(RegX(9), StackAddr(table.getOffsetFromTemp(dest))))
            loadInstr ++ storeInstr
      case _ =>
            throw new RuntimeException(s"Unsupported assignment expression: $expr")
    }

}