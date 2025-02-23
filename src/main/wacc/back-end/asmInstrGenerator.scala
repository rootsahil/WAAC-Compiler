package wacc  

import SpecialReg.*
import scala.collection.mutable
import IOHelper._
import LabelGenerator._
import AsmHelper._
import ArraysHelper._

object AsmGenerator {

    def asmInstrGenerator(ir: List[IRInstr], table: TempVarTable): (List[AsmInstr], FunctionMap) = {
      val prologue = commonPrologue()
      val epilogue = commonEpilogue()
      val setUpStack = allocateStack(table)
      val restoreStackInstr = restoreStack(table)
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
        
        case IRRead(operand: IRTemp) =>
          val (instr, label, func) = genReadInstr(operand, table)
          funcMap.addFunction(label, func)
          instr ++ List(STR(RegW(0), Imm(table.getOffsetFromTemp(operand))))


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

        // Arrays
        // case IRArrayAlloc(dest: IRTemp, size: Int) =>
        //   val (allocateInstr, funcs) = mallocAndStoreLength(size)
        //   funcMap.addFunctions(funcs) 
        //   val tempReg = RegX(9) // addr stored in RegX(9)
        //   val storeToTemp = storeTemp(dest, tempReg, table)
        //   allocateInstr ++ storeToTemp
        
        // convention: array ptr passed in X7, index in X17, 
        // value to store in X8
        // case IRArrayStore(arr: IRTemp, index: Int, srcVal: IRAtom) =>
        //   val arrayReg = RegX(7)
        //   val indexReg = RegW(17)
        //   val valueReg = RegX(8)
        //   val tempReg = RegX(9)
        //   val loadArrayAddr = loadTemp(arr, tempReg, table)
        //   val loadIndex = List(MOV(indexReg, Imm(index)))
        //   val loadValue = loadOperand(srcVal, valueReg, table)
        //   val (branchInstr, funcs) = getFuncsForArrayStore()
        //   funcMap.addFunctions(funcs)
        //   loadArrayAddr ++ loadIndex ++ loadValue ++ branchInstr
          

        case _ => List() // works for skip 
      }
      val finalInstr = prologue ++ setUpStack ++ translatedInstr ++ restoreStackInstr ++ epilogue
      (finalInstr, funcMap)
    }

    private def getExprAsmInstrs(dest: IRTemp, expr: Operand, table: TempVarTable) = {
      val tempReg = RegX(9)
      expr match {
      case binOp: IRBinOp => binaryOpAsmGen(dest, binOp.op, binOp.left, binOp.right, table)
      case unOp : IRUnOp => unaryOpAsmGen(dest, unOp.op, unOp.exp, table)
      case atom: IRAtom => 
            val loadInstr = loadOperand(atom, tempReg, table) 
            val storeInstr = storeTemp(dest, tempReg, table)
            loadInstr ++ storeInstr
      case _ =>
            throw new RuntimeException(s"Unsupported assignment expression: $expr")
    }
    }

}