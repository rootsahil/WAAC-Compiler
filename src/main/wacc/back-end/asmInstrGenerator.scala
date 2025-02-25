package wacc  

import SpecialReg.*
import scala.collection.mutable
import IOHelper._
import LabelGenerator._
import AsmHelper._
import ArraysHelper._
import LoadOrStore.*

object AsmGenerator {

    def asmInstrGenerator(ir: List[IRInstr], table: TempVarTable): (List[AsmInstr], FunctionMap) = {
      val prologue: List[AsmInstr]= commonPrologue()
      val epilogue: List[AsmInstr]= commonEpilogue()
      val setUpStack: List[AsmInstr] = allocateStack(table)
      val restoreStackInstr: List[AsmInstr] = restoreStack(table)
      val funcMap = new FunctionMap()
      val translatedInstr: List[AsmInstr] = ir.flatMap {
        case IRExit(atom : IRAtom) => loadOperand(atom, RegW(0), table) ++ List(BL(Label("exit")))
        // case IRReturn(value) => asmExprGenerator(value) ++ List(MOV(RegW(0), opToAsmOp(value)))
        case IRAssign(dest, expr) => getExprAsmInstrs(dest, expr, table, funcMap)
        case IRAssignment(dest, expr) => getExprAsmInstrs(dest, expr, table, funcMap)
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
        case IREmptyArrayAllocation(dest: IRTemp) =>
          val totalSize = BYTES_PER_ARRAY_ELEMENT
          val size = 0
          val (instr, funcs) = arrayAllocHelper(dest, size, totalSize, table)
          funcMap.addFunctions(funcs)
          instr

        case  IRArrayAlloc1D(dst: IRTemp, size: Int) =>
          val totalSize = (size + 1) * BYTES_PER_ARRAY_ELEMENT
          val (instr, funcs) = arrayAllocHelper(dst, size, totalSize, table)
          funcMap.addFunctions(funcs)
          instr

        case  IRArrayAllocMD(dst: IRTemp, size: Int) =>
          val totalSize = size * BYTES_PER_POINTER + BYTES_PER_ARRAY_ELEMENT
          val (instr, funcs) = arrayAllocHelper(dst, size, totalSize, table)
          funcMap.addFunctions(funcs)
          instr

        case IRArrayInit1D(arr: IRTemp, index: Int, srcVal: IRAtom) =>
          val addressOfs = index * BYTES_PER_ARRAY_ELEMENT
          val tempRegVal = RegW(8)
          val tempRegArr = RegX(9)
          val loadArr = loadOperand(arr, tempRegArr, table)
          val loadValue = loadOperand(srcVal, tempRegVal, table)
          val instr = List(STORE(tempRegVal, tempRegArr, Some(Imm(addressOfs)), Some(OfsMode.SignedOffset)))
          loadArr ++ loadValue ++ instr
        
        case IRArrayInitMD(arr: IRTemp, index: Int, srcVal: IRAtom) =>
          val addressOfs = index * BYTES_PER_POINTER
          val tempRegVal = RegX(8)
          val tempRegArr = RegX(7)
          val loadArr = loadOperand(arr, tempRegArr, table)
          val loadValue = loadOperand(srcVal, tempRegVal, table)
          val instr = List(STORE(tempRegVal, tempRegArr, Some(Imm(addressOfs)), Some(OfsMode.SignedOffset)))
          loadArr ++ loadValue ++ instr

        //baseAddress points to the first element of an array
        // we load the base address into x7
        case IRLoadArray(baseAddress, table) =>
          val loadInstrs = loadOperand(baseAddress, RegX(7), table)
          loadInstrs
        
        case IRArrLoad4(indexAtom) =>
          val loadIndexToIndexReg = loadOperand(indexAtom,arrayIndexReg, table)
          val (instrs, funcs) = arrayLoadOrStore(LOAD_MODE, 4)
          val branchInstr = List(BL(arrayLoad4Label))
          val funcUsed = List((arrayLoad4Label, instrs))
          funcMap.addFunctions(funcs ++ funcUsed)
          loadIndexToIndexReg ++ branchInstr
          
        case IRArrStore4(indexAtom, tempVar) =>
         val loadIndexToIndexReg = loadOperand(indexAtom,arrayIndexReg, table)
         val loadValToValReg = loadOperand(tempVar ,arrayValReg, table)
         val (instrs, funcs) = arrayLoadOrStore(STORE_MODE, 4)
         val branchInstr = List(BL(arrayStore4Label))
         val funcUsed = List((arrayStore4Label, instrs))
         funcMap.addFunctions(funcs ++ funcUsed)
         loadIndexToIndexReg ++ loadValToValReg ++ branchInstr


        case IRArrLoad8(indexAtom) =>
          val loadIndexToIndexReg = loadOperand(indexAtom,arrayIndexReg, table)
          val (instrs, funcs) = arrayLoadOrStore(LOAD_MODE, 8)
          val branchInstr = List(BL(arrayLoad8Label))
          val funcUsed = List((arrayLoad8Label, instrs))
          funcMap.addFunctions(funcs ++ funcUsed)
          loadIndexToIndexReg ++ branchInstr

        
        case IRArrStore8(indexAtom, tempVar) =>
          val loadIndexToIndexReg = loadOperand(indexAtom,arrayIndexReg, table)
          val loadValToValReg = loadOperand(tempVar ,arrayValReg, table)
          val (instrs, funcs) = arrayLoadOrStore(STORE_MODE, 8)
          val branchInstr = List(BL(arrayStore8Label))
          val funcUsed = List((arrayStore8Label, instrs))
          funcMap.addFunctions(funcs ++ funcUsed)
          loadIndexToIndexReg ++ loadValToValReg ++ branchInstr


        // case IRCheckBounds(index) => 


          // val loadIndexInstr = loadOperand(index, RegX(17), table)
          // val boundsCheckInstr = List (

          //   //check if index is negative <0
          //   CMP(RegX(17), Imm(0)),
          //   BLT(outOfBoundsLabel),

          //   // loading length of array and comparing index with it

          //   LDUR(RegW(9), RegX(7), Some(Imm(-BYTES_PER_ARRAY_ELEMENT))),
          //   CMP(RegW(17), RegW(9)),
          //   BGE(outOfBoundsLabel)

          // )
          // val (outOfBounds, funcs) = outOfBoundsInstr()
          // val funcUsed = List((outOfBoundsLabel, outOfBounds))
          // funcMap.addFunctions(funcs++funcUsed)
          
          // loadIndexInstr ++ boundsCheckInstr

        // put the addr of added ofs from the array in RegX(8)
        // case IRAccessIndex() =>
        //   List (
        //     LSL(RegX(17), RegX(17), Imm(2)),
        //     ADD(RegX(8), RegX(7), RegX(17))
        //   )
        // memory addr of value to be access is stored in RegX(8)
        // used to update Reg(7)
        // case IRUpdateArrayReg() =>

        //    List(LDUR(RegX(7), RegX(8), None, None))
        
        // case IRStoreArray(tempVar) =>

        //   val tempReg =  RegX(18)
          
        //   val loadPointerInstrs = loadOperand(tempVar, tempReg, table)

        //   val storeInstr = List(STORE(tempReg, RegX(8), None, None))

        //   loadPointerInstrs ++ storeInstr
        
        case IRArrayElementToStack(tempVar) =>
          val tempReg = RegX(9)
          List(
            LDR(tempReg, RegX(7)),
            STR(tempReg, Imm(table.getOffsetFromTemp(tempVar)))
          )
          


        case _ => List.empty[AsmInstr] // works for skip 
      }

      val finalInstr = prologue ++ setUpStack ++ translatedInstr ++ restoreStackInstr ++ epilogue
      (finalInstr, funcMap)
    }

    private def getExprAsmInstrs(dest: IRTemp, expr: Operand, table: TempVarTable, funcMap: FunctionMap) = {
      val tempReg = RegX(9)
      expr match {
      case binOp: IRBinOp => binaryOpAsmGen(dest, binOp.op, binOp.left, binOp.right, table, funcMap)
      case unOp : IRUnOp => unaryOpAsmGen(dest, unOp.op, unOp.exp, table, funcMap)
      case atom: IRAtom => 
            val loadInstr = loadOperand(atom, tempReg, table) 
            val storeInstr = storeTemp(dest, tempReg, table)
            loadInstr ++ storeInstr
      case _ =>
            throw new RuntimeException(s"Unsupported assignment expression: $expr")
    }
    }

}