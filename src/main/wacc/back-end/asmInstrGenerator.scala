package wacc  

import SpecialReg.*
import scala.collection.mutable
import IOHelper._
import LabelGenerator._
import AsmHelper._
import ArraysHelper._
import LoadOrStore.*
import ErrorHelper._
import PairsHelper._
import PairPosition.*
import FunctionHelper._
import scala.collection.mutable.ListBuffer
import wacc.AsmHelper.decrementSP
import wacc.AsmHelper.allocateStackByBytes
import wacc.AsmHelper.restoreStackByBytes

object AsmGenerator {
    def generateFuncAssembly(
      label: IRLabel,
      funcIRInfo: FuncIRInfo, 
      table: TempVarTable
      ): List[AsmInstr] = {
      val IRLabel(labelName) = label
      val labelDef = List(LabelDef(Label(labelName)))

      // convention: x1 stores the memory addr where the first param is stored
      val saveParamAddrInStack = List(STR(paramAddrReg, Imm(-16)))

      // translate function body 
      val bodyInstr = asmInstrGenerator(funcIRInfo.bodyInstr, funcIRInfo.bodyTable, Some(funcIRInfo.paramTable))
      
      //val loadTempReg = List(LDR(RegX(16), Imm(-16)))
      // store result to x0
      val storeRes = List()
      
      val finalInstr = 
        labelDef   ++ pushFPandLR ++ 
        allocateStack(table) ++ saveParamAddrInStack ++
        //loadTempReg ++
        bodyInstr // ++
        //storeRes   ++
        //restoreStack(table) ++ restoreFPandLR

      finalInstr

       // case IRFuncDef(name) =>
        //   val (_, body, funcTable) = funcIRMap.get(name) match {
        //     case Some(n) => n
        //     case None => "anon"
        //   }
        //   // scala.Predef.println(s"$name -> $body")
        //   // funcTable.printTable()
        //   val (instrs, _) = asmInstrGenerator(body, funcTable, funcMap)
        //   // scala.Predef.println(s"Instrs: $instrs")
        //   funcMap.addFunction(Label(name), List(LabelDef(Label(name))) ++ instrs)
        //   Nil
    }

    def generateMainProgramAssembly( 
      mainProgramIR: List[IRInstr], 
      mainProgramTable: TempVarTable
      ): List[AsmInstr]  = {
      val bodyInstr = asmInstrGenerator(mainProgramIR, mainProgramTable, None)
      val finalInstr = 
        pushFPandLR ++ 
        allocateStack(mainProgramTable) ++
        bodyInstr ++
        restoreStack(mainProgramTable) ++
        returnSuccess ++ 
        restoreFPandLR
      
      finalInstr
    }

    def asmInstrGenerator(
      ir: List[IRInstr], 
      table: TempVarTable,
      paramTable: Option[IRParamTable]
      ): List[AsmInstr] = {
      val translatedInstr: List[AsmInstr] = ir.flatMap {
       
        case IRExit(atom : IRAtom) => 
          loadOperand(atom, RegW(0), table, paramTable) ++ List(BL(Label("exit")))
        case IRAssign(dest, expr) => getExprAsmInstrs(dest, expr, table, paramTable)
        case IRAssignment(dest, expr) => getExprAsmInstrs(dest, expr, table, paramTable)
        case IRPrint(operand) =>
          val (instr, label, func) = genPrintInstr(operand, table, paramTable)
          FunctionMap.addFunction(label, func)
          instr

        // needs to add the newline 
        case IRPrintln(operand) => 
          val (instr, label, func) = genPrintInstr(operand, table, paramTable)
          FunctionMap.addFunction(label, func)
          val (printlnLabel, printlnFunc) = genPrintlnConst()
          FunctionMap.addFunction(printlnLabel, printlnFunc)
          instr ++ List(BL(printlnLabel))
        
        case IRRead(operand: IRTemp) =>
          val (instr, label, func) = genReadInstr(operand, table, paramTable)
          FunctionMap.addFunction(label, func)
          instr ++ List(STR(RegW(0), Imm(table.getOffsetFromTemp(operand))))


        // IfStmts convention: load the condition to RegX(9) and jump 
        case IRJumpTrue(cond: IRAtom, thenLabel: IRLabel) => 
          val tempReg = RegX(9)
          val loadInstr = loadOperand(cond, tempReg, table, paramTable)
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
          FunctionMap.addFunctions(funcs)
          instr

        case  IRArrayAllocString(dst: IRTemp, size: Int) =>
          val rem = (size % BYTES_PER_ARRAY_ELEMENT) match {
            case 0 => 0
            case _ => 1
          }
          val totalSize = size + rem +BYTES_PER_ARRAY_ELEMENT
          val (instr, funcs) = arrayAllocHelper(dst, size, totalSize, table)
          FunctionMap.addFunctions(funcs)
          instr

        case  IRArrayAlloc1D(dst: IRTemp, size: Int) =>
          val totalSize = (size + 1) * BYTES_PER_ARRAY_ELEMENT
          val (instr, funcs) = arrayAllocHelper(dst, size, totalSize, table)
          FunctionMap.addFunctions(funcs)
          instr

        case  IRArrayAllocMD(dst: IRTemp, size: Int) =>
          val totalSize = size * BYTES_PER_POINTER + BYTES_PER_ARRAY_ELEMENT
          val (instr, funcs) = arrayAllocHelper(dst, size, totalSize, table)
          FunctionMap.addFunctions(funcs)
          instr

        case IRArrayInitString(arr: IRTemp, index: Int, srcVal: IRAtom) =>
          val tempRegVal = RegW(8)
          val tempRegArr = RegX(9)
          val loadArr = loadOperand(arr, tempRegArr, table, paramTable)
          val loadValue = loadOperand(srcVal, tempRegVal, table, paramTable)
          val instr = List(STRB(tempRegVal, tempRegArr, Some(Imm(index)), Some(OfsMode.SignedOffset)))
          loadArr ++ loadValue ++ instr

        case IRArrayInit1D(arr: IRTemp, index: Int, srcVal: IRAtom) =>
          val addressOfs = index * BYTES_PER_ARRAY_ELEMENT
          val tempRegVal = RegW(8)
          val tempRegArr = RegX(9)
          val loadArr = loadOperand(arr, tempRegArr, table, paramTable)
          val loadValue = loadOperand(srcVal, tempRegVal, table, paramTable)
          val instr = List(STORE(tempRegVal, tempRegArr, Some(Imm(addressOfs)), Some(OfsMode.SignedOffset)))
          loadArr ++ loadValue ++ instr
        
        case IRArrayInitMD(arr: IRTemp, index: Int, srcVal: IRAtom) =>
          val addressOfs = index * BYTES_PER_POINTER
          val tempRegVal = RegX(8)
          val tempRegArr = RegX(7)
          val loadArr = loadOperand(arr, tempRegArr, table, paramTable)
          val loadValue = loadOperand(srcVal, tempRegVal, table, paramTable)
          val instr = List(STORE(tempRegVal, tempRegArr, Some(Imm(addressOfs)), Some(OfsMode.SignedOffset)))
          loadArr ++ loadValue ++ instr

        //baseAddress points to the first element of an array
        // we load the base address into x7
        case IRLoadArray(baseAddress, table) =>
          val loadInstrs = loadOperand(baseAddress, RegX(7), table, paramTable)
          loadInstrs
        case IRArrLoad1(indexAtom) =>
          val loadIndexToIndexReg = loadOperand(indexAtom,arrayIndexReg, table, paramTable)
          val (instrs, funcs) = arrayLoadOrStore(LOAD_MODE, 1)
          val branchInstr = List(BL(arrayLoad1Label))
          val funcUsed = List((arrayLoad1Label, instrs))
          FunctionMap.addFunctions(funcs ++ funcUsed)
          loadIndexToIndexReg ++ branchInstr
          
        case IRArrStore1(indexAtom, tempVar) =>
         val loadIndexToIndexReg = loadOperand(indexAtom,arrayIndexReg, table, paramTable)
         val loadValToValReg = loadOperand(tempVar ,arrayValReg, table, paramTable)
         val (instrs, funcs) = arrayLoadOrStore(STORE_MODE, 1)
         val branchInstr = List(BL(arrayStore1Label))
         val funcUsed = List((arrayStore1Label, instrs))
         FunctionMap.addFunctions(funcs ++ funcUsed)
         loadIndexToIndexReg ++ loadValToValReg ++ branchInstr

        case IRArrLoad4(indexAtom) =>
          val loadIndexToIndexReg = loadOperand(indexAtom,arrayIndexReg, table, paramTable)
          val (instrs, funcs) = arrayLoadOrStore(LOAD_MODE, 4)
          val branchInstr = List(BL(arrayLoad4Label))
          val funcUsed = List((arrayLoad4Label, instrs))
          FunctionMap.addFunctions(funcs ++ funcUsed)
          loadIndexToIndexReg ++ branchInstr
          
        case IRArrStore4(indexAtom, tempVar) =>
         val loadIndexToIndexReg = loadOperand(indexAtom,arrayIndexReg, table, paramTable)
         val loadValToValReg = loadOperand(tempVar ,arrayValReg, table, paramTable)
         val (instrs, funcs) = arrayLoadOrStore(STORE_MODE, 4)
         val branchInstr = List(BL(arrayStore4Label))
         val funcUsed = List((arrayStore4Label, instrs))
         FunctionMap.addFunctions(funcs ++ funcUsed)
         loadIndexToIndexReg ++ loadValToValReg ++ branchInstr


        case IRArrLoad8(indexAtom) =>
          val loadIndexToIndexReg = loadOperand(indexAtom,arrayIndexReg, table, paramTable)
          val (instrs, funcs) = arrayLoadOrStore(LOAD_MODE, 8)
          val branchInstr = List(BL(arrayLoad8Label))
          val funcUsed = List((arrayLoad8Label, instrs))
          FunctionMap.addFunctions(funcs ++ funcUsed)
          loadIndexToIndexReg ++ branchInstr

        
        case IRArrStore8(indexAtom, tempVar) =>
          val loadIndexToIndexReg = loadOperand(indexAtom,arrayIndexReg, table, paramTable)
          val loadValToValReg = loadOperand(tempVar ,arrayValReg, table, paramTable)
          val (instrs, funcs) = arrayLoadOrStore(STORE_MODE, 8)
          val branchInstr = List(BL(arrayStore8Label))
          val funcUsed = List((arrayStore8Label, instrs))
          FunctionMap.addFunctions(funcs ++ funcUsed)
          loadIndexToIndexReg ++ loadValToValReg ++ branchInstr

        case IRArrayElementToStack(tempVar) =>
          List(STR(RegW(7), Imm(table.getOffsetFromTemp(tempVar))))
        case IRArrayPointerToStack(tempVar) =>
          List(STR(RegX(7), Imm(table.getOffsetFromTemp(tempVar))))
        case IRCharToStack(tempVar) =>
          List(STRB_STACK(RegW(7), Imm(table.getOffsetFromTemp(tempVar))))
        
        // pairs
        case IRNewPair(freshPair, left, right) =>
          val (allocateInstr, funcs) = allocateNewPair()
          val storeLeft = storeIntoPair(left, FIRST_ELEMENT, table, paramTable)
          val storeRight = storeIntoPair(right, SECOND_ELEMENT, table, paramTable)
          val storeAddr = storeTemp(freshPair, pairAddrReg, table)
          FunctionMap.addFunctions(funcs)
          allocateInstr ++ storeLeft ++ storeRight ++ storeAddr
        
        case IRLoadFst(destTemp, pair) =>
          val loadPair = loadOperand(pair, pairAddrReg, table, paramTable)
          val (checkNullInstr, funcs) = checkNull()
          val loadInstr = loadPairElem(FIRST_ELEMENT, destTemp, table)
          FunctionMap.addFunctions(funcs)
          loadPair ++ checkNullInstr ++ loadInstr
        
        case IRLoadSnd(destTemp, pair) =>
          val loadPair = loadOperand(pair, pairAddrReg, table, paramTable)
          val (checkNullInstr, funcs) = checkNull()
          val loadInstr = loadPairElem(SECOND_ELEMENT, destTemp, table)
          FunctionMap.addFunctions(funcs)
          loadPair ++ checkNullInstr ++ loadInstr

        case IRStoreFst(pair, value) => 
          val (checkNullInstr, funcs) = checkNull()
          val storeInstr = storeIntoPair(value, FIRST_ELEMENT, table, paramTable)
          FunctionMap.addFunctions(funcs)
          checkNullInstr ++ storeInstr


        case IRStoreSnd(pair, value) =>
          val (checkNullInstr, funcs) = checkNull()
          val storeInstr = storeIntoPair(value, SECOND_ELEMENT, table, paramTable)
          FunctionMap.addFunctions(funcs)
          checkNullInstr ++ storeInstr
        
        // free 
        case IRFreeArray(arrayTemp) => 
          val tempReg = RegX(20)
          val loadArray = loadOperand(arrayTemp, tempReg, table, paramTable)
          val revertPointer = SUB(returnRegX, tempReg, Imm(BYTES_PER_ARRAY_ELEMENT))
          val free = BL(freeLabel)
          loadArray ++ List(revertPointer, free)
        
        case IRFreePair(pair) => 
          val loadPair = loadOperand(pair, returnRegX, table, paramTable)
          val free = List(BL(freePairLabel))
          val (freePair, funcs) = freePairInstr()
          FunctionMap.addFunctions(List((freePairLabel, freePair)) ++ funcs)
          loadPair ++ free

        // functions 
        case IRLoadArgs(fName, args) => List()
          val ptab = FuncIRMap.lookUpParamTable(fName)
          val instrBuffer = ListBuffer[AsmInstr]()
          instrBuffer += MOV(paramAddrReg, SP)
          val tempReg = RegX(10)
          val origOfs = args.length * BYTES_PER_POINTER
          val rem = origOfs % 16
          var ofs = origOfs + rem
          instrBuffer ++= allocateStackByBytes(ofs)
          args.foreach { arg =>
            instrBuffer ++= loadOperand(arg, tempReg, table, paramTable)
            instrBuffer ++= List(
              STORE(tempReg, SP, Some(Imm(ofs)), Some(OfsMode.SignedOffset)))
            ofs -= 8
          }
          instrBuffer.toList

        case IRCall(dst: IRTemp, nameLab@IRLabel(funcName)) =>
          val funcInfo@FuncIRInfo(_, _, bodyTable, paramTable) = FuncIRMap.lookUp(nameLab)
          val origOfs = paramTable.size() * BYTES_PER_POINTER
          val rem = origOfs % 16
          var ofs = origOfs + rem
          val finalInstr = 
            List(BL(Label(funcName))) ++
            storeTemp(dst, returnRegW, table) ++ 
            restoreStackByBytes(ofs)
          finalInstr
    
        case IRReturn(expr) =>
          loadOperand(expr, RegW(0), table, paramTable) ++
          restoreStack(table) ++
          restoreFPandLR
  
        case _ => List.empty[AsmInstr] // works for skip 
      }

      translatedInstr
    }

    private def getExprAsmInstrs(
      dest: IRAtom, 
      expr: Operand, 
      table: TempVarTable, 
      paramTable: Option[IRParamTable]) = {
      val tempReg = RegX(9)
      expr match {
      case binOp: IRBinOp => binaryOpAsmGen(dest, binOp.op, binOp.left, binOp.right, table, paramTable)
      case unOp : IRUnOp => unaryOpAsmGen(dest, unOp.op, unOp.exp, table, paramTable)
      case atom: IRAtom => 
            val loadInstr = loadOperand(atom, tempReg, table, paramTable) 
            val storeInstr = dest match {
              case t: IRTemp => storeTemp(t, tempReg, table)
              case p: IRParam => storeParam(p, tempReg, paramTable.get)
              }
            loadInstr ++ storeInstr
      case _ =>
            throw new RuntimeException(s"Unsupported assignment expression: $expr")
    }}
}