package wacc

import SpecialReg.*
import scala.collection.mutable
import IOHelper._
import LabelGenerator._
import AsmHelper._
import ArraysHelper._
import LoadOrStore.*
import PairsHelper._
import PairPosition.*
import scala.collection.mutable.ListBuffer
import wacc.AsmHelper.allocateStackByBytes
import wacc.AsmHelper.restoreStackByBytes

object AsmGenerator {

  // Generate assembly instructions for a given function
  def generateFuncAssembly(
      label: IRLabel, // The label for the function
      funcIRInfo: FuncIRInfo, // Intermediate representation information for the function
      table: TempVarTable // Temporary variable table
  ): List[AsmInstr] = {

    val IRLabel(labelName) = label // Extract label name from the IRLabel
    val labelDef = List(
      LabelDef(Label(labelName))
    ) // Create label definition for the function

    // Store the address of the first parameter in stack register
    val saveParamAddrInStack = List(
      ASM_STR(paramAddrReg, STACK_SIXTEEN_IMMEDIATE)
    )

    // Translate the function body into assembly instructions
    val bodyInstr = asmInstrGenerator(
      funcIRInfo.bodyInstr,
      funcIRInfo.bodyTable,
      Some(funcIRInfo.paramTable)
    )

    // Combine all instructions needed for the function
    val finalInstr =
      labelDef ++ // Add label definition
        pushFPandLR ++ // Push frame pointer and link register
        allocateStack(table) ++ // Allocate stack space for local variables
        saveParamAddrInStack ++ // Save parameter address
        bodyInstr // Add the translated body instructions

    finalInstr // Return the complete list of instructions
  }

  // Generate assembly instructions for the main program
  def generateMainProgramAssembly(
      mainProgramIR: List[
        IRInstr
      ], // Intermediate representation for the main program
      mainProgramTable: TempVarTable // Temporary variable table for the main program
  ): List[AsmInstr] = {
    // Generate assembly instructions from the main program IR
    val bodyInstr = asmInstrGenerator(mainProgramIR, mainProgramTable, None)

    // Combine all instructions needed for the main program
    val finalInstr =
      pushFPandLR ++ // Push frame pointer and link register
        allocateStack(mainProgramTable) ++ // Allocate stack space
        bodyInstr ++ // Add the main program instructions
        restoreStack(mainProgramTable) ++ // Restore stack space
        returnSuccess ++ // Add instruction to return success
        restoreFPandLR // Restore frame pointer and link register

    finalInstr // Return the complete list of instructions
  }

  // Generate assembly instructions from a list of IR instructions
  def asmInstrGenerator(
      ir: List[IRInstr], // List of intermediate representation instructions
      table: TempVarTable, // Temporary variable table
      paramTable: Option[IRParamTable] // Optional parameter table
  ): List[AsmInstr] = {
    // Translate each instruction from IR to assembly
    val translatedInstr: List[AsmInstr] = ir.flatMap {

      case IRExit(atom: IRAtom) =>
        // Handle exit instruction
        loadOperand(atom, returnRegW, table, paramTable) ++ List(
          BL(Label("exit"))
        ) // Load operand and call exit function

      case IRAssign(dest, expr) =>
        // Handle assignment instruction
        getExprAsmInstrs(dest, expr, table, paramTable)

      // case IRAssignment(dest, expr) =>
      //   // Handle assignment with a destination
      //   getExprAsmInstrs(dest, expr, table, paramTable)

      case IRPrint(operand) =>
        // Handle print instruction
        val (instr, label, func) = genPrintInstr(operand, table, paramTable)
        FunctionMap.addFunction(label, func) // Register the print function
        instr // Return the generated instructions

      // Handle print line instruction (adds a newline)
      case IRPrintln(operand) =>
        val (instr, label, func) = genPrintInstr(operand, table, paramTable)
        FunctionMap.addFunction(label, func) // Register the print function
        val (printlnLabel, printlnFunc) =
          genPrintlnConst() // Get print newline function
        FunctionMap.addFunction(
          printlnLabel,
          printlnFunc
        ) // Register the println function
        instr ++ List(
          BL(printlnLabel)
        ) // Return instructions with call to println function

      case IRRead(operand: IRTemp) =>
        // Handle read instruction
        val (instr, label, func) = genReadInstr(operand, table, paramTable)
        FunctionMap.addFunction(label, func) // Register the read function
        instr ++ storeHelper(
          returnRegW,
          table.getOffsetFromTemp(operand)
        ) // Store read value

      // Handle conditional jump instruction
      case IRJumpTrue(cond: IRAtom, thenLabel: IRLabel) =>
        val tempReg = tempRegExprW // Temporary register for the condition
        val loadInstr = loadOperand(
          cond,
          tempReg,
          table,
          paramTable
        ) // Load the condition into the temp register
        val cmpJump = List(
          CMP(tempReg, TRUE_IMM),
          BEQ(convertLabel(thenLabel))
        ) // Compare and branch if true
        loadInstr ++ cmpJump // Return instructions

      case IRJump(label: IRLabel) =>
        // Handle unconditional jump
        List(B(convertLabel(label))) // Return jump instruction

      case IRLabelDef(label: IRLabel) =>
        // Handle label definition
        List(LabelDef(convertLabel(label))) // Return label definition

      // Handle array allocations
      case IREmptyArrayAllocation(dest: IRTemp) =>
        val totalSize = BYTES_PER_ARRAY_ELEMENT // Size for empty array
        val size = 0 // No elements
        val (instr, funcs) =
          arrayAllocHelper(dest, size, totalSize, table) // Allocate array
        FunctionMap.addFunctions(funcs) // Register allocated functions
        instr // Return instructions

      case IRArrayAllocString(dst: IRTemp, size: Int) =>
        val rem = (size % BYTES_PER_ARRAY_ELEMENT) match {
          case EVEN_BYTES => 0 // No remainder
          case _ => 1 // Adjust for alignment
        }
        val totalSize =
          size + rem + BYTES_PER_ARRAY_ELEMENT // Total size for string array
        val (instr, funcs) =
          arrayAllocHelper(dst, size, totalSize, table) // Allocate string array
        FunctionMap.addFunctions(funcs) // Register functions
        instr // Return instructions

      case IRArrayAlloc1D(dst: IRTemp, size: Int) =>
        val totalSize =
          (size + 1) * BYTES_PER_ARRAY_ELEMENT // Total size for 1D array
        val (instr, funcs) =
          arrayAllocHelper(dst, size, totalSize, table) // Allocate 1D array
        FunctionMap.addFunctions(funcs) // Register functions
        instr // Return instructions

      case IRArrayAllocMD(dst: IRTemp, size: Int) =>
        val totalSize =
          size * BYTES_PER_POINTER + BYTES_PER_ARRAY_ELEMENT // Total size for multi-dimensional array
        val (instr, funcs) =
          arrayAllocHelper(dst, size, totalSize, table) // Allocate MD array
        FunctionMap.addFunctions(funcs) // Register functions
        instr // Return instructions

      // Handle initialization of array elements
      case IRArrayInitChar(arr: IRTemp, index: Int, srcVal: IRAtom) =>
        val tempRegVal = arrayValRegW // Temporary register for value
        val tempRegArr = tempRegPtr // Temporary register for array
        val loadArr = loadOperand(
          arr,
          tempRegArr,
          table,
          paramTable
        ) // Load array into register
        val loadValue = loadOperand(
          srcVal,
          tempRegVal,
          table,
          paramTable
        ) // Load value to store
        val instr = List(
          STRB(
            tempRegVal,
            tempRegArr,
            Some(Imm(index)),
            Some(OfsMode.SignedOffset)
          )
        ) // Store byte
        loadArr ++ loadValue ++ instr // Return combined instructions

      case IRArrayInit1D(arr: IRTemp, index: Int, srcVal: IRAtom) =>
        val addressOfs =
          index * BYTES_PER_ARRAY_ELEMENT // Calculate address offset
        val tempRegVal = arrayValRegW // Temporary register for value
        val tempRegArr = tempRegPtr // Temporary register for array
        val loadArr = loadOperand(
          arr,
          tempRegArr,
          table,
          paramTable
        ) // Load array into register
        val loadValue = loadOperand(
          srcVal,
          tempRegVal,
          table,
          paramTable
        ) // Load value to store
        val instr = List(
          STORE(
            tempRegVal,
            tempRegArr,
            Some(Imm(addressOfs)),
            Some(OfsMode.SignedOffset)
          )
        ) // Store value
        loadArr ++ loadValue ++ instr // Return combined instructions

      case IRArrayInitMD(arr: IRTemp, index: Int, srcVal: IRAtom) =>
        val addressOfs =
          index * BYTES_PER_POINTER // Calculate address offset for multi-dimensional array
        val tempRegVal = arrayValReg // Temporary register for value
        val tempRegArr = arrayReg // Temporary register for array
        val loadArr = loadOperand(
          arr,
          tempRegArr,
          table,
          paramTable
        ) // Load array into register
        val loadValue = loadOperand(
          srcVal,
          tempRegVal,
          table,
          paramTable
        ) // Load value to store
        val instr = List(
          STORE(
            tempRegVal,
            tempRegArr,
            Some(Imm(addressOfs)),
            Some(OfsMode.SignedOffset)
          )
        ) // Store value
        loadArr ++ loadValue ++ instr // Return combined instructions

      // Handle loading and storing of array elements
      case IRLoadArray(baseAddress, table) =>
        val loadInstrs = loadOperand(
          baseAddress,
          arrayReg,
          table,
          paramTable
        ) // Load base address into register
        loadInstrs // Return loading instructions

      case IRArrLoad1(indexAtom) =>
        val loadIndexToIndexReg = loadOperand(
          indexAtom,
          arrayIndexReg,
          table,
          paramTable
        ) // Load index into register
        val (instrs, funcs) =
          arrayLoadOrStore(LOAD_MODE, LOAD_ONE) // Prepare instructions for loading
        val branchInstr = List(BL(arrayLoad1Label)) // Call the load function
        val funcUsed = List((arrayLoad1Label, instrs)) // Register the function
        FunctionMap.addFunctions(funcs ++ funcUsed) // Register functions
        loadIndexToIndexReg ++ branchInstr // Return combined instructions

      case IRArrStore1(indexAtom, tempVar) =>
        val loadIndexToIndexReg = loadOperand(
          indexAtom,
          arrayIndexReg,
          table,
          paramTable
        ) // Load index into register
        val loadValToValReg = loadOperand(
          tempVar,
          arrayValReg,
          table,
          paramTable
        ) // Load value to store
        val (instrs, funcs) =
          arrayLoadOrStore(STORE_MODE, STORE_ONE) // Prepare instructions for storing
        val branchInstr = List(BL(arrayStore1Label)) // Call the store function
        val funcUsed = List((arrayStore1Label, instrs)) // Register the function
        FunctionMap.addFunctions(funcs ++ funcUsed) // Register functions
        loadIndexToIndexReg ++ loadValToValReg ++ branchInstr // Return combined instructions

      case IRArrLoad4(indexAtom) =>
        val loadIndexToIndexReg = loadOperand(
          indexAtom,
          arrayIndexReg,
          table,
          paramTable
        ) // Load index into register
        val (instrs, funcs) =
          arrayLoadOrStore(LOAD_MODE, 4) // Prepare instructions for loading
        val branchInstr = List(BL(arrayLoad4Label)) // Call the load function
        val funcUsed = List((arrayLoad4Label, instrs)) // Register the function
        FunctionMap.addFunctions(funcs ++ funcUsed) // Register functions
        loadIndexToIndexReg ++ branchInstr // Return combined instructions

      case IRArrStore4(indexAtom, tempVar) =>
        val loadIndexToIndexReg = loadOperand(
          indexAtom,
          arrayIndexReg,
          table,
          paramTable
        ) // Load index into register
        val loadValToValReg = loadOperand(
          tempVar,
          arrayValReg,
          table,
          paramTable
        ) // Load value to store
        val (instrs, funcs) =
          arrayLoadOrStore(STORE_MODE, FOUR_BYTES) // Prepare instructions for storing
        val branchInstr = List(BL(arrayStore4Label)) // Call the store function
        val funcUsed = List((arrayStore4Label, instrs)) // Register the function
        FunctionMap.addFunctions(funcs ++ funcUsed) // Register functions
        loadIndexToIndexReg ++ loadValToValReg ++ branchInstr // Return combined instructions

      case IRArrLoad8(indexAtom) =>
        val loadIndexToIndexReg = loadOperand(
          indexAtom,
          arrayIndexReg,
          table,
          paramTable
        ) // Load index into register
        val (instrs, funcs) =
          arrayLoadOrStore(LOAD_MODE, EIGHT_BYTES) // Prepare instructions for loading
        val branchInstr = List(BL(arrayLoad8Label)) // Call the load function
        val funcUsed = List((arrayLoad8Label, instrs)) // Register the function
        FunctionMap.addFunctions(funcs ++ funcUsed) // Register functions
        loadIndexToIndexReg ++ branchInstr // Return combined instructions

      case IRArrStore8(indexAtom, tempVar) =>
        val loadIndexToIndexReg = loadOperand(
          indexAtom,
          arrayIndexReg,
          table,
          paramTable
        ) // Load index into register
        val loadValToValReg = loadOperand(
          tempVar,
          arrayValReg,
          table,
          paramTable
        ) // Load value to store
        val (instrs, funcs) =
          arrayLoadOrStore(STORE_MODE, EIGHT_BYTES) // Prepare instructions for storing
        val branchInstr = List(BL(arrayStore8Label)) // Call the store function
        val funcUsed = List((arrayStore8Label, instrs)) // Register the function
        FunctionMap.addFunctions(funcs ++ funcUsed) // Register functions
        loadIndexToIndexReg ++ loadValToValReg ++ branchInstr // Return combined instructions

      case IRArrayElementToStack(tempVar) =>
        // Store array element to stack
        storeHelper(arrayRegW, table.getOffsetFromTemp(tempVar))

      case IRArrayPointerToStack(tempVar) =>
        // Store array pointer to stack
        storeHelper(arrayReg, table.getOffsetFromTemp(tempVar))

      case IRCharToStack(tempVar) =>
        // Store character to stack
        strbHelper(arrayRegW, table.getOffsetFromTemp(tempVar))

      // Handle pairs
      case IRNewPair(freshPair, left, right) =>
        // Allocate new pair and store its elements
        val (allocateInstr, funcs) = allocateNewPair()
        val storeLeft = storeIntoPair(
          left,
          FIRST_ELEMENT,
          table,
          paramTable
        ) // Store left element
        val storeRight = storeIntoPair(
          right,
          SECOND_ELEMENT,
          table,
          paramTable
        ) // Store right element
        val storeAddr =
          storeTemp(freshPair, pairAddrReg, table) // Store the new pair address
        FunctionMap.addFunctions(funcs) // Register functions
        allocateInstr ++ storeLeft ++ storeRight ++ storeAddr // Return combined instructions

      case IRLoadFst(destTemp, pair) =>
        // Load the first element of a pair
        val loadPair =
          loadOperand(pair, pairAddrReg, table, paramTable) // Load pair address
        val (checkNullInstr, funcs) = checkNull() // Check for null
        val loadInstr =
          loadPairElem(FIRST_ELEMENT, destTemp, table) // Load first element
        FunctionMap.addFunctions(funcs) // Register functions
        loadPair ++ checkNullInstr ++ loadInstr // Return combined instructions

      case IRLoadSnd(destTemp, pair) =>
        // Load the second element of a pair
        val loadPair =
          loadOperand(pair, pairAddrReg, table, paramTable) // Load pair address
        val (checkNullInstr, funcs) = checkNull() // Check for null
        val loadInstr =
          loadPairElem(SECOND_ELEMENT, destTemp, table) // Load second element
        FunctionMap.addFunctions(funcs) // Register functions
        loadPair ++ checkNullInstr ++ loadInstr // Return combined instructions

      case IRStoreFst(pair, value) =>
        // Store a value into the first element of a pair
        val (checkNullInstr, funcs) = checkNull() // Check for null
        val storeInstr =
          storeIntoPair(value, FIRST_ELEMENT, table, paramTable) // Store value
        FunctionMap.addFunctions(funcs) // Register functions
        checkNullInstr ++ storeInstr // Return combined instructions

      case IRStoreSnd(pair, value) =>
        // Store a value into the second element of a pair
        val (checkNullInstr, funcs) = checkNull() // Check for null
        val storeInstr =
          storeIntoPair(value, SECOND_ELEMENT, table, paramTable) // Store value
        FunctionMap.addFunctions(funcs) // Register functions
        checkNullInstr ++ storeInstr // Return combined instructions

      // Handle freeing of dynamically allocated memory
      case IRFreeArray(arrayTemp) =>
        val tempReg = freeArrayTempReg // Temporary register for array
        val loadArray = loadOperand(
          arrayTemp,
          tempReg,
          table,
          paramTable
        ) // Load array address
        val revertPointer = ASM_SUB(
          returnRegX,
          tempReg,
          Imm(BYTES_PER_ARRAY_ELEMENT)
        ) // Adjust pointer for free
        val free = BL(freeLabel) // Call free function
        loadArray ++ List(revertPointer, free) // Return combined instructions

      case IRFreePair(pair) =>
        val loadPair =
          loadOperand(pair, returnRegX, table, paramTable) // Load pair address
        val free = List(BL(freePairLabel)) // Call free pair function
        val (freePair, funcs) =
          freePairInstr() // Get instructions for freeing a pair
        FunctionMap.addFunctions(
          List((freePairLabel, freePair)) ++ funcs
        ) // Register functions
        loadPair ++ free // Return combined instructions

      // Handle function calls
      case IRLoadArgs(fName, args) =>
        // Load arguments for a function call
        FuncIRMap.lookUpParamTable(fName) // Look up parameter table
        val instrBuffer = ListBuffer[AsmInstr]() // Buffer for instructions
        instrBuffer += MOV(
          paramAddrReg,
          SP
        ) // Move stack pointer to param address register
        val tempReg = rightOpTempRegX // Temporary register for arguments
        val origOfs =
          args.length * BYTES_PER_POINTER // Original offset based on number of args
        val rem = origOfs % SIXTEEN_BYTES // Calculate remainder for alignment
        var ofs = origOfs + rem // Adjust offset for alignment
        instrBuffer ++= allocateStackByBytes(ofs) // Allocate stack space

        // Load each argument into stack
        args.foreach { arg =>
          instrBuffer ++= loadOperand(
            arg,
            tempReg,
            table,
            paramTable
          ) // Load argument into temp register
          instrBuffer ++= List(
            STORE(tempReg, SP, Some(Imm(ofs)), Some(OfsMode.SignedOffset))
          ) // Store argument to stack
          ofs -= EIGHT_BYTES // Decrement offset for next argument
        }
        instrBuffer.toList // Return list of instructions

      case IRCall(dst: IRTemp, nameLab @ IRLabel(funcName)) =>
        // Handle function call
        val funcInfo @ FuncIRInfo(_, _, bodyTable, paramTable) =
          FuncIRMap.lookUp(nameLab) // Look up function info
        val origOfs =
          paramTable
            .size() * BYTES_PER_POINTER // Original offset for parameters
        val rem = origOfs % SIXTEEN_BYTES // Calculate remainder for alignment
        val ofs = origOfs + rem // Adjust offset for alignment
        // Prepare instructions for function call
        val finalInstr =
          List(BL(Label(funcName))) ++ // Branch to function
            storeTemp(dst, returnRegW, table) ++ // Store return value
            restoreStackByBytes(ofs) // Restore stack space
        finalInstr // Return combined instructions

      case IRReturn(expr) =>
        // Handle return instruction
        loadOperand(
          expr,
          returnRegW,
          table,
          paramTable
        ) ++ // Load return expression
          restoreStack(table) ++ // Restore stack space
          restoreFPandLR // Restore frame pointer and link register

      case _ =>
        List.empty[AsmInstr] // For unsupported instructions, return empty list
    }

    translatedInstr // Return the translated instructions
  }

  // Generate assembly instructions for expressions
  private def getExprAsmInstrs(
      dest: IRAtom, // Destination for the result
      expr: Operand, // Expression to evaluate
      table: TempVarTable, // Temporary variable table
      paramTable: Option[IRParamTable] // Optional parameter table
  ) = {
    val tempReg = tempRegExprX // Temporary register for expression evaluation
    expr match {
      case binOp: IRBinOp =>
        // Handle binary operation
        binaryOpAsmGen(
          dest,
          binOp.op,
          binOp.left,
          binOp.right,
          table,
          paramTable
        )

      case unOp: IRUnOp =>
        // Handle unary operation
        unaryOpAsmGen(dest, unOp.op, unOp.exp, table, paramTable)

      case atom: IRAtom =>
        // Load operand and store in destination
        val loadInstr = loadOperand(atom, tempReg, table, paramTable)
        val storeInstr = dest match {
          case t: IRTemp =>
            storeTemp(t, tempReg, table) // Store to temporary variable
          case p: IRParam =>
            storeParam(p, tempReg, paramTable.get) // Store to parameter
          case _ =>
            throw new RuntimeException(
              s"Unsupported store at dest: $dest"
            ) // Invalid destination
        }
        loadInstr ++ storeInstr // Return combined instructions

      case _ =>
        throw new RuntimeException(
          s"Unsupported assignment expression: $expr"
        ) // Unsupported expression type
    }
  }
}
