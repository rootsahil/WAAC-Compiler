package wacc

import scala.collection.mutable.ListBuffer
import IRHelpers._
import stringTable._
import LabelGenerator._
import ArrayIRHelper._
import AssignmentHelper._

object ASTToIRGenerator {

  // Function to generate Intermediate Representation (IR) for a complete program
  def generateIRProgram(program: Program): (List[IRInstr], TempVarTable) = {

    // Initialize a temporary variable table to track variable types
    val tempVarTable = new TempVarTable()

    // 1) Convert each function in the program to its IR representation
    program.functions.foreach { fn =>
      generateIRFunc(fn) // Convert function to IR
    }

    // 2) Convert the main body statement of the program to IR
    val (mainIR, finalTable) = generateIRStmt(program.stmt, tempVarTable, None)

    // Return the compiled main IR and the final variable table
    (mainIR, finalTable)
  }

  // Function to convert a single function to its IR representation
  private def generateIRFunc(func: Func): Unit = {

    // Create a temporary variable table specific to the function body
    val bodyTable =
      new TempVarTable(Some(-24)) // Reserve space for function locals

    // Extract the function name from its identifier
    val fnName = extractName(func.ident)

    // Create a parameter table to hold function parameters
    val paramTable = new IRParamTable()
    func.params.foreach { param =>
      // Allocate qualified names for each parameter
      val qn = extractQualifiedNameOrAllocate(param.ident)
      paramTable.addParam(qn) // Add parameter to the parameter table
    }

    // Generate IR for the function body statement
    val (bodyIR, _) = generateIRStmt(func.stmt, bodyTable, Some(paramTable))

    val functionLabelDef = IRLabelDef(IRLabel(fnName))
    val labeledBodyIR = functionLabelDef +: bodyIR

    // Extract the qualified name for the function
    val Ident(QualName(qn)) = func.ident: @unchecked
    // Lookup the return type of the function in the symbol table
    val retType = SymbolTable.lookUpFunc(qn) match {
      case Some(_, typ, _) => typ // Found the type
      case None            => ? // Handle case where type is not found
    }

    // Create a new function IR information object
    val newFuncIRInfo = FuncIRInfo(retType, labeledBodyIR, bodyTable, paramTable)
    // Store the function IR information in the function IR map
    FuncIRMap.addFuncToIRMap(IRLabel(fnName), newFuncIRInfo)
  }

  // Function to generate IR for a statement
  def generateIRStmt(
      stmt: Stmt,
      tempTable: TempVarTable,
      paramTable: Option[IRParamTable]
  ): (List[IRInstr], TempVarTable) = stmt match {

    // Handle multiple statements
    case Stmts(stmts) =>
      // Fold over the statement list, accumulating IR instructions and temp tables
      stmts.foldLeft((List.empty[IRInstr], tempTable)) {
        case ((accIR, accT), s) =>
          // Generate IR for the current statement
          val (thisIR, nextT) = generateIRStmt(s, accT, paramTable)
          // Accumulate the IR instructions and update the temp table
          (accIR ++ thisIR, nextT)
      }

    // Handle skip statement
    case SkipStmt =>
      // No operation, return current temp table
      (Nil, tempTable)

    // Handle variable declaration with array literal
    case VarDeclStmt(_, Ident(QualName(name)), ArrayLiteral(exprs)) =>
      exprs match {
        case Nil =>
          emptyArrayAssignment(name, tempTable) // Handle empty array assignment
        case _ =>
          arrayAssignment(
            name,
            exprs,
            tempTable,
            paramTable
          ) // Handle array assignment
      }

    // Handle variable declaration with a right-hand value (Rvalue)
    case VarDeclStmt(_, Ident(QualName(name)), rv) =>
      // Generate IR for the Rvalue
      val (rvInstrs, rvAtom, tab1) = generateIRRvalue(rv, tempTable, paramTable)
      // Allocate a new temporary variable for this variable
      val newTemp = tab1.addTemp(name)
      // Ensure that if the Rvalue is an IRTemp, it has the correct type
      if (rvAtom.isInstanceOf[IRTemp]) {
        tab1.unifyTempType(newTemp, rvAtom) // Unify types if necessary
      }
      // Create an assignment instruction
      val assignInstr = IRAssign(newTemp, rvAtom)
      // Return the instructions and updated temp table
      (rvInstrs :+ assignInstr, tab1)

    // Handle assignment statement for an identifier with an array literal
    case AssignmentStmt(
          LvalueIdent(Ident(QualName(name))),
          ArrayLiteral(exprs)
        ) =>
      exprs match {
        case Nil =>
          emptyArrayAssignment(name, tempTable) // Handle empty array assignment
        case _ =>
          arrayAssignment(
            name,
            exprs,
            tempTable,
            paramTable
          ) // Handle array assignment
      }

    // Handle assignment statement for an array element with an array literal
    case AssignmentStmt(
          LvalueArrayElem(ArrayElem(base, indices)),
          ArrayLiteral(exprs)
        ) =>
      // Allocate space for the new array and get the temporary variable
      val (allocateInstr, tempVar, tabR) =
        allocateArray(exprs, tempTable, paramTable)
      // Generate IR for the base expression of the array
      val (exprInstr, irAtom, tabL) = generateIRExpr(base, tabR, paramTable)

      // Retrieve the type of the base array and update the temp type
      val KnownType.Array(typ, _) = tabL.lookupType(irAtom).get: @unchecked
      tabL.updateTempType(tempVar, KnownType.Array(typ, ONE_DIM))

      // Load the base array
      val loadBaseArray = IRLoadArray(irAtom, tabL)
      val instrBuffer =
        ListBuffer[IRInstr]() // Buffer to accumulate instructions
      var tempVarTable = tabL // Update temp variable table

      // Iterate through indices and generate instructions
      for (i <- 0 until indices.length) {
        // Generate IR for the index expression
        val (instr, indexAtom, updatedTable) =
          generateIRExpr(indices(i), tempVarTable, paramTable)
        instr.foreach(instrBuffer += _) // Add generated instructions to buffer
        tempVarTable = updatedTable // Update temp variable table
        if (i == 0) {
          instrBuffer += loadBaseArray // Load base array for the first index
        }
        if (i != indices.length - 1) {
          instrBuffer += IRArrLoad8(
            indexAtom
          ) // Load the next index into an 8-byte temp
        } else {
          instrBuffer += IRArrStore8(
            indexAtom,
            tempVar
          ) // Store the final result in the array
        }
      }
      // Return the combined instructions and updated temp variable table
      (allocateInstr ++ exprInstr ++ instrBuffer.toList, tempVarTable)

    // Handle assignment to an array element from a right-hand value
    case AssignmentStmt(LvalueArrayElem(ArrayElem(base, indices)), rhs) =>
      // Generate IR for the right-hand value
      val (rhsInstrs, rvAtom, tabR) =
        generateIRRvalue(rhs, tempTable, paramTable)
      // Load the address of the array element
      val (loadArrayElem, finalType, tabLoad) =
        loadArrayElemAddr(base, indices, tabR, paramTable)

      // Ensure the IRTemp records the correct type
      tabR.updateTempType(rvAtom, finalType)

      // Generate IR for the last index to access the correct array element
      val (indexInstr, indexAtom, updatedTable) =
        generateIRExpr(indices.last, tabLoad, paramTable)
      // Determine the order of IR instructions based on the number of indices
      val intermediate = (indices.length) match {
        case 1 => indexInstr ++ loadArrayElem
        case _ => loadArrayElem ++ indexInstr
      }

      // Create the store instruction based on the type
      val storeInstr = finalType match {
        case KnownType.Array(_, _) | KnownType.Pair(_, _) | KnownType.String =>
          IRArrStore8(indexAtom, rvAtom) // Store for arrays, pairs, or strings
        case KnownType.Char =>
          IRArrStore1(indexAtom, rvAtom) // Store for char type
        case _ =>
          IRArrStore4(indexAtom, rvAtom) // Default store for other types
      }

      // Return the combined instructions and updated table
      (rhsInstrs ++ intermediate ++ List(storeInstr), updatedTable)

    // Handle assignment to a pair element
    case AssignmentStmt(lv @ LvaluePairElem(pe), rhs) =>
      // Generate IR for the right-hand value
      val (rhsInstrs, rhsAtom, tabR) =
        generateIRRvalue(rhs, tempTable, paramTable)
      // Load the address of the pair element
      val (loadPairElem, peAtom, tabL) = generateIRLvalue(lv, tabR, paramTable)
      // Unify the types of the right-hand value and pair element
      tabL.unifyTempType(rhsAtom, peAtom)
      // Determine the store instruction based on whether it's the first or second element
      val storeInstr = pe match {
        case Fst(subLv) => IRStoreFst(peAtom, rhsAtom)
        case Snd(subLv) => IRStoreSnd(peAtom, rhsAtom)
      }
      // Return the instructions for storing the pair element
      (rhsInstrs ++ loadPairElem :+ storeInstr, tabL)

    // Handle assignment statement for an identifier
    case AssignmentStmt(LvalueIdent(idExpr), rhs) =>
      // Generate IR for the identifier
      val (idInstrs, irt, tabL) = generateIRExpr(idExpr, tempTable, paramTable)
      // Generate IR for the right-hand value
      val (rhsInstrs, rhsOp, tabR) = generateIRRvalue(rhs, tabL, paramTable)
      // Unify the types of the right-hand value and identifier
      tabR.unifyTempType(rhsOp, irt)
      // Create an assignment instruction
<<<<<<< HEAD
      val assign = IRAssign(irt.asInstanceOf[IRTemp], rhsOp)
=======
      val assign = IRAssignment(irt, rhsOp)
      //  match {
      //   case tempVar: IRTemp => IRAssign(tempVar, rhsOp)
      //   case other           => IRAssignment(irt, rhsOp)
      // }
>>>>>>> origin/master
      // Return the instructions for the assignment
      (idInstrs ++ rhsInstrs :+ assign, tabR)

    // Handle print statement
    case PrintStmt(expr) =>
      // Generate IR for the expression to be printed
      val (exprInstrs, finalOp, tabE) =
        generateIRExpr(expr, tempTable, paramTable)
      // Create a print instruction
      val printInstr = IRPrint(finalOp)
      // Return the expression instructions with the print instruction
      (exprInstrs :+ printInstr, tabE)

    // Handle println statement
    case PrintlnStmt(expr) =>
      // Generate IR for the expression to be printed
      val (exprInstrs, finalOp, tabE) =
        generateIRExpr(expr, tempTable, paramTable)
      // Create a println instruction
      val printInstr = IRPrintln(finalOp)
      // Return the expression instructions with the println instruction
      (exprInstrs :+ printInstr, tabE)

    // Handle read statement
    case ReadStmt(lval) =>
      // Generate IR for the left-hand value
      val (lvInstrs, lvOp, tabL) = generateIRLvalue(lval, tempTable, paramTable)
      // Create a read instruction
      val readInstr = IRRead(lvOp)
      // Return the instructions for reading the value
      (lvInstrs :+ readInstr, tabL)

    // Handle free statement for dynamically allocated memory
    case FreeStmt(expr) =>
      // Generate IR for the expression being freed
      val (exprInstrs, finalOp, updatedTable) =
        generateIRExpr(expr, tempTable, paramTable)
      // Determine the free instruction based on the type of expression
      val freeInstr = finalOp match {
        case tempVar: IRTemp =>
          updatedTable.lookupType(tempVar).get match {
            case KnownType.Array(_, _) => IRFreeArray(tempVar) // Free an array
            case KnownType.Pair(_, _)  => IRFreePair(tempVar) // Free a pair
            case ? =>
              throw new RuntimeException("Unexpected ? type in tempVar.")
            case _ =>
              throw new RuntimeException("Unfreeable expression is freed.")
          }
        case IRNull => IRFreePair(IRNull) // Free a null reference
        case _ => throw new RuntimeException("Unfreeable expression is freed.")
      }
      // Return the expression instructions with the free instruction
      (exprInstrs :+ freeInstr, updatedTable)

    // Handle return statement
    case ReturnStmt(expr) =>
      // Generate IR for the expression being returned
      val (exprInstrs, finalOp, updatedTable) =
        generateIRExpr(expr, tempTable, paramTable)
      // Create a return instruction
      (exprInstrs :+ IRReturn(finalOp), updatedTable)

    // Handle exit statement
    case ExitStmt(expr) =>
      // Generate IR for the expression in exit
      val (exprInstrs, finalOp, updatedTable) =
        generateIRExpr(expr, tempTable, paramTable)
      // Create an exit instruction
      (exprInstrs :+ IRExit(finalOp), updatedTable)

    // Handle if statement
    case IfStmt(cond, thenB, elseB) =>
      // Generate IR for the condition expression
      val (condInstrs, condOp, tabC) =
        generateIRExpr(cond, tempTable, paramTable)
      // Generate labels for branching
      val labelThenBranch = genLabel("then_branch")
      val labelEnd = genLabel("if_end")

      // Create a jump instruction for true condition
      val jumpTrue = IRJumpTrue(condOp, labelThenBranch)
      // Generate IR for the then branch
      val (thenIR, tabThen) = generateIRStmt(thenB, tabC, paramTable)
      // Create jump instruction to the end after executing then branch
      val jumpEnd = IRJump(labelEnd)
      // Generate IR for the else branch
      val (elseIR, tabElse) = generateIRStmt(elseB, tabThen, paramTable)

      // Combine all instructions together
      val res = condInstrs ++
        List(jumpTrue) ++
        elseIR ++
        List(jumpEnd) ++
        List(IRLabelDef(labelThenBranch)) ++
        thenIR ++
        List(IRLabelDef(labelEnd))
      // Return the combined instructions and the final variable table
      (res, tabElse)

    // Handle while statement
    case WhileStmt(cond, body) =>
      // Generate labels for condition and body
      val labelCond = genLabel("while_cond")
      val labelBody = genLabel("while_body")

      // Generate IR for the condition expression
      val (condInstrs, condOp, tabC) =
        generateIRExpr(cond, tempTable, paramTable)
      // Create jump instruction for true condition
      val jumpTrue = IRJumpTrue(condOp, labelBody)

      // Generate IR for the loop body
      val (bodyIR, tabB) = generateIRStmt(body, tabC, paramTable)
      // Create jump instruction back to the condition check
      val jumpCond = IRJump(labelCond)

      // Combine all instructions for the while loop
      val res = List(jumpCond, IRLabelDef(labelBody)) ++
        bodyIR ++
        List(IRLabelDef(labelCond)) ++
        condInstrs ++
        List(jumpTrue)
      // Return the combined instructions and the final variable table
      (res, tabB)

    // Handle block statement
    case BlockStmt(st) =>
      // Generate IR for the block statement, reusing the given temp and param tables
      generateIRStmt(st, tempTable, paramTable)

    case UncheckedStmt(st) =>
      // Generate IR for the unchecked statement, reusing the given temp and param tables
      generateIRStmt(st, tempTable, paramTable)

    // Handle unsupported statement types
    case _ =>
      throw new RuntimeException(s"Unsupported stmt : $stmt")
  }

  // Function to generate IR for expressions
  def generateIRExpr(
      expr: Expr,
      tempTable: TempVarTable,
      paramTable: Option[IRParamTable]
  ): (List[IRInstr], IRAtom, TempVarTable) = expr match {

    // Handle integer expressions
    case IntExpr(value) => (Nil, IRInt(value), tempTable)

    // Handle boolean expressions
    case Bool(value) => (Nil, IRBool(value), tempTable)

    // Handle character expressions
    case Ch(value) => (Nil, IRChar(value), tempTable)

    // Handle string expressions by converting to a string label
    case Str(value) =>
      (
        Nil,
        getStringLabel(
          value.replace(DOUBLE_QUOTE_STRING, SLASH_DOUBLE_QUOTE_STRING)
        ),
        tempTable
      )

    // Handle pair literal expressions
    case PairLiteral => (Nil, IRNull, tempTable)

    // Handle identifier expressions
    case Ident(QualName(qn)) =>
      // Check if the identifier is in the parameter table
      paramTable.flatMap(_.lookupQualifiedName(qn)) match {
        case Some(irParam) => (Nil, irParam, tempTable) // Found in parameters
        case None          =>
          // Check if the identifier is in the temporary variable table
          tempTable.lookupQualifiedName(qn) match {
            case Some(temp) => (Nil, temp, tempTable) // Found in temp table
            case None       =>
              // Allocate a new temporary variable for this identifier
              val newTemp = tempTable.addTemp(qn)
              (Nil, newTemp, tempTable) // Return the new temp
          }
      }

    // Handle array indexing on the left side (load from array)
    case ArrayElem(baseExpr @ Ident(QualName(qn)), indices) =>
      // Determine the final type of the array element
      val finalType: SemType = SymbolTable.lookUpVar(qn).get match {
        case KnownType.Array(typ, dim) =>
          // Check if the dimension matches the number of indices
          if (dim == indices.length) {
            typ match {
              case KnownType.Array(t, _) =>
                t // Return the inner type of the array
              case t => t // Return the type
            }
          } else {
            KnownType.Array(
              typ,
              dim - indices.length
            ) // Adjust the type for dimensions
          }
        case t => t // Return type if not an array
      }

      // Allocate a new temporary variable for the array element
      val newTemp = tempTable.addAnonymousTemp(finalType)
      // Generate IR for the base expression of the array
      val (exprInstr, irAtom, tabL) =
        generateIRExpr(baseExpr, tempTable, paramTable)
      // Load the base array into IR
      val loadBaseArray = IRLoadArray(irAtom, tabL)
      val instrBuffer = ListBuffer[IRInstr]() // Buffer for instructions
      var tempVarTable = tabL // Update temp variable table

      // Determine how to load elements based on the type
      val finalLoad = finalType match {
        case KnownType.Array(_, _) | KnownType.Pair(_, _) | KnownType.String =>
          // For arrays, pairs, or strings, iterate through indices
          for (i <- 0 until indices.length) {
            val (instr, indexAtom, updatedTable) =
              generateIRExpr(indices(i), tempVarTable, paramTable)
            instr.foreach(instrBuffer += _) // Add instructions to buffer
            tempVarTable = updatedTable // Update temp variable table
            if (i == 0) {
              instrBuffer += loadBaseArray // Load base array for the first index
            }
            instrBuffer += IRArrLoad8(indexAtom) // Load the next index
          }
          val bringElementToStack = List(
            IRArrayPointerToStack(newTemp)
          ) // Bring element to stack
          instrBuffer.toList ++ bringElementToStack // Return loaded instructions

        case KnownType.Char =>
          // For character arrays, iterate through indices
          for (i <- 0 until indices.length) {
            val (instr, indexAtom, updatedTable) =
              generateIRExpr(indices(i), tempVarTable, paramTable)
            instr.foreach(instrBuffer += _) // Add instructions to buffer
            tempVarTable = updatedTable // Update temp variable table
            if (i == 0) {
              instrBuffer += loadBaseArray // Load base array for the first index
            }
            if (i != indices.length - 1) {
              instrBuffer += IRArrLoad8(indexAtom) // Load with 8-byte temp
            } else {
              instrBuffer += IRArrLoad1(indexAtom) // Load final character
            }
          }
          val bringElementToStack = List(
            IRCharToStack(newTemp)
          ) // Bring character to stack
          instrBuffer.toList ++ bringElementToStack // Return loaded instructions
        case _ =>
          // For other types, iterate through indices
          for (i <- 0 until indices.length) {
            val (instr, indexAtom, updatedTable) =
              generateIRExpr(indices(i), tempVarTable, paramTable)
            instr.foreach(instrBuffer += _) // Add instructions to buffer
            tempVarTable = updatedTable // Update temp variable table
            if (i == 0) {
              instrBuffer += loadBaseArray // Load base array for the first index
            }
            if (i != indices.length - 1) {
              instrBuffer += IRArrLoad8(indexAtom) // Load with 8-byte temp
            } else {
              instrBuffer += IRArrLoad4(indexAtom) // Load final value
            }
          }
          val bringElementToStack = List(
            IRArrayElementToStack(newTemp)
          ) // Bring element to stack
          instrBuffer.toList ++ bringElementToStack // Return loaded instructions
      }
      // Return the generated instructions and the new temp
      (exprInstr ++ finalLoad, newTemp, tempVarTable)

    // Handle unary operations
    case Not(e) => genUnaryOp(IROp.Not, e, tempTable, paramTable)
    case BNot(e) => genUnaryOp(IROp.BNot, e, tempTable, paramTable)
    case Neg(e) => genUnaryOp(IROp.Neg, e, tempTable, paramTable)
    case Len(e) => genUnaryOp(IROp.Len, e, tempTable, paramTable)
    case Ord(e) => genUnaryOp(IROp.Ord, e, tempTable, paramTable)
    case Chr(e) => genUnaryOp(IROp.Chr, e, tempTable, paramTable)

    // Handle binary operations
    case Add(l, r) => genBinaryOp(IROp.Add, l, r, tempTable, paramTable)
    case Sub(l, r) => genBinaryOp(IROp.Sub, l, r, tempTable, paramTable)
    case Mul(l, r) => genBinaryOp(IROp.Mul, l, r, tempTable, paramTable)
    case Div(l, r) => genBinaryOp(IROp.Div, l, r, tempTable, paramTable)
    case Mod(l, r) => genBinaryOp(IROp.Mod, l, r, tempTable, paramTable)
    case Gt(l, r)  => genBinaryOp(IROp.Gt, l, r, tempTable, paramTable)
    case Gte(l, r) => genBinaryOp(IROp.Gte, l, r, tempTable, paramTable)
    case Lt(l, r)  => genBinaryOp(IROp.Lt, l, r, tempTable, paramTable)
    case Lte(l, r) => genBinaryOp(IROp.Lte, l, r, tempTable, paramTable)
    case Eq(l, r)  => genBinaryOp(IROp.Eq, l, r, tempTable, paramTable)
    case Neq(l, r) => genBinaryOp(IROp.Neq, l, r, tempTable, paramTable)
    case And(l, r) => genBinaryOp(IROp.And, l, r, tempTable, paramTable)
    case Or(l, r)  => genBinaryOp(IROp.Or, l, r, tempTable, paramTable)
    case BAnd(l, r) => genBinaryOp(IROp.BAnd, l, r, tempTable, paramTable)
    case BOr(l, r)  => genBinaryOp(IROp.BOr, l, r, tempTable, paramTable)
    case BXor(l, r)  => genBinaryOp(IROp.BXor, l, r, tempTable, paramTable)

    // Handle unsupported expressions
    case _ => throw new RuntimeException(s"Unsupported expr : $expr")
  }

  // Helper function to generate IR for unary operations
  private def genUnaryOp(
      op: IROp,
      e: Expr,
      table: TempVarTable,
      paramTable: Option[IRParamTable]
  ): (List[IRInstr], IRAtom, TempVarTable) = {
    // Generate IR for the expression
    val (instrsE, atomE, tableE) = generateIRExpr(e, table, paramTable)
    // Allocate a new temporary variable for the result
    val newTemp = tableE.addAnonymousTemp(getSemTypeFromOp(op))
    // Create the unary operation instruction
    val newExpr = IRUnOp(op, atomE)
    // Create an assignment instruction for the temporary variable
    val newInstr = IRAssign(newTemp, newExpr)
    // Return the instructions and the new temporary variable
    (instrsE :+ newInstr, newTemp, tableE)
  }

  // Helper function to generate IR for binary operations
  private def genBinaryOp(
      op: IROp,
      left: Expr,
      right: Expr,
      table: TempVarTable,
      paramTable: Option[IRParamTable]
  ): (List[IRInstr], IRAtom, TempVarTable) = {
    // Generate IR for the left expression
    val (instrsL, atomL, tableL) = generateIRExpr(left, table, paramTable)
    // Generate IR for the right expression
    val (instrsR, atomR, tableR) = generateIRExpr(right, tableL, paramTable)
    // Allocate a new temporary variable for the result
    val newTemp = tableR.addAnonymousTemp(getSemTypeFromOp(op))
    // Create the binary operation instruction
    val newExpr = IRBinOp(op, atomL, atomR)
    // Create an assignment instruction for the temporary variable
    val newInstr = IRAssign(newTemp, newExpr)
    // Return the combined instructions and the new temporary variable
    (instrsL ++ instrsR :+ newInstr, newTemp, tableR)
  }

  // Helper function to determine the semantic type from an operation
  private def getSemTypeFromOp(op: IROp) = op match {
    // Integer operations return integer type
    case IROp.Add | IROp.Sub | IROp.Mul | IROp.Div | IROp.Mod | IROp.Len |
        IROp.Ord | IROp.Neg | IROp.BAnd | IROp.BOr | IROp.BXor | IROp.BNot =>
      KnownType.Int
    // Boolean operations return boolean type
    case IROp.Not | IROp.And | IROp.Or | IROp.Eq | IROp.Neq | IROp.Lt |
        IROp.Lte | IROp.Gt | IROp.Gte =>
      KnownType.Bool
    // Character operations return character type
    case IROp.Chr => KnownType.Char
  }
}