package wacc
import ASTToIRGenerator.generateIRExpr
import scala.collection.mutable.ListBuffer


object ArrayIRHelper{
<<<<<<< HEAD
  // note that the type of the IRAtom returned from these allocated arrays 
  // don't have correct types yet 
  def arrayAssignment(
    qName: QualifiedName, 
    exprs: List[Expr], 
    table: TempVarTable,
    paramTable: Option[IRParamTable]
    ): (List[IRInstr], TempVarTable) = {
    val tempVar = table.addTemp(qName) 
    val arrayDim = SymbolTable.lookUpVar(qName).get match {
      case KnownType.Array(KnownType.Pair(_, _), _) => -1
      case KnownType.Array(KnownType.Char, dim) => 0
      case KnownType.String        => 0
      case KnownType.Array(_, dim) => dim
      }
    val (instr, temp, newTable) =  arrayDim match {
        case -1 => allocateMDArray(exprs, table)
        case 0 => allocateStringArray(exprs, table, paramTable)
        case 1 => allocate1DArray(exprs, table, paramTable)
        case _ => allocateMDArray(exprs, table) 
      }
    val assignInstr = IRAssign(tempVar, temp)
    (instr :+ assignInstr, newTable)
  }

  def allocateArray(exprs: List[Expr], tempTable: TempVarTable, paramTable: Option[IRParamTable]
  ): (List[IRInstr], IRTemp, TempVarTable) = {
    if (checkIfArraysOfPairs(exprs, tempTable)) return allocateMDArray(exprs, tempTable)
    val length = exprs.length 
    length match {
      case 0 => 
        allocateEmptyArray(tempTable)
      case 1 => 
        allocate1DArray(exprs, tempTable, paramTable)
      case _ => 
        allocateMDArray(exprs, tempTable)
    }
  }

  private def checkIfArraysOfPairs(exprs: List[Expr], tempTable: TempVarTable
  ): Boolean = {
    if (exprs.nonEmpty) {
      val firstElem = exprs.head
      if (firstElem == PairLiteral) then return true
      firstElem match {
        case Ident(QualName(qn)) => 
          SymbolTable.lookUpVar(qn).get match {
            case KnownType.Pair(_, _) => return true
            case _ => 
          }
=======
    // note that the type of the IRAtom returned from these allocated arrays 
    // don't have correct types yet 
    def arrayAssignment(
      qName: QualifiedName, 
      exprs: List[Expr], 
      table: TempVarTable,
      paramTable: Option[IRParamTable]
      ): (List[IRInstr], TempVarTable) = {
      val tempVar = table.addTemp(qName) 
      val arrayDim = SymbolTable.lookUpVar(qName).get match {
        case KnownType.Array(KnownType.Pair(_, _), _) => -1
        case KnownType.Array(KnownType.Char, dim) => 0
        case KnownType.Array(KnownType.String, _)     => -1 
        case KnownType.Array(_, dim) => dim
        }
      val (instr, temp, newTable) =  arrayDim match {
          case -1 => allocateMDArray(exprs, table)
          case 0 => allocateStringArray(exprs, table, paramTable)
          case 1 => allocate1DArray(exprs, table, paramTable)
          case _ => allocateMDArray(exprs, table) 
        }
      val assignInstr = IRAssign(tempVar, temp)
      (instr :+ assignInstr, newTable)
    }

    def allocateArray(exprs: List[Expr], tempTable: TempVarTable, paramTable: Option[IRParamTable]
    ): (List[IRInstr], IRTemp, TempVarTable) = {
      if (checkIfArraysOfPairsOrString(exprs, tempTable)) return allocateMDArray(exprs, tempTable)
      val length = exprs.length 
      length match {
        case 0 => 
          allocateEmptyArray(tempTable)
        case 1 => 
          allocate1DArray(exprs, tempTable, paramTable)
>>>>>>> be5e4aa ([KH, SR] feat: array of string)
        case _ => 
      }
    }
    false
  }

<<<<<<< HEAD
  // creation of array 
  def allocate1DArray(
    exprs: List[Expr], 
    tempTable: TempVarTable, 
    paramTable: Option[IRParamTable]): (List[IRInstr], IRTemp, TempVarTable) = {
  // e.g. allocate array + store each element
    val (elemInstrs, elemOperands, updatedTable) =
      exprs.foldLeft((List.empty[IRInstr], List.empty[Operand], tempTable)) {
        case ((accI, accOps, accT), e) =>
          val (i, op, t) = generateIRExpr(e, accT, paramTable)
          (accI ++ i, accOps :+ op, t)
=======
    private def checkIfArraysOfPairsOrString(exprs: List[Expr], tempTable: TempVarTable
    ): Boolean = {
      if (exprs.nonEmpty) {
        val firstElem = exprs.head
        if (firstElem == PairLiteral) then return true
        firstElem match {
          case Ident(QualName(qn)) => 
            SymbolTable.lookUpVar(qn).get match {
              case KnownType.Pair(_, _) => return true
              case KnownType.String     => return true
              case _ => 
            }
          case _ => 
        }
>>>>>>> be5e4aa ([KH, SR] feat: array of string)
      }
    val freshArr = updatedTable.addAnonymousTemp(?)
    val allocInstr = IRArrayAlloc1D(freshArr, exprs.size)
    val storeInstrs = elemOperands.zipWithIndex.map { case (op, i) =>
      IRArrayInit1D(freshArr, i, op.asInstanceOf[IRAtom])
    }
    (elemInstrs ++ (allocInstr +: storeInstrs), freshArr, updatedTable)
  }

  def allocateMDArray(exprs: List[Expr], table: TempVarTable): (List[IRInstr], IRTemp, TempVarTable) = {
    // e.g.  array + store each eleme,nt
      val freshArr = table.addAnonymousTemp(?)
      val allocInstr = List(IRArrayAllocMD(freshArr, exprs.size))
      val elemInstrs = ListBuffer[IRInstr]()
      var index = 0 

      exprs.foreach {
        case Ident(QualName(name)) =>
          val tempVar = table.addTemp(name)
          elemInstrs += IRArrayInitMD(freshArr, index, tempVar)
          index += 1
<<<<<<< HEAD
        case PairLiteral =>
          IRArrayInitMD(freshArr, index, IRNull)
=======
        case IRNull =>
          elemInstrs += IRArrayInitMD(freshArr, index, IRNull)
          index += 1
        case Str(v) =>
        
          val stringLabel = stringTable.getStringLabel(v)
          elemInstrs += IRArrayInitMD(freshArr, index, stringLabel)
          index += 1
>>>>>>> be5e4aa ([KH, SR] feat: array of string)
        case _ => 
          throw new RuntimeException(s"Invalid expression in multidimensional array")
      }

      (allocInstr ++ elemInstrs.toList, freshArr, table)
    }

  def allocateEmptyArray(table: TempVarTable): (List[IRInstr], IRTemp, TempVarTable) = {
    val newTemp = table.addAnonymousTemp(?)
    val allocateEmptyArray = IREmptyArrayAllocation(newTemp)
    (List(allocateEmptyArray), newTemp, table)
  }

<<<<<<< HEAD
  def allocateStringArray(
    exprs: List[Expr], 
  tempTable: TempVarTable, 
  paramTable: Option[IRParamTable]): (List[IRInstr], IRTemp, TempVarTable) = {
  // e.g. allocate array + store each element
    val (elemInstrs, elemOperands, updatedTable) =
      exprs.foldLeft((List.empty[IRInstr], List.empty[Operand], tempTable)) {
        case ((accI, accOps, accT), e) =>
          val (i, op, t) = generateIRExpr(e, accT, paramTable)
          (accI ++ i, accOps :+ op, t)
=======
    def allocateStringArray(
      exprs: List[Expr], 
    tempTable: TempVarTable, 
    paramTable: Option[IRParamTable]): (List[IRInstr], IRTemp, TempVarTable) = {
    // e.g. allocate array + store each element
      val (elemInstrs, elemOperands, updatedTable) =
        exprs.foldLeft((List.empty[IRInstr], List.empty[Operand], tempTable)) {
          case ((accI, accOps, accT), e) =>
            val (i, op, t) = generateIRExpr(e, accT, paramTable)
            (accI ++ i, accOps :+ op, t)
        }
      val freshArr = updatedTable.addAnonymousTemp(?)
      val allocInstr = IRArrayAllocString(freshArr, exprs.size)
      val storeInstrs = elemOperands.zipWithIndex.map { case (op, i) =>
        IRArrayInitChar(freshArr, i, op.asInstanceOf[IRAtom])
>>>>>>> be5e4aa ([KH, SR] feat: array of string)
      }
    val freshArr = updatedTable.addAnonymousTemp(?)
    val allocInstr = IRArrayAllocString(freshArr, exprs.size)
    val storeInstrs = elemOperands.zipWithIndex.map { case (op, i) =>
      IRArrayInitString(freshArr, i, op.asInstanceOf[IRAtom])
    }
    (elemInstrs ++ (allocInstr +: storeInstrs), freshArr, updatedTable)
  }

  def emptyArrayAssignment(
    qName: QualifiedName,  
    table: TempVarTable
    ): (List[IRInstr], TempVarTable) = {
    val tempVar = table.addTemp(qName) 
    val (allocateInstr, newTemp, updatedTable) = allocateEmptyArray(table) 
    val assignInstr = List(IRAssign(tempVar, newTemp))
    (allocateInstr ++ assignInstr, updatedTable)
  }

  // load the address of the element to a certain reg
  // return the address of at the index of that array
  // def loadArrayElem(
  //   base: Expr, 
  //   indices: List[Expr],
  //   table: TempVarTable
  // ): (List[IRInstr], TempVarTable) = {

  //   // Get base array address
  //   val (exprInstr, irAtom, updatedTable) = generateIRExpr(base, table)
  //   val baseArrayAddr = IRLoadArray(irAtom, table)
  //   val instrBuffer = ListBuffer[IRInstr]()
  //   var tempVarTable = table

  //   // Iterate through indices and generate instructions
  //   for (i <- 0 until indices.length)  {
  //     val (instr, indexAtom, updatedTable) = generateIRExpr(indices(i), tempVarTable)
  //     instr.foreach(instrBuffer += _) 
  //     tempVarTable = updatedTable
  //     if (i != indices.length - 1) {
  //       instrBuffer += IRArrLoad8(indexAtom)
  //     } 
  //   }
  //   // Combine all instructions
  //   (exprInstr ++ List(baseArrayAddr) ++ instrBuffer.toList, tempVarTable) 
  // }

}