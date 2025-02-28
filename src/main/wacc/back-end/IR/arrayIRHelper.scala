package wacc
import ASTToIRGenerator.generateIRExpr
import scala.collection.mutable.ListBuffer


object ArrayIRHelper{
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
      case KnownType.Array(KnownType.Pair(_, _), _) => ERROR_EXIT_CODE
      case KnownType.Array(KnownType.Char, dim) => ZERO_DIM
      case KnownType.Array(KnownType.String, _)     => ERROR_EXIT_CODE
      case KnownType.String => ZERO_DIM
      case KnownType.Array(_, dim) => dim
      case t => ERROR_EXIT_CODE
      }
    val (instr, temp, newTable) =  arrayDim match {
        case ERROR_EXIT_CODE => allocateMDArray(exprs, table)
        case ZERO_DIM => allocateStringArray(exprs, table, paramTable)
        case ONE_DIM => allocate1DArray(exprs, table, paramTable)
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
      case ZERO_DIM => 
        allocateEmptyArray(tempTable)
      case ONE_DIM => 
        allocate1DArray(exprs, tempTable, paramTable)
      case _ => 
        allocateMDArray(exprs, tempTable)
    }
  }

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
        }
      val freshArr = updatedTable.addAnonymousTemp(?)
      val allocInstr = IRArrayAlloc(freshArr, exprs.size, ArrayDimensionType.ONE_DIMENSION)
      val storeInstrs = elemOperands.zipWithIndex.map { case (op, i) =>
        IRArrayInit(freshArr, i, op.asInstanceOf[IRAtom], ArrayDimensionType.ONE_DIMENSION)
      }
      (elemInstrs ++ (allocInstr +: storeInstrs), freshArr, updatedTable)
  }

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
    }
    false
  }

  def allocateMDArray(exprs: List[Expr], table: TempVarTable): (List[IRInstr], IRTemp, TempVarTable) = {
    // e.g.  array + store each eleme,nt
      val freshArr = table.addAnonymousTemp(?)
      val allocInstr = List(IRArrayAlloc(freshArr, exprs.size, ArrayDimensionType.MULTI_DIMENSION))
      val elemInstrs = ListBuffer[IRInstr]()
      var index = ZERO_DIM

      exprs.foreach {
        case Ident(QualName(name)) =>
          val tempVar = table.addTemp(name)
          elemInstrs += IRArrayInit(freshArr, index, tempVar, ArrayDimensionType.MULTI_DIMENSION)
          index += 1
        case PairLiteral =>
          elemInstrs += IRArrayInit(freshArr, index, IRNull, ArrayDimensionType.MULTI_DIMENSION)
          index += 1   
        case Str(v) =>       
          val stringLabel = stringTable.getStringLabel(v)
          elemInstrs += IRArrayInit(freshArr, index, stringLabel, ArrayDimensionType.MULTI_DIMENSION)
          index += 1
        case _ => 
          throw new RuntimeException(s"Invalid expression in multidimensional array")
      }

      (allocInstr ++ elemInstrs.toList, freshArr, table)
    }

  def allocateEmptyArray(table: TempVarTable): (List[IRInstr], IRTemp, TempVarTable) = {
    val newTemp = table.addAnonymousTemp(?)
    val allocateEmptyArray = IRArrayAlloc(newTemp, 0, ArrayDimensionType.EMPTY_ARRAY)
    (List(allocateEmptyArray), newTemp, table)
  }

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
    val allocInstr = IRArrayAlloc(freshArr, exprs.size, ArrayDimensionType.STRING_TYPE_ARRAY)
    val storeInstrs = elemOperands.zipWithIndex.map { case (op, i) =>
      IRArrayInit(freshArr, i, op.asInstanceOf[IRAtom], ArrayDimensionType.ONE_DIMENSION) // r$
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
}