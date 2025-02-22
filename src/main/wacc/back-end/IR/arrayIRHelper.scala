package wacc

object ArrayIRHelper{
    def generateIRArrayElemAsExpr(
      baseExpr: Expr,
      indices: List[Expr],
      table: TempVarTable
  ): (List[IRInstr], IRTemp, TempVarTable) = {
    val (arrInstrs, arrOp, tab1) = generateIRExpr(baseExpr, table)
    val (idxInstrs, idxOp, tab2) = generateIRExpr(indices.head, tab1)

    val resultTemp = tab2.addAnonymousTemp(KnownType.Int)
    val accessInstr = IRArrayAccess(resultTemp, baseOp, indexOps)
    (baseInstrs ++ indexInstrs :+ accessInstr, resultTemp, tab2)
    // val fresh = tab2.addAnonymousTemp(?)
    // val load  = IRArrayLoad(fresh, arrOp, idxOp)
    // (arrInstrs ++ idxInstrs :+ load, fresh, tab2)
  }
    // creation of array 
    def arrayLiteralAsRValue(exprs: List[Expr]):  = {
    // e.g. allocate array + store each element
      val (elemInstrs, elemOperands, updatedTable) =
        exprs.foldLeft((List.empty[IRInstr], List.empty[Operand], tempTable)) {
          case ((accI, accOps, accT), e) =>
            val (i, op, t) = generateIRExpr(e, accT)
            (accI ++ i, accOps :+ op, t)
        }
      val freshArr = updatedTable.addAnonymousTemp(?)
      val allocInstr = IRArrayAlloc(freshArr, exprs.size)
      val storeInstrs = elemOperands.zipWithIndex.map { case (op, i) =>
        IRArrayStore(freshArr, i, op)
      }
      (elemInstrs ++ (allocInstr +: storeInstrs), freshArr, updatedTable)
    }

     def generateIRArrayElemAsLvalue(
      baseExpr: Expr,
      indices: List[Expr],
      table: TempVarTable
    ): (List[IRInstr], Operand, TempVarTable) = {
        val (arrInstrs, arrOp, tab1) = generateIRExpr(baseExpr, table)
        val (idxInstrs, idxOp, tab2) = generateIRExpr(indices.head, tab1)
        // Return an IRArrayLocation as the "operand"
        val arrLoc = IRArrayLocation(arrOp, idxOp)
        (arrInstrs ++ idxInstrs, arrLoc, tab2)
    }
}