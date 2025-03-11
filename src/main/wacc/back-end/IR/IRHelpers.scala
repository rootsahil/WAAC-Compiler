package wacc
import ASTToIRGenerator.generateIRExpr

object IRHelpers {

  def extractName(expr: Expr): String = expr match {
    case Ident(StrName(s)) => s
    case Ident(QualName(qn)) =>
      val funcName = SymbolTable.lookUpFuncName(qn) match {
        case Some(n) => n
        case None    => qn
      }
      s"wacc_${funcName}_${qn}"
    // fallback if you want
    case _ => "<anon>"
  }

  def extractNameOperand(op: Operand): String = op match {

    // case IRString(fn) => fn

    case IRVar(qn) => s"func$qn"

    case IRTemp(id) => s"functionTemp$id"

    case _ => "<unknownFn>"
  }

  def extractQualifiedNameOrAllocate(expr: Expr): QualifiedName = expr match {
    case Ident(QualName(qn)) => qn
    case _ =>
      TempVarGenerator.newTemp()
  }

  def genUnaryOp(
      op: IROp,
      e: Expr,
      table: TempVarTable,
      paramTable: Option[IRParamTable]
  ): (List[IRInstr], IRAtom, TempVarTable) = {
    val (instrsE, atomE, tableE) = generateIRExpr(e, table, paramTable)
    val newTemp = tableE.addAnonymousTemp(getSemTypeFromOp(op))
    val newExpr = IRUnOp(op, atomE)
    val newInstr = IRAssign(newTemp, newExpr)
    (instrsE:+ newInstr, newTemp, tableE)
  }

  def genBinaryOp(
      op: IROp,
      left: Expr,
      right: Expr,
      table: TempVarTable,
      paramTable: Option[IRParamTable]
  ): (List[IRInstr], IRAtom, TempVarTable) = {
    val (instrsL, atomL, tableL) = generateIRExpr(left, table, paramTable)
    val (instrsR, atomR, tableR) = generateIRExpr(right, tableL, paramTable)
    val newTemp = tableR.addAnonymousTemp(getSemTypeFromOp(op))
    val newExpr = IRBinOp(op, atomL, atomR)
    val newInstr = IRAssign(newTemp, newExpr)
    (instrsL ++ instrsR :+ newInstr, newTemp, tableR)
  }

  def getSemTypeFromOp(op: IROp) = op match {
    case IROp.Add | IROp.Sub | IROp.Mul | IROp.Div | IROp.Mod | IROp.Len | IROp.Ord | IROp.Neg | IROp.BAnd | IROp.BOr | IROp.BXor | IROp.BNot => KnownType.Int
    case IROp.Not | IROp.And | IROp.Or | IROp.Eq | IROp.Neq | IROp.Lt | IROp.Lte | IROp.Gt | IROp.Gte => KnownType.Bool
    case IROp.Chr => KnownType.Char
  }

}
