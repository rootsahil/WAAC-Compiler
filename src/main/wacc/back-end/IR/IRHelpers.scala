package wacc

object IRHelpers {

  def extractName(expr: Expr): String = expr match {
    case Ident(StrName(s))   => s
    case Ident(QualName(qn)) =>
      val funcName = SymbolTable.lookUpFuncName(qn) match {
        case Some(n) => n
        case None => qn
      }
      s"wacc_$funcName"
    // fallback if you want
    case _ => "<anon>"
  }

  def extractNameOperand(op: Operand): String = op match {

    // case IRString(fn) => fn

    case IRVar(qn)    => s"func$qn"

   
    case IRTemp(id)   => s"functionTemp$id"

    
    case _ => "<unknownFn>"
  }

 
  def extractQualifiedNameOrAllocate(expr: Expr): QualifiedName = expr match {
    case Ident(QualName(qn)) => qn
    case _ =>

    TempVarGenerator.newTemp()
  }

}
