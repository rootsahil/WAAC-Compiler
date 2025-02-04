package wacc

object TypeChecker {

  def checkTypeProgram(prog: Program): Unit = {
  }
  //  def checkTypeExpr(expr: Expr): Type = expr match {
    // Atoms
    // case IntExpr(_)       => IntType
    // case Bool(_)   => BoolType
    // case Ch(_)   => CharType
    // case Str(_) => StringType
    // TODO: case PairLiteral => 
    // case Variable(name)   => symbolTable.lookup(name).getOrElse(UnknownType)

    // Unary Operators
    // case UnaryOp(op, e) =>
    //     val exprType = typeCheckExpr(e, symbolTable)
    //     op match {
    //     case "-" if exprType == IntType  => IntType
    //     case "!" if exprType == BoolType => BoolType
    //     case "len" if exprType.isInstanceOf[ArrayType] => IntType
    //     case "ord" if exprType == CharType => IntType
    //     case "chr" if exprType == IntType  => CharType
    //     case _ =>
    //         println(s"Type Error: Unary operator '$op' cannot be applied to type $exprType")
    //         UnknownType
    //     }

    // Binary Operators
    // case BinaryOp(op, l, r) =>
    //     val leftType = typeCheckExpr(l, symbolTable)
    //     val rightType = typeCheckExpr(r, symbolTable)

    //     op match {
    //     case "+" | "-" | "*" | "/" | "%" if leftType == IntType && rightType == IntType => IntType
    //     case "&&" | "||" if leftType == BoolType && rightType == BoolType => BoolType
    //     case "==" | "!=" if leftType == rightType => BoolType
    //     case ">" | "<" | ">=" | "<=" if leftType == IntType && rightType == IntType => BoolType
    //     case _ =>
    //         println(s"Type Error: Binary operator '$op' cannot be applied to types $leftType and $rightType")
    //         UnknownType
    //     }

    // Default Case
    // case _ => 
    //     println(s"Type Error: Invalid expression: ${expr}") 
    //     UnknownType

}