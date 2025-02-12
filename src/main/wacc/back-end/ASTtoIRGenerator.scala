package wacc 

object ASTToIRGenerator {

    /** Convert an expression to TAC IR */
   def generateIRExpr(expr: Expr, tempTable: TempVarTable): Operand = expr match {
        // atoms are directly converted
        case IntExpr(value) => IRInt(value)
        case Bool(value)    => IRBool(value)
        case Ch(value)      => IRChar(value)
        case Str(value)     => IRString(value)

        // ident gets a temp value 
        case Ident(QualName(qname)) =>
            tempTable.getTemp(qname).getOrElse {
                val newTemp: IRTemp = tempTable.addTemp(qname)
                newTemp
            }
        // unary operator operands 
        case Not(e) => IRUnaryOp(IROp.Not, generateIRExpr(e, tempTable)) 
        case Neg(e) => IRUnaryOp(IROp.Neg, generateIRExpr(e, tempTable)) 
        case Len(e) => IRUnaryOp(IROp.Len, generateIRExpr(e, tempTable)) 
        case Ord(e) => IRUnaryOp(IROp.Ord, generateIRExpr(e, tempTable)) 
        case Chr(e) => IRUnaryOp(IROp.Chr, generateIRExpr(e, tempTable)) 
        
        // binary operators operands
        case Add(left, right) => IRBinaryOp(IROp.Add, 
                                            generateIRExpr(left, tempTable), 
                                            generateIRExpr(right, tempTable))
        case Sub(left, right) => IRBinaryOp(IROp.Sub, 
                                            generateIRExpr(left, tempTable), 
                                            generateIRExpr(right, tempTable))
        case Mul(left, right) => IRBinaryOp(IROp.Mul, 
                                            generateIRExpr(left, tempTable), 
                                            generateIRExpr(right, tempTable))
        case Div(left, right) => IRBinaryOp(IROp.Div, 
                                            generateIRExpr(left, tempTable), 
                                            generateIRExpr(right, tempTable))
        case Mod(left, right) => IRBinaryOp(IROp.Mod, 
                                            generateIRExpr(left, tempTable), 
                                            generateIRExpr(right, tempTable))
        case Gt(left, right) => IRBinaryOp(IROp.Gt, 
                                            generateIRExpr(left, tempTable), 
                                            generateIRExpr(right, tempTable))
        case Gte(left, right) => IRBinaryOp(IROp.Gte, 
                                            generateIRExpr(left, tempTable), 
                                            generateIRExpr(right, tempTable))
        case Lt(left, right) => IRBinaryOp(IROp.Lt, 
                                            generateIRExpr(left, tempTable), 
                                            generateIRExpr(right, tempTable))
        case Lte(left, right) => IRBinaryOp(IROp.Lte, 
                                            generateIRExpr(left, tempTable), 
                                            generateIRExpr(right, tempTable))
        case Eq(left, right)  => IRBinaryOp(IROp.Eq, 
                                            generateIRExpr(left, tempTable), 
                                            generateIRExpr(right, tempTable))
        case Neq(left, right) => IRBinaryOp(IROp.Neq, 
                                            generateIRExpr(left, tempTable), 
                                            generateIRExpr(right, tempTable))
        case And(left, right) => IRBinaryOp(IROp.And, 
                                            generateIRExpr(left, tempTable), 
                                            generateIRExpr(right, tempTable))
        case Or(left, right)  => IRBinaryOp(IROp.Or, 
                                            generateIRExpr(left, tempTable), 
                                            generateIRExpr(right, tempTable))

        case _ =>
            throw new UnsupportedOperationException(s"Unsupported expression: $expr")
    }

}
