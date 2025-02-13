package wacc 

object ASTToIRGenerator {

    /** Convert an expression to TAC IR */
   def generateIRExpr(expr: Expr, tempTable: TempVarTable): 
                     (Operand, TempVarTable) = expr match {
        // atoms are directly converted
        case IntExpr(value) => (IRInt(value), tempTable)
        case Bool(value)    => (IRBool(value), tempTable)
        case Ch(value)      => (IRChar(value), tempTable)
        case Str(value)     => (IRString(value), tempTable) 

        // ident gets a temp value 
        case Ident(QualName(qname)) =>
            tempTable.getTemp(qname) match {
            case Some(temp) => (temp, tempTable) // Variable already exists
            case None =>
                val newTemp = tempTable.addTemp(qname) // Allocate new temp
                (newTemp, tempTable)
        }
        // unary operator operands 
        case Not(e) => unaryOpIRGenHelper(IROp.Not, e, tempTable)
        case Neg(e) => unaryOpIRGenHelper(IROp.Neg, e, tempTable)
        case Len(e) => unaryOpIRGenHelper(IROp.Len, e, tempTable)
        case Ord(e) => unaryOpIRGenHelper(IROp.Ord, e, tempTable) 
        case Chr(e) => unaryOpIRGenHelper(IROp.Chr, e, tempTable)
        
        // binary operators operands
        case Add(left, right) => binaryOpIRGenHelper(IROp.Add, left, right, tempTable)
        case Sub(left, right) => binaryOpIRGenHelper(IROp.Sub, left, right, tempTable)
        case Mul(left, right) => binaryOpIRGenHelper(IROp.Mul, left, right, tempTable)
        case Div(left, right) => binaryOpIRGenHelper(IROp.Div, left, right, tempTable)
        case Mod(left, right) => binaryOpIRGenHelper(IROp.Mod, left, right, tempTable)
        case Gt(left, right)  => binaryOpIRGenHelper(IROp.Gt, left, right, tempTable)
        case Gte(left, right) => binaryOpIRGenHelper(IROp.Gte, left, right, tempTable)
        case Lt(left, right)  => binaryOpIRGenHelper(IROp.Lt, left, right, tempTable)
        case Lte(left, right) => binaryOpIRGenHelper(IROp.Lte, left, right, tempTable)
        case Eq(left, right)  => binaryOpIRGenHelper(IROp.Eq, left, right, tempTable)
        case Neq(left, right) => binaryOpIRGenHelper(IROp.Neq, left, right, tempTable)
        case And(left, right) => binaryOpIRGenHelper(IROp.And, left, right, tempTable)
        case Or(left, right)  => binaryOpIRGenHelper(IROp.Or, left, right, tempTable)
        case _ =>
            throw new UnsupportedOperationException(s"Unsupported expression: $expr")
    }
    private def binaryOpIRGenHelper(op: IROp, left: Expr, 
                                    right: Expr, table: TempVarTable): (Operand, TempVarTable) = {
            val (leftOp, tempTable1) = generateIRExpr(left, table)
            val (rightOp, tempTable2) = generateIRExpr(right, tempTable1)
            (IRBinaryOp(op, leftOp, rightOp), tempTable2)
        }
    private def unaryOpIRGenHelper(op: IROp, e: Expr, 
                                    table: TempVarTable): (Operand, TempVarTable) = {
            val (operand, tempTable1) = generateIRExpr(e, table)
            (IRUnaryOp(op, operand), tempTable1)
        }

    def generateIRStmt(stmt: Stmt, tempTable: TempVarTable): 
        (List[IRInstr], TempVarTable) = stmt match {

        /** List of Statements */
        case Stmts(statements) =>
            statements.foldLeft((List[IRInstr](), tempTable)) { 
                case ((accIR, accTable), stmt) =>
                val (stmtIR, updatedTable) = generateIRStmt(stmt, accTable)
                (accIR ++ stmtIR, updatedTable)
            }
        /** Skip Statement */
        case SkipStmt =>
            (List(), tempTable)
        
        case ReturnStmt(expr) =>
            val (finalOp, updatedTable) = generateIRExpr(expr, tempTable)
            (List(IRReturn(finalOp)), updatedTable)

        case ExitStmt(expr) =>
            val (finalOp, updatedTable) = generateIRExpr(expr, tempTable)
            (List(IRExit(finalOp)), updatedTable)
        
        case VarDeclStmt(_, Ident(QualName(name)), rvalue) =>
            val (instrs, finalOp, updatedTable) = generateIRRvalue(rvalue, tempTable)
            val newTemp = updatedTable.addTemp(name)
            (instrs :+ IRAssign(newTemp, finalOp), updatedTable)

        /** Unsupported Cases */
        case _ =>
            throw new UnsupportedOperationException(s"Unsupported statement: $stmt")
}
    def generateIRRvalue(rvalue: Rvalue, tempTable: TempVarTable): 
        (List[IRInstr], Operand, TempVarTable) = rvalue match {

        /** Simple Expression - Directly Returns an Operand */
        case RvalueExpr(expr) =>
            val (exprOp, updatedTable) = generateIRExpr(expr, tempTable)
            (List(), exprOp, updatedTable)
        case ArrayLiteral(exprs) => ???
        case FunctionCall(expr, params) => ???
        case NewPair(ex1, ex2) => ???
        case PairElement(pe) => generateIRPairElem(pe, tempTable)
        case _ => throw new UnsupportedOperationException(s"Unsupported rvalue: $rvalue")

    }

    def generateIRLvalue(lvalue: Lvalue, tempTable: TempVarTable): 
        (List[IRInstr], Operand, TempVarTable) = lvalue match {

        /** Simple Expression - Directly Returns an Operand */
        case LvalueIdent(expr) => 
            val (exprOp, updatedTable) = generateIRExpr(expr, tempTable)
            (List(), exprOp, updatedTable)
        case LvalueArrayElem(expr) =>
            val (exprOp, updatedTable) = generateIRExpr(expr, tempTable)
            (List(), exprOp, updatedTable)
        case LvaluePairElem(pe) => generateIRPairElem(pe, tempTable)
        case _ => throw new UnsupportedOperationException(s"Unsupported lvalue: $lvalue")

    }
    
    def generateIRPairElem(pe: PairElem, tempTable: TempVarTable): 
        (List[IRInstr], Operand, TempVarTable) = pe match {
            case Fst(lv) => generateIRLvalue(lv, tempTable)
            case Snd(lv) => generateIRLvalue(lv, tempTable)
        }
}
