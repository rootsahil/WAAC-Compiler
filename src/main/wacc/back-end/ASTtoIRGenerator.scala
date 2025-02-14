package wacc

object ASTToIRGenerator {

  // def generateIRProgram(program: Program): (List[IRInstr], TempVarTable) = {
    // val tempVarTable = new TempVarTable()
    
    // // Generate IR for functions
    // /val funcIRs = program.functions.flatMap(func => generateIRFunc(func, tempVarTable))
    
    // // Generate IR for main statement
    // val mainIR = generateIRStmt(program.stmt, tempVarTable)
    
    // // Return IR instructions + tempVarTable
    // (funcIRs ++ mainIR, tempVarTable)
  // }


  def generateIRExpr(
      expr: Expr,
      tempTable: TempVarTable
  ): (List[IRInstr], Operand, TempVarTable) = expr match {

    case IntExpr(value) =>
      // the result is just an immediate IRInt
      (Nil, IRInt(value), tempTable)

    case Bool(value) =>
      (Nil, IRBool(value), tempTable)

    case Ch(value) =>
      (Nil, IRChar(value), tempTable)

    case Str(value) =>
      (Nil, IRString(value), tempTable)

    case Ident(QualName(qn)) =>
      tempTable.getTemp(qn) match {
        case Some(temp) => (Nil, temp, tempTable)
        case None =>
          val newTemp = tempTable.addTemp(qn)
          (Nil, newTemp, tempTable)
      }

    // Unary Operators
    case Not(e) => genUnaryOp(IROp.Not, e, tempTable)
    case Neg(e) => genUnaryOp(IROp.Neg, e, tempTable)
    case Len(e) => genUnaryOp(IROp.Len, e, tempTable)
    case Ord(e) => genUnaryOp(IROp.Ord, e, tempTable)
    case Chr(e) => genUnaryOp(IROp.Chr, e, tempTable)

    // Binary Operators
    case Add(l, r) => genBinaryOp(IROp.Add, l, r, tempTable)
    case Sub(l, r) => genBinaryOp(IROp.Sub, l, r, tempTable)
    case Mul(l, r) => genBinaryOp(IROp.Mul, l, r, tempTable)
    case Div(l, r) => genBinaryOp(IROp.Div, l, r, tempTable)
    case Mod(l, r) => genBinaryOp(IROp.Mod, l, r, tempTable)
    case Gt(l, r)  => genBinaryOp(IROp.Gt, l, r, tempTable)
    case Gte(l, r) => genBinaryOp(IROp.Gte, l, r, tempTable)
    case Lt(l, r)  => genBinaryOp(IROp.Lt, l, r, tempTable)
    case Lte(l, r) => genBinaryOp(IROp.Lte, l, r, tempTable)
    case Eq(l, r)  => genBinaryOp(IROp.Eq, l, r, tempTable)
    case Neq(l, r) => genBinaryOp(IROp.Neq, l, r, tempTable)
    case And(l, r) => genBinaryOp(IROp.And, l, r, tempTable)
    case Or(l, r)  => genBinaryOp(IROp.Or, l, r, tempTable)

    case _ =>
      throw new UnsupportedOperationException(s"Unsupported expression: $expr")
  }

  private def genUnaryOp(
      op: IROp,
      e: Expr,
      table: TempVarTable
  ): (List[IRInstr], Operand, TempVarTable) = {
    val (instrsE, operandE, tableE) = generateIRExpr(e, table)

    val fresh = tableE.addAnonymousTemp()
    val irInstr = op match {
      case IROp.Not => IRNot(fresh, operandE)
      case IROp.Neg => IRNeg(fresh, operandE)
      case IROp.Len => IRLen(fresh, operandE)
      case IROp.Ord => IROrd(fresh, operandE)
      case IROp.Chr => IRChr(fresh, operandE)
      case _ =>
        throw new UnsupportedOperationException(s"Invalid unary op: $op")
    }
    (instrsE :+ irInstr, fresh, tableE)
  }

  private def genBinaryOp(
      op: IROp,
      left: Expr,
      right: Expr,
      table: TempVarTable
  ): (List[IRInstr], Operand, TempVarTable) = {

    val (instrsL, operandL, tableL) = generateIRExpr(left, table)
    val (instrsR, operandR, tableR) = generateIRExpr(right, tableL)

    val fresh = tableR.addAnonymousTemp()
    val irInstr = op match {
      case IROp.Add => IRAdd(fresh, operandL, operandR)
      case IROp.Sub => IRSub(fresh, operandL, operandR)
      case IROp.Mul => IRMul(fresh, operandL, operandR)
      case IROp.Div => IRDiv(fresh, operandL, operandR)
      case IROp.Mod => IRMod(fresh, operandL, operandR)
      case IROp.Gt  => IRGt(fresh, operandL, operandR)
      case IROp.Gte => IRGte(fresh, operandL, operandR)
      case IROp.Lt  => IRLt(fresh, operandL, operandR)
      case IROp.Lte => IRLte(fresh, operandL, operandR)
      case IROp.Eq  => IREq(fresh, operandL, operandR)
      case IROp.Neq => IRNeq(fresh, operandL, operandR)
      case IROp.And => IRAnd(fresh, operandL, operandR)
      case IROp.Or  => IROr(fresh, operandL, operandR)
      case _ =>
        throw new UnsupportedOperationException(s"Invalid binary op: $op")
    }
    (instrsL ++ instrsR :+ irInstr, fresh, tableR)
  }

  def generateIRRvalue(
      rvalue: Rvalue,
      tempTable: TempVarTable
  ): (List[IRInstr], Operand, TempVarTable) = rvalue match {

    case RvalueExpr(expr) =>
      generateIRExpr(expr, tempTable)

    case ArrayLiteral(exprs) =>
      val (elemInstrs, elemOperands, updatedTable) = exprs.foldLeft(
        (List.empty[IRInstr], List.empty[Operand], tempTable)
      ) { case ((accInstrs, accOps, accTable), e) =>
        val (i, op, t) = generateIRExpr(e, accTable)
        (accInstrs ++ i, accOps :+ op, t)
      }
      val freshArr = updatedTable.addAnonymousTemp()
      val allocInstr = IRArrayAlloc(freshArr, IRInt(exprs.size))
      val storeInstrs = elemOperands.zipWithIndex.map { case (op, i) =>
        IRArrayStore(freshArr, IRInt(i), op)
      }
      (elemInstrs ++ (allocInstr +: storeInstrs), freshArr, updatedTable)

    case NewPair(ex1, ex2) =>
      val (instrs1, op1, tab1) = generateIRExpr(ex1, tempTable)
      val (instrs2, op2, tab2) = generateIRExpr(ex2, tab1)
      val freshPair = tab2.addAnonymousTemp()
      val newPairInstr = IRNewPair(freshPair, op1, op2)
      (instrs1 ++ instrs2 :+ newPairInstr, freshPair, tab2)

    case PairElement(pe) =>
      generateIRPairElem(pe, tempTable)

    case FunctionCall(expr, params) =>
      val (instrsFn, opFn, tabFn) = generateIRExpr(expr, tempTable)
      val (paramInstrs, paramOps, tabParams) =
        params.foldLeft((List.empty[IRInstr], List.empty[Operand], tabFn)) {
          case ((accI, accOps, accT), p) =>
            val (pi, po, pt) = generateIRExpr(p, accT)
            (accI ++ pi, accOps :+ po, pt)
        }
      val freshRet = tabParams.addAnonymousTemp()
      val callInstr = IRCall(freshRet, opFn.toString, paramOps)
      (instrsFn ++ paramInstrs :+ callInstr, freshRet, tabParams)

    case _ =>
      throw new UnsupportedOperationException(s"Unsupported Rvalue: $rvalue")
  }

  def generateIRLvalue(
      lvalue: Lvalue,
      tempTable: TempVarTable
  ): (List[IRInstr], Operand, TempVarTable) = lvalue match {
    case LvalueIdent(expr) =>
      generateIRExpr(expr, tempTable)

    case LvalueArrayElem(expr) =>
      generateIRExpr(expr, tempTable)

    case LvaluePairElem(pe) =>
      generateIRPairElem(pe, tempTable)

    case _ =>
      throw new UnsupportedOperationException(s"Unsupported Lvalue: $lvalue")
  }

  def generateIRPairElem(
      pe: PairElem,
      tempTable: TempVarTable
  ): (List[IRInstr], Operand, TempVarTable) = pe match {
    case Fst(lv) =>
      val (lvInstrs, lvOp, lvTable) = generateIRLvalue(lv, tempTable)
      val freshElem = lvTable.addAnonymousTemp()
      val loadInstr = IRLoadFst(freshElem, lvOp)
      (lvInstrs :+ loadInstr, freshElem, lvTable)
    case Snd(lv) =>
      val (lvInstrs, lvOp, lvTable) = generateIRLvalue(lv, tempTable)
      val freshElem = lvTable.addAnonymousTemp()
      val loadInstr = IRLoadSnd(freshElem, lvOp)
      (lvInstrs :+ loadInstr, freshElem, lvTable)
  }

  def generateIRStmt(
      stmt: Stmt,
      tempTable: TempVarTable
  ): (List[IRInstr], TempVarTable) = stmt match {

    case Stmts(statements) =>
      statements.foldLeft((List[IRInstr](), tempTable)) {
        case ((accIR, accTable), s) =>
          val (stmtIR, updatedTable) = generateIRStmt(s, accTable)
          (accIR ++ stmtIR, updatedTable)
      }

    case SkipStmt =>
      (Nil, tempTable)

    case ReturnStmt(expr) =>
      val (exprInstrs, finalOp, updatedTable) = generateIRExpr(expr, tempTable)
      val retInstr = IRReturn(finalOp)
      (exprInstrs :+ retInstr, updatedTable)

    case ExitStmt(expr) =>
      val (exprInstrs, finalOp, updatedTable) = generateIRExpr(expr, tempTable)
      val exitInstr = IRExit(finalOp)
      (exprInstrs :+ exitInstr, updatedTable)

    case VarDeclStmt(_, Ident(QualName(name)), rvalue) =>
      val (rvInstrs, rvOp, tab1) = generateIRRvalue(rvalue, tempTable)

      val newTemp = tab1.addTemp(name)

      val assignInstr = IRAssign(newTemp, rvOp)
      (rvInstrs :+ assignInstr, tab1)

    case AssignmentStmt(lhs, rhs) =>
      val (rvInstrs, rvOp, tabR) = generateIRRvalue(rhs, tempTable)

      val (lvInstrs, lvOp, tabL) = generateIRLvalue(lhs, tabR)

      val assignInstr = IRAssign(lvOp, rvOp)
      (rvInstrs ++ lvInstrs :+ assignInstr, tabL)

    case ReadStmt(value) =>
      val (lvInstrs, lvOp, tabL) = generateIRLvalue(value, tempTable)
      val readInstr = IRRead(lvOp)
      (lvInstrs :+ readInstr, tabL)

    case FreeStmt(expr) =>
      val (exprInstrs, finalOp, updatedTable) = generateIRExpr(expr, tempTable)
      val freeInstr = IRFree(finalOp)
      (exprInstrs :+ freeInstr, updatedTable)

    case PrintStmt(expr) =>
      val (exprInstrs, finalOp, tabE) = generateIRExpr(expr, tempTable)
      val printInstr = IRPrint(finalOp)
      (exprInstrs :+ printInstr, tabE)

    case PrintlnStmt(expr) =>
      val (exprInstrs, finalOp, tabE) = generateIRExpr(expr, tempTable)
      val printInstr = IRPrint(finalOp)
      val newlineInstr = IRPrint(IRString("\n"))
      (exprInstrs ++ List(printInstr, newlineInstr), tabE)

    case IfStmt(cond, thenBranch, elseBranch) =>
      val (condInstrs, condOp, tabC) = generateIRExpr(cond, tempTable)
      // We generate two fresh labels
      val labelThen = IRLabel(genLabelName("if_then"))
      val labelElse = IRLabel(genLabelName("if_else"))
      val labelEnd = IRLabel(genLabelName("if_end"))

      //   <condInstrs...>
      //   IRJumpZero(condOp, labelElse)
      //   <then IR>
      //   IRJump(labelEnd)
      // labelElse:
      //   <else IR>
      // labelEnd:

      val jumpZero = IRJumpZero(condOp, labelElse.label)
      val (thenIR, tabThen) = generateIRStmt(thenBranch, tabC)
      val jumpEnd = IRJump(labelEnd.label)
      val (elseIR, tabElse) = generateIRStmt(elseBranch, tabThen)
      (
        condInstrs ++
          List(jumpZero) ++
          thenIR ++
          List(jumpEnd, labelElse) ++
          elseIR ++
          List(labelEnd),
        tabElse
      )

    case WhileStmt(cond, body) =>
      // three fresh labels
      val labelCond = IRLabel(genLabelName("while_cond"))
      val labelBody = IRLabel(genLabelName("while_body"))
      val labelEnd = IRLabel(genLabelName("while_end"))

      //   labelCond:
      //     <condInstr>
      //     IRJumpZero(condOp, labelEnd)
      //   labelBody:
      //     <bodyIR>
      //     IRJump(labelCond)
      //   labelEnd:
      //

      val (condInstrs, condOp, tabC) = generateIRExpr(cond, tempTable)
      val (bodyIR, tabB) = generateIRStmt(body, tabC)

      val jumpZero = IRJumpZero(condOp, labelEnd.label)
      val jumpCond = IRJump(labelCond.label)

      (
        List(labelCond) ++
          condInstrs ++
          List(jumpZero, labelBody) ++
          bodyIR ++
          List(jumpCond, labelEnd),
        tabB
      )

    case BlockStmt(st) =>
      generateIRStmt(st, tempTable)
  }

  private var labelCounter = 0
  private def genLabelName(prefix: String): String = {
    labelCounter += 1
    s"${prefix}_$labelCounter"
  }
}
