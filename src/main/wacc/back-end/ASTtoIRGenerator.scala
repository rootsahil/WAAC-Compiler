package wacc

object ASTToIRGenerator {

  import IRHelpers._


  def generateIRProgram(program: Program): (List[IRInstr], TempVarTable) = {
    val tempVarTable = new TempVarTable()

    // 1) convert each function
    val funcIRs = program.functions.flatMap(fn => generateIRFunc(fn))

    // 2) Convert the main body statement
    val (mainIR, finalTable) = generateIRStmt(program.stmt, tempVarTable)

    (funcIRs ++ mainIR, finalTable)
  }

  private def generateIRFunc(func: Func): List[IRInstr] = {

    val table = new TempVarTable()


    val fnName = extractName(func.ident)

    val paramTemps: List[IRVar] = func.params.map { param =>
      val qn = extractQualifiedNameOrAllocate(param.ident)
      val t  = table.addTemp(qn)
      IRVar(qn)
    }

    val (bodyIR, _) = generateIRStmt(func.stmt, table)

    List(IRFuncDef(fnName, paramTemps, bodyIR))
  }

  def generateIRStmt(stmt: Stmt, tempTable: TempVarTable
  ): (List[IRInstr], TempVarTable) = stmt match {

    // multiple statements 
    case Stmts(stmts) =>
      stmts.foldLeft((List.empty[IRInstr], tempTable)) {
        case ((accIR, accT), s) =>
          val (thisIR, nextT) = generateIRStmt(s, accT)
          (accIR ++ thisIR, nextT)
      }

    // skip
    case SkipStmt =>
      (Nil, tempTable)

    // var-declaration: e.g. int x = ...
    case VarDeclStmt(_, Ident(QualName(name)), rv) =>
      val (rvInstrs, rvOp, tab1) = generateIRRvalue(rv, tempTable)
      // allocate a new temp for this variable
      val newTemp = tab1.addTemp(name)
      val assignInstr = IRAssign(newTemp, rvOp)
      (rvInstrs :+ assignInstr, tab1)

    // x = e, or arr[i] = e, or fst p = e, etc.
    case AssignmentStmt(lhs, rhs) =>
      val (rhsInstrs, rhsOp, tabR) = generateIRRvalue(rhs, tempTable)
      // LHS could be LvalueIdent, LvalueArrayElem, or LvaluePairElem
      lhs match {

        case LvalueIdent(idExpr) =>
          // LvalueIdent(Ident(QualName(...))) => fetch the IRTemp
          val (idInstrs, idOp, tabL) = generateIRLvalue(lhs, tabR)
          val assign = IRAssign(idOp, rhsOp)
          (rhsInstrs ++ idInstrs :+ assign, tabL)

        case LvalueArrayElem(ArrayElem(base, indices)) =>
          // store in arr[idx]
          val (lhsInstrs, lhsOp, tabL) =
            generateIRArrayElemAsLvalue(base, indices, tabR)
          lhsOp match {
            case IRArrayLocation(arrOp, idxOp) =>
              val storeInstr = IRArrayStore(arrOp, idxOp, rhsOp)
              (rhsInstrs ++ lhsInstrs :+ storeInstr, tabL)
            case _ =>
              // error case if your design differs
              throw new RuntimeException("Expected IRArrayLocation as LHS operand")
          }

        case LvaluePairElem(Fst(subLv)) =>
          // store into fst p
          val (subInstrs, pairOp, tabL) = generateIRLvalue(subLv, tabR)
          val storeInstr = IRStoreFst(pairOp, rhsOp)
          (rhsInstrs ++ subInstrs :+ storeInstr, tabL)

        case LvaluePairElem(Snd(subLv)) =>
          // store into snd p
          val (subInstrs, pairOp, tabL) = generateIRLvalue(subLv, tabR)
          val storeInstr = IRStoreSnd(pairOp, rhsOp)
          (rhsInstrs ++ subInstrs :+ storeInstr, tabL)
      }

    // printing
    case PrintStmt(expr) =>
      val (exprInstrs, finalOp, tabE) = generateIRExpr(expr, tempTable)
      val printInstr = IRPrint(finalOp)
      (exprInstrs :+ printInstr, tabE)

    case PrintlnStmt(expr) =>
      val (exprInstrs, finalOp, tabE) = generateIRExpr(expr, tempTable)
      val printInstr = IRPrint(finalOp)
      val newlineInstr = IRPrint(IRString("\n"))
      (exprInstrs ++ List(printInstr, newlineInstr), tabE)

    // read lval
    case ReadStmt(lval) =>
      val (lvInstrs, lvOp, tabL) = generateIRLvalue(lval, tempTable)
      val readInstr = IRRead(lvOp)
      (lvInstrs :+ readInstr, tabL)

    // free expr
    case FreeStmt(expr) =>
      val (exprInstrs, finalOp, updatedTable) = generateIRExpr(expr, tempTable)
      (exprInstrs :+ IRFree(finalOp), updatedTable)

    // return e
    case ReturnStmt(expr) =>
      val (exprInstrs, finalOp, updatedTable) = generateIRExpr(expr, tempTable)
      (exprInstrs :+ IRReturn(finalOp), updatedTable)

    // exit e
    case ExitStmt(expr) =>
      val (exprInstrs, finalOp, updatedTable) = generateIRExpr(expr, tempTable)
      (exprInstrs :+ IRExit(finalOp), updatedTable)

    // if c then s1 else s2 fi
    case IfStmt(cond, thenB, elseB) =>
      val (condInstrs, condOp, tabC) = generateIRExpr(cond, tempTable)
      val labelThenBranch = genLabelName("then_branch")
      val labelEnd  = genLabelName("if_end")

      val jumpTrue = IRJumpTrue(condOp, labelThenBranch)
      val (thenIR, tabThen) = generateIRStmt(thenB, tabC)
      val jumpEnd = IRJump(labelEnd)
      val (elseIR, tabElse) = generateIRStmt(elseB, tabThen)

      val res = condInstrs ++
                List(jumpTrue) ++
                elseIR ++
                List(jumpEnd) ++
                List(labelThenBranch) ++
                thenIR ++
                List(labelEnd)
      (res, tabElse)

    // while c do s done
    case WhileStmt(cond, body) =>
      val labelCond = genLabelName("while_cond")
      val labelBody = genLabelName("while_body")
    //   val labelEnd  = IRLabel(genLabelName("while_end"))

      val (condInstrs, condOp, tabC) = generateIRExpr(cond, tempTable)
      val jumpTrue = IRJumpTrue(condOp, labelBody)

      val (bodyIR, tabB) = generateIRStmt(body, tabC)
      val jumpCond = IRJump(labelCond)

      val res = List(labelBody) ++
                bodyIR ++
                List(labelCond) ++
                condInstrs ++
                List(jumpTrue)
        // removed the end label as will move on if condition is not satisfied
      (res, tabB)

    // begin ... end block
    case BlockStmt(st) =>
      // either create a new table or reuse
      generateIRStmt(st, tempTable)
  }

  def generateIRRvalue(rvalue: Rvalue, tempTable: TempVarTable
  ): (List[IRInstr], Operand, TempVarTable) = rvalue match {

    case RvalueExpr(expr) =>
      generateIRExpr(expr, tempTable)

    case ArrayLiteral(exprs) =>
      // e.g. allocate array + store each element
      val (elemInstrs, elemOperands, updatedTable) =
        exprs.foldLeft((List.empty[IRInstr], List.empty[Operand], tempTable)) {
          case ((accI, accOps, accT), e) =>
            val (i, op, t) = generateIRExpr(e, accT)
            (accI ++ i, accOps :+ op, t)
        }
      val freshArr = updatedTable.addAnonymousTemp()
      val allocInstr = IRArrayAlloc(freshArr, IRInt(exprs.size))
      val storeInstrs = elemOperands.zipWithIndex.map { case (op, i) =>
        IRArrayStore(freshArr, IRInt(i), op)
      }
      (elemInstrs ++ (allocInstr +: storeInstrs), freshArr, updatedTable)

    case NewPair(ex1, ex2) =>
      // allocate pair and store ex1->fst, ex2->snd
      val (instrs1, op1, tab1) = generateIRExpr(ex1, tempTable)
      val (instrs2, op2, tab2) = generateIRExpr(ex2, tab1)
      val freshPair = tab2.addAnonymousTemp()
      val newPairInstr = IRNewPair(freshPair, op1, op2)
      (instrs1 ++ instrs2 :+ newPairInstr, freshPair, tab2)

    case PairElement(pe) =>
      // reading from fst or snd
      generateIRPairElem(pe, tempTable)

    // case FunctionCall(fnExpr, args) =>
    //   val (fnInstrs, fnOp, tabFn) = generateIRExpr(fnExpr, tempTable)
    //   val (paramInstrs, paramOps, tabParams) =
    //     args.foldLeft((List.empty[IRInstr], List.empty[Operand], tabFn)) {
    //       case ((accI, accOps, accT), argE) =>
    //         val (i, op, t) = generateIRExpr(argE, accT)
    //         (accI ++ i, accOps :+ op, t)
    //     }
    //   val freshRet = tabParams.addAnonymousTemp()
    //   // use our helper to get the call name
    //   val callName = extractNameOperand(fnOp)
    //   val callInstr = List(IRCall(freshRet, callName, paramOps), jumpEnd) ++
    //   (fnInstrs ++ paramInstrs :+ callInstr, freshRet, tabParams)
  }


  def generateIRExpr(expr: Expr, tempTable: TempVarTable
  ): (List[IRInstr], Operand, TempVarTable) = expr match {

    case IntExpr(value)  => (Nil, IRInt(value), tempTable)
    case Bool(value)     => (Nil, IRBool(value), tempTable)
    case Ch(value)       => (Nil, IRChar(value), tempTable)
    case Str(value)      => (Nil, IRString(value), tempTable)

    case PairLiteral =>
      // null pair
      (Nil, IRNull, tempTable)

    case Ident(QualName(qn)) =>
      tempTable.getTemp(qn) match {
        case Some(temp) => (Nil, temp, tempTable)
        case None =>
          // optionally throw an error or create a new one
          val newTemp = tempTable.addTemp(qn)
          (Nil, newTemp, tempTable)
      }

    // array indexing on the right side => load from array
    case ArrayElem(baseExpr, indices) =>
      generateIRArrayElemAsExpr(baseExpr, indices, tempTable)

    // unary ops
    case Not(e) => genUnaryOp(IROp.Not, e, tempTable)
    case Neg(e) => genUnaryOp(IROp.Neg, e, tempTable)
    case Len(e) => genUnaryOp(IROp.Len, e, tempTable)
    case Ord(e) => genUnaryOp(IROp.Ord, e, tempTable)
    case Chr(e) => genUnaryOp(IROp.Chr, e, tempTable)

    // binary ops
    case Add(l, r) => genBinaryOp(IROp.Add, l, r, tempTable)
    case Sub(l, r) => genBinaryOp(IROp.Sub, l, r, tempTable)
    case Mul(l, r) => genBinaryOp(IROp.Mul, l, r, tempTable)
    case Div(l, r) => genBinaryOp(IROp.Div, l, r, tempTable)
    case Mod(l, r) => genBinaryOp(IROp.Mod, l, r, tempTable)
    case Gt(l, r)  => genBinaryOp(IROp.Gt,  l, r, tempTable)
    case Gte(l, r) => genBinaryOp(IROp.Gte, l, r, tempTable)
    case Lt(l, r)  => genBinaryOp(IROp.Lt,  l, r, tempTable)
    case Lte(l, r) => genBinaryOp(IROp.Lte, l, r, tempTable)
    case Eq(l, r)  => genBinaryOp(IROp.Eq,  l, r, tempTable)
    case Neq(l, r) => genBinaryOp(IROp.Neq, l, r, tempTable)
    case And(l, r) => genBinaryOp(IROp.And, l, r, tempTable)
    case Or(l, r)  => genBinaryOp(IROp.Or,  l, r, tempTable)
  }


  private def generateIRArrayElemAsExpr(
      baseExpr: Expr,
      indices: List[Expr],
      table: TempVarTable
  ): (List[IRInstr], Operand, TempVarTable) = {
    val (arrInstrs, arrOp, tab1) = generateIRExpr(baseExpr, table)
    val (idxInstrs, idxOp, tab2) = generateIRExpr(indices.head, tab1)
    val fresh = tab2.addAnonymousTemp()
    val load  = IRArrayLoad(fresh, arrOp, idxOp)
    (arrInstrs ++ idxInstrs :+ load, fresh, tab2)
  }


  def generateIRLvalue(lv: Lvalue, tempTable: TempVarTable
  ): (List[IRInstr], Operand, TempVarTable) = lv match {
    case LvalueIdent(expr) =>
      generateIRExpr(expr, tempTable)

    case LvalueArrayElem(ArrayElem(base, indices)) =>
      generateIRArrayElemAsLvalue(base, indices, tempTable)

    case LvaluePairElem(pe) =>
      generateIRPairElem(pe, tempTable)
  }

  // pair elem
  def generateIRPairElem(pe: PairElem, tempTable: TempVarTable
  ): (List[IRInstr], Operand, TempVarTable) = pe match {

    // fst p
    case Fst(lv) =>
      val (lvInstrs, lvOp, tabL) = generateIRLvalue(lv, tempTable)
      val fresh = tabL.addAnonymousTemp()
      val loadInstr = IRLoadFst(fresh, lvOp)
      (lvInstrs :+ loadInstr, fresh, tabL)

    // snd p
    case Snd(lv) =>
      val (lvInstrs, lvOp, tabL) = generateIRLvalue(lv, tempTable)
      val fresh = tabL.addAnonymousTemp()
      val loadInstr = IRLoadSnd(fresh, lvOp)
      (lvInstrs :+ loadInstr, fresh, tabL)
  }

  private def generateIRArrayElemAsLvalue(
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

  private def genUnaryOp(
      op: IROp,
      e: Expr,
      table: TempVarTable
  ): (List[IRInstr], Operand, TempVarTable) = {
    val (instrsE, operandE, tableE) = generateIRExpr(e, table)
    // val fresh = tableE.addAnonymousTemp()
    // val irInstr = op match {
    //   case IROp.Not => IRNot(fresh, operandE)
    //   case IROp.Neg => IRNeg(fresh, operandE)
    //   case IROp.Len => IRLen(fresh, operandE)
    //   case IROp.Ord => IROrd(fresh, operandE)
    //   case IROp.Chr => IRChr(fresh, operandE)
    //   case _ =>
    //     throw new UnsupportedOperationException(s"Invalid unary op: $op")
    // }
    // (instrsE :+ irInstr, fresh, tableE)
    val newOperand = IRUnOp(op, operandE)
    (List(), newOperand, tableE)
  }

  private def genBinaryOp(
      op: IROp,
      left: Expr,
      right: Expr,
      table: TempVarTable
  ): (List[IRInstr], Operand, TempVarTable) = {
    val (instrsL, operandL, tableL) = generateIRExpr(left, table)
    val (instrsR, operandR, tableR) = generateIRExpr(right, tableL)
    // val fresh = tableR.addAnonymousTemp()
    // val irInstr = op match {
    //   case IROp.Add => IRAdd(fresh, operandL, operandR)
    //   case IROp.Sub => IRSub(fresh, operandL, operandR)
    //   case IROp.Mul => IRMul(fresh, operandL, operandR)
    //   case IROp.Div => IRDiv(fresh, operandL, operandR)
    //   case IROp.Mod => IRMod(fresh, operandL, operandR)
    //   case IROp.Gt  => IRGt(fresh, operandL, operandR)
    //   case IROp.Gte => IRGte(fresh, operandL, operandR)
    //   case IROp.Lt  => IRLt(fresh, operandL, operandR)
    //   case IROp.Lte => IRLte(fresh, operandL, operandR)
    //   case IROp.Eq  => IREq(fresh, operandL, operandR)
    //   case IROp.Neq => IRNeq(fresh, operandL, operandR)
    //   case IROp.And => IRAnd(fresh, operandL, operandR)
    //   case IROp.Or  => IROr(fresh, operandL, operandR)
    //   case _ =>
    //     throw new UnsupportedOperationException(s"Invalid binary op: $op")
    // }
    // (instrsL ++ instrsR :+ irInstr, fresh, tableR)
    val newOperand = IRBinOp(op, operandL, operandR)
    (List(), newOperand, tableR)
  }
}