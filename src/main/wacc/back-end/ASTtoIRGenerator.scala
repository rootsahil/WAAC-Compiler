package wacc

import scala.collection.mutable.ListBuffer
import scala.collection.mutable.Map
import IRHelpers._
import stringTable._
import LabelGenerator._
import ArrayIRHelper._
import AssignmentHelper._

object ASTToIRGenerator {

  def generateIRProgram(program: Program): (List[IRInstr], TempVarTable) = {

    val tempVarTable = new TempVarTable()

    // 1) convert each function
    program.functions.foreach { fn =>
      generateIRFunc(fn)
    }

    // 2) Convert the main body statement
    val (mainIR, finalTable) = generateIRStmt(program.stmt, tempVarTable, None)
    (mainIR, finalTable)
  }

  private def generateIRFunc(func: Func): Unit = {

    val bodyTable = new TempVarTable(Some(-24)) // function body table

    val fnName = extractName(func.ident)

    val paramTable = new IRParamTable()  // arguments passed to function 
    func.params.foreach { param =>
      val qn = extractQualifiedNameOrAllocate(param.ident)
      paramTable.addParam(qn)
    }

    val (bodyIR, _) = generateIRStmt(func.stmt, bodyTable, Some(paramTable))
    val Ident(QualName(qn)) = func.ident
    val retType = SymbolTable.lookUpFunc(qn) match {
      case Some(_, typ, _) => typ
      case None => ?
    }
    val newFuncIRInfo = FuncIRInfo(retType, bodyIR, bodyTable, paramTable)
    FuncIRMap.addFuncToIRMap(IRLabel(fnName), newFuncIRInfo)
  }

  def generateIRStmt(stmt: Stmt, tempTable: TempVarTable, paramTable: Option[IRParamTable]
  ): (List[IRInstr], TempVarTable) = stmt match {

    // multiple statements 
    case Stmts(stmts) =>
      stmts.foldLeft((List.empty[IRInstr], tempTable)) {
        case ((accIR, accT), s) =>
          val (thisIR, nextT) = generateIRStmt(s, accT, paramTable)
          (accIR ++ thisIR, nextT)
      }

    // skip
    case SkipStmt =>
      (Nil, tempTable)

    case VarDeclStmt(_, Ident(QualName(name)), ArrayLiteral(exprs)) =>
      exprs match {
          case Nil => emptyArrayAssignment(name, tempTable)
          case _   => arrayAssignment(name, exprs, tempTable, paramTable)
        }
      
    case VarDeclStmt(_, Ident(QualName(name)), rv) =>
      val (rvInstrs, rvAtom, tab1) = generateIRRvalue(rv, tempTable, paramTable)
      // allocate a new temp for this variable
      val newTemp = tab1.addTemp(name)
      // ensure that if the rvAtom is a IRTemp, it has the correct type 
      if (rvAtom.isInstanceOf[IRTemp]) {
        tab1.unifyTempType(newTemp, rvAtom)
      }
      val assignInstr = IRAssign(newTemp, rvAtom)
      (rvInstrs :+ assignInstr, tab1)

    case AssignmentStmt(LvalueIdent(Ident(QualName(name))), ArrayLiteral(exprs)) =>
      exprs match {
        case Nil => emptyArrayAssignment(name, tempTable)
        case _   => arrayAssignment(name, exprs, tempTable, paramTable)
      }
    
    case AssignmentStmt(LvalueArrayElem(ArrayElem(base, indices)), ArrayLiteral(exprs)) =>
      val (allocateInstr, tempVar, tabR) = allocateArray(exprs, tempTable, paramTable)
      val (exprInstr, irAtom, tabL) = generateIRExpr(base, tabR, paramTable)

      val KnownType.Array(typ, _) = tabL.lookupType(irAtom).get
      tabL.updateTempType(tempVar, KnownType.Array(typ, 1))

      val loadBaseArray = IRLoadArray(irAtom, tabL)
      val instrBuffer = ListBuffer[IRInstr]()
      var tempVarTable = tabL

      // Iterate through indices and generate instructions
      for (i <- 0 until indices.length)  {
        val (instr, indexAtom, updatedTable) = generateIRExpr(indices(i), tempVarTable, paramTable)
        instr.foreach(instrBuffer += _) 
        tempVarTable = updatedTable
        if (i == 0) {
              instrBuffer += loadBaseArray
            }
        if (i != indices.length - 1) {
          instrBuffer += IRArrLoad8(indexAtom)
        } else {
          instrBuffer += IRArrStore8(indexAtom, tempVar)
        }
      }
      (allocateInstr ++ exprInstr ++ instrBuffer.toList, tempVarTable)
    
    case AssignmentStmt(LvalueArrayElem(ArrayElem(base, indices)), rhs) =>
      val (rhsInstrs, rvAtom, tabR) = generateIRRvalue(rhs, tempTable, paramTable)
      val (exprInstr, arrayTemp, tabL) = generateIRExpr(base, tabR, paramTable)

      // make sure the IRTemp records the correct type, eg newpairs are initialised with type ?
      val elementType = tabL.lookupType(arrayTemp).get
      tabL.updateTempType(rvAtom, elementType)

      val loadBaseArray = IRLoadArray(arrayTemp, tabL)
      val instrBuffer = ListBuffer[IRInstr]()
      var tempVarTable = tabL
      rvAtom match {
        case IRChar(_) => 
          for (i <- 0 until indices.length)  {
          val (instr, indexAtom, updatedTable) = generateIRExpr(indices(i), tempVarTable, paramTable)
          instr.foreach(instrBuffer += _) 
          tempVarTable = updatedTable
          if (i == 0) {
              instrBuffer += loadBaseArray
            }
          if (i != indices.length - 1) {
            instrBuffer += IRArrLoad8(indexAtom)
          } else {

            instrBuffer += IRArrStore1(indexAtom, rvAtom)
          }
        }
        case _ =>
        // Iterate through indices and generate instructions
        for (i <- 0 until indices.length)  {
          val (instr, indexAtom, updatedTable) = generateIRExpr(indices(i), tempVarTable, paramTable)
          instr.foreach(instrBuffer += _) 
          tempVarTable = updatedTable
          if (i == 0) {
              instrBuffer += loadBaseArray
            }
          if (i != indices.length - 1) {
            instrBuffer += IRArrLoad8(indexAtom)
          } else {
            instrBuffer += IRArrStore4(indexAtom, rvAtom)
          }
        }
      }
      
      (rhsInstrs ++ exprInstr ++ instrBuffer.toList, tempVarTable)

    case AssignmentStmt(lv@LvaluePairElem(pe), rhs) => 
      val (rhsInstrs, rhsAtom, tabR) = generateIRRvalue(rhs, tempTable, paramTable)
      val (loadPairElem, peAtom, tabL) = generateIRLvalue(lv, tabR, paramTable)
      tabL.unifyTempType(rhsAtom, peAtom)
      val storeInstr = pe match {
        case Fst(subLv)=> IRStoreFst(peAtom, rhsAtom)        
        case Snd(subLv)=> IRStoreSnd(peAtom, rhsAtom)
      }
      (rhsInstrs++ loadPairElem :+ storeInstr, tabL)

    case AssignmentStmt(LvalueIdent(idExpr), rhs) =>
      val (idInstrs, irt, tabL) = generateIRExpr(idExpr, tempTable, paramTable)
      val (rhsInstrs, rhsOp, tabR) = generateIRRvalue(rhs, tabL, paramTable)
      tabR.unifyTempType(rhsOp, irt)
      val assign = IRAssignment(irt, rhsOp)
      (idInstrs ++ rhsInstrs :+ assign, tabR)

    // printing
    case PrintStmt(expr) =>
      val (exprInstrs, finalOp, tabE) = generateIRExpr(expr, tempTable, paramTable)
      val printInstr = IRPrint(finalOp)
      (exprInstrs :+ printInstr, tabE)

    case PrintlnStmt(expr) =>
      val (exprInstrs, finalOp, tabE) = generateIRExpr(expr, tempTable, paramTable)
      val printInstr = IRPrintln(finalOp)
      (exprInstrs :+ printInstr, tabE)

    // read lval
    case ReadStmt(lval) =>
      val (lvInstrs, lvOp, tabL) = generateIRLvalue(lval, tempTable, paramTable)
      val readInstr = IRRead(lvOp)
      (lvInstrs :+ readInstr, tabL)

    // free expr, expr must be an array or pair
    case FreeStmt(expr) => 
      val (exprInstrs, finalOp, updatedTable) = generateIRExpr(expr, tempTable, paramTable)
      val freeInstr = finalOp match {
        case tempVar: IRTemp =>
          updatedTable.lookupType(tempVar).get match {
            case KnownType.Array(_, _) => IRFreeArray(tempVar)
            case KnownType.Pair(_, _)  => IRFreePair(tempVar)
            case ? => throw new RuntimeException("Unexpected ? type in tempVar.")
            case _ => throw new RuntimeException("Unfreeable expression is freed.")
          }
        case IRNull => IRFreePair(IRNull)
        case _ =>throw new RuntimeException("Unfreeable expression is freed.")
          }
      (exprInstrs :+ freeInstr, updatedTable)

    // return e
    case ReturnStmt(expr) =>
      val (exprInstrs, finalOp, updatedTable) = generateIRExpr(expr, tempTable, paramTable)
      (exprInstrs :+ IRReturn(finalOp), updatedTable)

    // exit e
    case ExitStmt(expr) =>
      val (exprInstrs, finalOp, updatedTable) = generateIRExpr(expr, tempTable, paramTable)
      (exprInstrs :+ IRExit(finalOp), updatedTable)

    // if c then s1 else s2 fi
    case IfStmt(cond, thenB, elseB) =>
      val (condInstrs, condOp, tabC) = generateIRExpr(cond, tempTable, paramTable)
      val labelThenBranch = genLabel("then_branch")
      val labelEnd  = genLabel("if_end")

      val jumpTrue = IRJumpTrue(condOp, labelThenBranch)
      val (thenIR, tabThen) = generateIRStmt(thenB, tabC, paramTable)
      val jumpEnd = IRJump(labelEnd)
      val (elseIR, tabElse) = generateIRStmt(elseB, tabThen, paramTable)

      val res = condInstrs ++
                List(jumpTrue) ++
                elseIR ++
                List(jumpEnd) ++
                List(IRLabelDef(labelThenBranch)) ++
                thenIR ++
                List(IRLabelDef(labelEnd))
      (res, tabElse)

    // while c do s done
    case WhileStmt(cond, body) =>
      val labelCond = genLabel("while_cond")
      val labelBody = genLabel("while_body")

      val (condInstrs, condOp, tabC) = generateIRExpr(cond, tempTable, paramTable)
      val jumpTrue = IRJumpTrue(condOp, labelBody)

      val (bodyIR, tabB) = generateIRStmt(body, tabC, paramTable)
      val jumpCond = IRJump(labelCond)

      val res = List(jumpCond, IRLabelDef(labelBody)) ++
                bodyIR ++
                List(IRLabelDef(labelCond)) ++
                condInstrs ++
                List(jumpTrue)
        // removed the end label as will move on if condition is not satisfied
      (res, tabB)

    // begin ... end block
    case BlockStmt(st) =>
      // either create a new table or reuse
      generateIRStmt(st, tempTable, paramTable)
  }

  // def generateIRRvalue(rvalue: Rvalue, tempTable: TempVarTable, paramTable: Option[IRParamTable]
  // ): (List[IRInstr], IRAtom, TempVarTable) = rvalue match {

  //   case RvalueExpr(expr) =>
  //     generateIRExpr(expr, tempTable, paramTable)

  //   case NewPair(ex1, ex2) =>
  //     // allocate pair and store ex1->fst, ex2->snd
  //     val (instrs1, op1, tab1) = generateIRExpr(ex1, tempTable, paramTable)
  //     val (instrs2, op2, tab2) = generateIRExpr(ex2, tab1, paramTable)
  //     val freshPair = tab2.addAnonymousTemp(?)
  //     val newPairInstr = IRNewPair(freshPair, op1, op2)
  //     (instrs1 ++ instrs2 :+ newPairInstr, freshPair, tab2)

  //   case PairElement(pe) =>
  //     // reading from fst or snd
  //     generateIRPairElem(pe, tempTable, paramTable)

  //   case FunctionCall(fnExpr@Ident(QualName(qn)), args) =>
  //     val (paramInstrs, paramAtoms, tabParams) =
  //       args.foldLeft((List.empty[IRInstr], List.empty[IRAtom], tempTable)) {
  //         case ((accI, accOps, accT), argE) =>
  //           val (i, op, t) = generateIRExpr(argE, accT, paramTable)
  //           (accI ++ i, accOps :+ op, t)
  //       }
  //     val funcNameLabel = IRLabel(extractName(fnExpr)) 
  //     val loadArgs = List(IRLoadArgs(funcNameLabel, paramAtoms))

  //     val returnType = SymbolTable.lookUpFunc(qn) match {
  //       case Some(_, typ, _) => typ
  //       case _ => ?
  //     }
  //     // unsure whether return type is useful in the funcIRMap, but keep it until we finish functions
  //     val freshRet = tabParams.addAnonymousTemp(returnType)
  //     // use our helper to get the call name
  //     val callInstr = List(IRCall(freshRet, funcNameLabel)) 

  //     (paramInstrs ++ loadArgs ++ callInstr, freshRet, tabParams)
  // }


  def generateIRExpr(expr: Expr, tempTable: TempVarTable, paramTable: Option[IRParamTable]
  ): (List[IRInstr], IRAtom, TempVarTable) = expr match {

    case IntExpr(value)  => (Nil, IRInt(value), tempTable)
    case Bool(value)     => (Nil, IRBool(value), tempTable)
    case Ch(value)       => (Nil, IRChar(value), tempTable)
    case Str(value)      => (Nil, getStringLabel(value.replace(DOUBLE_QUOTE_STRING, SLASH_DOUBLE_QUOTE_STRING)) , tempTable)
    case PairLiteral     => (Nil, IRNull, tempTable)

    case Ident(QualName(qn)) =>
    // if there is a paramTable passed in, first check if the ident is a param 
      // paramTable match {
      //   case Some(paramTable) => 
      //     paramTable.lookupQualifiedName(qn) match {
      //       case Some(irParam) => return (Nil, irParam, tempTable)
      //       case None =>
      //     }
      //   case None =>
      // }
      // tempTable.lookupQualifiedName(qn) match {
      //   case Some(temp) => (Nil, temp, tempTable)
      //   case None =>
      //     // optionally throw an error or create a new one
      //     // I think it should get the defined tempVar if exist, or create new one if not 
      //     val newTemp = tempTable.addTemp(qn)
      //     (Nil, newTemp, tempTable)
      // }
      paramTable.flatMap(_.lookupQualifiedName(qn)) match {
        case Some(irParam) => (Nil, irParam, tempTable)
        case None =>
          tempTable.lookupQualifiedName(qn) match {
            case Some(temp) => (Nil, temp, tempTable)
            case None =>
              val newTemp = tempTable.addTemp(qn)
              (Nil, newTemp, tempTable)
          }
      }

    // array indexing on the left side => load from array
    case ArrayElem(baseExpr@Ident(QualName(qn)), indices) =>
      val finalType: SemType = SymbolTable.lookUpVar(qn).get match {
        case KnownType.Array(typ, dim) => 
          if (dim == indices.length) {
            typ match {
              case KnownType.Array(t, _) => t
              case t => t
            }
          } else {
            KnownType.Array(typ, dim - indices.length)
          }
      }
      val newTemp = tempTable.addAnonymousTemp(finalType)
      val (exprInstr, irAtom, tabL) = generateIRExpr(baseExpr, tempTable, paramTable)
      val loadBaseArray = IRLoadArray(irAtom, tabL)
      val instrBuffer = ListBuffer[IRInstr]()
      var tempVarTable = tabL
      val finalLoad = finalType match {
        case KnownType.Array(_, _) |  KnownType.Pair(_, _) => 
          for (i <- 0 until indices.length)  {
          val (instr, indexAtom, updatedTable) = generateIRExpr(indices(i), tempVarTable, paramTable)
          instr.foreach(instrBuffer += _) 
          if (i == 0) {
            instrBuffer += loadBaseArray
          }
          instrBuffer += IRArrLoad8(indexAtom)
          tempVarTable = updatedTable
          }
          val bringElementToStack = List(IRArrayPointerToStack(newTemp))
          instrBuffer.toList ++ bringElementToStack
  
        case KnownType.Char => 
          // Iterate through indices and generate instructions
          for (i <- 0 until indices.length)  {
            val (instr, indexAtom, updatedTable) = generateIRExpr(indices(i), tempVarTable, paramTable)
            instr.foreach(instrBuffer += _) 
            tempVarTable = updatedTable
            if (i == 0) {
              instrBuffer += loadBaseArray
            }
            if (i != indices.length - 1) {
              instrBuffer += IRArrLoad8(indexAtom)
            } else {
              instrBuffer += IRArrLoad1(indexAtom)
            }
          }
          val bringElementToStack = List(IRCharToStack(newTemp))
          instrBuffer.toList ++ bringElementToStack
        case _ => 
          // Iterate through indices and generate instructions
          for (i <- 0 until indices.length)  {
            val (instr, indexAtom, updatedTable) = generateIRExpr(indices(i), tempVarTable, paramTable)
            instr.foreach(instrBuffer += _) 
            tempVarTable = updatedTable
            if (i == 0) {
              instrBuffer += loadBaseArray
            }
            if (i != indices.length - 1) {
              instrBuffer += IRArrLoad8(indexAtom)
            } else {
              instrBuffer += IRArrLoad4(indexAtom)
            }
          }
          val bringElementToStack = List(IRArrayElementToStack(newTemp))
          instrBuffer.toList ++ bringElementToStack
      }
      (exprInstr ++ finalLoad, newTemp , tempVarTable)

    // unary ops
    case Not(e) => genUnaryOp(IROp.Not, e, tempTable, paramTable)
    case Neg(e) => genUnaryOp(IROp.Neg, e, tempTable, paramTable)
    case Len(e) => genUnaryOp(IROp.Len, e, tempTable, paramTable)
    case Ord(e) => genUnaryOp(IROp.Ord, e, tempTable, paramTable)
    case Chr(e) => genUnaryOp(IROp.Chr, e, tempTable, paramTable)

    // binary ops
    case Add(l, r) => genBinaryOp(IROp.Add, l, r, tempTable, paramTable)
    case Sub(l, r) => genBinaryOp(IROp.Sub, l, r, tempTable, paramTable)
    case Mul(l, r) => genBinaryOp(IROp.Mul, l, r, tempTable, paramTable)
    case Div(l, r) => genBinaryOp(IROp.Div, l, r, tempTable, paramTable)
    case Mod(l, r) => genBinaryOp(IROp.Mod, l, r, tempTable, paramTable)
    case Gt(l, r)  => genBinaryOp(IROp.Gt,  l, r, tempTable, paramTable)
    case Gte(l, r) => genBinaryOp(IROp.Gte, l, r, tempTable, paramTable)
    case Lt(l, r)  => genBinaryOp(IROp.Lt,  l, r, tempTable, paramTable)
    case Lte(l, r) => genBinaryOp(IROp.Lte, l, r, tempTable, paramTable)
    case Eq(l, r)  => genBinaryOp(IROp.Eq,  l, r, tempTable, paramTable)
    case Neq(l, r) => genBinaryOp(IROp.Neq, l, r, tempTable, paramTable)
    case And(l, r) => genBinaryOp(IROp.And, l, r, tempTable, paramTable)
    case Or(l, r)  => genBinaryOp(IROp.Or,  l, r, tempTable, paramTable)
  }

  private def genUnaryOp(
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

  private def genBinaryOp(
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

  private def getSemTypeFromOp(op: IROp) = op match {
    case IROp.Add | IROp.Sub | IROp.Mul | IROp.Div | IROp.Mod | IROp.Len | IROp.Ord | IROp.Neg => KnownType.Int
    case IROp.Not | IROp.And | IROp.Or | IROp.Eq | IROp.Neq | IROp.Lt | IROp.Lte | IROp.Gt | IROp.Gte => KnownType.Bool
    case IROp.Chr => KnownType.Char
    case _ => ?
  }
}
