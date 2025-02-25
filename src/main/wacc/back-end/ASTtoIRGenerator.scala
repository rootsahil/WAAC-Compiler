package wacc

import scala.collection.mutable.ListBuffer
import scala.collection.mutable.Map

object ASTToIRGenerator {

  import IRHelpers._
  import stringTable._
  import LabelGenerator._
  import ArrayIRHelper._

  val funcIRMap: Map[String, (List[IRVar], List[IRInstr], TempVarTable)] = Map()

  def generateIRProgram(program: Program): (List[IRInstr], TempVarTable) = {
    val tempVarTable = new TempVarTable()

    // 1) convert each function
    val funcDefs = program.functions.map { fn =>
      val (fname, paramTemps, instrs, funcTable) = generateIRFunc(fn)
      funcIRMap += (fname -> (paramTemps, instrs, funcTable))
      IRFuncDef(fname)
    }

    // 2) Convert the main body statement
    val (mainIR, finalTable) = generateIRStmt(program.stmt, tempVarTable)
    (funcDefs ++ mainIR, finalTable)
  }

  private def generateIRFunc(func: Func): (String, List[IRVar], List[IRInstr], TempVarTable) = {

    val table = new TempVarTable()


    val fnName = extractName(func.ident)

    val paramTemps: List[IRVar] = func.params.map { param =>
      val qn = extractQualifiedNameOrAllocate(param.ident)
      val t  = table.addTemp(qn)
      IRVar(qn)
    }

    val (bodyIR, _) = generateIRStmt(func.stmt, table)
    (fnName, paramTemps, bodyIR, table)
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

    // empty array 
    case VarDeclStmt(_, Ident(QualName(name)), ArrayLiteral(Nil)) => 
      emptyArrayAssignment(name, tempTable)
    // defined array 
    case VarDeclStmt(_, Ident(QualName(name)), ArrayLiteral(exprs)) =>
      arrayAssignment(name, exprs, tempTable)
      
    // var-declaration: e.g. int x = ...
    case VarDeclStmt(_, Ident(QualName(name)), rv) =>
      val (rvInstrs, rvOp, tab1) = generateIRRvalue(rv, tempTable)
      // allocate a new temp for this variable
      val newTemp = tab1.addTemp(name)
      val assignInstr = IRAssign(newTemp, rvOp)
      (rvInstrs :+ assignInstr, tab1)

    // x = e, or arr[i] = e, or fst p = e, etc.
    case AssignmentStmt(LvalueIdent(Ident(QualName(name))), ArrayLiteral(exprs)) =>
      exprs match {
        case Nil => emptyArrayAssignment(name, tempTable)
        case _   => arrayAssignment(name, exprs, tempTable)
      }
    case AssignmentStmt(LvalueArrayElem(ArrayElem(base, indices)), ArrayLiteral(exprs)) =>
      val length = exprs.length 
      val (allocateInstr, tempVar, tabR) = length match {
        case 0 => 
          allocateEmptyArray(tempTable)
        case 1 => 
          allocate1DArray(exprs, tempTable)
        case _ => 
          allocateMDArray(exprs, tempTable)
      }
      
      val (exprInstr, irAtom, tabL) = generateIRExpr(base, tabR)
      val loadBaseArray = List(IRLoadArray(irAtom, tabL))
      val instrBuffer = ListBuffer[IRInstr]()
      var tempVarTable = tabL

      // Iterate through indices and generate instructions
      for (i <- 0 until indices.length)  {
        val (instr, indexAtom, updatedTable) = generateIRExpr(indices(i), tempVarTable)
        instr.foreach(instrBuffer += _) 
        tempVarTable = updatedTable
        if (i != indices.length - 1) {
          instrBuffer += IRArrLoad8(indexAtom)
        } else {
          instrBuffer += IRArrStore8(indexAtom, tempVar)
        }
      }
      (allocateInstr ++ exprInstr ++ loadBaseArray ++ instrBuffer.toList, tempVarTable)
    
    case AssignmentStmt(LvalueArrayElem(ArrayElem(base, indices)), rhs) =>
      val (rhsInstrs, rhsOp, tabR) = generateIRRvalue(rhs, tempTable)
      val (exprInstr, irAtom, tabL) = generateIRExpr(base, tabR)
      val loadBaseArray = List(IRLoadArray(irAtom, tabL))
      val instrBuffer = ListBuffer[IRInstr]()
      var tempVarTable = tabL
      rhsOp match {
        case IRChar(_) => 
          for (i <- 0 until indices.length)  {
          val (instr, indexAtom, updatedTable) = generateIRExpr(indices(i), tempVarTable)
          instr.foreach(instrBuffer += _) 
          tempVarTable = updatedTable
          if (i != indices.length - 1) {
            instrBuffer += IRArrLoad8(indexAtom)
          } else {
            instrBuffer += IRArrStore1(indexAtom, rhsOp)
          }
        }
        case _ =>
        // Iterate through indices and generate instructions
        for (i <- 0 until indices.length)  {
          val (instr, indexAtom, updatedTable) = generateIRExpr(indices(i), tempVarTable)
          instr.foreach(instrBuffer += _) 
          tempVarTable = updatedTable
          if (i != indices.length - 1) {
            instrBuffer += IRArrLoad8(indexAtom)
          } else {
            instrBuffer += IRArrStore4(indexAtom, rhsOp)
          }
        }
      }
      
      (rhsInstrs ++ exprInstr ++ loadBaseArray ++ instrBuffer.toList, tempVarTable)
    
    // case AssignmentStmt(LvalueArrayElem(base, indices), rhs) =>
    //   val (rhsInstrs, rhsOp, tabR) = generateIRRvalue(rhs, tempTable)
    //   val (lhsInstr, tabL) = loadArrayElem(base, indices, tabR)
    //   val storeElemInstr = List(IRArrayStoreElem(rhsOp))
    //   (rhsInstrs ++ lhsInstr ++ storeElemInstr, tabL)

    // added during dinner - when doing ir -> asm we can just look for IRArrayAlloc to do malloc(), IRArrayStore to do the store an element at offset, and IRArrayLoad to load an element from offset : )
    // case AssignmentStmt(LvalueArrayElem(ArrayElem(base, indices)), rhs) =>
    //   val (rhsInstrs, rhsOp, tabR) = generateIRRvalue(rhs, tempTable)
    //   val (lhsInstrs, lhsOperand, tabL) = generateIRArrayElemAsLvalue(base, indices, tabR)
    //   lhsOperand match {
    //     case IRArrayLocation(arrOp, idxOp) =>
    //       val storeInstr = IRArrayStore(arrOp, idxOp, rhsOp)
    //       (rhsInstrs ++ lhsInstrs :+ storeInstr, tabL)
    //     case _ =>
    //       throw new RuntimeException("Expected IRArrayLocation for arr[i] LHS")
    // }  
    case AssignmentStmt(lhs, rhs) =>
      val (rhsInstrs, rhsOp, tabR) = generateIRRvalue(rhs, tempTable)
      // LHS could be LvalueIdent, LvalueArrayElem, or LvaluePairElem
      lhs match {

        case LvalueIdent(idExpr) =>
          // LvalueIdent(Ident(QualName(...))) => fetch the IRTemp
          val (idInstrs, irt@IRTemp(_), tabL) = generateIRLvalue(lhs, tabR)
          val assign = IRAssignment(irt, rhsOp)
          (rhsInstrs ++ idInstrs :+ assign, tabL)

        // case LvalueArrayElem(ArrayElem(base, indices)) =>
        //   val baseArrayAddr = IRLoadArray(base, table)
        //   val instrBuffer = ListBuffer[IRInstr]()
        //   var tempVarTable = table
        //   for (i <- indices) {
        //     val (instr, irAtom, updatedTable) = generateIRExpr(i)
        //     instrBuffer +=  instr
        //     tempVarTable = updatedTable
        //     val arrayAccessInstr = IRAccessArray(irAtom)
        //     instrBuffer += arrayAccessInstr
        //   }
          
          // (List(baseArrayAddr) ::: instrBuffer, tempVarTable)

          // // store in arr[idx]
          // val (lhsInstrs, lhsOp, tabL) =
          //   generateIRArrayElemAsLvalue(base, indices, tabR)
          // lhsOp match {
          //   case IRArrayLocation(arrOp, idxOp) =>
          //     val storeInstr = IRArrayStore(arrOp, idxOp, rhsOp)
          //     (rhsInstrs ++ lhsInstrs :+ storeInstr, tabL)
          //   case _ =>
          //     // error case if your design differs
          //     throw new RuntimeException("Expected IRArrayLocation as LHS operand")
          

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
      val printInstr = IRPrintln(finalOp)
      (exprInstrs :+ printInstr, tabE)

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
      val labelThenBranch = genLabel("then_branch")
      val labelEnd  = genLabel("if_end")

      val jumpTrue = IRJumpTrue(condOp, labelThenBranch)
      val (thenIR, tabThen) = generateIRStmt(thenB, tabC)
      val jumpEnd = IRJump(labelEnd)
      val (elseIR, tabElse) = generateIRStmt(elseB, tabThen)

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

      val (condInstrs, condOp, tabC) = generateIRExpr(cond, tempTable)
      val jumpTrue = IRJumpTrue(condOp, labelBody)

      val (bodyIR, tabB) = generateIRStmt(body, tabC)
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
      generateIRStmt(st, tempTable)
  }

  def generateIRRvalue(rvalue: Rvalue, tempTable: TempVarTable
  ): (List[IRInstr], IRAtom, TempVarTable) = rvalue match {

    case RvalueExpr(expr) =>
      generateIRExpr(expr, tempTable)

    case NewPair(ex1, ex2) =>
      // allocate pair and store ex1->fst, ex2->snd
      val (instrs1, op1, tab1) = generateIRExpr(ex1, tempTable)
      val (instrs2, op2, tab2) = generateIRExpr(ex2, tab1)
      val freshPair = tab2.addAnonymousTemp(?)
      val newPairInstr = IRNewPair(freshPair, op1, op2)
      (instrs1 ++ instrs2 :+ newPairInstr, freshPair, tab2)

    case PairElement(pe) =>
      // reading from fst or snd
      generateIRPairElem(pe, tempTable)

    case FunctionCall(fnExpr, args) =>
      val (fnInstrs, fnOp, tabFn) = generateIRExpr(fnExpr, tempTable)
      val (paramInstrs, paramOps, tabParams) =
        args.foldLeft((List.empty[IRInstr], List.empty[Operand], tabFn)) {
          case ((accI, accOps, accT), argE) =>
            val (i, op, t) = generateIRExpr(argE, accT)
            (accI ++ i, accOps :+ op, t)
        }
      val freshRet = tabParams.addAnonymousTemp(?)
      // use our helper to get the call name
      val callName = extractNameOperand(fnOp)
      val callInstr = List(IRCall(freshRet, callName, paramOps)) //, jumpEnd) ++
      (fnInstrs ++ paramInstrs ++ callInstr, freshRet, tabParams)
  }


  def generateIRExpr(expr: Expr, tempTable: TempVarTable
  ): (List[IRInstr], IRAtom, TempVarTable) = expr match {

    case IntExpr(value)  => (Nil, IRInt(value), tempTable)
    case Bool(value)     => (Nil, IRBool(value), tempTable)
    case Ch(value)       => (Nil, IRChar(value), tempTable)
    case Str(value)      => (Nil, getStringLabel(value) , tempTable)

    case PairLiteral =>
      // null pair
      (Nil, IRNull, tempTable)

    case Ident(QualName(qn)) =>
      tempTable.lookupQualifiedName(qn) match {
        case Some(temp) => (Nil, temp, tempTable)
        case None =>
          // optionally throw an error or create a new one
          // I think it should get the defined tempVar if exist, or create new one if not 
          val newTemp = tempTable.addTemp(qn)
          (Nil, newTemp, tempTable)
      }

    // array indexing on the left side => load from array
    case ArrayElem(baseExpr@Ident(QualName(qn)), indices) =>
      val finalType: SemType = SymbolTable.lookUpVar(qn).get match {
        case KnownType.Array(typ, dim) => 
          if (dim == indices.length) {
            typ
          } else {
            KnownType.Array(typ, dim - indices.length)
          }
      }
      val newTemp = tempTable.addAnonymousTemp(finalType)
      val (exprInstr, irAtom, tabL) = generateIRExpr(baseExpr, tempTable)
      val loadBaseArray = List(IRLoadArray(irAtom, tabL))
      val instrBuffer = ListBuffer[IRInstr]()
      var tempVarTable = tabL
      val finalLoad = finalType match {
        case KnownType.Array(_, _) => 
          for (i <- 0 until indices.length)  {
          val (instr, indexAtom, updatedTable) = generateIRExpr(indices(i), tempVarTable)
          instr.foreach(instrBuffer += _) 
          tempVarTable = updatedTable
          instrBuffer += IRArrLoad8(indexAtom)
          }
          val bringElementToStack = List(IRArrayPointerToStack(newTemp))
          instrBuffer.toList ++ bringElementToStack
        case KnownType.Char => 
          // Iterate through indices and generate instructions
          for (i <- 0 until indices.length)  {
            val (instr, indexAtom, updatedTable) = generateIRExpr(indices(i), tempVarTable)
            instr.foreach(instrBuffer += _) 
            tempVarTable = updatedTable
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
            val (instr, indexAtom, updatedTable) = generateIRExpr(indices(i), tempVarTable)
            instr.foreach(instrBuffer += _) 
            tempVarTable = updatedTable
            if (i != indices.length - 1) {
              instrBuffer += IRArrLoad8(indexAtom)
            } else {
              instrBuffer += IRArrLoad4(indexAtom)
            }
          }
          val bringElementToStack = List(IRArrayElementToStack(newTemp))
          instrBuffer.toList ++ bringElementToStack
      }

      
      (exprInstr ++ loadBaseArray ++ finalLoad, newTemp , tempVarTable)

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


  def generateIRLvalue(lv: Lvalue, tempTable: TempVarTable
  ): (List[IRInstr], Operand, TempVarTable) = lv match {
    case LvalueIdent(expr) =>
      generateIRExpr(expr, tempTable)

    // case LvalueArrayElem(ArrayElem(base, indices)) =>
    //   generateIRArrayElemAsLvalue(base, indices, tempTable)

    case LvaluePairElem(pe) =>
      generateIRPairElem(pe, tempTable)
  }

  // pair elem
  def generateIRPairElem(pe: PairElem, tempTable: TempVarTable
  ): (List[IRInstr], IRAtom, TempVarTable) = pe match {

    // fst p
    case Fst(lv) =>
      val (lvInstrs, lvOp, tabL) = generateIRLvalue(lv, tempTable)
      val fresh = tabL.addAnonymousTemp(?)
      val loadInstr = IRLoadFst(fresh, lvOp)
      (lvInstrs :+ loadInstr, fresh, tabL)

    // snd p
    case Snd(lv) =>
      val (lvInstrs, lvOp, tabL) = generateIRLvalue(lv, tempTable)
      val fresh = tabL.addAnonymousTemp(?)
      val loadInstr = IRLoadSnd(fresh, lvOp)
      (lvInstrs :+ loadInstr, fresh, tabL)
  }

  private def genUnaryOp(
      op: IROp,
      e: Expr,
      table: TempVarTable
  ): (List[IRInstr], IRAtom, TempVarTable) = {
    val (instrsE, atomE, tableE) = generateIRExpr(e, table)
    val newTemp = tableE.addAnonymousTemp(getSemTypeFromOp(op))
    val newExpr = IRUnOp(op, atomE)
    val newInstr = IRAssign(newTemp, newExpr)
    (instrsE:+ newInstr, newTemp, tableE)
  }

  private def genBinaryOp(
      op: IROp,
      left: Expr,
      right: Expr,
      table: TempVarTable
  ): (List[IRInstr], IRAtom, TempVarTable) = {
    val (instrsL, atomL, tableL) = generateIRExpr(left, table)
    val (instrsR, atomR, tableR) = generateIRExpr(right, tableL)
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
