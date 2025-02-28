package wacc
import ASTToIRGenerator._
import ArrayIRHelper._
import IRHelpers.extractName
import scala.collection.mutable.ListBuffer

object AssignmentHelper {
  def generateIRLvalue(
      lhs: Lvalue,
      table: TempVarTable,
      paramTable: Option[IRParamTable]
  ): (List[IRInstr], IRAtom, TempVarTable) = lhs match {
    case LvalueIdent(ident) => generateIRExpr(ident, table, paramTable)
    case LvaluePairElem(pe) => generateIRPairElem(pe, table, paramTable)
    case LvalueArrayElem(arrayElem) =>
      generateIRExpr(arrayElem, table, paramTable)
  }
  def generateIRRvalue(
      rvalue: Rvalue,
      table: TempVarTable,
      paramTable: Option[IRParamTable]
  ): (List[IRInstr], IRAtom, TempVarTable) = rvalue match {

    case RvalueExpr(expr) =>
      generateIRExpr(expr, table, paramTable)

    case NewPair(ex1, ex2) =>
      // allocate pair and store ex1->fst, ex2->snd
      val (instrs1, atom1, tab1) = generateIRExpr(ex1, table, paramTable)
      val (instrs2, atom2, tab2) = generateIRExpr(ex2, tab1, paramTable)
      // will update the type during assignment
      val freshPair = tab2.addAnonymousTemp(?)
      val newPairInstr = IRNewPair(freshPair, atom1, atom2)
      (instrs1 ++ instrs2 :+ newPairInstr, freshPair, tab2)

    case PairElement(pe) => generateIRPairElem(pe, table, paramTable)

    case ArrayLiteral(exprs) => allocateArray(exprs, table, paramTable)

    case FunctionCall(fnExpr @ Ident(QualName(qn)), args) =>
      val (paramInstrs, paramAtoms, tabParams) =
        args.foldLeft((List.empty[IRInstr], List.empty[IRAtom], table)) {
          case ((accI, accOps, accT), argE) =>
            val (i, op, t) = generateIRExpr(argE, accT, paramTable)
            (accI ++ i, accOps :+ op, t)
        }
      val funcNameLabel = IRLabel(extractName(fnExpr))
      val loadArgs = List(IRLoadArgs(funcNameLabel, paramAtoms))

      val returnType = SymbolTable.lookUpFunc(qn) match {
        case Some(_, typ, _) => typ
        case _               => ?
      }
      // unsure whether return type is useful in the funcIRMap, but keep it until we finish functions
      val freshRet = tabParams.addAnonymousTemp(returnType)
      // use our helper to get the call name
      val callInstr = List(IRCall(freshRet, funcNameLabel))

      (paramInstrs ++ loadArgs ++ callInstr, freshRet, tabParams)

    case _ => throw new RuntimeException(s"unexpected match of RValue")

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
  //   def getSemTypeFromLhs(lhs: Lvalue, table: TempVarTable): SemType ={
  //   lhs match {
  //     case LvalueIdent(Ident(QualName(qn))) => SymbolTable.lookUpVar(qn).get
  //     case LvaluePairElem(Fst(lv)) =>
  //       val KnownType.Pair(t1, _) = getSemTypeFromLhs(lv, table)
  //       t1
  //     case LvaluePairElem(Snd(lv)) =>
  //       val KnownType.Pair(_, t2) = getSemTypeFromLhs(lv, table)
  //       t2
  //   }
  // }
  // def getSemTypeFromIR(atom: IRAtom, table: TempVarTable): SemType = atom match {
  //   case IRInt(_) => KnownType.Int
  //   case IRBool(_) => KnownType.Bool
  //   case IRChar(_) => KnownType.Char
  //   case IRTemp(id) => table.lookupType(id).get
  // }

  def generateIRPairElem(
      pairElem: PairElem,
      table: TempVarTable,
      paramTable: Option[IRParamTable]
  ): (List[IRInstr], IRTemp, TempVarTable) = pairElem match {
    case Fst(lv) =>
      val (lvInstrs, pairTemp, tabL) = generateIRLvalue(lv, table, paramTable)
      val KnownType.Pair(t1, _) = tabL.lookupType(pairTemp).get: @unchecked
      val freshTemp = tabL.addAnonymousTemp(t1)
      val loadInstr: IRInstr = IRLoadFst(freshTemp, pairTemp)
      (lvInstrs :+ loadInstr, freshTemp, tabL)
    case Snd(lv) =>
      val (lvInstrs, pairTemp, tabL) = generateIRLvalue(lv, table, paramTable)
      val KnownType.Pair(_, t2) = tabL.lookupType(pairTemp).get: @unchecked
      val freshTemp = tabL.addAnonymousTemp(t2)
      val loadInstr: IRInstr = IRLoadSnd(freshTemp, pairTemp)
      (lvInstrs :+ loadInstr, freshTemp, tabL)
  }

  // load the correct address to x7
  // do not access the element yet
  def loadArrayElemAddr(
      baseExpr: Expr,
      indices: List[Expr],
      table: TempVarTable,
      paramTable: Option[IRParamTable]
  ): (
      (
          List[IRInstr],
          SemType,
          TempVarTable
      )
  ) = {
    val Ident(QualName(qn)) = baseExpr: @unchecked
    val finalType: SemType = SymbolTable.lookUpVar(qn).get match {
      case KnownType.Array(typ, dim) =>
        if (dim == indices.length) {
          typ match {
            case KnownType.Array(t, _) => t
            case t                     => t
          }
        } else {
          KnownType.Array(typ, dim - indices.length)
        }
      case t => t
    }
    val (exprInstr, irAtom, tabL) = generateIRExpr(baseExpr, table, paramTable)
    val loadBaseArray = IRLoadArray(irAtom, tabL)
    val instrBuffer = ListBuffer[IRInstr]()
    var tempVarTable = tabL
    if (indices.length == 1) {
      (exprInstr ++ List(loadBaseArray), finalType, tabL)
    } else {
      for (i <- 0 until indices.length - 1) {
        val (instr, indexAtom, updatedTable) =
          generateIRExpr(indices(i), tempVarTable, paramTable)
        instr.foreach(instrBuffer += _)
        if (i == 0) {
          instrBuffer += loadBaseArray
        }
        instrBuffer += IRArrLoad8(indexAtom)
        tempVarTable = updatedTable
      }
      (exprInstr ++ instrBuffer.toList, finalType, tempVarTable)
    }
  }
}
