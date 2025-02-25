package wacc
import ASTToIRGenerator._
object AssignmentHelper {
    def generateIRLvalue(lhs: Lvalue, table: TempVarTable
    ): (List[IRInstr], IRAtom, TempVarTable) = lhs match {
        case LvalueIdent(ident) => generateIRExpr(ident, table)
        case LvaluePairElem(Fst(lv)) => 
            val (lvInstrs, lvOp@IRTemp(temp), tabL) = generateIRLvalue(lv,table)
            // val typ = tabL.lookupType(temp).get match {
            //     case KnownType.Pair(t1, _) => t1
            // }
            val fresh = tabL.addAnonymousTemp(?)
            val loadInstr: IRInstr  = IRLoadFst(fresh, lvOp)
            (lvInstrs :+ loadInstr, fresh, tabL)
        case LvaluePairElem(Snd(lv)) => 
            val (lvInstrs, lvOp@IRTemp(temp), tabL) = generateIRLvalue(lv,table)
            // val typ = tabL.lookupType(temp).get match {
            //     case KnownType.Pair(_, t2) => t2
            // }
            val fresh = tabL.addAnonymousTemp(?)
            val loadInstr: IRInstr = IRLoadFst(fresh, lvOp)
            (lvInstrs :+ loadInstr, fresh, tabL)
    }
    def generateIRRvalue(rvalue: Rvalue, tempTable: TempVarTable
  ): (List[IRInstr], IRAtom, TempVarTable) = rvalue match {

    case RvalueExpr(expr) =>
      generateIRExpr(expr, tempTable)

    case NewPair(ex1, ex2) =>
      // allocate pair and store ex1->fst, ex2->snd
      val (instrs1, op1, tab1) = generateIRExpr(ex1, tempTable)
      val (instrs2, op2, tab2) = generateIRExpr(ex2, tab1)
    //   val t1 = getSemTypeFromIR(op1, tab2)
    //   val t2 = getSemTypeFromIR(op2, tab2)
    //   val typ = KnownType.Pair(t1, t2)
      val freshPair = tab2.addAnonymousTemp(?)
      val newPairInstr = IRNewPair(freshPair, op1, op2)
      (instrs1 ++ instrs2 :+ newPairInstr, freshPair, tab2)

    case PairElement(pe) => pe match {
        case Fst(lv) =>
            val (lvInstrs, lvOp, tabL) = generateIRLvalue(lv,tempTable)
            // val typ = tabL.lookupType(temp).get match {
            //     case KnownType.Pair(t1, _) => t1
            // }
            val fresh = tabL.addAnonymousTemp(?)
            val loadInstr: IRInstr = IRLoadFst(fresh, lvOp)
            (lvInstrs :+ loadInstr, fresh, tabL)
        case Snd(lv) => 
            val (lvInstrs, lvOp, tabL) = generateIRLvalue(lv, tempTable)
            // val typ = tabL.lookupType(temp).get match {
            //     case KnownType.Pair(_, t2) => t2
            // }
            val fresh = tabL.addAnonymousTemp(?)
            val loadInstr: IRInstr = IRLoadFst(fresh, lvOp)
            (lvInstrs :+ loadInstr, fresh, tabL)
    }
      // reading from fst or snd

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
    def getSemTypeFromLhs(lhs: Lvalue, table: TempVarTable): SemType ={
    lhs match {
      case LvalueIdent(Ident(QualName(qn))) => SymbolTable.lookUpVar(qn).get
      case LvaluePairElem(Fst(lv)) => 
        val KnownType.Pair(t1, _) = getSemTypeFromLhs(lv, table)
        t1
      case LvaluePairElem(Snd(lv)) => 
        val KnownType.Pair(_, t2) = getSemTypeFromLhs(lv, table)
        t2
    }
  }
  def getSemTypeFromIR(atom: IRAtom, table: TempVarTable): SemType = atom match {
    case IRInt(_) => KnownType.Int
    case IRBool(_) => KnownType.Bool
    case IRChar(_) => KnownType.Char
    case IRTemp(id) => table.lookupType(id).get
  }
}