package wacc 
import AsmHelper._
import LabelGenerator._
import IOHelper.*

// convention: load left expression to tempRegPtr, right to RegX(10), result to RegX(11) 
// and then store to the dest TempVar
  def binaryOpAsmGen(
  dest: IRAtom, 
  op: IROp, left: IRAtom,
   right: IRAtom, 
   table: TempVarTable, 
   paramTable: Option[IRParamTable]): List[AsmInstr] = {
  val destReg = tempDestRegW
  val destMulReg = tempDestRegX
  val leftReg = tempRegExprW
  val rightReg = rightOpTempRegW
  var label = Label("")
  val opInstr = op match {
    case IROp.Add  =>
      FunctionMap.addFunctions(errOverflowFuncDefs)
      List(ADDS(destReg, leftReg, rightReg ), BVS(errOverflowLabel))
    case IROp.Sub  =>
      FunctionMap.addFunctions(errOverflowFuncDefs)
      List(SUBS(destReg, leftReg, rightReg ), BVS(errOverflowLabel))
    case IROp.Mul  =>
      FunctionMap.addFunctions(errOverflowFuncDefs)
      List(
        SMULL(destMulReg, leftReg, rightReg ),
        CMPE(destMulReg, destReg, SXTW),
        BNE(errOverflowLabel))
    case IROp.Div  => checkAndDivInstr(destReg, leftReg, rightReg)
    case IROp.Mod  =>
      checkAndDivInstr(destReg, leftReg, rightReg) ++
      List(MSUB(destReg, destReg, rightReg ,leftReg))
    case IROp.BAnd  => List(ASM_AND(destReg, leftReg, rightReg))
    case IROp.BOr   => List(ORR(destReg, leftReg, rightReg))
    case IROp.BXor   => List(EOR(destReg, leftReg, rightReg))
    case IROp.And  =>
      label = genGenericLabel()
      List(
        CMP(leftReg, Imm(1)),
        BNE(label)
      )
    case IROp.Or   =>
      label = genGenericLabel()
      List(
        CMP(leftReg, Imm(1)),
        BEQ(label)
      )

    case IROp.Eq | IROp.Neq | IROp.Lt | IROp.Lte | IROp.Gt | IROp.Gte =>
      List(
        CMP( leftReg, rightReg)
      ) ++ (op match {
        case IROp.Eq  => List(CSET(destReg, CF.EQ))
        case IROp.Neq => List(CSET(destReg, CF.NE))
        case IROp.Lt  => List(CSET(destReg, CF.LT))
        case IROp.Lte => List(CSET(destReg, CF.LE))
        case IROp.Gt  => List(CSET(destReg, CF.GT))
        case IROp.Gte => List(CSET(destReg, CF.GE))
        case _        => Nil
      })

    case _ => throw new RuntimeException(s"Unsupported binary operation: $op")
  }

  val leftInstrs  = loadOperand(left, leftReg, table, paramTable)  
  val rightInstrs = loadOperand(right, rightReg, table, paramTable) 

  val storeInstr = dest match {
      case t: IRTemp => storeTemp(t, destReg, table)
      case p: IRParam => storeParam(p, destReg, paramTable.get)
      case _ =>
            throw new RuntimeException(s"Unsupported store at dest: $dest")
  }

  val andOrStore = List(
    CMP(rightReg, Imm(1)),
    LabelDef(label),
    CSET(destReg, CF.EQ)
  ) ++ storeInstr

  if (isAndorOr(op)) then
    leftInstrs ++ opInstr ++ rightInstrs ++ andOrStore
  else
    leftInstrs ++ rightInstrs ++ opInstr ++ storeInstr
}

// load the expr to tempRegExprX, then save the result in RegX(11)
// then store it in the dest IRTemp 
def unaryOpAsmGen(dest: IRAtom, op: IROp, exp: IRAtom, table: TempVarTable, paramTable: Option[IRParamTable]): List[AsmInstr] = {
  val destReg = tempDestRegW
  val destChrReg = tempDestRegX
  val expReg = tempRegExprW
  val expChrReg = tempRegExprX
  val opInstr = op match {
  case IROp.Not  =>
    List(
      CMP(expReg, Imm(1)),
      CSET(destReg, CF.NE)
    )
  case IROp.BNot  =>
    List(
      MVN(destReg, expReg)
    )
  case IROp.Neg  =>
    FunctionMap.addFunctions(errOverflowFuncDefs)
    List(
      NEGS(destReg, expReg),
      BVS(errOverflowLabel)
    )
  case IROp.Ord =>
    List()
  case IROp.Chr =>
    FunctionMap.addFunctions(errBadChrFuncDefs)
    List(
      TST(destReg, Imm(CHR_COMPARE)),
      CSEL(expChrReg, destChrReg, expChrReg, CF.NE),
      BNE(errBadChrLabel)
    )
  case IROp.Len =>
    List(
      LDUR(destReg, tempRegExprX, Some(Imm(-BYTES_PER_ARRAY_ELEMENT)), Some(OfsMode.SignedOffset))
    )
  case _ => throw new RuntimeException(s"Unsupported unary operation: $op")
}

  val expInstrs  = loadOperand(exp, if op != IROp.Ord && op != IROp.Chr then tempRegExprX else destReg, table, paramTable)  
  val storeInstr = dest match {
    case t: IRTemp => storeTemp(t, destReg, table)
    case p: IRParam => storeParam(p, destReg, paramTable.get)
    case _ =>
            throw new RuntimeException(s"Unsupported store at dest: $dest")
  }

  expInstrs ++ opInstr ++ storeInstr
}

def isArithmeticOrBool(op: IROp): Boolean = op match {
  case IROp.Add | IROp.Sub | IROp.Mul | IROp.Div | IROp.Mod |
        IROp.Eq | IROp.Neq | IROp.Gt | IROp.Lt | IROp.Gte | IROp.Lte => true  
  case _ => false  
}

def isAndorOr(op: IROp): Boolean = op match {
  case IROp.And | IROp.Or => true  
  case _ => false  
}

val errOverflowFunc: List[AsmInstr] =
  generateWordsHelper(List((errOverflowStrLabel, errOverflowMsg))) ++
  List(
    LabelDef(errOverflowLabel),
    ADR(errorReturnReg, errOverflowStrLabel),
    BL(prints),
    MOV(returnRegW, Imm(ERROR_EXIT_CODE)),
    BL(exitLabel)
  )

val errOverflowFuncDefs: FuncDefs = List((prints, funcPrints), (errOverflowLabel, errOverflowFunc))

def checkAndDivInstr(destReg: RegW, leftReg: RegW, rightReg: RegW): List[AsmInstr] =
  FunctionMap.addFunctions(errDivZeroFuncDefs)
  List(
    CMP(rightReg, ZERO_IMMEDIATE),
    BEQ(errDivZeroLabel),
    SDIV(destReg, leftReg, rightReg)
  )

val errDivZeroFunc: List[AsmInstr] =
  generateWordsHelper(List((errDivZeroStrLabel, errDivZeroMsg))) ++
  List(
    LabelDef(errDivZeroLabel),
    ADR(errorReturnReg, errDivZeroStrLabel),
    BL(prints),
    MOV(returnRegW, Imm(ERROR_EXIT_CODE)),
    BL(exitLabel)
  )

val errDivZeroFuncDefs: FuncDefs = List((prints, funcPrints), (errDivZeroLabel, errDivZeroFunc))

val errBadChrFunc: List[AsmInstr] =
  generateWordsHelper(List((errBadChrStrLabel, errBadCharMsg))) ++
  List(
    LabelDef(errBadChrLabel),
    ADR(errorReturnReg, errBadChrStrLabel),
    BL(printfLabel),
    MOV(returnRegX, Imm(0)),
    BL(flushLabel),
    MOV(returnRegW, Imm(ERROR_EXIT_CODE)),
    BL(exitLabel)
  )

val errBadChrFuncDefs: FuncDefs = List((errBadChrLabel, errBadChrFunc))
