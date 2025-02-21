package wacc 

    def binaryOpAsmGen(dest: IRTemp, op: IROp, left: IRAtom, right: IRAtom, table: TempVarTable): List[AsmInstr] = {
      val destReg = RegX(11)
      var label = Label("")
      val opInstr = op match {
        case IROp.Add  => List(ADDS(destReg, RegX(9), RegX(10)))
        case IROp.Sub  => List(SUBS(destReg, RegX(9), RegX(10)))
        case IROp.Mul  => List(SMULL(destReg, RegW(9), RegW(10)))
        case IROp.Div  => List(SDIV(destReg, RegX(9), RegX(10)))
        case IROp.Mod  => List(SDIV(RegX(11), RegX(9), RegX(10)), MSUB(destReg, RegX(11), RegX(10), RegX(9)))
        case IROp.And  =>
          label = genGenericLabel()
          List(
            CMP(RegX(9), Imm(1)),
            BNE(label)
          )
        case IROp.Or   =>
          label = genGenericLabel()
          List(
            CMP(RegX(9), Imm(1)),
            BEQ(label)
          )

        case IROp.Eq | IROp.Neq | IROp.Lt | IROp.Lte | IROp.Gt | IROp.Gte =>
          List(
            CMP( RegX(9), RegX(10))
          ) ++ (op match {
            case IROp.Eq  => List(CSET(RegX(11), CF.EQ))
            case IROp.Neq => List(CSET(RegX(11), CF.NE))
            case IROp.Lt  => List(CSET(RegX(11), CF.LT))
            case IROp.Lte => List(CSET(RegX(11), CF.LE))
            case IROp.Gt  => List(CSET(RegX(11), CF.GT))
            case IROp.Gte => List(CSET(RegX(11), CF.GE))
            case _        => Nil
          })

        case _ => throw new RuntimeException(s"Unsupported binary operation: $op")
      }

      val leftInstrs  = loadOperand(left, RegX(9), table)  
      val rightInstrs = loadOperand(right, RegX(10), table) 

      val storeInstr = if (isArithmeticOrBool(op)) List(STR(destReg, StackAddr(table.getOffsetFromTemp(dest)))) else Nil

      val andOrStore = List(
        CMP(RegX(10), Imm(1)),
        LabelDef(label),
        CSET(destReg, CF.EQ),
        STR(destReg, StackAddr(table.getOffsetFromTemp(dest)))
      )

      if (isArithmeticOrBool(op)) then
        leftInstrs ++ rightInstrs ++ opInstr ++ storeInstr
      else if (isAndorOr(op)) then
        leftInstrs ++ opInstr ++ rightInstrs ++ andOrStore
      else
        leftInstrs ++ opInstr ++ rightInstrs
  }

  def unaryOpAsmGen(dest: IRTemp, op: IROp, exp: IRAtom, table: TempVarTable): List[AsmInstr] = {
    val destReg = RegX(11)
    val opInstr = op match {
      case IROp.Not  =>
      List(
        CMP(RegX(9), Imm(1)),
        CSET(destReg, CF.NE)
      )
      case IROp.Neg  =>
      List(
        NEGS(destReg, RegX(9))
      )
      case _ => throw new RuntimeException(s"Unsupported unary operation: $op")
    }

    val expInstrs  = loadOperand(exp, RegX(9), table)  
    val storeInstr = List(STR(destReg, StackAddr(table.getOffsetFromTemp(dest))))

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

  // Label generator
  private var labelCounter = 0
  private def genGenericLabel(): Label = {
    val labelName = s".L$labelCounter"
    labelCounter += 1
    Label(labelName)
  }