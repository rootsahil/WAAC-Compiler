package wacc 
import AsmHelper._
import LabelGenerator._
    // convention: load left expression to RegX(9), right to RegX(10), result to RegX(11) 
    // and then store to the dest TempVar
    def binaryOpAsmGen(dest: IRTemp, op: IROp, left: IRAtom, right: IRAtom, table: TempVarTable): List[AsmInstr] = {
      val destReg = RegX(11)
      val leftReg = RegX(9)
      val rightReg = RegX(10)
      var label = Label("")
      val opInstr = op match {
        case IROp.Add  => List(ADDS(destReg, leftReg, rightReg ))
        case IROp.Sub  => List(SUBS(destReg, leftReg, rightReg ))
        case IROp.Mul  => List(SMULL(destReg, leftReg, rightReg ))
        case IROp.Div  => List(SDIV(destReg, leftReg, rightReg ))
        case IROp.Mod  => List(SDIV(destReg, leftReg, rightReg ), 
                               MSUB(destReg, destReg, rightReg , leftReg))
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

      val leftInstrs  = loadOperand(left, leftReg, table)  
      val rightInstrs = loadOperand(right, rightReg, table) 

      val storeInstr = List(STR(destReg, Imm(table.getOffsetFromTemp(dest))))

      val andOrStore = List(
        CMP(rightReg, Imm(1)),
        LabelDef(label),
        CSET(destReg, CF.EQ),
        STR(destReg, Imm(table.getOffsetFromTemp(dest)))
      )

      if (isAndorOr(op)) then
        leftInstrs ++ opInstr ++ rightInstrs ++ andOrStore
      else
        leftInstrs ++ rightInstrs ++ opInstr ++ storeInstr
  }
  // load the expr to RegX(9), then save the result in RegX(11)
  // then store it in the dest IRTemp 
  def unaryOpAsmGen(dest: IRTemp, op: IROp, exp: IRAtom, table: TempVarTable): List[AsmInstr] = {
    val destReg = RegX(11)
    val expInstrs = loadOperand(exp, RegX(9), table)  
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
      case IROp.Len =>
      List(
        LDR_GENERAL(destReg, RegX(9), Some(Imm(-BYTES_PER_ARRAY_ELEMENT)), Some(OfsMode.PreIndex))
      )
      case _ => throw new RuntimeException(s"Unsupported unary operation: $op")
    }
    val storeInstr = List(STR(destReg, Imm(table.getOffsetFromTemp(dest))))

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
