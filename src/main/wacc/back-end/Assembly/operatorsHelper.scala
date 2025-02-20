package wacc 

def binaryOpAsmGen(dest: IRTemp, op: IROp, left: IRAtom, right: IRAtom, table: TempVarTable): List[AsmInstr] = {
      val leftInstrs  = loadOperand(left, RegX(9), table)  
      val rightInstrs = loadOperand(right, RegX(10), table) 

      val destReg = RegX(11)

      val opInstr = op match {
        case IROp.Add  => List(ADDS(destReg, RegX(9), RegX(10)))
        case IROp.Sub  => List(SUBS(destReg, RegX(9), RegX(10)))
        case IROp.Mul  => List(SMULL(destReg, RegW(9), RegW(10)))
        case IROp.Div  => List(SDIV(destReg, RegX(9), RegX(10)))
        case IROp.And  => List(AND(destReg, RegX(9), RegX(10)))
        case IROp.Or   => List(ORR(destReg, RegX(9), RegX(10)))

        case IROp.Eq | IROp.Neq | IROp.Lt | IROp.Lte | IROp.Gt | IROp.Gte =>
          List(
            CMP( RegX(9), RegX(10))
          ) ++ (op match {
            case IROp.Eq  => List(BEQ(Label("label_true")))
            case IROp.Neq => List(BNE(Label("label_true")))
            case IROp.Lt  => List(BLT(Label("label_true")))
            case IROp.Lte => List(BLE(Label("label_true")))
            case IROp.Gt  => List(BGT(Label("label_true")))
            case IROp.Gte => List(BGE(Label("label_true")))
            case _        => Nil
          })

        case _ => throw new RuntimeException(s"Unsupported binary operation: $op")
      }

      val storeInstr = if (isArithmetic(op)) List(STR(destReg, StackAddr(table.getOffsetFromTemp(dest)))) else Nil

      leftInstrs ++ rightInstrs ++ opInstr ++ storeInstr
  }

def isArithmetic(op: IROp): Boolean = op match {
    case IROp.Add | IROp.Sub | IROp.Mul | IROp.Div | IROp.Mod => true  
    case _ => false  
}