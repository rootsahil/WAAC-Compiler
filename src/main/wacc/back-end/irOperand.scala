package wacc

enum IROp {
    case Add, Sub, Mul, Div, Mod
    case Gt, Gte, Lt, Lte
    case Eq, Neq
    case And, Or
    case Not, Neg, Len, Ord, Chr
}

sealed trait Operand 

case class IRInt(value: BigInt)            extends Operand
case class IRBool(value: Boolean)          extends Operand
case class IRChar(value: Char)             extends Operand
case class IRString(value: String)         extends Operand
case class IRVar(qn: QualifiedName)        extends Operand  
case class IRTemp(id: Int)                 extends Operand
case class IRUnaryOp(op: IROp, value: Operand) extends Operand
case class IRBinaryOp(op: IROp, left: Operand, right: Operand) extends Operand

// TODO: Pair, arrayelem
