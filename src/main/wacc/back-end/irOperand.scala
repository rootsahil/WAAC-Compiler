package wacc

import scala.collection.mutable

sealed trait Operand

// Imm 
case class IRInt(value: BigInt)   extends Operand
case class IRBool(value: Boolean) extends Operand
case class IRChar(value: Char)    extends Operand
case class IRString(value: String)extends Operand

case object IRNull extends Operand

case class IRVar(qn: QualifiedName) extends Operand
case class IRTemp(id: Int)          extends Operand

case class IRArrayLocation(base: Operand, index: Operand) extends Operand

enum IROp {
  case Add, Sub, Mul, Div, Mod
  case Gt, Gte, Lt, Lte
  case Eq, Neq
  case And, Or
  case Not, Neg, Len, Ord, Chr
}

case class IRBinOp(op: IROp, left: Operand, right: Operand) extends Operand
case class IRUnOp(op: IROp, exp: Operand) extends Operand
