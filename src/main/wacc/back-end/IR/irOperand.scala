package wacc

import scala.collection.mutable

sealed trait Operand
sealed trait IRAtom extends Operand
sealed trait IRExpr extends Operand
// Imm 
case class IRInt(value: BigInt)   extends IRAtom
case class IRBool(value: Boolean) extends IRAtom
case class IRChar(value: Char)    extends IRAtom
// case class IRString(value: String)extends IRExpr

case object IRRegForArrayElem extends IRAtom

case object IRNull extends IRAtom

case class IRVar(qn: QualifiedName) extends Operand
case class IRTemp(id: Int)          extends IRAtom

case class IRArrayLocation(base: IRAtom, index: Operand) extends Operand

enum IROp {
  case Add, Sub, Mul, Div, Mod
  case Gt, Gte, Lt, Lte
  case Eq, Neq
  case And, Or
  case Not, Neg, Len, Ord, Chr
}

case class IRBinOp(op: IROp, left: IRAtom, right: IRAtom) extends IRExpr
case class IRUnOp(op: IROp, exp: IRAtom) extends IRExpr

case class IRLabel(label: String) extends IRAtom 
case class IRStringLabel(label: String) extends IRAtom
