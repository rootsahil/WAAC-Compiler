package wacc

sealed trait Expr

// Base expressions
case class Int(x: BigInt) extends Expr
case class Bool(value: Boolean) extends Expr
case class Char(value: Char) extends Expr
case class Str(value: String) extends Expr
case class Pair(left: Expr, right: Expr) extends Expr
case class Ident(v: String) extends Expr
case class ArrayElem(name: Ident, indices: List[Expr]) extends Expr

// Unary and binary operators
case class Not(x: Expr) extends Expr
case class Neg(x: Expr) extends Expr
case class Len(x: Expr) extends Expr
case class Ord(x: Expr) extends Expr
case class Chr(x: Expr) extends Expr

case class Mul(x: Expr, y: Expr) extends Expr
case class Div(x: Expr, y: Expr) extends Expr
case class Mod(x: Expr, y: Expr) extends Expr
case class Add(x: Expr, y: Expr) extends Expr
case class Sub(x: Expr, y: Expr) extends Expr
case class Gt(x: Expr, y: Expr) extends Expr
case class Gte(x: Expr, y: Expr) extends Expr
case class Lt(x: Expr, y: Expr) extends Expr
case class Lte(x: Expr, y: Expr) extends Expr
case class Eq(x: Expr, y: Expr) extends Expr
case class Neq(x: Expr, y: Expr) extends Expr
case class And(x: Expr, y: Expr) extends Expr
case class Or(x: Expr, y: Expr) extends Expr
