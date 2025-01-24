package wacc

import parsley.generic.{ParserBridge2, ParserBridge1, ParserBridge0}

sealed trait Expr

// Base expressions
case class Int(x: BigInt) extends Expr
object Int extends ParserBridge1[BigInt, Expr]

case class Bool(value: Boolean) extends Expr
object Bool extends ParserBridge1[Boolean, Expr]

case class Char(value: Char) extends Expr
object Char extends ParserBridge1[Char, Expr]

case class Str(value: String) extends Expr
object Str extends ParserBridge1[String, Expr]


// case class Pair(left: Expr, right: Expr) extends Expr
// object Pair extends ParserBridge2[Expr, Expr, Expr]

case object PairLiteral extends Expr, ParserBridge0[Expr]

case class Ident(v: String) extends Expr
object Ident extends ParserBridge1[String, Expr]


case class ArrayElem(name: Expr, indices: List[Expr]) extends Expr
object ArrayElem extends ParserBridge2[Expr, List[Expr], Expr]

// Unary and binary operators
case class Not(x: Expr) extends Expr
object Not extends ParserBridge1[Expr, Expr]

case class Neg(x: Expr) extends Expr
object Neg extends ParserBridge1[Expr, Expr]

case class Len(x: Expr) extends Expr
object Len extends ParserBridge1[Expr, Expr]

case class Ord(x: Expr) extends Expr
object Ord extends ParserBridge1[Expr, Expr]

case class Chr(x: Expr) extends Expr
object Chr extends ParserBridge1[Expr, Expr]

case class Mul(x: Expr, y: Expr) extends Expr
object Mul extends ParserBridge2[Expr, Expr, Expr]

case class Div(x: Expr, y: Expr) extends Expr
object Div extends ParserBridge2[Expr, Expr, Expr]

case class Mod(x: Expr, y: Expr) extends Expr
object Mod extends ParserBridge2[Expr, Expr, Expr]

case class Add(x: Expr, y: Expr) extends Expr
object Add extends ParserBridge2[Expr, Expr, Expr]

case class Sub(x: Expr, y: Expr) extends Expr
object Sub extends ParserBridge2[Expr, Expr, Expr]

case class Gt(x: Expr, y: Expr) extends Expr
object Gt extends ParserBridge2[Expr, Expr, Expr]

case class Gte(x: Expr, y: Expr) extends Expr
object Gte extends ParserBridge2[Expr, Expr, Expr]

case class Lt(x: Expr, y: Expr) extends Expr
object Lt extends ParserBridge2[Expr, Expr, Expr]

case class Lte(x: Expr, y: Expr) extends Expr
object Lte extends ParserBridge2[Expr, Expr, Expr]

case class Eq(x: Expr, y: Expr) extends Expr
object Eq extends ParserBridge2[Expr, Expr, Expr]

case class Neq(x: Expr, y: Expr) extends Expr
object Neq extends ParserBridge2[Expr, Expr, Expr]

case class And(x: Expr, y: Expr) extends Expr
object And extends ParserBridge2[Expr, Expr, Expr]

case class Or(x: Expr, y: Expr) extends Expr
object Or extends ParserBridge2[Expr, Expr, Expr]

sealed trait Stmt

case class VarDeclStmt(varType: Type, ident: Expr, value: Rvalue) extends Stmt

case class AssignmentStmt(ident: Lvalue, value: Rvalue) extends Stmt

case class ReadStmt(value: Lvalue) extends Stmt

case class FreeStmt(expr: Expr)extends Stmt

case class ReturnStmt(expr: Expr)extends Stmt

case class ExitStmt(expr: Expr)extends Stmt

case class PrintStmt(expr: Expr)extends Stmt

case class PrintlnStmt(expr: Expr)extends Stmt

case class IfStmt(cond: Expr, thenBranch: Stmt, elseBranch: Stmt) extends Stmt

case class WhileStmt(cond: Expr, body: Stmt) extends Stmt

case class BeginEndStmt(stmt: Stmt) extends Stmt

case class BlockStmt(statements: List[Stmt]) extends Stmt

case object Skip extends Stmt

sealed trait Lvalue

sealed trait Rvalue

sealed trait Type 

case class Program(functions: List[Func], stmt: Stmt)

case class Func(funcReturnType: Type, ident: Expr, params: List[Param], stmt: Stmt)

case class Param(paramType: Type, ident: Expr)