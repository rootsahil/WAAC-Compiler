package wacc

import parsley.generic.{ParserBridge2, ParserBridge1, ParserBridge0, ParserBridge3}
import parsley.combinator.option
import parsley.Parsley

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

case object PairLiteral extends Expr, ParserBridge0[Expr]

case class Ident(v: String) extends Expr
object Ident extends ParserBridge1[String, Expr]

case class ArrayElem(name: Expr, indices: List[Expr]) extends Expr
object ArrayElem extends ParserBridge2[Expr, List[Expr], Expr]

object ArrayOrIdent extends ParserBridge2[String, Option[List[Expr]], Expr] {
    def apply(ident: String, indices: Option[List[Expr]]) = indices match {
        case None => Ident(ident)
        case Some(es) => ArrayElem(Ident(ident), es)
    }
}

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

case object SkipStmt extends Stmt, ParserBridge0[Stmt]

case class VarDeclStmt(varType: Type, ident: Expr, value: Rvalue) extends Stmt
// object VarDeclStmt extends ParserBridge3[Type, Ident, Rvalue, VarDeclStmt] {
//     lazy val parser: Parsley[VarDeclStmt] =
//     for {
//       varType <- Type.parser
//       ident   <- Ident.parser
//       value   <- lexer.assign *> Rvalue.parser
//     } yield VarDeclStmt(varType, ident, value)
// }

case class AssignmentStmt(ident: Lvalue, value: Rvalue) extends Stmt

case class ReadStmt(value: Lvalue) extends Stmt

case class FreeStmt(expr: Expr)extends Stmt

case class ReturnStmt(expr: Expr)extends Stmt

case class ExitStmt(expr: Expr)extends Stmt

case class PrintStmt(expr: Expr)extends Stmt

case class PrintlnStmt(expr: Expr)extends Stmt

case class IfStmt(cond: Expr, thenBranch: Stmt, elseBranch: Stmt) extends Stmt

case class WhileStmt(cond: Expr, body: Stmt) extends Stmt

case class BlockStmt(stmt: Stmt) extends Stmt
// object BlockStmt extends ParserBridge0[Stmt] {
//   def parser: Parsley[Stmt] =
//     (lexer.begin *> Stmt.parser <* lexer.end).map(BlockStmt)
// }

case class CompoundStmt(statements: List[Stmt]) extends Stmt
// object CompoundStmt extends ParserBridge0[List[Stmt]] {
//   def parser: Parsley[List[Stmt]] =
//     Stmt.parser.sepBy1(lexer.semicolon)
// }

sealed trait Lvalue

sealed trait Rvalue
case class RvalueExpr(expr: Expr) extends Rvalue
case class ArrayLiteral(elements: List[Expr]) extends Rvalue
case class NewPair(first: Expr, second: Expr) extends Rvalue
case class PairElement(pairElem: PairElem) extends Rvalue
case class FunctionCall(ident: Expr, args: List[Expr]) extends Rvalue

// object Rvalue extends ParserBridge0[Rvalue] {
//   def parser: Parsley[Rvalue] =
//       RvalueExpr.parser <|>
//       ArrayLiteral.parser <|>
//       NewPair.parser <|>
//       PairElement.parser <|>
//       FunctionCall.parser
// }

sealed  trait PairElem 
case class Fst(value: Lvalue) extends PairElem
case class Snd(value: Rvalue) extends PairElem

sealed trait Type 
// object Type extends ParserBridge0[Type] {
//   def parser: Parsley[Type] =
//     Parsley.pure(IntType) // Always returns `IntType` as a placeholder
// }

case class Program(functions: List[Func], stmt: Stmt)

case class Func(funcReturnType: Type, ident: Expr, params: List[Param], stmt: Stmt)

case class Param(paramType: Type, ident: Expr)