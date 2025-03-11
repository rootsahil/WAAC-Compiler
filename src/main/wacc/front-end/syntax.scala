package wacc

import parsley.generic.{ParserBridge2, ParserBridge1, ParserBridge0}

// Define the base trait for all expressions in WACC
sealed trait Expr

// Integer expression case class with position tracking
case class IntExpr(x: BigInt)(val pos: (Int, Int)) extends Expr
object IntExpr extends ParserBridgePos1[BigInt, Expr]

// Boolean expression case class with position tracking
case class Bool(value: Boolean)(val pos: (Int, Int)) extends Expr
object Bool extends ParserBridgePos1[Boolean, Expr]

// Character expression case class with position tracking
case class Ch(value: Char)(val pos: (Int, Int)) extends Expr
object Ch extends ParserBridgePos1[Char, Expr]

// String expression case class with position tracking
case class Str(value: String)(val pos: (Int, Int)) extends Expr
object Str extends ParserBridgePos1[String, Expr]

// Pair literal expression as a case object
case object PairLiteral extends Expr, ParserBridge0[Expr]

// Define names as either string or qualified names
sealed trait NameType
case class StrName(value: String) extends NameType
object StrName extends ParserBridge1[String, NameType]
case class QualName(value: Int) extends NameType
object QualName extends ParserBridge1[Int, NameType]

// Identifier expression case class with position tracking
case class Ident(v: NameType)(val pos: (Int, Int)) extends Expr
object Ident extends ParserBridgePos1[NameType, Expr]

// Array element access case class with position tracking
case class ArrayElem(name: Expr, indices: List[Expr])(val pos: (Int, Int)) extends Expr
object ArrayElem extends ParserBridgePos2[Expr, List[Expr], Expr]

// Bridge for handling either an identifier or an array element
object ArrayOrIdent extends ParserBridgePos2[NameType, Option[List[Expr]], Expr] {
    def apply(ident: NameType, indices: Option[List[Expr]])(pos: (Int, Int)) = indices match {
        case None => Ident(ident)(pos) // If no indices, return as identifier
        case Some(es) => ArrayElem(Ident(ident)(pos), es)(pos) // Otherwise, return as ArrayElem
    }
}

// Unary operators for expressions
case class Not(x: Expr)(val pos: (Int, Int)) extends Expr
object Not extends ParserBridgePos1[Expr, Expr]

case class Neg(x: Expr)(val pos: (Int, Int)) extends Expr
object Neg extends ParserBridgePos1[Expr, Expr]

case class Len(x: Expr)(val pos: (Int, Int)) extends Expr
object Len extends ParserBridgePos1[Expr, Expr]

case class Ord(x: Expr)(val pos: (Int, Int)) extends Expr
object Ord extends ParserBridgePos1[Expr, Expr]

case class Chr(x: Expr)(val pos: (Int, Int)) extends Expr
object Chr extends ParserBridgePos1[Expr, Expr]

// Binary operators for expressions
case class Mul(x: Expr, y: Expr)(val pos: (Int, Int)) extends Expr
object Mul extends ParserBridgePos2[Expr, Expr, Expr]

case class Div(x: Expr, y: Expr)(val pos: (Int, Int)) extends Expr
object Div extends ParserBridgePos2[Expr, Expr, Expr]

case class Mod(x: Expr, y: Expr)(val pos: (Int, Int)) extends Expr
object Mod extends ParserBridgePos2[Expr, Expr, Expr]

case class Add(x: Expr, y: Expr)(val pos: (Int, Int)) extends Expr
object Add extends ParserBridgePos2[Expr, Expr, Expr]

case class Sub(x: Expr, y: Expr)(val pos: (Int, Int)) extends Expr
object Sub extends ParserBridgePos2[Expr, Expr, Expr]

case class Gt(x: Expr, y: Expr)(val pos: (Int, Int)) extends Expr
object Gt extends ParserBridgePos2[Expr, Expr, Expr]

case class Gte(x: Expr, y: Expr)(val pos: (Int, Int)) extends Expr
object Gte extends ParserBridgePos2[Expr, Expr, Expr]

case class Lt(x: Expr, y: Expr)(val pos: (Int, Int)) extends Expr
object Lt extends ParserBridgePos2[Expr, Expr, Expr]

case class Lte(x: Expr, y: Expr)(val pos: (Int, Int)) extends Expr
object Lte extends ParserBridgePos2[Expr, Expr, Expr]

case class Eq(x: Expr, y: Expr)(val pos: (Int, Int)) extends Expr
object Eq extends ParserBridgePos2[Expr, Expr, Expr]

case class Neq(x: Expr, y: Expr)(val pos: (Int, Int)) extends Expr
object Neq extends ParserBridgePos2[Expr, Expr, Expr]

case class And(x: Expr, y: Expr)(val pos: (Int, Int)) extends Expr
object And extends ParserBridgePos2[Expr, Expr, Expr]

case class Or(x: Expr, y: Expr)(val pos: (Int, Int)) extends Expr
object Or extends ParserBridgePos2[Expr, Expr, Expr]

case class BAnd(x: Expr, y: Expr)(val pos: (Int, Int)) extends Expr
object BAnd extends ParserBridgePos2[Expr, Expr, Expr]

case class BOr(x: Expr, y: Expr)(val pos: (Int, Int)) extends Expr
object BOr extends ParserBridgePos2[Expr, Expr, Expr]

case class BXor(x: Expr, y: Expr)(val pos: (Int, Int)) extends Expr
object BXor extends ParserBridgePos2[Expr, Expr, Expr]

case class BNot(x: Expr)(val pos: (Int, Int)) extends Expr
object BNot extends ParserBridgePos1[Expr, Expr]

// Statement classes
sealed trait Stmt

// Skip statement case object
case object SkipStmt extends Stmt, ParserBridge0[Stmt]

// Variable declaration statement case class
case class VarDeclStmt(varType: Type, ident: Expr, value: Rvalue)(val pos: (Int, Int)) extends Stmt
case object VarDeclStmt extends ParserBridgePos3[Type, Expr, Rvalue, Stmt]

// Assignment statement case class
case class AssignmentStmt(lhs: Lvalue, rhs: Rvalue)(val pos: (Int, Int)) extends Stmt
case object AssignmentStmt extends ParserBridgePos2[Lvalue, Rvalue, Stmt]

// Read statement case class
case class ReadStmt(value: Lvalue)(val pos: (Int, Int)) extends Stmt
case object ReadStmt extends ParserBridgePos1[Lvalue, Stmt]

// Free statement case class
case class FreeStmt(expr: Expr)(val pos: (Int, Int))extends Stmt
case object FreeStmt extends ParserBridgePos1[Expr, Stmt]

// Return statement case class
case class ReturnStmt(expr: Expr)(val pos: (Int, Int))extends Stmt
case object ReturnStmt extends ParserBridgePos1[Expr, Stmt]

// Exit statement case class
case class ExitStmt(expr: Expr)(val pos: (Int, Int))extends Stmt
case object ExitStmt extends ParserBridgePos1[Expr, Stmt]

// Print statement case class
case class PrintStmt(expr: Expr)(val pos: (Int, Int))extends Stmt
case object PrintStmt extends ParserBridgePos1[Expr, Stmt]

// Printline statement case class
case class PrintlnStmt(expr: Expr)(val pos: (Int, Int))extends Stmt
case object PrintlnStmt extends ParserBridgePos1[Expr, Stmt]

// If statement case class
case class IfStmt(cond: Expr, thenBranch: Stmt, elseBranch: Stmt)(val pos: (Int, Int)) extends Stmt
case object IfStmt extends ParserBridgePos3[Expr, Stmt, Stmt, Stmt]

// While statement case class
case class WhileStmt(cond: Expr, body: Stmt)(val pos: (Int, Int)) extends Stmt
case object WhileStmt extends ParserBridgePos2[Expr, Stmt, Stmt]

// Block statement case class
case class BlockStmt(stmt: Stmt)(val pos: (Int, Int)) extends Stmt
case object BlockStmt extends ParserBridgePos1[Stmt, Stmt]

// Statement list case class
case class Stmts(statements: List[Stmt])(val pos: (Int, Int)) extends Stmt
object Stmts extends ParserBridgePos1[List[Stmt], Stmt]

case class UncheckedStmt(stmt: Stmt)(val pos: (Int, Int)) extends Stmt
case object UncheckedStmt extends ParserBridgePos1[Stmt, Stmt]

// Lvalue classes
sealed trait Lvalue

// Parser bridge for either identifier or array element
object LvalueIdentOrArrayElem extends ParserBridgePos1[Expr, Lvalue] {
    def apply(identOrArrayElem: Expr)(pos: (Int, Int)) = identOrArrayElem match {
        case Ident(_) => LvalueIdent(identOrArrayElem)(pos) // Return as Ident
        case ArrayElem(_, _) => LvalueArrayElem(identOrArrayElem)(pos) // Return as ArrayElem
        case _ => throw new IllegalStateException("Unexpected case encountered") // Error for unexpected cases
    }
}

// Lvalue for identifiers
case class LvalueIdent(arrayElem: Expr)(val pos: (Int, Int)) extends Lvalue
object LvalueIdent extends ParserBridgePos1[Expr, Lvalue]

// Lvalue for array elements
case class LvalueArrayElem(arrayElem: Expr)(val pos: (Int, Int)) extends Lvalue
object LvalueArrayElem extends ParserBridgePos1[Expr, Lvalue]

// Lvalue for pair elements
case class LvaluePairElem(pairElem: PairElem)(val pos: (Int, Int)) extends Lvalue
object LvaluePairElem extends ParserBridgePos1[PairElem, Lvalue]

// Rvalue classes
sealed trait Rvalue

// Rvalue for expressions
case class RvalueExpr(expr: Expr)(val pos: (Int, Int)) extends Rvalue
object RvalueExpr extends ParserBridgePos1[Expr, Rvalue]

// Rvalue for array literals
case class ArrayLiteral(elements: List[Expr])(val pos: (Int, Int)) extends Rvalue
object ArrayLiteral extends ParserBridgePos1[List[Expr], Rvalue]

// Rvalue for new pair expressions
case class NewPair(first: Expr, second: Expr)(val pos: (Int, Int)) extends Rvalue
object NewPair extends ParserBridgePos2[Expr, Expr, Rvalue]

// Rvalue for pair element access
case class PairElement(pairElem: PairElem)(val pos: (Int, Int)) extends Rvalue
object PairElement extends ParserBridgePos1[PairElem, Rvalue]

// Function call Rvalue
case class FunctionCall(ident: Expr, args: List[Expr])(val pos: (Int, Int)) extends Rvalue
object FunctionCall extends ParserBridgePos2[Expr, List[Expr], Rvalue]

// Pair Element classes
sealed trait PairElem 

// Pair element for first element
case class Fst(value: Lvalue)(val pos: (Int, Int)) extends PairElem
object Fst extends ParserBridgePos1[Lvalue, PairElem]

// Pair element for second element
case class Snd(value: Lvalue)(val pos: (Int, Int)) extends PairElem
object Snd extends ParserBridgePos1[Lvalue, PairElem]

// Type classes
sealed trait Type 
sealed trait PairElemType
sealed trait BaseTypes extends Type, PairElemType

// Base types for the language
case object IntType extends BaseTypes with ParserBridge0[BaseTypes]
case object BoolType extends BaseTypes with ParserBridge0[BaseTypes]
case object CharType extends BaseTypes with ParserBridge0[BaseTypes]
case object StringType extends BaseTypes with ParserBridge0[BaseTypes]

// Array type definition
case class ArrayType(arrayType: Type, dimension: Int) extends Type, PairElemType

// Pair type definition
case class PairType(type1: PairElemType, type2: PairElemType) extends Type
object PairType extends ParserBridge2[PairElemType, PairElemType, Type]

// Pair keyword for type definition
case object PairKeyWord extends PairElemType with ParserBridge0[PairElemType]

// Function to parse types and arrays
object TypeOrArrayType1 extends ParserBridge2[Type, Option[List[Unit]], Type] {
  def apply(base: Type, brackets: Option[List[Unit]]) = brackets match {
    case None => base // Return base type if no brackets
    case Some(braces) => braces.foldLeft(base)((t, _) => ArrayType(t, braces.length)) // Construct array type
  }
}

// Function to parse types and arrays with pair types
object TypeOrArrayType2 extends ParserBridge2[Type & PairElemType, Option[List[Unit]], PairElemType] {
  def apply(base: Type & PairElemType, brackets: Option[List[Unit]]) = brackets match {
    case None => base // Return base type if no brackets
    case Some(braces) => braces.foldLeft(base)((t, _) => ArrayType(t, braces.length)) // Construct array type
  }
}

// Other classes
case class Program(imports: List[Import], functions: List[Func], stmt: Stmt)(val pos: (Int, Int)) // Program class containing functions and statements
object Program extends ParserBridgePos3[List[Import], List[Func], Stmt, Program]

case class Import(file: String)(val pos: (Int, Int))
object Import extends ParserBridgePos1[String, Import]

// Function class definition
trait ParamOrFuncTrait
case class Func(funcReturnType: Type, ident: Expr, params: List[Param], stmt: Stmt)(val pos: (Int, Int))
object Func extends ParserBridgePos4[Type, Expr, List[Param], Stmt, Func]

// Valid function definition with return check
object ValidFunc extends ParserBridgePos4[Type, Expr, List[Param], Stmt, Func] {
  def apply(funcReturnType: Type, ident: Expr, params: List[Param], stmt: Stmt)(pos: (Int, Int)) =
    if checkReturn(stmt) then // Ensure the function contains a return statement
      Func(funcReturnType, ident, params, stmt)(pos)
    else
      ErrorHandler.reportSyntactic(GenericSyntaxError("Function has no return type"))
      sys.exit(SYNTAX_ERROR_CODE)
}

// Check if the last statement is a return statement
def checkReturn(stmt: Stmt): Boolean = lastStmt(stmt) match {
  case ReturnStmt(_) => true
  case ExitStmt(_) => true
  case IfStmt(_, t, e) => checkReturn(t) && checkReturn(e) 
  case BlockStmt(s) => checkReturn(s)
  case _ => false
}

// Get the last statement in a block
def lastStmt(stmt: Stmt): Stmt = stmt match {
  case Stmts(statements) => statements.last // Return the last statement in a list
  case _ => stmt
}

// Parameter class definition
case class Param(paramType: Type, ident: Expr)(val pos: (Int, Int)) 
object Param extends ParserBridgePos2[Type, Expr, Param]
