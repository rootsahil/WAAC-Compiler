package wacc

import parsley.generic.{ParserBridge2, ParserBridge1, ParserBridge4,
                        ParserBridge0, ParserBridge3}
import parsley.combinator.option
import parsley.Parsley

sealed trait Expr

// Base expressions
case class IntExpr(x: BigInt) extends Expr
object IntExpr extends ParserBridge1[BigInt, Expr]

case class Bool(value: Boolean) extends Expr
object Bool extends ParserBridge1[Boolean, Expr]

case class Ch(value: Char) extends Expr
object Ch extends ParserBridge1[Char, Expr]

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
case class Not(x: Expr)  extends Expr
object Not extends UnaryTypeCheckingBridge[Expr, Expr]
{
  def checkType(x: Expr): Boolean = x match {
    case Bool(_) => true 
    case _       => false 
  }
  def errorMessage: String = 
    "Logical NOT is not applied to a Boolean expression"
}

case class Neg(x: Expr) extends Expr
object Neg extends UnaryTypeCheckingBridge[Expr, Expr]
{
  def checkType(x: Expr): Boolean = x match {
    case IntExpr(_) => true 
    case _       => false 
  }
  def errorMessage: String = 
    "Negation is not applied to an integer expression"
}

case class Len(x: Expr) extends Expr
object Len extends ParserBridge1[Expr, Expr]

case class Ord(x: Expr) extends Expr
object Ord extends UnaryTypeCheckingBridge[Expr, Expr]
{
  def checkType(x: Expr): Boolean = x match {
    case Ch(_) => true 
    case _       => false 
  }
  def errorMessage: String = "Ord is not applied to a character"
}

case class Chr(x: Expr) extends Expr
object Chr extends UnaryTypeCheckingBridge[Expr, Expr]
{
  def checkType(x: Expr): Boolean = x match {
    case IntExpr(_) => true 
    case _       => false 
  }
  def errorMessage: String = 
    "Chr is not applied to an integer"
}

case class Mul(x: Expr, y: Expr) extends Expr
object Mul extends BinaryTypeCheckingBridge[Expr, Expr, Expr] {
  def checkType(x: Expr, y: Expr): Boolean = (x, y) match {
    case (IntExpr(_), IntExpr(_)) => true
    case _                        => false
  }
  def errorMessage: String = "Multiplication is only allowed between integers"
}

case class Div(x: Expr, y: Expr) extends Expr
object Div extends BinaryTypeCheckingBridge[Expr, Expr, Expr] {
  def checkType(x: Expr, y: Expr): Boolean = (x, y) match {
    case (IntExpr(_), IntExpr(_)) => true
    case _                        => false
  }
  def errorMessage: String = "Division is only allowed between integers"
}

case class Mod(x: Expr, y: Expr) extends Expr
object Mod extends BinaryTypeCheckingBridge[Expr, Expr, Expr] {
  def checkType(x: Expr, y: Expr): Boolean = (x, y) match {
    case (IntExpr(_), IntExpr(_)) => true
    case _                        => false
  }
  def errorMessage: String = "Mod is only allowed between integers"
}

case class Add(x: Expr, y: Expr) extends Expr
object Add extends BinaryTypeCheckingBridge[Expr, Expr, Expr] {
  def checkType(x: Expr, y: Expr): Boolean = (x, y) match {
    case (IntExpr(_), IntExpr(_)) => true
    case _                        => false
  }
  def errorMessage: String = "Addition is only allowed between integers"
}

case class Sub(x: Expr, y: Expr) extends Expr
object Sub extends BinaryTypeCheckingBridge[Expr, Expr, Expr] {
  def checkType(x: Expr, y: Expr): Boolean = (x, y) match {
    case (IntExpr(_), IntExpr(_)) => true
    case _                        => false
  }
  def errorMessage: String = "Subtraction is only allowed between integers"
}

case class Gt(x: Expr, y: Expr) extends Expr
object Gt extends BinaryTypeCheckingBridge[Expr, Expr, Expr] {
  def checkType(x: Expr, y: Expr): Boolean = (x, y) match {
    case (Bool(_), Bool(_))        => true
    case (IntExpr(_), IntExpr(_))  => true
    case _                         => false
  }
  def errorMessage: String = 
    "Gt(>) comparison is only allowed between integers or booleans"
}

case class Gte(x: Expr, y: Expr) extends Expr
object Gte extends BinaryTypeCheckingBridge[Expr, Expr, Expr] {
  def checkType(x: Expr, y: Expr): Boolean = (x, y) match {
    case (Bool(_), Bool(_))        => true
    case (IntExpr(_), IntExpr(_))  => true
    case _                         => false
  }
  def errorMessage: String = 
    "Gte(>=) comparison is only allowed between integers or booleans"
}

case class Lt(x: Expr, y: Expr) extends Expr
object Lt extends BinaryTypeCheckingBridge[Expr, Expr, Expr] {
  def checkType(x: Expr, y: Expr): Boolean = (x, y) match {
    case (Bool(_), Bool(_))        => true
    case (IntExpr(_), IntExpr(_))  => true
    case _                         => false
  }
  def errorMessage: String = 
    "Lt(<) comparison is only allowed between integers or booleans"
}

case class Lte(x: Expr, y: Expr) extends Expr
object Lte extends BinaryTypeCheckingBridge[Expr, Expr, Expr] {
  def checkType(x: Expr, y: Expr): Boolean = (x, y) match {
    case (Bool(_), Bool(_))        => true
    case (IntExpr(_), IntExpr(_))  => true
    case _                         => false
  }
  def errorMessage: String = 
    "Lte(<=) comparison is only allowed between integers or booleans"
}

case class Eq(x: Expr, y: Expr) extends Expr
object Eq extends ParserBridge2[Expr, Expr, Expr]

case class Neq(x: Expr, y: Expr) extends Expr
object Neq extends ParserBridge2[Expr, Expr, Expr]

case class And(x: Expr, y: Expr) extends Expr
object And extends BinaryTypeCheckingBridge[Expr, Expr, Expr] {
  def checkType(x: Expr, y: Expr): Boolean = (x, y) match {
    case (Bool(_), Bool(_)) => true
    case _                  => false
  }
  def errorMessage: String = 
    "Logical AND is only allowed between Boolean expressions"
}

case class Or(x: Expr, y: Expr) extends Expr
object Or extends BinaryTypeCheckingBridge[Expr, Expr, Expr] {
  def checkType(x: Expr, y: Expr): Boolean = (x, y) match {
    case (Bool(_), Bool(_)) => true
    case _                  => false
  }
  def errorMessage: String = 
    "Logical OR is only allowed between Boolean expressions"
}

// statement classes 
sealed trait Stmt

case object SkipStmt extends Stmt, ParserBridge0[Stmt]

case class VarDeclStmt(varType: Type, ident: Expr, value: Rvalue) extends Stmt
case object VarDeclStmt extends ParserBridge3[Type, Expr, Rvalue, Stmt]

case class AssignmentStmt(lhs: Lvalue, rhs: Rvalue) extends Stmt
case object AssignmentStmt extends ParserBridge2[Lvalue, Rvalue, Stmt]

case class ReadStmt(value: Lvalue) extends Stmt
case object ReadStmt extends ParserBridge1[Lvalue, Stmt]

case class FreeStmt(expr: Expr)extends Stmt
case object FreeStmt extends ParserBridge1[Expr, Stmt]

case class ReturnStmt(expr: Expr)extends Stmt
case object ReturnStmt extends ParserBridge1[Expr, Stmt]

case class ExitStmt(expr: Expr)extends Stmt
case object ExitStmt extends ParserBridge1[Expr, Stmt]

case class PrintStmt(expr: Expr)extends Stmt
case object PrintStmt extends ParserBridge1[Expr, Stmt]

case class PrintlnStmt(expr: Expr)extends Stmt
case object PrintlnStmt extends ParserBridge1[Expr, Stmt]

case class IfStmt(cond: Expr, thenBranch: Stmt, elseBranch: Stmt) extends Stmt
case object IfStmt extends ParserBridge3[Expr, Stmt, Stmt, Stmt]

case class WhileStmt(cond: Expr, body: Stmt) extends Stmt
case object WhileStmt extends ParserBridge2[Expr, Stmt, Stmt]

case class BlockStmt(stmt: Stmt) extends Stmt
case object BlockStmt extends ParserBridge1[Stmt, Stmt]

case class Stmts(statements: List[Stmt]) extends Stmt
object Stmts extends ParserBridge1[List[Stmt], Stmt] 

// Lvalue classes 
sealed trait Lvalue

object LvalueIdentOrArrayElem extends ParserBridge1[Expr, Lvalue] {
    def apply(identOrArrayElem: Expr) = identOrArrayElem match {
        case Ident(_)=> LvalueIdent(identOrArrayElem)
        case ArrayElem(_, _) => LvalueArrayElem(identOrArrayElem)
        case _ => ??? // Error parsing comes here
    }
}
case class LvalueIdent(arrayElem: Expr) extends Lvalue
object LvalueIdent extends ParserBridge1[Expr, Lvalue]

case class LvalueArrayElem(arrayElem: Expr) extends Lvalue
object LvalueArrayElem extends ParserBridge1[Expr, Lvalue]

case class LvaluePairElem(pairElem: PairElem) extends Lvalue
object LvaluePairElem extends ParserBridge1[PairElem, Lvalue]

// Rvalue classes
sealed trait Rvalue

case class RvalueExpr(expr: Expr) extends Rvalue
object RvalueExpr extends ParserBridge1[Expr, Rvalue]

case class ArrayLiteral(elements: List[Expr]) extends Rvalue
object ArrayLiteral extends ParserBridge1[List[Expr], Rvalue]

case class NewPair(first: Expr, second: Expr) extends Rvalue
object NewPair extends ParserBridge2[Expr, Expr, Rvalue]

case class PairElement(pairElem: PairElem) extends Rvalue
object PairElement extends ParserBridge1[PairElem, Rvalue]

case class FunctionCall(ident: Expr, args: List[Expr]) extends Rvalue
object FunctionCall extends ParserBridge2[Expr, List[Expr], Rvalue]

// Pair Elem classes 
sealed  trait PairElem 

case class Fst(value: Lvalue) extends PairElem
object Fst extends ParserBridge1[Lvalue, PairElem]

case class Snd(value: Lvalue) extends PairElem
object Snd extends ParserBridge1[Lvalue, PairElem]

// Type classes
sealed trait Type 
sealed trait PairElemType
sealed trait BaseTypes extends Type, PairElemType

case object IntType extends BaseTypes with ParserBridge0[BaseTypes]
case object BoolType extends BaseTypes with ParserBridge0[BaseTypes]
case object CharType extends BaseTypes with ParserBridge0[BaseTypes]
case object StringType extends BaseTypes with ParserBridge0[BaseTypes]
case class ArrayType(arrayType: Type) extends Type, PairElemType

case class PairType(type1: PairElemType, type2: PairElemType) extends Type
object PairType extends ParserBridge2[PairElemType, PairElemType,Type]

case object PairKeyWord extends PairElemType with ParserBridge0[PairElemType]

object TypeOrArrayType1 extends ParserBridge2[Type, Option[List[Unit]], Type] {
  def apply(base: Type, brackets: Option[List[Unit]])
    = brackets match {
    case None    => base                                  
    case Some(braces) => braces.foldLeft(base)((t, _) => ArrayType(t))
  }
}


object TypeOrArrayType2 extends ParserBridge2[Type & PairElemType, Option[List[Unit]], PairElemType] {
  def apply(base: Type & PairElemType, brackets: Option[List[Unit]])
    = brackets match {
        case None         => base                                  
        case Some(braces) => braces.foldLeft(base)((t, _) => ArrayType(t))
  }
}


// Other classes 
case class Program(functions: List[Func], stmt: Stmt)
object Program extends ParserBridge2[List[Func], Stmt, Program]

trait ParamOrFuncTrait
case class Func(funcReturnType: Type, ident: Expr, params: List[Param], stmt: Stmt)
object Func extends ParserBridge4[Type, Expr, List[Param], Stmt, Func]

object ValidFunc extends ParserBridge4[Type, Expr, List[Param], Stmt, Func] {
  def apply(funcReturnType: Type, ident: Expr, params: List[Param], stmt: Stmt) =
    if checkReturn(stmt) then
      Func(funcReturnType, ident, params, stmt)
    else
      sys.exit(100)      
  }

def checkReturn(stmt: Stmt): Boolean = lastStmt(stmt) match {
  case ReturnStmt(_) => true
  case ExitStmt(_) => true
  case IfStmt(_, t, e) => checkReturn(t) && checkReturn(e) 
  case _ => false
}

def lastStmt(stmt: Stmt): Stmt = stmt match {
  case Stmts(statements) => statements.last
  case _ => stmt
}

case class Param(paramType: Type, ident: Expr) 
object Param extends ParserBridge2[Type, Expr, Param]

case class ReturningBlock(statements: (List[Stmt], Stmt)) extends Stmt
object ReturningBlock extends ParserBridge1[(List[Stmt], Stmt), Stmt]

// object ParamOrFunction extends ParserBridge3[Type, Expr, Option[(List[Param], Stmt)], ParamOrFuncTrait] {
//     def apply(typeOfPOrF: Type, ident: Expr, 
//               paramListAndStmt: Option[(List[Param], Stmt)]) 
//         = paramListAndStmt match {
//             case None               => Param(typeOfPOrF, ident)
//             case Some(params, stmt) => Func(typeOfPOrF, ident, params, stmt)

//         }
// }