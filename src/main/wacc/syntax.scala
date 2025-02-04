package wacc

import parsley.generic.{ParserBridge2, ParserBridge1, ParserBridge4,
                        ParserBridge0, ParserBridge3}
import parsley.combinator.option
import parsley.Parsley

sealed trait Expr

// Base expressions
case class IntExpr(x: BigInt)(val pos: (Int, Int)) extends Expr
object IntExpr extends ParserBridgePos1[BigInt, Expr]

case class Bool(value: Boolean)(val pos: (Int, Int)) extends Expr
object Bool extends ParserBridgePos1[Boolean, Expr]

case class Ch(value: Char)(val pos: (Int, Int)) extends Expr
object Ch extends ParserBridgePos1[Char, Expr]

case class Str(value: String)(val pos: (Int, Int)) extends Expr
object Str extends ParserBridgePos1[String, Expr]

case object PairLiteral extends Expr, ParserBridge0[Expr]

sealed trait NameType
case class StrName(value: String) extends NameType
object StrName extends ParserBridge1[String, NameType]
case class QualName(value: Int) extends NameType
object QualName extends ParserBridge1[Int, NameType]

case class Ident(v: NameType)(val pos: (Int, Int)) extends Expr
object Ident extends ParserBridgePos1[NameType, Expr]

case class ArrayElem(name: Expr, indices: List[Expr])(val pos: (Int, Int)) extends Expr
object ArrayElem extends ParserBridgePos2[Expr, List[Expr], Expr]

object ArrayOrIdent extends ParserBridgePos2[NameType, Option[List[Expr]], Expr] {
    def apply(ident: NameType, indices: Option[List[Expr]])(pos: (Int, Int)) = indices match {
        case None => Ident(ident)(pos)
        case Some(es) => ArrayElem(Ident(ident)(pos), es)(pos)
    }
}

// Unary and binary operators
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

// statement classes 
sealed trait Stmt

case object SkipStmt extends Stmt, ParserBridge0[Stmt]

case class VarDeclStmt(varType: Type, ident: Expr, value: Rvalue)(val pos: (Int, Int)) extends Stmt
case object VarDeclStmt extends ParserBridgePos3[Type, Expr, Rvalue, Stmt]

case class AssignmentStmt(lhs: Lvalue, rhs: Rvalue)(val pos: (Int, Int)) extends Stmt
case object AssignmentStmt extends ParserBridgePos2[Lvalue, Rvalue, Stmt]

case class ReadStmt(value: Lvalue)(val pos: (Int, Int)) extends Stmt
case object ReadStmt extends ParserBridgePos1[Lvalue, Stmt]

case class FreeStmt(expr: Expr)(val pos: (Int, Int))extends Stmt
case object FreeStmt extends ParserBridgePos1[Expr, Stmt]

case class ReturnStmt(expr: Expr)(val pos: (Int, Int))extends Stmt
case object ReturnStmt extends ParserBridgePos1[Expr, Stmt]

case class ExitStmt(expr: Expr)(val pos: (Int, Int))extends Stmt
case object ExitStmt extends ParserBridgePos1[Expr, Stmt]

case class PrintStmt(expr: Expr)(val pos: (Int, Int))extends Stmt
case object PrintStmt extends ParserBridgePos1[Expr, Stmt]

case class PrintlnStmt(expr: Expr)(val pos: (Int, Int))extends Stmt
case object PrintlnStmt extends ParserBridgePos1[Expr, Stmt]

case class IfStmt(cond: Expr, thenBranch: Stmt, elseBranch: Stmt)(val pos: (Int, Int)) extends Stmt
case object IfStmt extends ParserBridgePos3[Expr, Stmt, Stmt, Stmt]

case class WhileStmt(cond: Expr, body: Stmt)(val pos: (Int, Int)) extends Stmt
case object WhileStmt extends ParserBridgePos2[Expr, Stmt, Stmt]

case class BlockStmt(stmt: Stmt)(val pos: (Int, Int)) extends Stmt
case object BlockStmt extends ParserBridgePos1[Stmt, Stmt]

case class Stmts(statements: List[Stmt])(val pos: (Int, Int)) extends Stmt
object Stmts extends ParserBridgePos1[List[Stmt], Stmt] 

// Lvalue classes 
sealed trait Lvalue

object LvalueIdentOrArrayElem extends ParserBridgePos1[Expr, Lvalue] {
    def apply(identOrArrayElem: Expr)(pos: (Int, Int)) = identOrArrayElem match {
        case Ident(_)=> LvalueIdent(identOrArrayElem)(pos)
        case ArrayElem(_, _) => LvalueArrayElem(identOrArrayElem)(pos)
        case _ => ??? // Error parsing comes here
    }
}
case class LvalueIdent(arrayElem: Expr)(val pos: (Int, Int)) extends Lvalue
object LvalueIdent extends ParserBridgePos1[Expr, Lvalue]

case class LvalueArrayElem(arrayElem: Expr)(val pos: (Int, Int)) extends Lvalue
object LvalueArrayElem extends ParserBridgePos1[Expr, Lvalue]

case class LvaluePairElem(pairElem: PairElem)(val pos: (Int, Int)) extends Lvalue
object LvaluePairElem extends ParserBridgePos1[PairElem, Lvalue]

// Rvalue classes
sealed trait Rvalue

case class RvalueExpr(expr: Expr)(val pos: (Int, Int)) extends Rvalue
object RvalueExpr extends ParserBridgePos1[Expr, Rvalue]

case class ArrayLiteral(elements: List[Expr])(val pos: (Int, Int)) extends Rvalue
object ArrayLiteral extends ParserBridgePos1[List[Expr], Rvalue]

case class NewPair(first: Expr, second: Expr)(val pos: (Int, Int)) extends Rvalue
object NewPair extends ParserBridgePos2[Expr, Expr, Rvalue]

case class PairElement(pairElem: PairElem)(val pos: (Int, Int)) extends Rvalue
object PairElement extends ParserBridgePos1[PairElem, Rvalue]

case class FunctionCall(ident: Expr, args: List[Expr])(val pos: (Int, Int)) extends Rvalue
object FunctionCall extends ParserBridgePos2[Expr, List[Expr], Rvalue]

// Pair Elem classes 
sealed  trait PairElem 

case class Fst(value: Lvalue)(val pos: (Int, Int)) extends PairElem
object Fst extends ParserBridgePos1[Lvalue, PairElem]

case class Snd(value: Lvalue)(val pos: (Int, Int)) extends PairElem
object Snd extends ParserBridgePos1[Lvalue, PairElem]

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

// Represents an erased pair (`pair` type without known elements)
case object AnyPair extends PairElemType 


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
case class Program(functions: List[Func], stmt: Stmt)(val pos: (Int, Int))
object Program extends ParserBridgePos2[List[Func], Stmt, Program]

trait ParamOrFuncTrait
case class Func(funcReturnType: Type, ident: Expr, params: List[Param], stmt: Stmt)(val pos: (Int, Int))
object Func extends ParserBridgePos4[Type, Expr, List[Param], Stmt, Func]

object ValidFunc extends ParserBridgePos4[Type, Expr, List[Param], Stmt, Func] {
  def apply(funcReturnType: Type, ident: Expr, params: List[Param], stmt: Stmt)(pos: (Int, Int)) =
    if checkReturn(stmt) then
      Func(funcReturnType, ident, params, stmt)(pos)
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

case class Param(paramType: Type, ident: Expr)(val pos: (Int, Int)) 
object Param extends ParserBridgePos2[Type, Expr, Param]

case class ReturningBlock(statements: (List[Stmt], Stmt))(val pos: (Int, Int)) extends Stmt
object ReturningBlock extends ParserBridgePos1[(List[Stmt], Stmt), Stmt]

// object ParamOrFunction extends ParserBridge3[Type, Expr, Option[(List[Param], Stmt)], ParamOrFuncTrait] {
//     def apply(typeOfPOrF: Type, ident: Expr, 
//               paramListAndStmt: Option[(List[Param], Stmt)]) 
//         = paramListAndStmt match {
//             case None               => Param(typeOfPOrF, ident)
//             case Some(params, stmt) => Func(typeOfPOrF, ident, params, stmt)

//         }
// }