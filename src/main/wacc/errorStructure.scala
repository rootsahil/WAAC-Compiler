package wacc

import scala.collection.mutable

sealed trait WaccError {
    lazy val message: String
}

sealed trait SyntaxError extends WaccError

sealed trait SemanticError extends WaccError

enum IdentType {
    case VAR, FUNC, PARAM
}

case class GenericSyntaxError(mes: String) extends SyntaxError {
    override lazy val message = s"Syntax Error at $mes"
    // override lazy val pos: (Int, Int) = ???
}

case class UndeclaredError(ident: String, idt: IdentType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Scope Error at (${pos._1}, ${pos._2}):\n    ${{idTypeToString(idt)}} $ident is not declared in this scope."
    // override lazy val pos = position
}

case class DoubleDeclarationError(ident: String, idt: IdentType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Scope Error at (${pos._1}, ${pos._2}):\n    ${idTypeToString(idt)} $ident has already been declared."
    // override lazy val pos = position
}

case class TypeMismatchError(expected: SemType, actual: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Expected: ${semTypeToString(expected)}, Actual: ${semTypeToString(actual)}."
    // override lazy val pos = position
}

case class TypesMismatchError(expected1: SemType, expected2: SemType, actual: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Expected: ${semTypeToString(expected1)} or ${semTypeToString(expected2)}, Actual: ${semTypeToString(actual)}."
    // override lazy val pos = position
}

// expr type errors

case class NotExprTypeMismatchError(actual: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Not operator expected bool, but is applied on ${semTypeToString(actual)}."

}

case class NegExprTypeMismatchError(actual: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Neg operator expected int, but is applied on ${semTypeToString(actual)}."

}

case class LenExprTypeMismatchError(actual: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Len operator expected array, but is applied on ${semTypeToString(actual)}."

}

case class OrdExprTypeMismatchError(actual: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Ord operator expected char, but is applied on ${semTypeToString(actual)}."

}

case class ChrExprTypeMismatchError(actual: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Ord operator expected int, but is applied on ${semTypeToString(actual)}."

}

case class BinaryOperandTypeMismatchError(ty: SemType, expected: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Binary operator expected ${semTypeToString(expected)}, but is applied on ${semTypeToString(ty)}."
}

case class BinaryOperandTypeMismatchError2(ty: SemType, expected1: SemType, expected2: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Binary operator expected${semTypeToString(expected1)}or ${semTypeToString(expected2)}, but is applied on ${semTypeToString(ty)}."
}

case class AssignmentTypeMismatchError(lhsType: SemType, rhsType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Assignment tries to assign ${semTypeToString(rhsType)} to ${semTypeToString(lhsType)}."
}

case class VarDeclTypeMismatchError(lhsType: SemType, rhsType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Declaration tries to create ${semTypeToString(lhsType)}, but ${semTypeToString(rhsType)} found."
}

 case class  PairElementTypeMismatch(pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Assignment tries to assign pairs with different types."
}

case class ErasedTypeInPairError(pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Assignment tries to assign pairs with erased type."
}

case class ErasedPairTypeError(pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Assignment tries to assign an erased pair type."
}

case class PairSubComponentSingleErasedError(a1: SemType, b1: SemType, pos: (Int, Int))
  extends SemanticError {
  
  override lazy val message =
    s"Type Error at (${pos._1}, ${pos._2}):\n" +
    s"    pair sub-components are erased and cannot unify:\n" +
    s"        pair: ($a1, $b1)\n" 
}

case class PairSubComponentBothErasedError(a1: SemType, b1: SemType, a2: SemType, b2: SemType, pos: (Int, Int))
  extends SemanticError {

  override lazy val message =
    s"Type Error at (${pos._1}, ${pos._2}):\n" +
    s"    Some sub-components are fully erased.\n" +
    s"        First pair: ($a1, $b1)\n" +
    s"        Second pair: ($a2, $b2)."
}

case class PairSubComponentMismatch(a1: SemType, b1: SemType, a2: SemType, b2: SemType, pos: (Int, Int))
  extends SemanticError {

  override lazy val message =
    s"Type Error at (${pos._1}, ${pos._2}):\n" +
    s"    pair sub-components mismatched.\n" +
    s"        First pair: ($a1, $b1)\n" +
    s"        Second pair: ($a2, $b2)."
}


case class UnknownTypeError(ident: String, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Variable $ident has unknown type."
}

case class UnknownTypeArrayElemError(pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Array index is of unknown type."
    // override lazy val pos = position
}

case class ReturnTypeMismatchError(funcName: String, retType: SemType, bodyType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Function $funcName expects ${semTypeToString(retType)} but returns ${semTypeToString(bodyType)}."
    // override lazy val pos = position
}

case class ReturnPlacementError(pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Return Placement Error at (${pos._1}, ${pos._2}):\n    Return outside of function is not allowed."
    // override lazy val pos = position
}

case class IfConditionTypeMismatchError(condType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Condition of If statement expects boolean but returns ${semTypeToString(condType)}."
    // override lazy val pos = position
}

case class WhileConditionTypeMismatchError(condType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Condition of While statement expects boolean but returns ${semTypeToString(condType)}."
    // override lazy val pos = position
}

case class ReadTypeMismatchError(actualType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Read statement expects int or char but gets ${semTypeToString(actualType)}."
    // override lazy val pos = position
}

case class ReadUnknownTypeError(pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Attempting to read from unknown type."
    // override lazy val pos = position
}

case class ExitTypeMismatchError(actualType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Exit statement expects int but gets ${semTypeToString(actualType)}."
    // override lazy val pos = position
}

case class FreeTypeMismatchError(actualType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Free statement expects array or pair but gets ${semTypeToString(actualType)}."
    // override lazy val pos = position
}

case class ArrayIndexTypeError(actualType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message: String = s"Type Error at (${pos._1}, ${pos._2}):\n    Array index expects int but gets ${semTypeToString(actualType)}."
}

case class NonArrayTypeError(qname: QualifiedName, actualType: SemType, pos: (Int, Int)) extends SemanticError {
    val arrayName = SymbolTable.lookUpName(qname).get
    override lazy val message: String = s"Type Error at (${pos._1}, ${pos._2}):\n    Array $arrayName expects an array type but gets ${semTypeToString(actualType)}."
}

case class ArrayElementTypeUnificationError(soFar: SemType, t: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message: String = s"Type Error at (${pos._1}, ${pos._2}):\n    Array element expects ${semTypeToString(soFar)} but gets ${semTypeToString(t)}"
}

case class ArrayDimensionError(name: String, exDim: Int, accDim: Int, pos: (Int, Int)) extends SemanticError {
    override lazy val message: String = s"Type Error at (${pos._1}, ${pos._2}):\n    Trying to access a $accDim-dimensional array, but $name is $exDim-dimensional."
}


case class StatementsMustNotReturnError(actualType: SemType) extends SemanticError {
    override lazy val message = s"Type Error:\n    statement of program should not return but returns ${semTypeToString(actualType)}."
    // override lazy val pos = position
}

// Pair Elem Errors 
case class FstOrSndUsedOnNonPairType(lvType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message: String = s"Type Error at (${pos._1}, ${pos._2}):\n    Fst or Snd expects a pair but is applied to ${semTypeToString(lvType)}"
}

case class FstOrSndUsedOnUnknownType(pos: (Int, Int)) extends SemanticError {
    override lazy val message: String = s"Type Error at (${pos._1}, ${pos._2}):\n    Fst or Snd applied to an unknown type."
}

case class ArgTypeMismatchError(funcName: String, expectedTy: SemType, actualTy: SemType, pos: (Int, Int))  extends SemanticError {
    override lazy val message: String = s"Type Error at (${pos._1}, ${pos._2}):\n    Function $funcName argument expects ${semTypeToString(expectedTy)}, but gets ${semTypeToString(actualTy)}."
}

case class ArgCountMismatchError(funcName: String, paramlen: Int, arglen: Int, pos: (Int, Int)) extends SemanticError {
    override lazy val message: String = s"Type Error at (${pos._1}, ${pos._2}):\n    Function $funcName expects $paramlen arguments, but gets $arglen arguments."
}

object ErrorHandler {
    private var syntaxError: Option[SyntaxError] = None

    private val semanticErrorList = mutable.ListBuffer.empty[SemanticError]

    def reportSyntactic (error: SyntaxError): Unit = {
        syntaxError = Some(error)
    }

    def reportSemantic (error: SemanticError): Unit = {
        semanticErrorList += error
    }
    
    def printErrors(): Unit = {
        if (syntaxError.isDefined) {
            println(syntaxError.get.message)
        }
        else if (semanticErrorList.nonEmpty) {
            println("\nSemantic Errors Found:")
            semanticErrorList.foreach(err => println(err.message))
        }

    }

    def noErrors(): Boolean = syntaxError.isEmpty && semanticErrorList.isEmpty
}

def idTypeToString(idt: IdentType): String = idt match {
    case IdentType.VAR => "Variable"
    case IdentType.FUNC => "Function"
    case IdentType.PARAM => "Parameter"
}

def semTypeToString(st: SemType): String = st match {
    case KnownType.Int => "int"
    case KnownType.Bool => "bool"
    case KnownType.Char => "char"
    case KnownType.String => "String"
    case KnownType.Array(t, dim) => s"${semTypeToString(t)}" + "[]" * dim
    case KnownType.Pair(t1, t2) => s"Pair(${semPairTypeToString(t1)},${semPairTypeToString(t2)})"
    case NoReturnValue => "no return value"
    case _ => "?"
}

def semPairTypeToString(st: SemType): String = st match {
    case KnownType.Int => "int"
    case KnownType.Bool => "bool"
    case KnownType.Char => "char"
    case KnownType.String => "String"
    case KnownType.Array(t, dim) => s"${semTypeToString(t)}" + "[]" * dim
    case _ => "any"
}