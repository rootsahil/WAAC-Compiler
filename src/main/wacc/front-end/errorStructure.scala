package wacc

import scala.collection.mutable

// Base trait for all WACC errors
sealed trait WaccError {
    lazy val message: String
}

sealed trait SyntaxError extends WaccError

sealed trait SemanticError extends WaccError

sealed trait Warning extends WaccError

// Enum representing different identifier types
enum IdentType {
    case VAR, FUNC, PARAM
}

// For generic syntax errors
case class GenericSyntaxError(mes: String) extends SyntaxError {
    override lazy val message = s"Syntax Error at $mes"
}

case class NoFileError(file: String) extends SyntaxError {
    override lazy val message = s"File $file does not exist!"
}

// Error for using an undeclared identifier
case class UndeclaredError(ident: String, idt: IdentType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Scope Error at (${pos._1}, ${pos._2}):\n    ${{idTypeToString(idt)}} $ident is not declared in this scope."
}

// Error for redeclaring an identifier in the same scope
case class DoubleDeclarationError(ident: String, idt: IdentType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Scope Error at (${pos._1}, ${pos._2}):\n    ${idTypeToString(idt)} $ident has already been declared."
}

// Error for type mismatches in expressions
case class TypeMismatchError(expected: SemType, actual: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Expected: ${semTypeToString(expected)}, Actual: ${semTypeToString(actual)}."
}

// Error for when types mismatch in expressions 
case class TypesMismatchError(expected1: SemType, expected2: SemType, actual: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Expected: ${semTypeToString(expected1)} or ${semTypeToString(expected2)}, Actual: ${semTypeToString(actual)}."
}

// Error when an operation expects a specific type but gets another
case class NotExprTypeMismatchError(actual: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Not operator expected bool, but is applied on ${semTypeToString(actual)}."
}

// Error when bnot expects an int but gets another 
case class BNotExprTypeMismatchError(actual: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Bitwise Not operator expected int, but is applied on ${semTypeToString(actual)}."
}

// Error when neg expects an int but gets another 
case class NegExprTypeMismatchError(actual: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Neg operator expected int, but is applied on ${semTypeToString(actual)}."
}

// Error when len operator expects array but gets another 
case class LenExprTypeMismatchError(actual: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Len operator expected array, but is applied on ${semTypeToString(actual)}."
}

// Error when ord operator expects char but gets another 
case class OrdExprTypeMismatchError(actual: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Ord operator expected char, but is applied on ${semTypeToString(actual)}."
}

// Error when ord operator expects int but gets another 
case class ChrExprTypeMismatchError(actual: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Ord operator expected int, but is applied on ${semTypeToString(actual)}."
}

// Error when binary operator gets unexpected type
case class BinaryOperandTypeMismatchError(ty: SemType, expected: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Binary operator expected ${semTypeToString(expected)}, but is applied on ${semTypeToString(ty)}."
}

// Error when binary operator gets unexpected type 
case class BinaryOperandTypeMismatchError2(ty: SemType, expected1: SemType, expected2: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Binary operator expected${semTypeToString(expected1)}or ${semTypeToString(expected2)}, but is applied on ${semTypeToString(ty)}."
}

// Error for assignment type mismatches
case class AssignmentTypeMismatchError(lhsType: SemType, rhsType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Assignment tries to assign ${semTypeToString(rhsType)} to ${semTypeToString(lhsType)}."
}

// Error for variable declaration type mismatches
case class VarDeclTypeMismatchError(lhsType: SemType, rhsType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Declaration tries to create ${semTypeToString(lhsType)}, but ${semTypeToString(rhsType)} found."
}

// The following errors are related to pairs (erasure and type mismatches)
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

// The following errors relate to unknown type errors 
case class UnknownTypeError(ident: String, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Variable $ident has unknown type."
}

case class UnknownTypeArrayElemError(pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Array index is of unknown type."
}

// The following errors relate to returns  
case class ReturnTypeMismatchError(funcName: String, retType: SemType, bodyType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Function $funcName expects ${semTypeToString(retType)} but returns ${semTypeToString(bodyType)}."
}

case class ReturnPlacementError(pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Return Placement Error at (${pos._1}, ${pos._2}):\n    Return outside of function is not allowed."
}

// The following errors relate to boolean expression in if and while blocks 
case class IfConditionTypeMismatchError(condType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Condition of If statement expects boolean but returns ${semTypeToString(condType)}."
}

case class WhileConditionTypeMismatchError(condType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Condition of While statement expects boolean but returns ${semTypeToString(condType)}."
}

// The following errors relate to read types 
case class ReadTypeMismatchError(actualType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Read statement expects int or char but gets ${semTypeToString(actualType)}."
}

case class ReadUnknownTypeError(pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Attempting to read from unknown type."
}

// Error when exit expect int but gets another 
case class ExitTypeMismatchError(actualType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Exit statement expects int but gets ${semTypeToString(actualType)}."
}

// Error when free expects array or pair but gets another 
case class FreeTypeMismatchError(actualType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message = s"Type Error at (${pos._1}, ${pos._2}):\n    Free statement expects array or pair but gets ${semTypeToString(actualType)}."
}

// The following errors relate to arrays, elements, index, dimensions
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

// Error when statement returns 
case class StatementsMustNotReturnError(actualType: SemType) extends SemanticError {
    override lazy val message = s"Type Error:\n    statement of program should not return but returns ${semTypeToString(actualType)}."
}

// Pair Elem Errors 
case class FstOrSndUsedOnNonPairType(lvType: SemType, pos: (Int, Int)) extends SemanticError {
    override lazy val message: String = s"Type Error at (${pos._1}, ${pos._2}):\n    Fst or Snd expects a pair but is applied to ${semTypeToString(lvType)}"
}

case class FstOrSndUsedOnUnknownType(pos: (Int, Int)) extends SemanticError {
    override lazy val message: String = s"Type Error at (${pos._1}, ${pos._2}):\n    Fst or Snd applied to an unknown type."
}

// Function argument errors 
case class ArgTypeMismatchError(funcName: String, expectedTy: SemType, actualTy: SemType, pos: (Int, Int))  extends SemanticError {
    override lazy val message: String = s"Type Error at (${pos._1}, ${pos._2}):\n    Function $funcName argument expects ${semTypeToString(expectedTy)}, but gets ${semTypeToString(actualTy)}."
}

case class ArgCountMismatchError(funcName: String, paramlen: Int, arglen: Int, pos: (Int, Int)) extends SemanticError {
    override lazy val message: String = s"Type Error at (${pos._1}, ${pos._2}):\n    Function $funcName expects $paramlen arguments, but gets $arglen arguments."
}

case class DivByZeroWarning(pos: (Int, Int)) extends Warning {
    override lazy val message: String = warningMsg(pos) + "Attempt to divide by 0."
}

case class UnusedSymbolWarning(qname: QualifiedName, idt: IdentType, pos: (Int, Int)) extends Warning {
    val name = SymbolTable.lookUpSymbolName(qname).get
    override lazy val message: String = s"Warning:\n    Unused ${idTypeToString(idt)} '$name', at (${pos._1}, ${pos._2})."
}

case class ArrayIndexOutOfBoundsWarning(acc: Int, length: Int, pos: (Int, Int)) extends Warning {
    override lazy val message: String = warningMsg(pos) + s"Array index $acc out of bounds for array of length $length."
}

case class NullPointerWarning(pos: (Int, Int)) extends Warning {
    override lazy val message: String = warningMsg(pos) + s"Null pair may be dereferenced or freed."
}

case class OverflowWarning(pos: (Int, Int)) extends Warning {
    override lazy val message: String = warningMsg(pos) + s"Operation result may cause a overflow."
}

def warningMsg(pos: (Int, Int)) = s"Warning at (${pos._1}, ${pos._2}):\n    "

// Error handler object to manage error reporting
object ErrorHandler {
    private var syntaxError: Option[SyntaxError] = None

    private val semanticErrorList = mutable.ListBuffer.empty[SemanticError]

    private val warningList = mutable.ListBuffer.empty[Warning]

    private var checkWarnings = true

    // Reports a syntax error
    def reportSyntactic (error: SyntaxError): Unit = {
        syntaxError = Some(error)
    }

    // Reports a semantic error
    def reportSemantic (error: SemanticError): Unit = {
        semanticErrorList += error
    }

    // Reports a warning
    def reportWarning (warning: Warning): Unit = {
        if (checkWarnings) {
            warningList += warning
        }
    }
    
    // Prints all recorded errors
    def printErrors(name: String): Unit = {
        println(s"In file $name:")
        if (syntaxError.isDefined) {
            println(syntaxError.get.message)
        }
        else if (semanticErrorList.nonEmpty) {
            println("Semantic Errors Found:")
            semanticErrorList.foreach(err => println(err.message))
        }
    }

    // Prints all recorded warnings
    def printWarnings(warningsAsErrors: Boolean): Unit = {
        if (warningList.nonEmpty) {
            println("Warnings Found:")
            warningList.foreach(warn => println(warn.message))
            if (warningsAsErrors)
                println(s"Finished with exit code $WARNING_ERROR_CODE")
                sys.exit(WARNING_ERROR_CODE)
        }
    }

    // Checks if there are no errors
    def noErrors(): Boolean = syntaxError.isEmpty && semanticErrorList.isEmpty

    def setCheckWarnings(checkW: Boolean): Unit = {
        checkWarnings = checkW
    }
}

// Converts identifier type to a string representation
def idTypeToString(idt: IdentType): String = idt match {
    case IdentType.VAR => "Variable"
    case IdentType.FUNC => "Function"
    case IdentType.PARAM => "Parameter"
}

// Converts a semantic type to a string representation
def semTypeToString(st: SemType): String = st match {
    case KnownType.Int => "int"
    case KnownType.Bool => "bool"
    case KnownType.Char => "char"
    case KnownType.String => "string"
    case KnownType.Array(t, dim) => s"${semTypeToString(t)}" + "[]" * dim
    case KnownType.Pair(t1, t2) => s"Pair(${semPairTypeToString(t1)},${semPairTypeToString(t2)})"
    case NoReturnValue => "no return value"
    case _ => "?"
}

// Converts a semantic pair type to a string representation
def semPairTypeToString(st: SemType): String = st match {
    case KnownType.Int => "int"
    case KnownType.Bool => "bool"
    case KnownType.Char => "char"
    case KnownType.String => "String"
    case KnownType.Array(t, dim) => s"${semTypeToString(t)}" + "[]" * dim
    case _ => "any"
}