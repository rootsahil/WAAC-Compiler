package typeCheckerTest

import wacc._
import org.scalatest.funsuite.AnyFunSuite

class TypeCheckerTests extends AnyFunSuite {

  test("Integer literal should return IntType") {
    assert(TypeChecker.checkTypeExpr(IntExpr(42)) == IntType)
  }

  test("Boolean literal should return BoolType") {
    assert(TypeChecker.checkTypeExpr(Bool(true)) == BoolType)
  }

  test("Character literal should return CharType") {
    assert(TypeChecker.checkTypeExpr(Ch('a')) == CharType)
  }

  test("String literal should return StringType") {
    assert(TypeChecker.checkTypeExpr(Str("hello")) == StringType)
  }

  test("Pair literal should return PairType(AnyPair, AnyPair)") {
    assert(TypeChecker.checkTypeExpr(PairLiteral) == PairType(AnyPair, AnyPair))
  }

  test("Variable lookup should return correct type if defined") {
    SymbolTable.addVar("x", IntType) // Assume addVar is a function to insert a variable
    assert(TypeChecker.checkTypeExpr(Ident("x")) == IntType)
  }

  test("Variable lookup should assert if variable is undefined") {
    intercept[AssertionError] {
      TypeChecker.checkTypeExpr(Ident("undefinedVar"))
    }
  }

  test("Array indexing with int should return element type") {
    SymbolTable.addVar("arr", ArrayType(CharType))
    assert(TypeChecker.checkTypeExpr(ArrayElem(Ident("arr"), List(IntExpr(0)))) == CharType)
  }

  test("Array indexing with non-int should produce a type error") {
    SymbolTable.addVar("arr", ArrayType(CharType))
    val caught = intercept[RuntimeException] {
      TypeChecker.checkTypeExpr(ArrayElem(Ident("arr"), List(Bool(true))))
    }
    assert(caught.getMessage.contains("Type Error: Array index"))
  }

  test("Accessing a non-array variable as an array should produce a type error") {
    SymbolTable.addVar("notArray", IntType)
    val caught = intercept[RuntimeException] {
      TypeChecker.checkTypeExpr(ArrayElem(Ident("notArray"), List(IntExpr(1))))
    }
    assert(caught.getMessage.contains("Type Error: Variable"))
  }

  test("Undefined array variable should assert") {
    intercept[AssertionError] {
      TypeChecker.checkTypeExpr(ArrayElem(Ident("undefinedArray"), List(IntExpr(0))))
    }
  }

}
