package ParserBridgeTest

import wacc._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers._
import parsley.{Success, Failure}

class ParserSpec extends AnyFlatSpec {

  // ✅ Success Case: Multiplication of two integers should parse correctly
  "The parser" should "parse a MUL expression correctly" in {
    parser.parse("""
      5 * 3
    """) match {
      case Success(result) =>
        result shouldBe Mul(IntExpr(5), IntExpr(3)) // ✅ Ensure correct AST output
      case Failure(err) =>
        fail(s"Parsing failed with error: $err") // ❌ Fail if parsing fails
    }
  }

  // ❌ Failure Case: Multiplication of a boolean should fail
  it should "fail when MUL is applied to a non-integer expression" in {
    parser.parse("""
      5 * true
    """) match {
      case Success(result) =>
        fail(s"Expected failure, but got: $result") // ❌ Fail if it succeeds
      case Failure(err) =>
        err should include ("Semantic Error: Multiplication is only allowed between integers") // ✅ Ensure error message
    }
  }
}

