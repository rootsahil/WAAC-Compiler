package wacc

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers.*
import parsley.{Parsley,Success, Failure}
import wacc.lexer.*

class LexerSpec extends AnyFlatSpec {

  "The lexer" should "parse integers" in {
    integer.parse("123") shouldBe Success(123)
    integer.parse("-456") shouldBe Success(-456)
    integer.parse("+789") shouldBe Success(789)
    // integer.parse("0123") match {
    //   case Success(result) => fail(s"Expected Failure, got Success: $result")
    //   case Failure(_) => succeed
    // }
  }

  // it should "parse string literals correctly" in {
  //   stringLiteral.parse("\"hello\"") shouldBe Success("hello")
  //   stringLiteral.parse("\"hello\\nworld\"") shouldBe Success("hello\nworld")
  //   stringLiteral.parse("\"unterminated") shouldBe a[Failure[_]] // Unterminated string
  // }

  // it should "parse identifiers correctly" in {
  //   identifier.parse("variableName123") shouldBe Success("variableName123")
  //   identifier.parse("123variable") shouldBe a[Failure[_]] // Identifiers cannot start with digits
  // }

  // it should "parse boolean literals correctly" in {
  //   booleanLiteral.parse("true") shouldBe Success("true")
  //   booleanLiteral.parse("false") shouldBe Success("false")
  //   booleanLiteral.parse("tru") shouldBe a[Failure[_]] // Not a valid boolean
  // }
}