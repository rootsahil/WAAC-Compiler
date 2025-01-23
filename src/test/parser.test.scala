package wacc

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers.*
import parsley.{Success, Failure}

class ParserSpec extends AnyFlatSpec {

"The parser" should "parse integers correctly" in {
    parser.parse("123") match {
      case Success(expr) => expr shouldBe Int(123)
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "fail for invalid input" in {
    parser.parse("True") match {
      case Success(_) => fail("Expected Failure, but got Success")
      case Failure(_) => succeed
    }
  }
    parser.parse("") match {
      case Success(_) => fail("Expected Failure, but got Success")
      case Failure(_) => succeed
    }
    parser.parse("false") match {
      case Success(expr) => expr shouldBe Bool(false)
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }

}
