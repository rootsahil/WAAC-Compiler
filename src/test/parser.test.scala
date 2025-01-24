package wacc

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers.*
import parsley.{Success, Failure}

class ParserSpec extends AnyFlatSpec {
  "The parser" should "parse integers correctly" in {
    parser.parse("123") match {
      case Success(expr) => expr shouldBe wacc.Int(123)
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "parse boolean literals correctly" in {
    parser.parse("true") match {
      case Success(expr) => expr shouldBe Bool(true)
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }

    parser.parse("false") match {
      case Success(expr) => expr shouldBe Bool(false)
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "parse parentheses correctly" in {
    parser.parse("(123)") match {
      case Success(expr) => expr shouldBe wacc.Int(123)
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "parse identifiers correctly" in {
    parser.parse("x") match {
      case Success(expr) => expr shouldBe Ident("x")
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
    parser.parse("_validIdentifier123") match {
    case Success(expr) => expr shouldBe Ident("_validIdentifier123")
    case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
  }
  }

  it should "handle nested parentheses correctly" in {
    parser.parse("((false))") match {
      case Success(expr) => expr shouldBe Bool(false)
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "parse negation and not operators correctly" in {
    parser.parse("-123") match {
      case Success(expr) => expr shouldBe Neg(Int(123))
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }

    parser.parse("!true") match {
      case Success(expr) => expr shouldBe Not(Bool(true))
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "parse addition and subtraction correctly" in {
    parser.parse("1 + 2") match {
      case Success(expr) => expr shouldBe Add(Int(1), Int(2))
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }

    parser.parse("3 - 4") match {
      case Success(expr) => expr shouldBe Sub(Int(3), Int(4))
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "parse multiplication and division correctly" in {
    parser.parse("5 * 6") match {
      case Success(expr) => expr shouldBe Mul(Int(5), Int(6))
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }

    parser.parse("7 / 8") match {
      case Success(expr) => expr shouldBe Div(Int(7), Int(8))
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "handle nested expressions correctly" in {
    parser.parse("(1 + 2) * (3 - 4)") match {
      case Success(expr) =>
        expr shouldBe Mul(
          Add(Int(1), Int(2)),
          Sub(Int(3), Int(4))
        )
      case Failure(msg) => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "fail on invalid input" in {
    parser.parse("123invalid") match {
      case Success(_) => fail("Expected Failure, but got Success")
      case Failure(_) => succeed
    }

    parser.parse("!") match {
      case Success(_) => fail("Expected Failure, but got Success")
      case Failure(_) => succeed
    }
  }

}
