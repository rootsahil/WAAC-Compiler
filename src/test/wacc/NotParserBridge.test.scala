package ParserBridgeTest

import wacc._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers._
import parsley.{Success, Failure}

class ParserSpec extends AnyFlatSpec {
  "The parser" should "parse a NOT expression correctly" in {
    parser.parse("""
      !true
    """) match {
      case Success(result) =>
        result shouldBe Not(Bool(true))
      case Failure(err) =>
        fail(s"Parsing failed with error: $err")
    }
  }

  it should "fail when NOT is applied to a non-boolean expression" in {
    parser.parse("""
      !42
    """) match {
      case Success(result) =>
        fail(s"Expected failure, but got: $result") // ❌ Fail if it succeeds
      case Failure(err) =>
        err should include ("Semantic Error: Logical NOT is not applied to a Boolean expression")
    }
    }
  }

