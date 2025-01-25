package statementTest

import wacc._

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import parsley.{Success, Failure} 

class ParserSpec extends AnyFlatSpec with Matchers {
  
  "The parser" should "parse skip statements correctly" in {
    parser.parse("skip") match {
      case Success(stmt) => stmt shouldBe Stmts(List(SkipStmt))
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "parse assignment statements correctly" in {
    parser.parse("x = 5") match {
      case Success(stmt) => stmt shouldBe 
        Stmts(List(AssignmentStmt(LvalueIdent(Ident("x")), RvalueExpr(Int(5)))))
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "parse read statements correctly" in {
    parser.parse("read x") match {
      case Success(stmt) => stmt shouldBe 
        Stmts(List(ReadStmt(LvalueIdent(Ident("x")))))
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "parse free statements correctly" in {
    parser.parse("free myPair") match {
      case Success(stmt) => stmt shouldBe Stmts(List(FreeStmt(Ident("myPair"))))
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "parse return statements correctly" in {
    parser.parse("return 42") match {
      case Success(stmt) => stmt shouldBe Stmts(List(ReturnStmt(Int(42))))
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "parse exit statements correctly" in {
    parser.parse("exit -1") match {
      case Success(stmt) => stmt shouldBe Stmts(List(ExitStmt(Neg(Int(1)))))
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "parse print statements correctly" in {
    parser.parse("print \"Hello\"") match {
      case Success(stmt) => stmt shouldBe Stmts(List(PrintStmt(Str("Hello"))))
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "parse println statements correctly" in {
    parser.parse("println 123") match {
      case Success(stmt) => stmt shouldBe Stmts(List(PrintlnStmt(Int(123))))
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "parse if statements correctly" in {
    val input =
      """if x > 0 then
        |  print "Positive"
        |else
        |  print "Non-positive"
        |fi
      """.stripMargin
    parser.parse(input) match {
      case Success(stmt) =>
        stmt shouldBe Stmts(List(IfStmt(
          Gt(Ident("x"), Int(0)),
          PrintStmt(Str("Positive")),
          PrintStmt(Str("Non-positive"))
        )))
      case Failure(msg) => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "parse while statements correctly" in {
    val input =
      """while x != 0 do
        |  x = x - 1
        |done
      """.stripMargin
    parser.parse(input) match {
      case Success(stmt) =>
        stmt shouldBe Stmts(List(WhileStmt(
          Neq(Ident("x"), Int(0)),
          AssignmentStmt(
            LvalueIdent(Ident("x")),
            RvalueExpr(Sub(Ident("x"),Int(1)))
          )
        )))
      case Failure(msg) => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "parse block statements correctly" in {
    val input =
      """begin
        |  print "Hello"
        |end
      """.stripMargin
    parser.parse(input) match {
      case Success(stmt) => stmt shouldBe 
        Stmts(List(BlockStmt(PrintStmt(Str("Hello")))))
      case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
    }
  }

  it should "parse compound statements correctly" in {
    val input =
      """print "Hello";
        |println "World"
      """.stripMargin
    parser.parse(input) match {
      case Success(stmt) =>
        stmt shouldBe Stmts(List(
          PrintStmt(Str("Hello")),
          PrintlnStmt(Str("World"))
        ))
      case Failure(msg) => fail(s"Expected Success, but got Failure: $msg")
    }
  }
}
