package programParsingTest

import wacc._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers.*
import parsley.{Success, Failure}

class ParserSpec extends AnyFlatSpec {
  "The parser" should "parse a program with an exit statement correctly" in {
    parser.parse("""
    begin
      println "this will just exit";
      println -2147483648;
      exit -1
    end
  """) match {
      case Success(result) =>
        result shouldBe Program(
          Nil,
          Stmts(
            List(
              PrintlnStmt(Str("this will just exit")(0,0))(0,0),
              PrintlnStmt(IntExpr(-2147483648)((0,0)))(0,0),
              ExitStmt(IntExpr(-1)((0,0)))(0,0))
          )(0,0)
        )(0,0)
      case Failure(msg) => fail(s"Expected Success, but got Failure: $msg")
    }
  }
  // it should "parse a program with an assignment" in {
  //   parser.parse("""
  //   begin
  //     int a = 5
  //   end
  // """) match {
  //     case Success(result) =>
  //       result shouldBe Program(
  //         Nil,
  //         Stmts(
  //           List(
  //             VarDeclStmt(
  //               IntType,
  //               Ident("a"),
  //               RvalueExpr(IntExpr(5)((0,0)))
  //             )
  //           )
  //         )
  //       )
  //     case Failure(msg) => fail(s"Expected Success, but got Failure: $msg")
  //   }
  // }

  // it should "parse a program with a function ret" in {
  //   parser.parse("""
  //   begin
  //     bool f() is
  //       if true then
  //         return true
  //       else
  //         return false
  //       fi
  //     end
  //     skip
  //   end
  //   """) match {
  //     case Success(result) =>
  //       result shouldBe Program(List(
  //         Func(
  //           BoolType,
  //           Ident("f"),
  //           List(),
  //           Stmts(
  //             List(
  //               IfStmt(
  //                 Bool(true),
  //                 Stmts(List(ReturnStmt(Bool(true)))),
  //                 Stmts(List(ReturnStmt(Bool(false))))
  //               )
  //             )
  //           )
  //         )),
  //         Stmts(
  //           List(
  //             SkipStmt
  //           )
  //         )
  //       )
  //     case Failure(msg) => fail(s"Expected Success, but got Failure: $msg")
  //   }
  // }

  // it should "parse a program with a recursive fibonacci function correctly" in {
  //   parser.parse("""
  //     # this is a test comment
  //     # hiii
  //     ######## valid
  //     begin
  //       int fibonacci(int n) is
  //         if n <= 1
  //         then
  //           println "in then block";
  //           return n
  //         else
  //           skip
  //         fi ; # comment in line end end!
  //         int f1 = call fibonacci(n - 1) ;
  //         int f2 = call fibonacci(n - 2) ;
  //         return f1 + f2
  //       end
  //       println "This program calculates the nth fibonacci number recursively." ;
  //       print "Please enter n (should not be too large): " ;
  //       int n = 0;
  //       read n ;
  //       print "The input n is " ;
  //       println n ;
  //       print "The nth fibonacci number is " ;
  //       int length = call fibonacci(n) ;
  //       println length
  //     end
  //   """) match {
  //     case Success(result) =>
  //       result shouldBe Program(
  //         List(
  //           Func(
  //             IntType,
  //             Ident("fibonacci"),
  //             List(Param(IntType, Ident("n"))),
  //             Stmts(
  //               List(
  //                 IfStmt(
  //                   Lte(Ident("n"), IntExpr(1)((0,0))),
  //                   Stmts(
  //                     List(
  //                       PrintlnStmt(Str("in then block")),
  //                       ReturnStmt(Ident("n"))
  //                     )
  //                   ),
  //                   Stmts(List(SkipStmt))
  //                 ),
  //                 VarDeclStmt(
  //                   IntType,
  //                   Ident("f1"),
  //                   FunctionCall(
  //                     Ident("fibonacci"),
  //                     List(Sub(Ident("n"), IntExpr(1)((0,0))))
  //                   )
  //                 ),
  //                 VarDeclStmt(
  //                   IntType,
  //                   Ident("f2"),
  //                   FunctionCall(
  //                     Ident("fibonacci"),
  //                     List(Sub(Ident("n"), IntExpr(2)((0,0))))
  //                   )
  //                 ),
  //                 ReturnStmt(Add(Ident("f1"), Ident("f2")))
  //               )
  //             )
  //           )
  //         ),
  //         Stmts(
  //           List(
  //             PrintlnStmt(
  //               Str(
  //                 "This program calculates the nth fibonacci number recursively."
  //               )
  //             ),
  //             PrintStmt(Str("Please enter n (should not be too large): ")),
  //             VarDeclStmt(IntType, Ident("n"), RvalueExpr(IntExpr(0)((0,0)))),
  //             ReadStmt(LvalueIdent(Ident("n"))),
  //             PrintStmt(Str("The input n is ")),
  //             PrintlnStmt(Ident("n")),
  //             PrintStmt(Str("The nth fibonacci number is ")),
  //             VarDeclStmt(
  //               IntType,
  //               Ident("length"),
  //               FunctionCall(Ident("fibonacci"), List(Ident("n")))
  //             ),
  //             PrintlnStmt(Ident("length"))
  //           )
  //         )
  //       )
  //     case Failure(msg) => fail(s"Expected Success, but got Failure: $msg")
  //   }
  // }

}
