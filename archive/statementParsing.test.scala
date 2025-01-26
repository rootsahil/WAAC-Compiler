// package statementParsingTest

// import wacc._

// import org.scalatest.flatspec.AnyFlatSpec
// import org.scalatest.matchers.should.Matchers
// import parsley.{Success, Failure} 

// class ParserSpec extends AnyFlatSpec with Matchers {
  
//   "The parser" should "parse skip statements correctly" in {
//     parser.parse("skip") match {
//       case Success(stmt) => stmt shouldBe Stmts(List(SkipStmt))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse assignment statements correctly" in {
//     parser.parse("x = 5") match {
//       case Success(stmt) => stmt shouldBe 
//         Stmts(List(AssignmentStmt(LvalueIdent(Ident("x")), RvalueExpr(Int(5)))))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse read statements correctly" in {
//     parser.parse("read x") match {
//       case Success(stmt) => stmt shouldBe 
//         Stmts(List(ReadStmt(LvalueIdent(Ident("x")))))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse free statements correctly" in {
//     parser.parse("free myPair") match {
//       case Success(stmt) => stmt shouldBe Stmts(List(FreeStmt(Ident("myPair"))))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse return statements correctly" in {
//     parser.parse("return 42") match {
//       case Success(stmt) => stmt shouldBe Stmts(List(ReturnStmt(Int(42))))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse exit statements correctly" in {
//     parser.parse("exit -1") match {
//       case Success(stmt) => stmt shouldBe Stmts(List(ExitStmt(Neg(Int(1)))))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse print statements correctly" in {
//     parser.parse("print \"Hello\"") match {
//       case Success(stmt) => stmt shouldBe Stmts(List(PrintStmt(Str("Hello"))))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse println statements correctly" in {
//     parser.parse("println 123") match {
//       case Success(stmt) => stmt shouldBe Stmts(List(PrintlnStmt(Int(123))))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse if statements correctly" in {
//     val input =
//       """if x > 0 then
//         |  print "Positive"
//         |else
//         |  print "Non-positive"
//         |fi
//       """.stripMargin
//     parser.parse(input) match {
//       case Success(stmt) =>
//         stmt shouldBe Stmts(List(IfStmt(
//           Gt(Ident("x"), Int(0)),
//           PrintStmt(Str("Positive")),
//           PrintStmt(Str("Non-positive"))
//         )))
//       case Failure(msg) => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse while statements correctly" in {
//     val input =
//       """while x != 0 do
//         |  x = x - 1
//         |done
//       """.stripMargin
//     parser.parse(input) match {
//       case Success(stmt) =>
//         stmt shouldBe Stmts(List(WhileStmt(
//           Neq(Ident("x"), Int(0)),
//           AssignmentStmt(
//             LvalueIdent(Ident("x")),
//             RvalueExpr(Sub(Ident("x"),Int(1)))
//           )
//         )))
//       case Failure(msg) => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse block statements correctly" in {
//     val input =
//       """begin
//         |  print "Hello"
//         |end
//       """.stripMargin
//     parser.parse(input) match {
//       case Success(stmt) => stmt shouldBe 
//         Stmts(List(BlockStmt(PrintStmt(Str("Hello")))))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse compound statements correctly" in {
//     val input =
//       """print "Hello";
//         |println "World"
//       """.stripMargin
//     parser.parse(input) match {
//       case Success(stmt) =>
//         stmt shouldBe Stmts(List(
//           PrintStmt(Str("Hello")),
//           PrintlnStmt(Str("World"))
//         ))
//       case Failure(msg) => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }
//   it should "parse variable declarations with base types correctly" in {
//     parser.parse("int x = 5") match {
//       case Success(result) => result shouldBe 
//       Stmts(List(VarDeclStmt(IntType, Ident("x"), RvalueExpr(Int(5)))))
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse variable declarations with arrays correctly" in {
//     parser.parse("int[] arr = [1, 2, 3]") match {
//       case Success(result) => result shouldBe Stmts(List(VarDeclStmt(
//         ArrayType(IntType),
//         Ident("arr"),
//         ArrayLiteral(List(Int(1), Int(2), Int(3)))
//       )))
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse variable declarations with pairs correctly" in {
//     parser.parse("pair(int, bool) p = newpair(1, true)") match {
//       case Success(result) => result shouldBe Stmts(List(VarDeclStmt(
//         PairType(IntType, BoolType),
//         Ident("p"),
//         NewPair(Int(1), Bool(true))
//       )))
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "fail on invalid variable declarations" in {
//     parser.parse("int 5x = 10") match {
//       case Success(_) => fail("Expected Failure, but parsing succeeded.")
//       case Failure(_) => succeed 
//     }
//   }

//   it should "parse nested variable declarations correctly" in {
//     parser.parse("pair(int[], bool) p = newpair(a[1], true)") match {
//       case Success(result) => result shouldBe Stmts(List(VarDeclStmt(
//         PairType(ArrayType(IntType), BoolType),
//         Ident("p"),
//         NewPair(
//           ArrayElem(Ident("a"), List(Int(1))),
//           Bool(true)
//         )
//       )))
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse empty array declarations correctly" in {
//     parser.parse("int[] arr = [1]") match {
//       case Success(result) => result shouldBe Stmts(List(VarDeclStmt(
//         ArrayType(IntType),
//         Ident("arr"),
//         ArrayLiteral(List(Int(1)))
//       )))
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse variable declarations with string type correctly" in {
//     parser.parse("string s = \"hello\"") match {
//       case Success(result) => result shouldBe Stmts(List(VarDeclStmt(
//         StringType,
//         Ident("s"),
//         RvalueExpr(Str("hello"))
//       )))
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }
// }
