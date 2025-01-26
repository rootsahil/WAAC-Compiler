// package exprTest

// import wacc._
// import org.scalatest.flatspec.AnyFlatSpec
// import org.scalatest.matchers.should.Matchers.*
// import parsley.{Success, Failure}

// class ParserSpec extends AnyFlatSpec {
//   "The parser" should "parse integers correctly" in {
//     parser.parse("123") match {
//       case Success(expr) => expr shouldBe wacc.Int(123)
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse boolean literals correctly" in {
//     parser.parse("true") match {
//       case Success(expr) => expr shouldBe Bool(true)
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }

//     parser.parse("false") match {
//       case Success(expr) => expr shouldBe Bool(false)
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse characters correctly" in {
//     parser.parse("'\\n'") match {
//       case Success(expr) => expr shouldBe Ch('\n')
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse strings correctly" in {
//     parser.parse("\"Hello world\\n\"") match {
//       case Success(expr) => expr shouldBe Str("Hello world\n")
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse empty strings correctly" in {
//     parser.parse("\"\"") match {
//       case Success(expr) => expr shouldBe Str("")
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse single-quoted characters correctly" in {
//     parser.parse("'a'") match {
//       case Success(expr) => expr shouldBe Ch('a')
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "handle invalid single-character literals" in {
//     parser.parse("'abc'") match {
//       case Success(_) => fail("Expected Failure, but got Success")
//       case Failure(msg) => succeed
//     }
//   }

//   it should "handle invalid string literals with unclosed quotes" in {
//     parser.parse("\"Unclosed string") match {
//       case Success(_) => fail("Expected Failure, but got Success")
//       case Failure(msg) => succeed
//     }
//   }

//   it should "parse escape sequences correctly in strings" in {
//     parser.parse("\"Tab\\tNewline\\n\"") match {
//       case Success(expr) => expr shouldBe Str("Tab\tNewline\n")
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "handle invalid escape sequences in strings" in {
//     parser.parse("\"Invalid\\xEscape\"") match {
//       case Success(_) => fail("Expected Failure, but got Success")
//       case Failure(msg) => succeed
//     }
//   }

//   it should "handle nested quotes in strings correctly" in {
//     parser.parse("\"He said, \\\"Hello!\\\"\"") match {
//       case Success(expr) => expr shouldBe Str("He said, \"Hello!\"")
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "handle backslashes in strings correctly" in {
//     parser.parse("\"Path\\\\to\\\\file\"") match {
//       case Success(expr) => expr shouldBe Str("Path\\to\\file")
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse parentheses correctly" in {
//     parser.parse("(123)") match {
//       case Success(expr) => expr shouldBe wacc.Int(123)
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse identifiers correctly" in {
//     parser.parse("x") match {
//       case Success(expr) => expr shouldBe Ident("x")
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//     parser.parse("_validIdentifier123") match {
//     case Success(expr) => expr shouldBe Ident("_validIdentifier123")
//     case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//   }
//   }

//   it should "handle nested parentheses correctly" in {
//     parser.parse("((false))") match {
//       case Success(expr) => expr shouldBe Bool(false)
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse negation and not operators correctly" in {
//     parser.parse("-123") match {
//       case Success(expr) => expr shouldBe Neg(Int(123))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }

//     parser.parse("!true") match {
//       case Success(expr) => expr shouldBe Not(Bool(true))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse addition and subtraction correctly" in {
//     parser.parse("1 + 2") match {
//       case Success(expr) => expr shouldBe Add(Int(1), Int(2))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }

//     parser.parse("3 - 4") match {
//       case Success(expr) => expr shouldBe Sub(Int(3), Int(4))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse multiplication and division correctly" in {
//     parser.parse("5 * 6") match {
//       case Success(expr) => expr shouldBe Mul(Int(5), Int(6))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }

//     parser.parse("7 / 8") match {
//       case Success(expr) => expr shouldBe Div(Int(7), Int(8))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "handle nested expressions correctly" in {
//     parser.parse("(1 + 2) * (3 - 4)") match {
//       case Success(expr) =>
//         expr shouldBe Mul(
//           Add(Int(1), Int(2)),
//           Sub(Int(3), Int(4))
//         )
//       case Failure(msg) => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse unary operators correctly" in {
//   parser.parse("-5") match {
//     case Success(expr) => expr shouldBe Neg(Int(5))
//     case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//   }

//   parser.parse("!true") match {
//     case Success(expr) => expr shouldBe Not(Bool(true))
//     case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//   }

//   parser.parse("len arr") match {
//     case Success(expr) => expr shouldBe Len(Ident("arr"))
//     case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//   }
// }


//   it should "parse multiplicative operators correctly" in {
//     parser.parse("3 * 4 / 2") match {
//       case Success(expr) => expr shouldBe Div(Mul(Int(3), Int(4)), Int(2))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }

//     parser.parse("10 % 3") match {
//       case Success(expr) => expr shouldBe Mod(Int(10), Int(3))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse additive operators correctly" in {
//     parser.parse("3 + 4 - 2") match {
//       case Success(expr) => expr shouldBe Sub(Add(Int(3), Int(4)), Int(2))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse relational operators correctly" in {
//     parser.parse("5 > 3") match {
//       case Success(expr) => expr shouldBe Gt(Int(5), Int(3))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }

//     parser.parse("x <= y") match {
//       case Success(expr) => expr shouldBe Lte(Ident("x"), Ident("y"))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse equality operators correctly" in {
//     parser.parse("x == y") match {
//       case Success(expr) => expr shouldBe Eq(Ident("x"), Ident("y"))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }

//     parser.parse("x != y") match {
//       case Success(expr) => expr shouldBe Neq(Ident("x"), Ident("y"))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse logical operators correctly" in {
//     parser.parse("true || false && true") match {
//       case Success(expr) => expr shouldBe Or(Bool(true), And(Bool(false), Bool(true)))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "fail on invalid input" in {
//     parser.parse("123invalid") match {
//       case Success(_) => fail("Expected Failure, but got Success")
//       case Failure(_) => succeed
//     }

//     parser.parse("!") match {
//       case Success(_) => fail("Expected Failure, but got Success")
//       case Failure(_) => succeed
//     }

//     parser.parse("x > > y") match {
//       case Success(_) => fail("Expected Failure, but got Success")
//       case Failure(_) => succeed
//     }

//     parser.parse("true ==") match {
//       case Success(_) => fail("Expected Failure, but got Success")
//       case Failure(_) => succeed
//     }
//   }
//   it should "parse nested boolean expressions" in {
//     parser.parse("(true || false) && true") match {
//       case Success(expr) => expr shouldBe And(Or(Bool(true), Bool(false)), Bool(true))
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse the pair literal correctly" in {
//     parser.parse("null") match {
//       case Success(expr) => expr shouldBe PairLiteral
//       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//     it should "parse array elements correctly" in {
//       parser.parse("arr [ 0 ]") match {
//           case Success(expr) => expr shouldBe ArrayElem(Ident("arr"), List(Int(0)))
//           case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//       }

//       parser.parse("matrix[1][2][3]") match {
//           case Success(expr) => expr shouldBe ArrayElem(Ident("matrix"), List(Int(1), Int(2), Int(3)))
//           case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//       }

//       parser.parse("mat") match {
//           case Success(expr) => expr shouldBe Ident("mat")
//           case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
//       }
//     }
  
// }
