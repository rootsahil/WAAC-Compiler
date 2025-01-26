// package typeParsingTest

// import wacc._
// import org.scalatest.flatspec.AnyFlatSpec
// import org.scalatest.matchers.should.Matchers
// import parsley.{Success, Failure} 

// class TypeParserSpec extends AnyFlatSpec with Matchers {

//   "The parser" should "parse base types correctly" in {
//     parser.parse("int") match {
//       case Success(result) => result shouldBe IntType
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }

//     parser.parse("bool") match {
//       case Success(result) => result shouldBe BoolType
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }

//     parser.parse("char") match {
//       case Success(result) => result shouldBe CharType
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }

//     parser.parse("string") match {
//       case Success(result) => result shouldBe StringType
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse array types correctly" in {
//     parser.parse("int[]") match {
//       case Success(result) => result shouldBe ArrayType(IntType)
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }

//     parser.parse("bool[][]") match {
//       case Success(result) => result shouldBe ArrayType(ArrayType(BoolType))
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }

//     parser.parse("string[]") match {
//       case Success(result) => result shouldBe ArrayType(StringType)
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse pair types correctly" in {
//     parser.parse("pair(int, bool)") match {
//       case Success(result) => result shouldBe PairType(IntType, BoolType)
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }

//     parser.parse("pair(char, string)") match {
//       case Success(result) => result shouldBe PairType(CharType, StringType)
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse pair elements with arrays correctly" in {
//     parser.parse("pair(int[], bool[])") match {
//       case Success(result) => result shouldBe PairType(ArrayType(IntType), ArrayType(BoolType))
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }

//     parser.parse("pair(string[], char[])") match {
//       case Success(result) => result shouldBe PairType(ArrayType(StringType), ArrayType(CharType))
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "fail to parse invalid types" in {
//     parser.parse("pair(pair(int, bool), int)") match {
//       case Success(_) => fail("Expected Failure, but parsing succeeded.")
//       case Failure(_) => succeed // Parsing correctly failed
//     }

//     parser.parse("pair(int[], pair(bool, string))") match {
//       case Success(_) => fail("Expected Failure, but parsing succeeded.")
//       case Failure(_) => succeed // Parsing correctly failed
//     }
//   }

//   it should "parse deeply nested arrays correctly" in {
//     parser.parse("int[][][][]") match {
//       case Success(result) => result shouldBe ArrayType(ArrayType(ArrayType(ArrayType(IntType))))
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse pair as a pair-elem-type correctly" in {
//     parser.parse("pair(pair, int)") match {
//       case Success(result) => result shouldBe PairType(PairKeyWord, IntType)
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }

//   it should "parse pair with array-type and base-type correctly" in {
//     parser.parse("pair(int[], bool)") match {
//       case Success(result) => result shouldBe PairType(ArrayType(IntType), BoolType)
//       case Failure(msg)    => fail(s"Expected Success, but got Failure: $msg")
//     }
//   }
//   it should "fail to parse invalid arrays" in {
//     parser.parse("pair(int[bool], string)") match {
//       case Success(_) => fail("Expected Failure, but parsing succeeded.")
//       case Failure(_) => succeed // Parsing correctly failed
//     }
//   }

//   it should "fail to parse empty pairs" in {
//     parser.parse("pair(, )") match {
//       case Success(_) => fail("Expected Failure, but parsing succeeded.")
//       case Failure(_) => succeed // Parsing correctly failed
//     }
//   }

//   it should "fail to parse pair with invalid types" in {
//     parser.parse("pair(foo, bar)") match {
//       case Success(_) => fail("Expected Failure, but parsing succeeded.")
//       case Failure(_) => succeed // Parsing correctly failed
//     }
//   }

//   it should "fail to parse invalid brackets in arrays" in {
//     parser.parse("int[[]]") match {
//       case Success(_) => fail("Expected Failure, but parsing succeeded.")
//       case Failure(_) => succeed // Parsing correctly failed
//     }
//   }
// }