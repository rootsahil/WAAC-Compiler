// package lexerTest

// import wacc._
// import org.scalatest.flatspec.AnyFlatSpec
// import org.scalatest.matchers.should.Matchers.*
// import parsley.{Success, Failure}
// import wacc.lexer.*

// class LexerSpec extends AnyFlatSpec {

  // "The lexer" should "parse integers" in {
  //   integer.parse("123") shouldBe Success(123)
  //   integer.parse("-456") shouldBe Success(-456)
  //   integer.parse("+789") shouldBe Success(789)
  //   integer.parse("2147483647") shouldBe Success(2147483647) // Max 32-bit int
  //   integer.parse("-2147483648") shouldBe Success(-2147483648) // Min 32-bit int
  //   integer.parse("0") shouldBe Success(0)
  // }

  // it should "parse string literals correctly" in {
  //   stringLiteral.parse("\"hello\"") shouldBe Success("hello")
  //   stringLiteral.parse("\"hello\\nworld\"") shouldBe Success("hello\nworld")
  //   stringLiteral.parse("\"\\\"escaped quotes\\\"\"") shouldBe Success("\"escaped quotes\"")
  //   stringLiteral.parse("\"\"") shouldBe Success("") // Empty string
  //   stringLiteral.parse("\"unterminated") shouldBe a[Failure[_]] // Unterminated string
  // }

  // it should "parse identifiers correctly" in {
  //   identifier.parse("variableName123") shouldBe Success("variableName123")
  //   identifier.parse("_underscoreStart") shouldBe Success("_underscoreStart")
  //   identifier.parse("a") shouldBe Success("a") // Single character identifier
  //   identifier.parse("UPPERCASE") shouldBe Success("UPPERCASE")
  //   identifier.parse("123variable") shouldBe a[Failure[_]] // Identifiers cannot start with digits
  //   identifier.parse("if") shouldBe a[Failure[_]] // Keywords should not be valid identifiers
  // }

  // it should "parse boolean literals correctly" in {
  //   booleanLiteral.parse("true") shouldBe Success(true)
  //   booleanLiteral.parse("false") shouldBe Success(false)
  //   booleanLiteral.parse("tru") shouldBe a[Failure[_]] // Not a valid boolean
  //   booleanLiteral.parse("TRUE") shouldBe a[Failure[_]] // Case sensitive
  // }

  // it should "parse character literals correctly" in {
  //   characterLiteral.parse("'a'") shouldBe Success('a')
  //   characterLiteral.parse("'\\n'") shouldBe Success('\n')
  //   characterLiteral.parse("'\\''") shouldBe Success('\'')
  //   characterLiteral.parse("'") shouldBe a[Failure[_]] // Unterminated character
  //   characterLiteral.parse("'ab'") shouldBe a[Failure[_]] // Too many characters
  // }

  // it should "parse keywords correctly" in {
  //   begin.parse("begin") shouldBe a[Success[_]]
  //   ifKW.parse("if") shouldBe a[Success[_]]
  //   whileKW.parse("while") shouldBe a[Success[_]]
  //   nullLiteral.parse("null") shouldBe a[Success[_]]
  // }

  // it should "parse operators correctly" in {
  //   plus.parse("+") shouldBe a[Success[_]]
  //   minus.parse("-") shouldBe a[Success[_]]
    // multiply.parse("*") shouldBe a[Success[_]]
    // divide.parse("/") shouldBe a[Success[_]]
    // modulo.parse("%") shouldBe a[Success[_]]
    // greaterThan.parse(">") shouldBe a[Success[_]]
    // lessThan.parse("<") shouldBe a[Success[_]]
    // equals.parse("==") shouldBe a[Success[_]]
    // notEquals.parse("!=") shouldBe a[Success[_]]
    // and.parse("&&") shouldBe a[Success[_]]
    // or.parse("||") shouldBe a[Success[_]]
  // }
// }
