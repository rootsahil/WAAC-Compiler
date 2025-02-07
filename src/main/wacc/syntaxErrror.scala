import parsley.errors.ErrorBuilder
import parsley.errors.Token

case class MyError(pos: (Int, Int), lines: MyErrorLines)

sealed trait MyErrorLines
case class VanillaError(
    unexpected: Option[String],
    expecteds: Set[String],
    reasons: Set[String]
) extends MyErrorLines
case class SpecializedError(msgs: Set[String]) extends MyErrorLines

// // For example, an error indicating invalid input or missing value
// case class InvalidInputError(pos: (Int, Int), message: String) extends MyError

// // For other general errors
// case class GeneralSyntaxError(pos: (Int, Int), message: String) extends MyError

abstract class MyErrorBuilder extends ErrorBuilder[MyError] {
  // Define the type aliases based on your error type

  override val numLinesBefore: Int = ???

  override val numLinesAfter: Int = ???

  override def unexpectedToken(
      cs: Iterable[Char],
      amountOfInputParserWanted: Int,
      lexicalError: Boolean
  ): Token = ???

  type Position = (Int, Int)
  type Source = Unit
  type ErrorInfoLines = MyError
  type Item =
    String // You can define this more specifically based on your needs
  type Raw = String
  type Named = String
  // type EndOfInput = Unit
  type Message = String
  type Messages = Set[String]
  type ExpectedItems = Set[String]
  type ExpectedLine = Set[String]
  type UnexpectedLine = Option[String]
  type LineInfo = String

  def build(pos: (Int, Int), source: Unit, lines: MyErrorLines): MyError = ???

  // Method to handle vanilla errors
  def vanillaError(
      unexpected: Option[String],
      expected: Set[String],
      reasons: Set[String],
      line: String,
      expectedline: ExpectedLine
  ): MyErrorLines = {
    VanillaError(unexpected, expected, reasons)
  }

  // Method for handling specialized errors
  def specializedError(
      msgs: Set[String],
      line: String,
      posi: Position
  ): SpecializedError = {
    SpecializedError(msgs)
  }

  // Other utility methods to combine or create error messages
  def pos(line: Int, col: Int): (Int, Int) = (line, col)
  def source(sourceName: Option[String]): Unit = ()
  def combineExpectedItems(alts: Set[String]): Set[String] = alts
  def combineMessages(alts: Seq[String]): Set[String] = alts.toSet
  def unexpected(item: Option[String]): Option[String] = item
  def expected(alts: Set[String]): Set[String] = alts
  def message(msg: String): String = msg
  def reason(msg: String): String = msg
  def raw(item: String): String = item
  def named(item: String): String = item

  // Handle line info, here it's kept simple as an example
  def lineInfo(
      line: String,
      linesBefore: Seq[String],
      linesAfter: Seq[String],
      lineNum: Int,
      errorPointsAt: Int,
      errorWidth: Int
  ): String = s"Line: $lineNum, Error at: $errorPointsAt"
}

// def vanillaError2(unexpected: Option[String], expected: Set[String], reasons: Set[String], line: String, pos: Position): MyError = {
//     val (lineNum, col) = pos
//     val unexpectedMsg = unexpected.map(tok => s"Unexpected token: '$tok'").getOrElse("Unexpected input")
//     val expectedMsg = if (expected.nonEmpty) s"Expected: ${expected.mkString(", ")}" else ""
//     val reasonMsg = if (reasons.nonEmpty) s"Reason: ${reasons.mkString(", ")}" else ""

//     // Highlighting error in the source line
//     val pointer = " " * (col - 1) + "^"

//     val fullMessage =
//       s"""|Syntax Error at line $lineNum, column $col:
//           |$line
//           |$pointer
//           |$unexpectedMsg
//           |$expectedMsg
//           |$reasonMsg
//           |""".stripMargin.trim

//   }
