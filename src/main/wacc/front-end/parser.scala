package wacc

import wacc.lexer.*

import parsley.{Parsley, Result}
import parsley.expr.{precedence}
import parsley.expr.Ops
import parsley.expr.{Prefix, InfixL, InfixN, InfixR}
import parsley.Parsley.{atomic, many, notFollowedBy, some}
import parsley.character.digit
import parsley.combinator.{option, sepBy1, sepBy}
import parsley.position.pos

object parser {
  // Main parse function for the input string
  def parse(input: String): Result[String, Program] = parser.parse(input)
  private lazy val parser = fully(program)

  def parseFuncs(input: String): Result[String, Program] = parserFunc.parse(input)
  private lazy val parserFunc = fully(program)

  // Expression parsing
  private lazy val intLiteral: Parsley[Expr] = IntExpr(integer)

  // Parse boolean literals and track position
  private lazy val boolLiteral: Parsley[Expr] = for {
    position <- pos
    expr <- trueLiteral.as(Bool(true)(position)) | falseLiteral.as(
      Bool(false)(position)
    )
  } yield expr

  // Parse expressions within parentheses
  private lazy val parenExpr: Parsley[Expr] = leftParen ~> expr <~ rightParen

  // Parse identifiers or array elements
  private lazy val identifierOrArrayElem: Parsley[Expr] =
    ArrayOrIdent(
      StrName(lexer.identifier),
      option(some(leftSquareBracket ~> expr <~ rightSquareBracket))
    )

  // Parse string literals
  private lazy val stringLiteralExpr: Parsley[Expr] = Str(stringLiteral)

  // Parse character literals
  private lazy val charLiteralExpr: Parsley[Expr] = Ch(characterLiteral)

  // Parse pair literals
  private lazy val pairLiteral: Parsley[Expr] = PairLiteral <# nullLiteral

  // Define the atom which can be any basic expression type
  private lazy val atom: Parsley[Expr] =
    intLiteral | boolLiteral | charLiteralExpr | stringLiteralExpr |
      pairLiteral | identifierOrArrayElem | parenExpr

  // Define the main expression parsing structure with precedence handling
  private lazy val expr: Parsley[Expr] =
    precedence(atom)(
      Ops(Prefix)(
        atomic(Neg <# minus <~ notFollowedBy(digit)),
        Not <# not,
        BNot <# bnot,
        Len <# len,
        Chr <# chr,
        Ord <# ord
      ),
      Ops(InfixL)(Mul <# multiply, Div <# divide, Mod <# modulo),
      Ops(InfixL)(Add <# plus, Sub <# minus),
      Ops(InfixL)(BAnd <# band),
      Ops(InfixL)(BXor <# bxor),
      Ops(InfixL)(BOr <# bor),
      Ops(InfixN)(
        Gt <# greaterThan,
        Gte <# greaterThanOrEqual,
        Lt <# lessThan,
        Lte <# lessThanOrEqual
      ),
      Ops(InfixN)(Eq <# equalsOp, Neq <# notEquals),
      Ops(InfixR)(And <# and),
      Ops(InfixR)(Or <# or)
    )

  // Statement parsing
  private lazy val stmt: Parsley[Stmt] =
    skipLiteral | varDeclStmt | assignmentStmt |
      printStmt | printlnStmt | ifStmt |
      whileStmt | blockStmt | readStmt |
      freeStmt | returnStmt | exitStmt | uncheckedStmt

  // Handle skip statement
  private lazy val skipLiteral: Parsley[Stmt] = SkipStmt <# skip

  // Handle variable declaration statements
  private lazy val varDeclStmt: Parsley[Stmt] =
    VarDeclStmt(typeParse, identifierOrArrayElem, assign ~> rvalue)

  // Handle assignment statements
  private lazy val assignmentStmt: Parsley[Stmt] =
    AssignmentStmt(lvalue, assign ~> rvalue)

  // Handle print statements
  private lazy val printStmt: Parsley[Stmt] = PrintStmt(print ~> expr)

  // Handle println statements
  private lazy val printlnStmt: Parsley[Stmt] = PrintlnStmt(println ~> expr)

  // Handle if statements
  private lazy val ifStmt: Parsley[Stmt] =
    IfStmt(ifKW ~> expr, thenKW ~> stmts, elseKW ~> stmts <~ fi)

  // Handle while statements
  private lazy val whileStmt: Parsley[Stmt] =
    WhileStmt(whileKW ~> expr, doKW ~> stmts <~ done)

  // Handle block statements
  private lazy val blockStmt: Parsley[Stmt] =
    BlockStmt(begin ~> stmts <~ end)

  // Handle read statements
  private lazy val readStmt: Parsley[Stmt] = ReadStmt(read ~> lvalue)

  // Handle free statements
  private lazy val freeStmt: Parsley[Stmt] = FreeStmt(free ~> expr)

  // Handle return statements
  private lazy val returnStmt: Parsley[Stmt] = ReturnStmt(returnKW ~> expr)

  // Handle exit statements
  private lazy val exitStmt: Parsley[Stmt] = ExitStmt(exit ~> expr)

  private lazy val uncheckedStmt: Parsley[Stmt] =
    UncheckedStmt(leftCurlyBracket ~> stmt <~ (rightCurlyBracket *> unchecked))

  // Parse multiple statements
  private lazy val stmts = Stmts(sepBy1(stmt, semicolon))

  // Rvalue parsing
  private lazy val rvalue: Parsley[Rvalue] =
    rvalueExpr | arrayLiteral | newPair | rvaluePairElem | functionCall

  // Handle rvalue expressions
  private lazy val rvalueExpr: Parsley[Rvalue] = RvalueExpr(expr)

  // Handle array literals
  private lazy val arrayLiteral: Parsley[Rvalue] =
    ArrayLiteral(leftSquareBracket ~> sepBy(expr, comma) <~ rightSquareBracket)

  // Handle new pair expressions
  private lazy val newPair: Parsley[Rvalue] =
    NewPair(newPairLiteral ~> leftParen ~> expr, comma ~> expr <~ rightParen)

  // Handle pair element expressions
  private lazy val rvaluePairElem: Parsley[Rvalue] = PairElement(pairElem)

  // Handle function calls
  private lazy val functionCall: Parsley[Rvalue] =
    FunctionCall(
      call ~> identifierOrArrayElem,
      leftParen ~> sepBy(expr, comma) <~ rightParen
    )

  // Lvalue parsing
  private lazy val lvalue: Parsley[Lvalue] =
    lvalueIdentorArrayElem | lvaluePairElem

  // Handle lvalue identifiers or array elements
  private lazy val lvalueIdentorArrayElem: Parsley[Lvalue] =
    LvalueIdentOrArrayElem(identifierOrArrayElem)

  // Handle lvalue pair elements
  private lazy val lvaluePairElem: Parsley[Lvalue] =
    LvaluePairElem(pairElem)

  // Type parsing
  private lazy val typeParse =
    TypeOrArrayType1(
      (baseTypes | pairType),
      option(many(leftSquareBracket ~> rightSquareBracket))
    )

  // Parse base types
  private lazy val baseTypes: Parsley[Type & PairElemType] =
    intTypeParse | boolTypeParse | charTypeParse | stringTypeParse

  // Individual type parsing functions
  private lazy val intTypeParse: Parsley[Type & PairElemType] =
    IntType <# intType

  private lazy val boolTypeParse: Parsley[Type & PairElemType] =
    BoolType <# boolType

  private lazy val charTypeParse: Parsley[Type & PairElemType] =
    CharType <# charType

  private lazy val stringTypeParse: Parsley[Type & PairElemType] =
    StringType <# stringType

  // Parse pair types
  private lazy val pairType: Parsley[Type] =
    PairType(
      pairKW ~> leftParen ~> pairElemType,
      comma ~> pairElemType <~ rightParen
    )

  // Parse pair element types
  private lazy val pairElemType: Parsley[PairElemType] =
    (TypeOrArrayType2(
      baseTypes,
      option(many(leftSquareBracket ~> rightSquareBracket))
    ))
  | pair

  // Parse pairs
  private lazy val pair: Parsley[PairElemType] = PairKeyWord <# pairKW

  // PairElem parsing
  private lazy val pairElem: Parsley[PairElem] = fst | snd

  // Parse first element of a pair
  private lazy val fst: Parsley[PairElem] = Fst(fstKW ~> lvalue)

  // Parse second element of a pair
  private lazy val snd: Parsley[PairElem] = Snd(sndKW ~> lvalue)

  // Program parsing
  private lazy val program: Parsley[Program] =
    Program(many(imports) <~ begin, many(func), stmts <~ end)

  private lazy val imports: Parsley[Import] =
    Import(importKW ~> stringLiteral)

  // Parse function declarations
  private lazy val func: Parsley[Func] =
    atomic(
      ValidFunc(
        typeParse,
        identifierOrArrayElem,
        leftParen ~> sepBy(param, comma) <~ rightParen,
        isKW ~> stmts <~ end
      )
    )

  // Parse function parameters
  private lazy val param: Parsley[Param] =
    Param(typeParse, identifierOrArrayElem)
}
