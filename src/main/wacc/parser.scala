package wacc

import wacc.lexer.*

import parsley.{Parsley, Result}
import parsley.expr.{chain, precedence}
import parsley.expr.Ops
import parsley.expr.{Prefix, InfixL, InfixN, InfixR}
import parsley.debug.DebugCombinators
import lexer.implicits.implicitSymbol
import lexer.{integer, fully}
import parsley.Parsley.{atomic, many, notFollowedBy, some}
import parsley.character.digit
import parsley.combinator.{option, sepBy1, sepBy}
import parsley.position.pos

object parser {
    def parse(input: String): Result[String, Program] = parser.parse(input)
    private lazy val parser = fully(program)

    // expression parsing 
    private lazy val intLiteral: Parsley[Expr] = IntExpr(integer)
    private lazy val boolLiteral: Parsley[Expr] = for {
        position <- pos
        expr <- trueLiteral.as(Bool(true)(position)) | falseLiteral.as(Bool(false)(position))
    } yield expr
    private lazy val parenExpr: Parsley[Expr] = leftParen ~> expr <~ rightParen

    private lazy val identifierOrArrayElem: Parsley[Expr] =
    ArrayOrIdent(StrName(lexer.identifier), 
                option(some(leftSquareBracket ~> expr <~ rightSquareBracket)))

    private lazy val stringLiteralExpr: Parsley[Expr] = Str(stringLiteral)

    private lazy val charLiteralExpr: Parsley[Expr] = Ch(characterLiteral)

    private lazy val pairLiteral: Parsley[Expr] = PairLiteral <# nullLiteral

    private lazy val atom: Parsley[Expr] =
        intLiteral | boolLiteral | charLiteralExpr | stringLiteralExpr | 
        pairLiteral | identifierOrArrayElem | parenExpr

    private lazy val expr: Parsley[Expr] = 
        precedence(atom)( 
            Ops(Prefix)(atomic(Neg <# minus <~ notFollowedBy(digit)), Not <# not, 
                Len <# len, Chr <# chr, Ord <# ord),
            Ops(InfixL)(Mul <# multiply, Div <# divide, Mod <# modulo), 
            Ops(InfixL)(Add <# plus, Sub <# minus),
            Ops(InfixN)(Gt <# greaterThan , 
                        Gte <# greaterThanOrEqual,
                        Lt <# lessThan, 
                        Lte <# lessThanOrEqual ),
            Ops(InfixN)(Eq <# equalsOp, 
                        Neq <# notEquals),
            Ops(InfixR)(And <# and, 
                        Or <# or)) 

    // Statement parsing 
    private lazy val stmt: Parsley[Stmt] = 
        skipLiteral | varDeclStmt | assignmentStmt |
        printStmt   | printlnStmt | ifStmt |
        whileStmt   | blockStmt   | readStmt |
        freeStmt    | returnStmt  | exitStmt 

    private lazy val skipLiteral: Parsley[Stmt] = SkipStmt <# skip
    private lazy val varDeclStmt: Parsley[Stmt] = 
        VarDeclStmt(typeParse, identifierOrArrayElem, assign ~> rvalue) 
    private lazy val assignmentStmt: Parsley[Stmt] = 
        AssignmentStmt(lvalue, assign ~> rvalue)
    private lazy val printStmt: Parsley[Stmt] = PrintStmt(print ~> expr)
    private lazy val printlnStmt: Parsley[Stmt] = PrintlnStmt(println ~> expr)
    private lazy val ifStmt: Parsley[Stmt] = 
        IfStmt(ifKW ~> expr, thenKW ~> stmts, elseKW ~> stmts <~ fi)
    private lazy val whileStmt: Parsley[Stmt] = 
        WhileStmt(whileKW ~> expr, doKW ~> stmts <~ done)
    private lazy val blockStmt: Parsley[Stmt] = 
        BlockStmt(begin ~> stmts <~ end)
    private lazy val readStmt: Parsley[Stmt] = ReadStmt(read ~> lvalue)
    private lazy val freeStmt: Parsley[Stmt] = FreeStmt(free ~> expr)
    private lazy val returnStmt: Parsley[Stmt] = ReturnStmt(returnKW ~> expr)
    private lazy val exitStmt: Parsley[Stmt] = ExitStmt(exit ~> expr)

    private lazy val stmts = Stmts(sepBy1(stmt, semicolon))

    // Rvalue parsing 
    private lazy val rvalue: Parsley[Rvalue] = 
        rvalueExpr | arrayLiteral | newPair | rvaluePairElem | functionCall

    private lazy val rvalueExpr: Parsley[Rvalue] = RvalueExpr(expr)    
    private lazy val arrayLiteral: Parsley[Rvalue] = 
    ArrayLiteral(leftSquareBracket ~> sepBy(expr, comma) <~ rightSquareBracket)
    private lazy val newPair: Parsley[Rvalue] =
        NewPair(newPairLiteral ~> leftParen ~> expr, comma ~> expr <~ rightParen)
    private lazy val rvaluePairElem: Parsley[Rvalue] = PairElement(pairElem)
    private lazy val functionCall: Parsley[Rvalue] = 
        FunctionCall(call ~> identifierOrArrayElem, 
                       leftParen ~> sepBy(expr, comma) <~ rightParen)

    // Lvalue parsing
    private lazy val lvalue : Parsley[Lvalue] = 
        lvalueIdentorArrayElem | lvaluePairElem

    private lazy val lvalueIdentorArrayElem: Parsley[Lvalue] = 
        LvalueIdentOrArrayElem(identifierOrArrayElem)
    private lazy val lvaluePairElem: Parsley[Lvalue] = 
        LvaluePairElem(pairElem)

    // Type parsing 
    private lazy val typeParse = 
        TypeOrArrayType1((baseTypes | pairType), 
                        option(many(leftSquareBracket ~> rightSquareBracket)))

    private lazy val baseTypes: Parsley[Type & PairElemType] = 
        intTypeParse | boolTypeParse | charTypeParse | stringTypeParse
    private lazy val intTypeParse: Parsley[Type & PairElemType] = 
        IntType <# intType  
    private lazy val boolTypeParse: Parsley[Type & PairElemType] = 
        BoolType <# boolType
    private lazy val charTypeParse: Parsley[Type & PairElemType] = 
        CharType <# charType
    private lazy val stringTypeParse: Parsley[Type & PairElemType] = 
        StringType <# stringType
    
    private lazy val pairType: Parsley[Type] = 
        PairType(pairKW ~> leftParen ~> pairElemType, 
                comma ~> pairElemType <~ rightParen)

    private lazy val pairElemType: Parsley[PairElemType] = 
        (TypeOrArrayType2(baseTypes, 
            option(many(leftSquareBracket ~> rightSquareBracket))))
            | pair
    private lazy val pair: Parsley[PairElemType] = PairKeyWord <# pairKW


    // PairElem parsing
    private lazy val pairElem: Parsley[PairElem] = fst | snd
    private lazy val fst: Parsley[PairElem]= Fst(fstKW ~> lvalue)
    private lazy val snd: Parsley[PairElem]= Snd(sndKW ~> lvalue)

    // Program parsing 
    private lazy val program: Parsley[Program] = 
        Program(begin ~> many(func), stmts <~ end)
    private lazy val func = 
        atomic(ValidFunc(typeParse, identifierOrArrayElem, 
                        leftParen ~> sepBy(param, comma) <~ rightParen, 
                        isKW ~> stmts <~ end))

    private lazy val param = 
        Param(typeParse, identifierOrArrayElem)
}