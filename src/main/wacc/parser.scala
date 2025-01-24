package wacc

import wacc.lexer.*

import parsley.{Parsley, Result}
import parsley.expr.{chain, precedence}
import parsley.expr.Ops
import parsley.expr.{Prefix, InfixL, InfixN, InfixR}
import lexer.implicits.implicitSymbol
import lexer.{integer, fully}
import parsley.Parsley.{many, some}
import parsley.combinator.option

object parser {
    def parse(input: String): Result[String, Expr] = parser.parse(input)
    private lazy val parser = fully(expr)

    private lazy val intLiteral: Parsley[Expr] = Int(integer)
    private lazy val boolLiteral: Parsley[Expr] =
        (trueLiteral.as(Bool(true))  | falseLiteral.as(Bool(false)))
    private lazy val parenExpr: Parsley[Expr] = leftParen ~> expr <~ rightParen

    private lazy val identifierOrArrayElem: Parsley[Expr] =
    ArrayOrIdent(lexer.identifier, option(some(leftSquareBracket ~> expr <~ rightSquareBracket)))

    // private lazy val stringLiteralExpr: Parsley[Expr] = Parsley(lexer.stringLiteral).map(Str(_))

    // private lazy val charLiteralExpr: Parsley[Expr] = Char(lexer.characterLiteral.parser)

    private lazy val pairLiteral: Parsley[Expr] = PairLiteral <# nullLiteral

    private lazy val atom: Parsley[Expr] =
        intLiteral | boolLiteral | parenExpr | identifierOrArrayElem | pairLiteral

    private lazy val expr: Parsley[Expr] = 
        precedence(atom)( 
            Ops(Prefix)(Neg <# minus, Not <# not, 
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

    private lazy val skipLiteral: Parsley[Stmt] = SkipStmt <# skip

    // private lazy val stmt: Parsley[Stmt] = 

    //     CompoundStmt.parser <|>
    //     skipLiteral <|>
    //     VarDeclStmt.parser <|>
    //     AssignmentStmt.parser <|>
    //     PrintStmt.parser <|>
    //     PrintlnStmt.parser <|>
    //     IfStmt.parser <|>
    //     WhileStmt.parser <|>
    //     BlockStmt.parser <|>
    //     ReadStmt.parser <|>
    //     FreeStmt.parser <|>
    //     ReturnStmt.parser <|>
    //     ExitStmt.parser
}
