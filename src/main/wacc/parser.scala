package wacc

import wacc.lexer.*
import wacc.Expr

import parsley.{Parsley, Result}
import parsley.expr.chain

import lexer.implicits.implicitSymbol
import lexer.{integer, fully}

object parser {
    def parse(input: String): Result[String, Expr] = parser.parse(input)
    private val parser = fully(expr)
    
    // private val add = (x: BigInt, y: BigInt) => x + y
    // private val sub = (x: BigInt, y: BigInt) => x - y
    // private val mul = (x: BigInt, y: BigInt) => x * y
    // private val div = (x: BigInt, y: BigInt) => x / y

    private lazy val intLiteral: Parsley[Expr] = integer.map(wacc.Int.apply)
    private lazy val boolLiteral: Parsley[Expr] =
        (trueLiteral.as(Bool(true)) <|> falseLiteral.as(Bool(false)))

    private lazy val primaryExpr: Parsley[Expr] =
        intLiteral | boolLiteral 

    private lazy val expr: Parsley[Expr] = primaryExpr
        // chain.left1(integer | "(" ~> expr <~ ")")(
        //     ("+" as add) | ("-" as sub) | ("*" as mul) | ("/" as div)
        // )
}
