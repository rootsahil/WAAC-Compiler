package wacc

import wacc.lexer.*

import parsley.{Parsley, Result}
import parsley.expr.{chain, precedence}
import parsley.expr.Ops
import parsley.expr.{Prefix, InfixL}
import lexer.implicits.implicitSymbol
import lexer.{integer, fully}

object parser {
    def parse(input: String): Result[String, Expr] = parser.parse(input)
    private lazy val parser = fully(expr)
    
    // private val add = (x: BigInt, y: BigInt) => x + y
    // private val sub = (x: BigInt, y: BigInt) => x - y
    // private val mul = (x: BigInt, y: BigInt) => x * y
    // private val div = (x: BigInt, y: BigInt) => x / y

    private lazy val intLiteral: Parsley[Expr] = integer.map(wacc.Int.apply)
    private lazy val boolLiteral: Parsley[Expr] =
        (trueLiteral.as(Bool(true)) | falseLiteral.as(Bool(false)))
    private lazy val parenExpr: Parsley[Expr] = leftParen ~> expr <~ rightParen
    private val identifier: Parsley[Expr] = lexer.identifier.map(Ident)


    private lazy val atom: Parsley[Expr] =
        intLiteral | boolLiteral | parenExpr | identifier

    private lazy val expr: Parsley[Expr] = 
        precedence(atom)( 
            Ops(Prefix)(minus as Neg, not as Not),
            Ops(InfixL)(multiply as Mul, divide as Div), 
            Ops(InfixL)(plus as Add, minus as Sub)) 

    // private lazy val expr: Parsley[Expr] = primaryExpr
        // chain.left1(integer | "(" ~> expr <~ ")")(
        //     ("+" as add) | ("-" as sub) | ("*" as mul) | ("/" as div)
        // )
}
