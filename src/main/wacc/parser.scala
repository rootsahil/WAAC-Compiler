package wacc

import wacc.lexer.*

import parsley.{Parsley, Result}
import parsley.expr.{chain, precedence}
import parsley.expr.Ops
import parsley.expr.{Prefix, InfixL, InfixN, InfixR}
import lexer.implicits.implicitSymbol
import lexer.{integer, fully}

object parser {
    def parse(input: String): Result[String, Expr] = parser.parse(input)
    private lazy val parser = fully(expr)

    private lazy val intLiteral: Parsley[Expr] = integer.map(wacc.Int.apply)
    private lazy val boolLiteral: Parsley[Expr] =
        (trueLiteral.as(Bool(true)) | falseLiteral.as(Bool(false)))
    private lazy val parenExpr: Parsley[Expr] = leftParen ~> expr <~ rightParen
    private val identifier: Parsley[Expr] = lexer.identifier.map(Ident)


    private lazy val atom: Parsley[Expr] =
        intLiteral | boolLiteral | parenExpr | identifier

    private lazy val expr: Parsley[Expr] = 
        precedence(atom)( 
            Ops(Prefix)(minus as Neg, not as Not, 
                len as Len, chr as Chr, ord as Ord),
            Ops(InfixL)(multiply as Mul, divide as Div, modulo as Mod), 
            Ops(InfixL)(plus as Add, minus as Sub),
            Ops(InfixN)(greaterThan as Gt, greaterThanOrEqual as Gte,
                lessThan as Lt, lessThanOrEqual as Lte),
            Ops(InfixN)(equalsOp as Eq, notEquals as Neq),
            Ops(InfixR)(and as And, or as Or)) 

}
