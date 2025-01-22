package wacc

import parsley.Parsley
import parsley.token.{Lexer, Basic}
import parsley.token.descriptions.*

object lexer {
    private val desc = LexicalDesc.plain.copy(
        // your configuration goes here
        nameDesc = NameDesc.plain.copy(
            identifierStart = Basic(_.isLetter),
            identifierLetter = Basic(c => c.isLetterOrDigit || c == '_'),
            operatorStart = Basic(_ => false),
            operatorLetter = Basic(_ => false)
        ),
        symbolDesc = SymbolDesc.plain.copy(
            hardKeywords = Set(
                // bool-liter
                "true", "false",
                // pair liter
                "null",
                // Type keywords
                "int", "bool", "char", "string", "pair", 
                // Statement keywords
                "begin", "end",
                "is", "skip", "read", "free", "return", "exit",
                "print", "println", "if", "then", "else", "fi",
                "while", "do", "done", "call",
                "newpair"),
            hardOperators = Set(
                // unaryy operators
                "!", "-", "len", "ord", "chr",
                // binary operators
                "+", "-", "*", "/", "%",
                ">", ">=", "<", "<=", 
                "==", "!=", "&&", "||",
                // special symbols 
                "=", ";", "(", ")", "[", "]",
                // pair operators
                "fst", "snd")
        ),
        numericDesc = NumericDesc.plain.copy(
            integerNumbersCanBeBinary = false,
            integerNumbersCanBeHexadecimal = false, 
            integerNumbersCanBeOctal = false,
            realNumbersCanBeBinary = false,
            realNumbersCanBeHexadecimal = false,
            realNumbersCanBeOctal = false,
            binaryLeads = Set.empty, 
            hexadecimalLeads = Set.empty,
            octalLeads = Set.empty, 
            leadingZerosAllowed = false,         
            decimalExponentDesc = ExponentDesc.NoExponents,
            hexadecimalExponentDesc = ExponentDesc.NoExponents,
            octalExponentDesc = ExponentDesc.NoExponents,
            binaryExponentDesc = ExponentDesc.NoExponents,
            leadingDotAllowed = false, 
            trailingDotAllowed = false,
            positiveSign = PlusSignPresence.Optional,
            literalBreakChar = BreakCharDesc.NoBreakChar
        ),

        // textDesc = TextDesc.plain.copy(
        //     escapeSequences = EscapeDesc.plain
        // ),
        spaceDesc = SpaceDesc.plain.copy(
            lineCommentStart = "#", 
            lineCommentAllowsEOF = true 
        )
    )
    private val lexer = Lexer(desc)

    val integer = lexer.lexeme.integer.decimal
    val implicits = lexer.lexeme.symbol.implicits
    def fully[A](p: Parsley[A]): Parsley[A] = lexer.fully(p)
}
