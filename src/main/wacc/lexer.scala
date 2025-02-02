package wacc

import parsley.Parsley
import parsley.token.{Lexer, Basic, Unicode}
import parsley.token.descriptions.*

object lexer {
    private val desc = LexicalDesc.plain.copy(
        // your configuration goes here
        nameDesc = NameDesc.plain.copy(
            identifierStart = Basic( c => c.isLetter || c == '_'),
            identifierLetter = Basic(c => c.isLetterOrDigit || c == '_'),
            operatorStart = Basic(_ => false),
            operatorLetter = Basic(_ => false)
        ),
        symbolDesc = SymbolDesc.plain.copy(
            hardKeywords = Set(
                "len", "ord", "chr",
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
                "newpair",
                // pair keywords
                "fst", "snd"
                ),
            hardOperators = Set(
                // unary operators
                "!", "-",
                // binary operators
                "+", "-", "*", "/", "%",
                ">", ">=", "<", "<=", 
                "==", "!=", "&&", "||",
                // special symbols 
                "=", ";", "(", ")", "[", "]"
                )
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
            leadingZerosAllowed = true,         
            decimalExponentDesc = ExponentDesc.NoExponents,
            hexadecimalExponentDesc = ExponentDesc.NoExponents,
            octalExponentDesc = ExponentDesc.NoExponents,
            binaryExponentDesc = ExponentDesc.NoExponents,
            leadingDotAllowed = false, 
            trailingDotAllowed = false,
            positiveSign = PlusSignPresence.Optional,
            literalBreakChar = BreakCharDesc.NoBreakChar
        ),

        textDesc =  TextDesc.plain.copy(
        escapeSequences =EscapeDesc.plain.copy(
            escBegin = '\\', 
            literals = Set('"', '\'', '\\'), 
            mapping = Map(
                "0" -> 0x00, 
                "b" -> 0x08, 
                "t" -> 0x09, 
                "n" -> 0x0A, 
                "f" -> 0x0C, 
                "r" -> 0x0D),
            ),         
        characterLiteralEnd = '\'',              
        stringEnds = Set("\"" -> "\""),           
        graphicCharacter = Unicode( c =>
            c >= ' ' && c != '"' && c != '\'' && c != '\\'
        )
        ),

        spaceDesc = SpaceDesc.plain.copy(
            lineCommentStart = "#", 
            lineCommentAllowsEOF = true 
        )
    )
    private val lexer = Lexer(desc)

    val implicits = lexer.lexeme.symbol.implicits

     // Numbers
    val integer = lexer.lexeme.integer.decimal32[BigInt]

    // Keywords
    val begin = lexer.lexeme.symbol("begin")
    val end = lexer.lexeme.symbol("end")
    val isKW = lexer.lexeme.symbol("is")
    val skip = lexer.lexeme.symbol("skip")
    val read = lexer.lexeme.symbol("read")
    val free = lexer.lexeme.symbol("free")
    val returnKW = lexer.lexeme.symbol("return")
    val exit = lexer.lexeme.symbol("exit")
    val print = lexer.lexeme.symbol("print")
    val println = lexer.lexeme.symbol("println")
    val ifKW = lexer.lexeme.symbol("if")
    val thenKW = lexer.lexeme.symbol("then")
    val elseKW = lexer.lexeme.symbol("else")
    val fi = lexer.lexeme.symbol("fi")
    val whileKW = lexer.lexeme.symbol("while")
    val doKW = lexer.lexeme.symbol("do")
    val done = lexer.lexeme.symbol("done")
    val call = lexer.lexeme.symbol("call")
    val newPairLiteral = lexer.lexeme.symbol("newpair")
    val nullLiteral = lexer.lexeme.symbol("null")

    // Operators
    val assign = lexer.lexeme.symbol("=")
    val plus = lexer.lexeme.symbol("+")
    val minus = lexer.lexeme.symbol("-")
    val multiply = lexer.lexeme.symbol("*")
    val divide = lexer.lexeme.symbol("/")
    val modulo = lexer.lexeme.symbol("%")
    val greaterThan = lexer.lexeme.symbol(">")
    val greaterThanOrEqual = lexer.lexeme.symbol(">=")
    val lessThan = lexer.lexeme.symbol("<")
    val lessThanOrEqual = lexer.lexeme.symbol("<=")
    val equalsOp = lexer.lexeme.symbol("==")
    val notEquals = lexer.lexeme.symbol("!=")
    val and = lexer.lexeme.symbol("&&")
    val or = lexer.lexeme.symbol("||")
    val not = lexer.lexeme.symbol("!")

    // Pair element accessors
    val fstKW = lexer.lexeme.symbol("fst")
    val sndKW = lexer.lexeme.symbol("snd")

    // Brackets and delimiters
    val leftParen = lexer.lexeme.symbol("(")
    val rightParen = lexer.lexeme.symbol(")")
    val leftSquareBracket = lexer.lexeme.symbol("[")
    val rightSquareBracket = lexer.lexeme.symbol("]")
    val comma = lexer.lexeme.symbol(",")
    val semicolon = lexer.lexeme.symbol(";")
    
    // Type keywords
    val intType = lexer.lexeme.symbol("int")
    val boolType = lexer.lexeme.symbol("bool")
    val charType = lexer.lexeme.symbol("char")
    val stringType = lexer.lexeme.symbol("string")
    val pairKW = lexer.lexeme.symbol("pair")
    
    // Unary operators
    val len = lexer.lexeme.symbol("len")
    val ord = lexer.lexeme.symbol("ord")
    val chr = lexer.lexeme.symbol("chr")
    
    // Identifiers
    val identifier = lexer.lexeme.names.identifier

    // Literals
    val trueLiteral = lexer.lexeme.symbol("true")
    val falseLiteral = lexer.lexeme.symbol("false")
    val characterLiteral = lexer.lexeme.character.ascii
    val stringLiteral = lexer.lexeme.string.ascii

    // Whitespace and Comments
    // val whitespace = lexer.space
    // val comment = lexer.space.comment.many.void

    def fully[A](p: Parsley[A]): Parsley[A] = lexer.fully(p)
}
