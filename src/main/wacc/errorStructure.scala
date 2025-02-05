package wacc

import scala.collection.mutable

sealed trait WaccError {
    lazy val message: String
    lazy val pos: (Int, Int)
}

sealed trait SyntaxError extends WaccError

sealed trait SemanticError extends WaccError

enum IdentType {
    case VAR, FUNC, PARAM
}

case class GenericSyntaxError(mes: String) extends SyntaxError {
    override lazy val message = s"Syntax Error at $mes"
    override lazy val pos: (Int, Int) = ???
}

case class UndeclaredError(ident: String, idt: IdentType, position: (Int, Int)) extends SemanticError {
    override lazy val message = s"Semantic Error at (${pos._1}, ${pos._2}):\n    ${{idTypeToString(idt)}} $ident is not declared in this scope."
    override lazy val pos = position
}

case class DoubleDeclarationError(ident: String, idt: IdentType, position: (Int, Int)) extends SemanticError {
    override lazy val message = s"Semantic Error at (${pos._1}, ${pos._2}):\n    ${idTypeToString(idt)} $ident has already been declared."
    override lazy val pos = position
}

case class TypeMismatch(expected: Type, unexpected: Type, expr: Expr) extends SemanticError {
    override lazy val message = ???
    override lazy val pos = ???
}

object ErrorHandler {
    private var syntaxError: Option[SyntaxError] = None

    private val semanticErrorList = mutable.ListBuffer.empty[SemanticError]

    def reportSyntactic (error: SyntaxError): Unit = {
        syntaxError = Some(error)
    }

    def reportSemantic (error: SemanticError): Unit = {
        semanticErrorList += error
    }
    
    def printErrors(): Unit = {
        if (syntaxError.isDefined) {
            println(syntaxError.get.message)
        }
        else if (semanticErrorList.nonEmpty) {
            println("\nSemantic Errors Found:")
            semanticErrorList.foreach(err => println(err.message))
        }

    }

    def noErrors(): Boolean = syntaxError.isEmpty && semanticErrorList.isEmpty
}

def idTypeToString(idt: IdentType): String = idt match {
    case IdentType.VAR => "Variable"
    case IdentType.FUNC => "Function"
    case IdentType.PARAM => "Parameter"
}