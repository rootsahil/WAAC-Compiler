package wacc

import scala.collection.mutable

sealed trait WaccError {
    val message: String
    val pos: (Int, Int)
}

sealed trait SyntaxError extends WaccError

sealed trait SemanticError extends WaccError

case class TypeMismatch(expected: Type, unexpected: Type, expr: Expr) extends SemanticError {
    override val message = ???
    override val pos = ???
}


object ErrorHandler {
    private val syntaxErrorList = mutable.ListBuffer.empty[SyntaxError]

    private val semanticErrorList = mutable.ListBuffer.empty[SemanticError]

    def reportSyntactic (error: SyntaxError): Unit = {
        syntaxErrorList += error
    }

    def reportSemantic (error: SemanticError): Unit = {
        semanticErrorList += error
    }
    
    def printErrors(): Unit = {
        if (syntaxErrorList.nonEmpty) {
            println("\nSyntax Errors Found:")
            syntaxErrorList.foreach(err => println(err.message))
        }
        else if (semanticErrorList.nonEmpty) {
            println("\nSemantic Errors Found:")
            semanticErrorList.foreach(err => println(err.message))
        }

    }
}
