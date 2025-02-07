package wacc

import parsley.{Success, Failure}

def main(args: Array[String]): Unit = {
    println("Hello WACC!")

    args.headOption match {
        case Some(filePath) => 
            val fileContent = scala.io.Source.fromFile(filePath).mkString
            println(s"Reading from: $filePath")
            println("File content:")
            println(fileContent)

            // Pass the file content to the parser
            parser.parse(fileContent) match {
                case Success(program) => {
                    val checkedProgram = SemanticAnalyser.analyseProgram(program)
                    TypeChecker.checkTypeProgram(checkedProgram)
                    if (ErrorHandler.noErrors()) {
                        println(s"Parsing succeeded: $checkedProgram")
                        println(s"Symbol Table: vars: ${SymbolTable.printSymbols()}")
                    }
                    else {
                        ErrorHandler.printErrors()
                        sys.exit(200)
                    }
                }
                case Failure(msg) => 
                    ErrorHandler.reportSyntactic(GenericSyntaxError(msg))
                    ErrorHandler.printErrors()
                    sys.exit(100)
            }
            
        
        case None => 
            println(s"${args.toString()} is not a file path")
    }
}
