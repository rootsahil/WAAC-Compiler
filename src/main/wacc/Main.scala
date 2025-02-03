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
                    val semAn = SemanticAnalyser()
                    semAn.analyseProgram(program)
                    TypeChecker.checkTypeProgram(program)
                    println(s"Parsing succeeded: $program")
                    println(s"Symbol Table: vars: ${semAn.st.printSymbols()}")
                }
                case Failure(msg) => 
                    println(s"Parsing failed: $msg")
                    sys.exit(100)
            }
            
        
        case None => 
            println(s"${args.toString()} is not a file path")
    }
}
