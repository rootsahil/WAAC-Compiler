package wacc

import java.io.{File, PrintWriter}
import parsley.{Success, Failure}
import wacc.AsmGenerator._
import wacc.ASTToIRGenerator.generateIRProgram
import wacc.stringTable.generateDataSection

val SYNTAX_ERROR_CODE: Int = 100
val SEMANTIC_ERROR_CODE: Int = 200

def main(args: Array[String]): Unit = {

  println("Hello WACC!") // Greet the user

  // Check if a file path is provided as an argument
  args.headOption match {
    case Some(filePath) =>
      // Read the content of the specified file
      val fileContent = scala.io.Source.fromFile(filePath).mkString

      println(s"Reading from: $filePath")
      println("File content:")
      println(fileContent)

      // Pass the file content to the parser
      parser.parse(fileContent) match {
        case Success(program) =>
          // Analyze the program semantically
          val checkedProgram = SemanticAnalyser.analyseProgram(program)

          // Check the types in the analyzed program
          TypeChecker.checkTypeProgram(checkedProgram)

          // Check for errors in the analysis
          if (ErrorHandler.noErrors()) {
            println(s"Parsing succeeded: $checkedProgram")
            println(s"Symbol Table: vars: ${SymbolTable.printSymbols()}")
            val (ir, tempTable) = ASTToIRGenerator.generateIRProgram(checkedProgram)
            // IRPrettyPrinter.dumpIR(ir)
            println(s"\nIR:\n$ir")
            FuncIRMap.funcIRMap.foreach { case (k, FuncIRInfo(_, fir, _, _)) =>
              println(s"$k: $fir")
            }

            // generate data section
            val data = generateDataSection()

            FuncIRMap.funcIRMap.foreach { 
              case (irNameLab@IRLabel(funcName), funcInfo@FuncIRInfo(_, _, bodyTable, _)) =>
                val nameLab = Label(funcName)
                FunctionMap.addFunction(nameLab, generateFuncAssembly(irNameLab, funcInfo, bodyTable))
            }

            // Generate assembly instructions and function map 
            val instrs = generateMainProgramAssembly(ir, tempTable)
            
            val functions = FunctionMap.getAllFunctions()

            var asmCode = (instrs ++ functions)
              .map(instr => asmInstrToString(instr))
              .mkString("\n")

            asmCode = data + ".align 4\n.text\n.global main\nmain:\n" + asmCode + "\n"

            println(s"\nAssembly:\n$asmCode")

            // Ensure output directory exists
            // val outputDir = "output_assembly"
            // new File(outputDir).mkdirs()

            // Determine output file path inside output_assembly
            val outputFilePath = s"${new File(filePath).getName.replace(".wacc", ".s")}"
            val outputFile = new File(outputFilePath)

            // Write to assembly file
            val writer = new PrintWriter(outputFile)
            writer.write(asmCode)
            writer.close()
          } else {
            // Print errors if any are found
            ErrorHandler.printErrors()
            sys.exit(SEMANTIC_ERROR_CODE) // Exit with error code 200
          }

        case Failure(msg) =>
          // Report any syntactic errors found during parsing
          ErrorHandler.reportSyntactic(GenericSyntaxError(msg))
          ErrorHandler.printErrors()
          sys.exit(SYNTAX_ERROR_CODE) // Exit with error code 100
      }

    case None =>
      // Handle the case where no file path is provided
      println(s"${args.toString()} is not a file path")
  }
}
