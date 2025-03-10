package wacc

import java.io.{File, PrintWriter}
import parsley.{Success, Failure}
import wacc.AsmGenerator._
import wacc.stringTable.generateDataSection

val SYNTAX_ERROR_CODE: Int = 100
val SEMANTIC_ERROR_CODE: Int = 200

def main(args: Array[String]): Unit = {
  if (args.isEmpty) {
    println("Usage: ./compile <file.wacc> [--opt]")
    sys.exit(1)
  }

  val filePath = args(0)
  val optimize = args.contains("--opt") // Detect optimization flag

  if (!new File(filePath).exists()) {
    println(s"File not found: $filePath")
    sys.exit(1)
  }

  val fileContent = scala.io.Source.fromFile(filePath).mkString
  println(s"Reading from: $filePath")
  println("File content:")
  println(fileContent)

  parser.parse(fileContent) match {
    case Success(program) =>
      val checkedProgram = SemanticAnalyser.analyseProgram(program)
      TypeChecker.checkTypeProgram(checkedProgram)

      if (ErrorHandler.noErrors()) {
        println(s"Parsing succeeded: $checkedProgram")
        println(s"Symbol Table: vars: ${SymbolTable.printSymbols()}")
        val (ir, tempTable) = ASTToIRGenerator.generateIRProgram(checkedProgram)
        
        println("\n==== Intermediate Representation (IR) ====")
        println(ir)
        
        FuncIRMap.funcIRMap.foreach { case (k, FuncIRInfo(_, fir, _, _)) =>
          println(s"$k: $fir")
        }

        val functionIR: List[IRInstr] = FuncIRMap.funcIRMap.values.toList.flatMap(_.bodyInstr)
        val fullIR: List[IRInstr] = ir ++ functionIR

        // Run control-flow optimizations if the flag is set
        if (optimize) {
          println("\n==== Running Control Flow Analysis (Optimizations ON) ====")
          controlFlowAnalysis(fullIR)
        } else {
          println("\n==== Skipping Control Flow Analysis (Optimizations OFF) ====")
        }

        // Continue with assembly generation
        val data = generateDataSection()
        FuncIRMap.funcIRMap.foreach {
          case (irNameLab @ IRLabel(funcName), funcInfo @ FuncIRInfo(_, _, bodyTable, _)) =>
            val nameLab = Label(funcName)
            FunctionMap.addFunction(nameLab, generateFuncAssembly(irNameLab, funcInfo, bodyTable))
        }

        val instrs = generateMainProgramAssembly(ir, tempTable)
        val functions = FunctionMap.getAllFunctions()
        var asmCode = (instrs ++ functions).map(instr => asmInstrToString(instr)).mkString("\n")
        asmCode = data + prologueToFile + asmCode + NEW_LINE

        println("\n==== Final Assembly Code ====")
        println(asmCode)

        // Write to output file
        val outputFilePath = filePath.replace(".wacc", ".s")
        val outputFile = new File(outputFilePath)
        val writer = new PrintWriter(outputFile)
        writer.write(asmCode)
        writer.close()
        println(s"\nGenerated Assembly File: $outputFilePath")

      } else {
        ErrorHandler.printErrors()
        sys.exit(SEMANTIC_ERROR_CODE)
      }

    case Failure(msg) =>
      ErrorHandler.reportSyntactic(GenericSyntaxError(msg))
      ErrorHandler.printErrors()
      sys.exit(SYNTAX_ERROR_CODE)
  }
}
