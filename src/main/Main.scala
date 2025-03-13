package wacc

import java.io.{File, PrintWriter}
import parsley.{Success, Failure}
import wacc.AsmGenerator._
import wacc.stringTable.generateDataSection
import scala.collection.mutable
import PeepholeOptOnAsm._
import PeepholeOptOnIR._
import AnalysisMode.*

val SYNTAX_ERROR_CODE: Int = 100
val SEMANTIC_ERROR_CODE: Int = 200
val WARNING_ERROR_CODE: Int = 201
val VALID_ERROR_CODE: Int = 0

def main(args: Array[String]): Unit = {
  // user should add the flag "--optimise-controlFlow" or "--optimise-peephole" or "--optimise-all"
  // after the filePath to turn on these optimisation
  var optimiseAll = args.contains(ALL_FLAG) && !args.contains(OPTIMISE_NONE)
  val optimiseLoop =
    args.contains(LOOP_FLAG)
  val optimiseDeadCode =
    args.contains(DEAD_CODE_FLAG)
  val analysisMode =
    if (args.contains(ANALYSIS_FLAG)) then ANALYSIS_MODE_ON
    else ANALYSIS_MODE_OFF
  val printAssembly = args.contains(ASSEMBLY_FLAG)
  val optimisePeephole =
    args.contains(PEEPHOLE_FLAG)
  val warningsAsErrors =
    args.contains(WARN_TO_ERROR_SHORT) || args.contains(WARN_TO_ERROR_LONG)
  val disableWarnings =
    args.contains(NO_WARN_SHORT) || args.contains(NO_WARN_LONG)
  if (args.contains(OPTIMISE_NONE)) {
    optimiseAll = false
  }
  // Check if a file path is provided as an argument
  if (optimiseLoop || optimisePeephole || optimiseDeadCode) {
    optimiseAll = false
  }
  args.headOption match {
    case Some(filePath) =>
      // Read the content of the specified file
      val fileContent = scala.io.Source.fromFile(filePath).mkString

      println(s"Reading from: $filePath")
      println("File content:")
      println(fileContent)
      println()

      // Pass the file content to the parser
      parser.parse(fileContent) match {
        case Success(program) =>
          // Analyze the program semantically
          val checkedProgram = new SemanticAnalyser().analyseProgram(
            program,
            filePath,
            mutable.Set.empty
          )

          // Check the types in the analyzed program
          TypeChecker.checkTypeProgram(checkedProgram)

          // Check for errors in the analysis
          if (ErrorHandler.noErrors()) {
            if (!disableWarnings) {
              FactChecker.generateWarningsProgram(checkedProgram)
              ErrorHandler.printWarnings(warningsAsErrors)
            }

            // println(s"Parsing succeeded: $checkedProgram")
            // println(s"Symbol Table: vars: ${SymbolTable.printSymbols()}")
            var ir: List[IRInstr] = List()
            var tempTable: TempVarTable = TempVarTable()
            val (originalIR, originalTable) =
              ASTToIRGenerator.generateIRProgram(checkedProgram)

            analysisMode match {
              case ANALYSIS_MODE_OFF =>
              case ANALYSIS_MODE_ON =>
                println("Orignial IR: ")
                originalIR.foreach { instr => println(instr) }
                println("IRFuncMap:")
                FuncIRMap.printFuncIRMap()
            }

            ir = originalIR
            tempTable = originalTable

            if (optimiseDeadCode || optimiseAll) {
              println("Optimisation Applied: Dead Code Analysis.")
              val (newIR, newTable) =
                deadCodeAnalysis(ir, tempTable, analysisMode)
              ir = newIR
              tempTable = newTable
            }

            if (optimiseLoop || optimiseAll) {
              println("Optimisation Applied: Loop Analysis.")
              val (newIR, newTable) = loopAnalysis(ir, tempTable, analysisMode)
              ir = newIR
              tempTable = newTable
            }

            if (optimisePeephole || optimiseAll) {
              println("Optimisation Applied: Peephole Optimisation.")
              analysisMode match {
                case ANALYSIS_MODE_OFF =>
                case ANALYSIS_MODE_ON =>
                  println("TempVarTable Before Optimisation:")
                  tempTable.printTable()
                  println(
                    s"stack size of the old table: ${-tempTable.getStackSize()}"
                  )
              }
              val (newIR, newTable) = peepholeOptOnIR(ir, tempTable)
              analysisMode match {
                case ANALYSIS_MODE_OFF =>
                case ANALYSIS_MODE_ON =>
                  println("Optimised IR:")
                  newIR.foreach { instr => println(instr) }
                  println("TempVarTable After Optimisation:")
                  newTable.printTable()
                  println(
                    s"stack size of the new table: ${-newTable.getStackSize()}"
                  )
              }
              ir = newIR
              tempTable = newTable
            }

            // generate data section
            val data = generateDataSection()

            FuncIRMap.funcIRMap.foreach {
              case (
                    irNameLab @ IRLabel(funcName),
                    funcInfo @ FuncIRInfo(_, _, bodyTable, _)
                  ) =>
                val nameLab = Label(funcName)
                FunctionMap.addFunction(
                  nameLab,
                  generateFuncAssembly(irNameLab, funcInfo, bodyTable)
                )
            }

            // Generate assembly instructions and function map
            val instrs = generateMainProgramAssembly(ir, tempTable)

            val functions = FunctionMap.getAllFunctions()

            var finalAsm = instrs ++ functions

            if (optimisePeephole || optimiseAll) {
              finalAsm = peepholeOptOnAsm(finalAsm)
            }

            var asmCode = finalAsm
              .map(instr => asmInstrToString(instr))
              .mkString("\n")

            asmCode = data + prologueToFile + asmCode + NEW_LINE
            if (printAssembly) {
              println(s"\nAssembly:\n$asmCode")
            }

            // Determine output file path inside output_assembly
            val outputFilePath =
              s"${new File(filePath).getName.replace(".wacc", ".s")}"
            val outputFile = new File(outputFilePath)

            // Write to assembly file
            val writer = new PrintWriter(outputFile)
            writer.write(asmCode)
            writer.close()
          } else {
            // Print errors if any are found
            ErrorHandler.printErrors(filePath)
            println(s"Finished with exit code $SEMANTIC_ERROR_CODE")
            sys.exit(SEMANTIC_ERROR_CODE) // Exit with error code 200
          }

        case Failure(msg) =>
          // Report any syntactic errors found during parsing
          ErrorHandler.reportSyntactic(GenericSyntaxError(msg))
          ErrorHandler.printErrors(filePath)
          println(s"Finished with exit code $SYNTAX_ERROR_CODE")
          sys.exit(SYNTAX_ERROR_CODE) // Exit with error code 100
      }
      println(s"Finished with exit code $VALID_ERROR_CODE")

    case None =>
      // Handle the case where no file path is provided
      println(s"${args.toString()} is not a file path")
  }
}
