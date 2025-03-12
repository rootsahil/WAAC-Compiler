// package wacc

// import org.scalatest.flatspec.AnyFlatSpec
// import org.scalatest.matchers.should.Matchers.*
// import parsley.{Success, Failure}
// import wacc.ASTToIRGenerator.*
// import wacc.AsmGenerator.*

// class IRSpec extends AnyFlatSpec {
//   "The IR" should "show converted expr" in {
//     println (generateIRStmt(
//       VarDeclStmt(
//         IntType,
//         Ident(QualName(1))(0,0),
//         RvalueExpr(Add(
//         IntExpr(1)(0,0),
//         Mul(
//           Ident(QualName(2))(0,0),
//           IntExpr(36)(0,0)
//           )(0,0))(0,0))(0,0))(0,0),
//           TempVarTable()))
//   }

//   it should "show converted" in {
//     val (irs, _) = generateIRStmt(
//       ExitStmt(IntExpr(5)(0,0))(0,0), TempVarTable()
//       )
//     val tempTable = new TempVarTable()
//     val res = asmInstrGenerator(irs, tempTable).map(asmInstrToString)
//     res.foreach { instr =>
//       println(instr)
//     }
//   }

// //   it should "parse boolean literals correctly" in {
// //     parser.parse("true") match {
// //       case Success(expr) => expr shouldBe Bool(true)
// //       case Failure(msg)  => fail(s"Expected Success, but got Failure: $msg")
// //     }
// //   }

// }
