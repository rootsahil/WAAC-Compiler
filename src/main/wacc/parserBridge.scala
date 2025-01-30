package wacc

import parsley.Parsley
import parsley.combinator._

trait CustomParserBridge[Input, Output] {
  def apply(input: Parsley[Input]): Parsley[Output]
}

object CustomIdentBridge extends CustomParserBridge[String, Expr] {
  override def apply(input: Parsley[String]): Parsley[Expr] = ???
    // input.map(name => ParserBridgeUtil.getQualifiedName(name))
}


// case class CustomVarDecl(varType: Type, name: String, value: Rvalue) extends Stmt

// object VarDeclBridge extends ParserBridge[(Type, String, Rvalue), Stmt] {
//   override def apply(input: Parsley[(Type, String, Rvalue)]): Parsley[Stmt] =
//     input.map { case (varType, name, value) =>
//       val qualifiedName = ParserBridgeUtil.getQualifiedName(name)
//       ParserBridgeUtil.symbolTable.define(name, qualifiedName)
//       CustomVarDecl(varType, qualifiedName, value)
//     }
// }
