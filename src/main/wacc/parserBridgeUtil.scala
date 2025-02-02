// package wacc

// object ParserBridgeUtil{
//   val symbolTable = new SymbolTable()
//   private var currentFunction: Option[String] = None // Track function scope
//   private var scopeDepth: Int = 0 // Track nested scope depth

//   def enterScope(): Unit = {
//     scopeDepth += 1
//     symbolTable.enterScope()
//   }

//   def exitScope(): Unit = {
//     scopeDepth -= 1
//     symbolTable.exitScope()
//   }

//   def startFunction(funcName: String, paramTypes: List[String]): Unit = {
//     val qualifiedFuncName = s"$funcName(${paramTypes.mkString(",")})"
//     currentFunction = Some(qualifiedFuncName)
//     scopeDepth = 0
//     symbolTable.enterScope() 
//   }

//   def endFunction(): Unit = {
//     currentFunction = None
//     scopeDepth = 0
//     symbolTable.exitScope() 
//   }

//   def getQualifiedName(name: String): String = {
//     currentFunction match {
//       case Some(funcName) if scopeDepth > 0 => s"$funcName.scope$scopeDepth.$name" 
//       case Some(funcName) => s"$funcName.$name" 
//       case None => s"global.$name"
//     }
//   }
// }
