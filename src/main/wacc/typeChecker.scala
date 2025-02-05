// package wacc

// object TypeChecker {

//   def checkTypeProgram(prog: Program): Unit = {
//   }
//   def checkTypeExpr(expr: Expr): Type = expr match {
//     // Atoms
//     case IntExpr(_)     => IntType
//     case Bool(_)        => BoolType
//     case Ch(_)          => CharType
//     case Str(_)         => StringType
//     case PairLiteral    => PairType(AnyPair, AnyPair) 
//     case Ident(qualifiedName) => 
//       SymbolTable.lookUpVar(qualifiedName) match {
//         case Some(tpe) => tpe  
//         case None =>
//           assert(false, s"Internal Error: Variable '$qualifiedName' should have been declared in `SemanticAnalyser`, but was not found.")
//       }

//     case ArrayElem(Ident(name), indices) =>
//       SymbolTable.lookUpVar(name) match {
//           case Some(ArrayType(elemType)) =>
//               indices.foreach { index =>
//                   val indexType = checkTypeExpr(index)
//                   if (indexType != IntType) {
//                       println(s"Type Error: Array index $index must of type int, but found $indexType")
//                       sys.exit(200)
//                   }
//               }
//               elemType  

//           case Some(nonArrayType) =>
//               println(s"Type Error: Variable '$name' is not an array (found $nonArrayType).")
//               sys.exit(200)

//           case None =>
//               // should have been reported
//               assert(false, s"Internal Error: Array '$name' should have been declared in `SemanticAnalyser`, but was not found.")
//       }

//   // Unary Operators
//   case Not(e) => 
//     val exprType = typeCheckExpr(e)
//     if exprType == BoolType then BoolType
//     else {
//       println(s"Type Error: Unary operator '!' cannot be applied to type $exprType")
//       sys.exit(200)
//     }
//   case UnaryOp(op, e) =>
//       val exprType = typeCheckExpr(e, symbolTable)
//       op match {
//       case "-" if exprType == IntType  => IntType
//       case "!" if exprType == BoolType => BoolType
//       case "len" if exprType.isInstanceOf[ArrayType] => IntType
//       case "ord" if exprType == CharType => IntType
//       case "chr" if exprType == IntType  => CharType
//       case _ =>
//           println(s"Type Error: Unary operator '$op' cannot be applied to type $exprType")
//           UnknownType
//       }
//     // // Binary Operators
//     // case BinaryOp(op, l, r) =>
//     //     val leftType = typeCheckExpr(l, symbolTable)
//     //     val rightType = typeCheckExpr(r, symbolTable)

//     //     op match {
//     //     case "+" | "-" | "*" | "/" | "%" if leftType == IntType && rightType == IntType => IntType
//     //     case "&&" | "||" if leftType == BoolType && rightType == BoolType => BoolType
//     //     case "==" | "!=" if leftType == rightType => BoolType
//     //     case ">" | "<" | ">=" | "<=" if leftType == IntType && rightType == IntType => BoolType
//     //     case _ =>
//     //         println(s"Type Error: Binary operator '$op' cannot be applied to types $leftType and $rightType")
//     //         UnknownType
//     //     }

//     // Default Case
//     // case _ => 
//     //     println(s"Type Error: Invalid expression: ${expr}") 
//     //     UnknownType

// }
//   private def isCompatible(t1: Type, t2: Type): Boolean = {
//     t1 == t2 || (t1 == ArrayType(CharType) && t2 == StringType)
//   }

//   private def lowestCommonAncestor(types: List[Type]): Option[Type] = {
//   if (types.distinct.size == 1) return Some(types.head)

//   if (types.contains(ArrayType(CharType)) && types.contains(StringType)) {
//     return Some(StringType)
//   }
//   None
// }
// }

// //rvalue
// // case ArrayLiteral(elements) =>
// //         if (elements.isEmpty) {
// //           println("Type Error: Empty arrays cannot infer their type.")
// //           sys.exit(200)
// //         }

// //         // Get type of first element
// //         val elemType = typeCheckExpr(elements.head, symbolTable)

// //         // Ensure all elements have the same type
// //         elements.foreach { elem =>
// //           if (typeCheckExpr(elem, symbolTable) != elemType) {
// //             println("Type Error: Array elements must have the same type.")
// //             sys.exit(200)
// //           }
// //         }

// //         // ❌ Reject erased pairs
// //         if (elemType == PairType(AnyPair, AnyPair)) {
// //           println("Type Error: Arrays cannot store erased pairs.")
// //           sys.exit(200)
// //         }

// //         ArrayType(elemType)  // ✅ Valid array type