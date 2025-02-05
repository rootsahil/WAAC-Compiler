package wacc

// types used here needs to be changed to the semtypes 
enum Constraint {
    case Is(expectedType: Type)   
    case IsInt
    case IsBool
    case IsChar      
    case IsString       
    case IsArray                 
    case IsPair                 
    case IsReadable // Ensures `IntType` or `CharType` (for `read` statement)
}

extension (ty: Type) def satisfies(c: Constraint): Option[Type] = (ty, c) match {
    case (ty, Constraint.Is(expected)) => if (ty == expected) Some(ty) else None
    // i suspect some of the following constraints are not needed if they only compare to 1 specific known type which can be done using the one above
    case (IntType, Constraint.IsInt) => Some(IntType)
    case (BoolType, Constraint.IsBool) => Some(BoolType)
    case (CharType, Constraint.IsChar) => Some(CharType)
    case (StringType, Constraint.IsString) => Some(StringType)
    case (ArrayType(_), Constraint.IsArray) => Some(ty)
    case (PairType(_, _), Constraint.IsPair) => Some(ty)
    case (IntType | CharType, Constraint.IsReadable) => Some(ty)  // ✅ `read` allows `int` or `char`
    case _ => None 
}

object TypeChecker {
    def checkTypeProgram(prog: Program) = {}
    def checkTypeExpr(expr: Expr, c: Constraint): Option[Type] = expr match {
        // Atoms
        case IntExpr(_)     => IntType.satisfies(c)
        case Bool(_)        => BoolType.satisfies(c)
        case Ch(_)          => CharType.satisfies(c)
        case Str(_)         => StringType.satisfies(c)
        case PairLiteral    => PairType(AnyPair, AnyPair).satisfies(c)
        case Ident(QualName(name))    => 
            SymbolTable.lookUpVar(name).flatMap(_.satisfies(c))

        // this arrayelem is not correct because i copied it from my bottom up version without modificatioin
        case ArrayElem(Ident(QualName(name)), indices) =>
        SymbolTable.lookUpVar(name) match {
            case Some(ArrayType(elemType)) =>
                indices.foreach { index =>
                    val indexType = checkTypeExpr(index, c)
                    if (indexType != IntType) {
                        println(s"Type Error: Array index $index must of type int, but found $indexType")
                        sys.exit(200)
                    }
                }
                Some(elemType  )

            case Some(nonArrayType) =>
                println(s"Type Error: Variable '$name' is not an array (found $nonArrayType).")
                sys.exit(200)

            case None =>
                // should have been reported
                assert(false, s"Internal Error: Array '$name' should have been declared in `SemanticAnalyser`, but was not found.")
      }
    case Not(e) => 
        checkTypeExpr(e, Constraint.IsBool).flatMap(_.satisfies(c))
    case Neg(e) =>
        checkTypeExpr(e, Constraint.IsInt).flatMap(_.satisfies(c))
    case Len(e) =>
        checkTypeExpr(e, Constraint.IsArray).map(_ => IntType).flatMap(_.satisfies(c))
    case Ord(e) =>
        checkTypeExpr(e, Constraint.IsChar).map(_ => IntType).flatMap(_.satisfies(c))
    case Chr(e) =>
        checkTypeExpr(e, Constraint.IsInt).map(_ => CharType).flatMap(_.satisfies(c))
}
}