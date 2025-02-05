package wacc

// types used here needs to be changed to the semtypes 
enum Constraint {
    case Is(expectedType: SemType)   
    case IsInt
    case IsBool
    case IsChar      
    case IsString       
    case IsArray                 
    case IsPair                 
    case IsReadable // Ensures `IntType` or `CharType` (for `read` statement)
    case IsUnknown
}

extension (ty: SemType) def satisfies(c: Constraint): Option[SemType] = (ty, c) match {
    case (ty, Constraint.Is(expected)) => if (ty == expected) Some(ty) else None
    case (KnownType.Int, Constraint.IsInt) => Some(KnownType.Int)
    case (KnownType.Bool, Constraint.IsBool) => Some(KnownType.Bool)
    case (KnownType.Char, Constraint.IsChar) => Some(KnownType.Char)
    case (KnownType.String, Constraint.IsString) => Some(KnownType.String)
    case (KnownType.Array(_), Constraint.IsArray) => Some(ty)
    case (KnownType.Pair(_, _), Constraint.IsPair) => Some(ty)
    case (KnownType.Int | KnownType.Char, Constraint.IsReadable) => Some(ty)  // ✅ `read` allows `int` or `char`
    case _ => None 
}

object TypeChecker {
    def checkTypeProgram(prog: Program) = {}

    def checkTypeExpr(expr: Expr, c: Constraint): Option[SemType] = expr match {
        // Atoms
        case IntExpr(_)     => KnownType.Int.satisfies(c)
        case Bool(_)        => KnownType.Bool.satisfies(c)
        case Ch(_)          => KnownType.Char.satisfies(c)
        case Str(_)         => KnownType.String.satisfies(c)
        case PairLiteral    => KnownType.Pair(?, ?).satisfies(c)
        case Ident(QualName(name))    => 
            SymbolTable.lookUpVar(name).flatMap(_.satisfies(c))

        // this arrayelem is not correct because i copied it from my bottom up version without modificatioin
        case ArrayElem(Ident(QualName(name)), indices) =>
        SymbolTable.lookUpVar(name) match {
            case Some(KnownType.Array(elemType)) =>
                indices.foreach { index =>
                    val indexType = checkTypeExpr(index, c)
                    if (indexType != KnownType.Int) {
                        println(s"Type Error: Array index $index must of type int, but found $indexType")
                        sys.exit(200)
                    }
                }
                Some(elemType)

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
        checkTypeExpr(e, Constraint.IsArray).map(_ => KnownType.Int).flatMap(_.satisfies(c))
    case Ord(e) =>
        checkTypeExpr(e, Constraint.IsChar).map(_ => KnownType.Int).flatMap(_.satisfies(c))
    case Chr(e) =>
        checkTypeExpr(e, Constraint.IsInt).map(_ => KnownType.Char).flatMap(_.satisfies(c))
}
}