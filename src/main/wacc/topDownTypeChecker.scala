package wacc

// Define the types of constraints that can be applied to types
enum Constraint {
    case Is(expectedType: SemType)       
    case IsArray                         
    case IsPair                          
    case IsIntOrChar                    
    case IsFreeable                      
    case IsAErasedPair                  
    case IsAnyPairType                  
}

object Constraint {
    // Define unconstrained types for general usage
    val Unconstrained = Is(?)
    val UnconstrainedReturn = Is(NoReturnValue)
}

// Extension method for type unification
extension (ty: SemType) def ~(refTy: SemType): Option[SemType] = (ty, refTy) match
    case (?, refTy)                 => Some(refTy) 
    case (ty, ?)                    => Some(ty) 
    case (KnownType.Array(KnownType.Char, 1), KnownType.String) => Some(KnownType.String) 
    case (KnownType.Array(ty, dim), KnownType.Array(refTy, _))  => (ty ~ refTy).map(r => KnownType.Array(r, dim)) 
    case (KnownType.Pair(a1, b1), KnownType.Pair(a2, b2)) =>
      for {
        ua <- (a1 ~ a2) 
        ub <- (b1 ~ b2) 
      } yield KnownType.Pair(ua, ub) 
    case (AnyPairType, p) => Some(p) 
    case (p, AnyPairType) => Some(p) 
    case (NoReturnValue, p) => Some(p) 
    case (ty, refTy) if ty == refTy => Some(ty) 
    case _                          => None 

// Extension method to check if a type satisfies a given constraint
extension (ty: SemType) def satisfies(c: Constraint): Option[SemType] = (ty, c) match {
    case (ty, Constraint.Is(expected)) => (ty ~ expected) 
    case (ty, Constraint.Unconstrained) => Some(ty) 
    case (NoReturnValue, Constraint.UnconstrainedReturn) => Some(NoReturnValue) 
    case (_, Constraint.UnconstrainedReturn) => None 
    case (?, _) => Some(?) 
    case (kty@KnownType.Pair(AnyPairType, AnyPairType), Constraint.IsAErasedPair) => Some(kty) 
    case (kty@KnownType.Pair(_, AnyPairType), Constraint.IsAErasedPair) => Some(kty) 
    case (kty@KnownType.Pair(AnyPairType, _), Constraint.IsAErasedPair) => Some(kty) 
    case (_, Constraint.IsAErasedPair) => None 
    case (kty@AnyPairType, Constraint.IsAnyPairType) => Some(kty) 
    case (_, Constraint.IsAnyPairType) => None 
    case (KnownType.Array(_, _), Constraint.IsArray) => Some(ty) 
    case (_, Constraint.IsArray) => None 
    case (kty@(KnownType.Pair(_, _)), Constraint.IsPair) => Some(kty) 
    case (_, Constraint.IsPair) => None 
    case (kty@(KnownType.Int | KnownType.Char), Constraint.IsIntOrChar) => Some(kty) 
    case (_, Constraint.IsIntOrChar) => None 
    case (kty@(KnownType.Array(_, _) | KnownType.Pair(_,_)), Constraint.IsFreeable) => Some(kty) 
    case (_, Constraint.IsFreeable) => None 
    case _ => None 
}

// Type checker object for semantic analysis
object TypeChecker {
    // Checks the types in a given program
    def checkTypeProgram(prog: Program): Unit = {
        val Program(funcs, mainStmt) = prog 
        funcs.foreach{ func => checkTypeFunc(func) } 
        val retType = checkTypeStmt(mainStmt, None) 
        retType match {
            // Case for handling return type from the main statement
            case Some(NoReturnValue) =>  
                () 
            case Some(actualType) =>  
                ErrorHandler.reportSemantic(StatementsMustNotReturnError(actualType)) 
            case None =>  
        }
    }

    // Checks the types in a given function
    def checkTypeFunc(func: Func): Option[SemType] = {
        val Func(_, Ident(QualName(qn)), _, body) = func : @unchecked
        val (funcName, semRetType) = SymbolTable.lookUpFunc(qn) match {
            // Retrieve function name and return type
            case Some((name, retType,_)) => (name, retType) 
            case None => return None 
        }
        val bodyType = checkTypeStmt(body, Some(semRetType)) 
        bodyType 
    }

    // Checks the types in a given statement
    def checkTypeStmt(stmt: Stmt, retType: Option[SemType]): Option[SemType] =
        stmt match {
            case Stmts(stmts) => 
                val intermediateResults = stmts.map { s => checkTypeStmt(s, retType) }.filter {
                    case Some(NoReturnValue) => false 
                    case None => false
                    case _ => true
                }
                intermediateResults.headOption match {
                    // Return first valid return type from the list of statements
                    case Some(retT) => retT 
                    case None => None 
                }

            // Handle return statement
            case r@ReturnStmt(expr) => 
                retType match {
                    case Some(rt) => checkTypeExpr(expr) match {
                        case Some(t) => (t ~ rt) match {
                            case Some(finalType) => Some(finalType) 
                            case None => 
                                ErrorHandler.reportSemantic(ReturnTypeMismatchError("K", rt, t, r.pos)) 
                                None
                        }
                        case None => None 
                    }
                    case None => None 
                }

            // Handle exit statement
            case e@ExitStmt(expr) => checkTypeExpr(expr) match {
                case Some(KnownType.Int) => Some(NoReturnValue) 
                case Some(t) =>
                    ErrorHandler.reportSemantic(ExitTypeMismatchError(t, e.pos)) 
                    None
                case None => None 
            }

            // Handle if statement
            case ifstmt@IfStmt(cond, thenStmt, elseStmt) =>
                val condType = checkTypeExpr(cond) 
                condType match {
                    case Some(KnownType.Bool) =>     
                    case Some(t) => ErrorHandler.reportSemantic(IfConditionTypeMismatchError(t, ifstmt.pos)) 
                    case None => 
                }
                val thenType = checkTypeStmt(thenStmt, retType) 
                val elseType = checkTypeStmt(elseStmt, retType) 
                (thenType, elseType) match {
                    case (Some(NoReturnValue), Some(NoReturnValue)) => Some(NoReturnValue) 
                    case (res1@Some(t1), res2@Some(t2)) => Some(mostSpecific(res1, res2))  
                    case _ => None 
                }
            
            // Handle while statement
            case whilestmt@WhileStmt(cond, body) =>
                val condType = checkTypeExpr(cond) 
                condType match {
                    case Some(actualType) if actualType.satisfies(Constraint.Is(KnownType.Bool)).isEmpty =>
                        ErrorHandler.reportSemantic(WhileConditionTypeMismatchError(actualType, whilestmt.pos)) 
                        None
                    case Some(_) => Some(NoReturnValue) 
                    case None => None 
                }
                val bodyType = checkTypeStmt(body, retType)  
                bodyType 

            case SkipStmt => Some(NoReturnValue) 

            // Handle read statement
            case r@ReadStmt(value) => checkTypeLvalue(value) match {
                case Some(?) => 
                    ErrorHandler.reportSemantic(ReadUnknownTypeError(r.pos)) 
                    None
                case Some(AnyPairType) => 
                    ErrorHandler.reportSemantic(ReadUnknownTypeError(r.pos)) 
                    None
                case Some(actualType) if actualType.satisfies(Constraint.IsIntOrChar).isEmpty =>
                    ErrorHandler.reportSemantic(ReadTypeMismatchError(actualType, r.pos)) 
                    None
                case Some(_) => Some(NoReturnValue) 
                case None => None 
            } 

            // Handle free statement
            case f@FreeStmt(expr) => checkTypeExpr(expr) match {
                case Some(actualType) if actualType.satisfies(Constraint.IsFreeable).isEmpty =>
                    ErrorHandler.reportSemantic(FreeTypeMismatchError(actualType, f.pos)) 
                    None
                case Some(_) => Some(NoReturnValue) 
                case None => None 
            }

            case BlockStmt(stmt) => checkTypeStmt(stmt, retType) 

            // Handle variable declaration statement
            case v@VarDeclStmt(varType, vid@Ident(QualName(qn)), value) =>
                val lhsTypeOpt = Some(mapToSem(Some(varType))) 
                val rhsTypeOpt = checkTypeRvalue(value) 
                (lhsTypeOpt, rhsTypeOpt) match {
                    case (_, None) => None 

                    case (Some(lhsType), Some(rhsType)) =>
                        lhsType match {
                            case KnownType.Pair(a1, b1) => 
                                rhsType match {
                                    case KnownType.Pair(a2, b2) =>
                                        // Unify sub-components explicitly
                                        val leftUnif  = (a1 ~ a2) 
                                        val rightUnif = (b1 ~ b2) 

                                        (leftUnif, rightUnif) match {
                                            case (Some(AnyPairType), Some(AnyPairType)) =>
                                                ErrorHandler.reportSemantic(PairSubComponentBothErasedError(a1, b1, a2, b2, v.pos)) 
                                                None
                                            case (Some(AnyPairType), Some(_)) =>
                                                ErrorHandler.reportSemantic(PairSubComponentSingleErasedError(a1, b1, v.pos)) 
                                                None
                                            case (Some(_), Some(AnyPairType)) => 
                                                ErrorHandler.reportSemantic(PairSubComponentSingleErasedError(a2, b2, v.pos)) 
                                                None
                                            case (Some(_), Some(_)) => 
                                                Some(NoReturnValue) 
                                            case _ =>
                                                ErrorHandler.reportSemantic(PairSubComponentMismatch(a1, b1, a2, b2, v.pos)) 
                                                None
                                        }

                                    case _ =>
                                        // LHS is a pair, RHS is not
                                        (lhsType ~ rhsType) match {
                                            case None =>
                                                ErrorHandler.reportSemantic(VarDeclTypeMismatchError(lhsType, rhsType, v.pos)) 
                                                None
                                            case Some(_) => Some(NoReturnValue) 
                                        }
                                }
                            case KnownType.String =>
                                (rhsType ~ lhsType) match {
                                    case None =>
                                        ErrorHandler.reportSemantic(VarDeclTypeMismatchError(lhsType, rhsType, v.pos)) 
                                        None
                                    case Some(AnyPairType) => 
                                        ErrorHandler.reportSemantic(ErasedPairTypeError(v.pos)) 
                                        None
                                    case Some(_) => Some(NoReturnValue) 
                                }
                            case _ =>
                                // Fallback to normal unification
                                (lhsType ~ rhsType) match {
                                    case None =>
                                        ErrorHandler.reportSemantic(VarDeclTypeMismatchError(lhsType, rhsType, v.pos)) 
                                        None
                                    case Some(AnyPairType) => 
                                        ErrorHandler.reportSemantic(ErasedPairTypeError(v.pos)) 
                                        None
                                    case Some(_) => Some(NoReturnValue) 
                                }
                        }
                }

            // Handle assignment statement
            case a@AssignmentStmt(lhs, rhs) =>
                val lhsTypeOpt = checkTypeLvalue(lhs) 
                val rhsTypeOpt = checkTypeRvalue(rhs) 
                (lhsTypeOpt, rhsTypeOpt) match {
                    case (None, _) | (_, None) => None 

                    case (Some(lhsType), Some(rhsType)) => lhsType match {
                        case KnownType.Pair(a1, b1) => 
                            rhsType match {
                                case KnownType.Pair(a2, b2) =>
                                    // Unify sub-components explicitly
                                    val leftUnif  = (a1 ~ a2) 
                                    val rightUnif = (b1 ~ b2) 

                                    (leftUnif, rightUnif) match {
                                        case (Some(AnyPairType), Some(AnyPairType)) =>
                                            ErrorHandler.reportSemantic(PairSubComponentBothErasedError(a1, b1, a2, b2, a.pos)) 
                                            None
                                        case (Some(AnyPairType), Some(_)) =>
                                            ErrorHandler.reportSemantic(PairSubComponentSingleErasedError(a1, b1, a.pos)) 
                                            None
                                        case (Some(_), Some(AnyPairType)) => 
                                            ErrorHandler.reportSemantic(PairSubComponentSingleErasedError(a2, b2, a.pos)) 
                                            None
                                        case (Some(_), Some(_)) => 
                                            Some(NoReturnValue) 
                                        case _ =>
                                            ErrorHandler.reportSemantic(PairSubComponentMismatch(a1, b1, a2, b2, a.pos)) 
                                            None
                                    }

                                case _ =>
                                    // LHS is a pair, RHS is not
                                    (lhsType ~ rhsType) match {
                                        case None =>
                                            ErrorHandler.reportSemantic(AssignmentTypeMismatchError(lhsType, rhsType, a.pos)) 
                                            None
                                        case Some(_) => Some(NoReturnValue) 
                                    }
                            }

                        case _ => 
                            // Fallback to normal unification
                            (lhsType ~ rhsType) match {
                                case None =>
                                    ErrorHandler.reportSemantic(AssignmentTypeMismatchError(lhsType, rhsType, a.pos)) 
                                    None
                                case Some(AnyPairType) => 
                                    ErrorHandler.reportSemantic(ErasedPairTypeError(a.pos)) 
                                    None
                                case Some(_) => Some(NoReturnValue) 
                            }
                    }
                }

            // Handle print statements
            case p@PrintStmt(expr) => checkTypeExpr(expr) match {
                case Some(t) => Some(NoReturnValue) 
                case None => Some(NoReturnValue) 
            } 
            case PrintlnStmt(expr) => checkTypeExpr(expr) match {
                case Some(t) => Some(NoReturnValue) 
                case None => Some(NoReturnValue) 
            }

            case _ => None 
        }
   
    // Checks the type of a left-hand side value
    def checkTypeLvalue(lvalue: Lvalue): Option[SemType] = lvalue match {
        case LvalueIdent(expr) => checkTypeExpr(expr) 
        case LvalueArrayElem(expr) => checkTypeExpr(expr) 
        case LvaluePairElem(expr) => checkTypePairElem(expr) 
    }

    // Checks the type of a right-hand side value
    def checkTypeRvalue(rvalue: Rvalue): Option[SemType] = rvalue match {
        case RvalueExpr(expr) => checkTypeExpr(expr) 

        case al@ArrayLiteral(elems) =>
            val elemTypes = elems.map(expr => checkTypeExpr(expr)) 
            if (elemTypes.contains(None)) then return None 
            if (elemTypes.isEmpty) then return Some(KnownType.Array(?, 1)) 
            val actualTypes: List[SemType] = elemTypes.flatten 
            val firstType = actualTypes.head 
            val unifiedTypeOpt =
                actualTypes.tail.foldLeft[Option[SemType]](Some(firstType)) { (acc, t) =>
                acc match {
                    case Some(soFar) =>
                    (soFar ~ t) match {
                        case None =>
                        ErrorHandler.reportSemantic(ArrayElementTypeUnificationError(soFar, t, al.pos)) 
                        None
                        case s@Some(_) => s 
                    }
                    case None =>
                    None 
                }
                }
            unifiedTypeOpt match {
                case Some(elementType) => Some(KnownType.Array(elementType, 1)) 
                case None => None 
            }

        case NewPair(firstExpr, secondExpr) =>
            val firstTypeOpt  = checkTypeExpr(firstExpr) 
            val secondTypeOpt = checkTypeExpr(secondExpr) 
            val leftSlotType = firstTypeOpt match {
                case Some(KnownType.Pair(_, _)) => Some(AnyPairType) 
                case other => other 
            }
            val rightSlotType = secondTypeOpt match {
                case Some(KnownType.Pair(_, _)) => Some(AnyPairType) 
                case other => other 
            }

            (leftSlotType, rightSlotType) match {
                case (Some(ft), Some(st)) =>
                Some(KnownType.Pair(ft, st)) 
                case _ =>
                None 
            }
        case PairElement(pairElem) => checkTypePairElem(pairElem) 

        // Handle function calls
        case fc@FunctionCall(Ident(QualName(qn)), args) => 
            SymbolTable.lookUpFunc(qn) match {
                case None => None 

                case Some((funcName, retType, params)) =>
                    if (args.length != params.length) {
                        ErrorHandler.reportSemantic(
                            ArgCountMismatchError(funcName, params.length, args.length, fc.pos) 
                        )
                        None
                    } else {
                        val paramTypes = params.map{ case Param(t, _) => 
                            mapToSem(Some(t))
                        } 
                        val argChecks: List[Option[SemType]] =
                            args.zip(paramTypes).map { case (argExpr, expectedTy) =>
                                val argTyOpt = checkTypeExpr(argExpr) 
                                argTyOpt match {
                                    case None => None 
                                    case Some(actualTy) =>
                                        actualTy.satisfies(Constraint.Is(expectedTy)) match {
                                            case None =>
                                                ErrorHandler.reportSemantic(
                                                    ArgTypeMismatchError(funcName, expectedTy, actualTy, fc.pos) 
                                                )
                                                None
                                            case Some(_) =>
                                                Some(actualTy) 
                                        }
                                }
                            }

                        if (argChecks.contains(None)) then None 
                        else {
                            Some(retType) // Return function's return type
                        }
                    }
            }

        case _ => throw new IllegalStateException("Unexpected case encountered") 
    }

    // Checks the type of pair elements
    def checkTypePairElem(elem: PairElem): Option[SemType] = elem match {
        case fst@Fst(lv) =>
            val lvTypeOpt = checkTypeLvalue(lv) 
            lvTypeOpt.flatMap { lvType =>
                lvType.satisfies(Constraint.IsPair) match {
                    case Some(pairTy@KnownType.Pair(t1, _)) =>
                        Some(t1) 
                    case Some(?) => 
                        ErrorHandler.reportSemantic(FstOrSndUsedOnUnknownType(fst.pos)) 
                        None
                    case _ =>
                        ErrorHandler.reportSemantic(FstOrSndUsedOnNonPairType(lvType, fst.pos)) 
                        None
                }
            }

        case snd@Snd(lv) =>
            val lvTypeOpt = checkTypeLvalue(lv) 
            lvTypeOpt.flatMap { lvType =>
                lvType.satisfies(Constraint.IsPair) match {
                    case Some(pairTy@KnownType.Pair(_, t2)) =>
                        Some(t2) 
                    case Some(?) => 
                        ErrorHandler.reportSemantic(FstOrSndUsedOnUnknownType(snd.pos)) 
                        None
                    case _ =>
                        ErrorHandler.reportSemantic(FstOrSndUsedOnNonPairType(lvType, snd.pos)) 
                        None
                }
            }
    }

    // Checks the type of a given expression
    def checkTypeExpr(expr: Expr): Option[SemType] = expr match {
        // Handle atomic types
        case IntExpr(_)     => Option(KnownType.Int) 
        case Bool(_)        => Option(KnownType.Bool) 
        case Ch(_)          => Option(KnownType.Char) 
        case Str(_)         => Option(KnownType.String) 
        case PairLiteral    => Option(KnownType.Pair(AnyPairType, AnyPairType)) 
        case Ident(QualName(name)) => 
            (name >= 0) match {
                case true => SymbolTable.lookUpVar(name) 
                case false => None 
            }   
        
        // Handle array element access
        case ArrayElem(i@Ident(QualName(name)), indices) =>
            SymbolTable.lookUpVar(name) match {
                case Some(KnownType.Array(elemType, dim)) =>
                    indices.foreach { index =>
                        val indexType = checkTypeExpr(index) 
                        indexType match {
                            case Some(KnownType.Int) => 
                            case Some(?) => 
                            case Some(t) => ErrorHandler.reportSemantic(ArrayIndexTypeError(t, i.pos)) 
                            case _ => ErrorHandler.reportSemantic(UnknownTypeArrayElemError(i.pos)) 
                        } 
                    }
                    if (dim < indices.length)
                        ErrorHandler.reportSemantic(ArrayDimensionError(SymbolTable.lookUpName(name).get, dim, indices.length, i.pos)) 
                    Some(elemType) 
                case Some(?) => Some(?) 
                case Some(nonArrayType) =>
                    ErrorHandler.reportSemantic(NonArrayTypeError(name, nonArrayType, i.pos)) 
                    None

                case None =>
                    assert(false, s"Internal Error: Array '$name' should have been declared in `SemanticAnalyser`, but was not found.") 
            }
        
        // Handle negation
        case n@Not(e) => 
            val actualTy = checkTypeExpr(e) 
            actualTy.flatMap { subTy =>
                subTy.satisfies(Constraint.Is(KnownType.Bool)) match {
                    case None =>
                        ErrorHandler.reportSemantic(NotExprTypeMismatchError(subTy, n.pos)) 
                        None
                    case Some(_) =>
                        Some(KnownType.Bool) 
                }
            }

        // Handle negation for numeric types
        case neg@Neg(e) =>
            val actualTy = checkTypeExpr(e) 
            actualTy.flatMap { subTy =>
                subTy.satisfies(Constraint.Is(KnownType.Int)) match {
                    case None =>
                        ErrorHandler.reportSemantic(NegExprTypeMismatchError(subTy, neg.pos)) 
                        None
                    case Some(_) =>
                        Some(KnownType.Int) 
                }
            }

        // Handle length expression
        case len@Len(e) =>
            val actualTy = checkTypeExpr(e) 
            actualTy.flatMap { subTy =>
                subTy.satisfies(Constraint.IsArray) match {
                    case None =>
                        ErrorHandler.reportSemantic(LenExprTypeMismatchError(subTy, len.pos)) 
                        None
                    case Some(_) =>
                        Some(KnownType.Int) 
                }
            }

        // Handle ordinal expression
        case ord@Ord(e) =>
            val actualTy = checkTypeExpr(e) 
            actualTy.flatMap { subTy =>
                subTy.satisfies(Constraint.Is(KnownType.Char)) match {
                    case None =>
                        ErrorHandler.reportSemantic(OrdExprTypeMismatchError(subTy, ord.pos)) 
                        None
                    case Some(_) =>
                        Some(KnownType.Int) 
                }
            }

        // Handle character expression
        case chr@Chr(e) =>
            val actualTy = checkTypeExpr(e) 
            actualTy.flatMap { subTy =>
                subTy.satisfies(Constraint.Is(KnownType.Int)) match {
                    case None =>
                        ErrorHandler.reportSemantic(ChrExprTypeMismatchError(subTy, chr.pos)) 
                        None
                    case Some(_) =>
                        Some(KnownType.Char) 
                }
            }

        // Handle binary operations
        case add@Add(x, y) => checkBinaryInt(x, y, add.pos) 
        case sub@Sub(x, y) => checkBinaryInt(x, y, sub.pos) 
        case mul@Mul(x, y) => checkBinaryInt(x, y, mul.pos) 
        case div@Div(x, y) => checkBinaryInt(x, y, div.pos) 
        case mod@Mod(x, y) => checkBinaryInt(x, y, mod.pos) 
        case gt@Gt(x, y) => checkComparison(x, y, gt.pos) 
        case gte@Gte(x, y) => checkComparison(x, y, gte.pos) 
        case lt@Lt(x, y) => checkComparison(x, y, lt.pos) 
        case lte@Lte(x, y) => checkComparison(x, y, lte.pos) 
        case eq@Eq(x, y) => checkComparisonEq(x, y, eq.pos) 
        case neq@Neq(x, y) => checkComparisonEq(x, y, neq.pos) 
        case and@And(x, y) => checkBinaryBool(x, y, and.pos) 
        case or@Or(x, y) => checkBinaryBool(x, y, or.pos) 

        case _ => throw new IllegalStateException("Unexpected case encountered") 
    }

    // Checks the types of binary integer operations
    def checkBinaryInt(x: Expr, y: Expr, pos: (Int, Int)): Option[SemType] = {
        val lhsOpt = checkTypeExpr(x) 
        lhsOpt match {
            case None =>
                checkTypeExpr(y) 
                None

            case Some(lhsTy) =>
                val rhsOpt = checkTypeExpr(y) 
                rhsOpt match {
                    case None => None 
                    case Some(rhsTy) =>
                        val lhsIntOpt = lhsTy.satisfies(Constraint.Is(KnownType.Int)) 
                        if (lhsIntOpt.isEmpty) {
                            ErrorHandler.reportSemantic(
                                BinaryOperandTypeMismatchError(lhsTy, KnownType.Int, pos) 
                            )
                            None
                        } else {
                            val rhsIntOpt = rhsTy.satisfies(Constraint.Is(KnownType.Int)) 
                            if (rhsIntOpt.isEmpty) {
                                ErrorHandler.reportSemantic(
                                    BinaryOperandTypeMismatchError(rhsTy, KnownType.Int, pos) 
                                )
                                None
                            } else {
                                Some(KnownType.Int) 
                            }
                        }
                }
        }
    }

    // Checks the types of binary boolean operations
    def checkBinaryBool(x: Expr, y: Expr, pos: (Int, Int)): Option[SemType] = {
        val lhsOpt = checkTypeExpr(x) 
        lhsOpt match {
            case None =>
                checkTypeExpr(y) 
                None

            case Some(lhsTy) =>
                val rhsOpt = checkTypeExpr(y) 
                rhsOpt match {
                    case None => None 
                    case Some(rhsTy) =>
                        val lhsBoolOpt = lhsTy.satisfies(Constraint.Is(KnownType.Bool)) 
                        if (lhsBoolOpt.isEmpty) {
                            ErrorHandler.reportSemantic(
                                BinaryOperandTypeMismatchError(lhsTy, KnownType.Bool, pos) 
                            )
                            None
                        } else {
                            val rhsBoolOpt = rhsTy.satisfies(Constraint.Is(KnownType.Bool)) 
                            if (rhsBoolOpt.isEmpty) {
                                ErrorHandler.reportSemantic(
                                    BinaryOperandTypeMismatchError(rhsTy, KnownType.Bool, pos) 
                                )
                                None
                            } else {
                                Some(KnownType.Bool) 
                            }
                        }
                }
        }
    }

    // Checks the types of comparisons
    def checkComparison(x: Expr, y: Expr, pos: (Int, Int)) = {
        val lhsOpt = checkTypeExpr(x) 
        lhsOpt match {
            case None =>
                checkTypeExpr(y) 
                None

            case Some(lhsTy) =>
                val rhsOpt = checkTypeExpr(y) 
                rhsOpt match {
                    case None => None 
                    case Some(rhsTy) =>
                        val lhsBoolOpt = lhsTy.satisfies(Constraint.IsIntOrChar) 
                        if (lhsBoolOpt.isEmpty) {
                            ErrorHandler.reportSemantic(
                                BinaryOperandTypeMismatchError2(lhsTy, KnownType.Int, KnownType.Char, pos) 
                            )
                            None
                        } else {
                            val rhsBoolOpt = rhsTy.satisfies(Constraint.IsIntOrChar) 
                            if (rhsBoolOpt.isEmpty) {
                                ErrorHandler.reportSemantic(
                                    BinaryOperandTypeMismatchError2(rhsTy, KnownType.Int, KnownType.Char, pos) 
                                )
                                None
                            } else {
                                Some(KnownType.Bool) 
                            }
                        }
                }
        }
    }

    // Checks the types of equality comparisons
    def checkComparisonEq(x: Expr, y: Expr, pos: (Int, Int)): Option[SemType] = {
        val lhsOpt = checkTypeExpr(x) 
        lhsOpt match {
            case None =>
                checkTypeExpr(y) 
                None

            case Some(lhsTy) =>
                val rhsOpt = checkTypeExpr(y) 
                rhsOpt match {
                    case None => None 
                    case Some(rhsTy) =>
                        (lhsTy ~ rhsTy) match {
                            case None =>
                                ErrorHandler.reportSemantic(
                                    TypeMismatchError(lhsTy, rhsTy, pos) 
                                )
                                None

                            case Some(unifiedTy) =>
                                Some(KnownType.Bool) 
                        }
                }
        }
    }

    // Determines the most specific type between two types
    def mostSpecific(ty1: Option[SemType], ty2: Option[SemType]): SemType = (ty1, ty2) match {
        case (Some(NoReturnValue), Some(t)) => t 
        case (Some(t), Some(NoReturnValue)) => t 
        case (Some(?), Some(t)) => t 
        case (Some(t), _) => t 
        case (None, t) => t.getOrElse(?) 
    }
}