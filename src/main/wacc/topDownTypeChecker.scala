package wacc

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
    val Unconstrained = Is(?)
    val UnconstrainedReturn = Is(NoReturnValue)
    // val IsArray = Is(KnownType.Array(?))
}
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

extension (ty: SemType) def satisfies(c: Constraint): Option[SemType] = (ty, c) match {
    case (ty, Constraint.Is(expected)) => (ty ~ expected)
    case (ty, Constraint.Unconstrained) => Some(ty)
    case (NoReturnValue, Constraint.UnconstrainedReturn) => Some(NoReturnValue)
    case (_, Constraint.UnconstrainedReturn) => None
    // other contraints give no single specific type, so ? matches them with no additional info?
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

object TypeChecker {
    def checkTypeProgram(prog: Program): Unit = {
        val Program(funcs, mainStmt) = prog
        funcs.foreach{ func => checkTypeFunc(func) }
        val retType = checkTypeStmt(mainStmt, None)
        retType match {
        case Some(NoReturnValue) =>  
            ()
        case Some(actualType) =>  
            ErrorHandler.reportSemantic(StatementsMustNotReturnError(actualType))
        case None =>  
            // TODO
            // ErrorHandler.reportSemantic(TypeMismatchError(NoReturnValue, ?, mainStmt.pos))
        }
    }

    def checkTypeFunc(func: Func): Option[SemType] = {
        val Func(_, Ident(QualName(qn)), _, body) = func : @unchecked
        val (funcName, semRetType) = SymbolTable.lookUpFunc(qn) match {
            case Some((name, retType,_)) => (name, retType)
            // None should never be the case since it is a reported 
            // as a scope error, so we ignore it by returning None
            case None => return None
        }
        val bodyType = checkTypeStmt(body, Some(semRetType))
        // bodyType match {
        //     case Some(bt) => (bt ~ semRetType) match {
        //         case Some(t) => Some(t) 
        //         case None =>
        //             ErrorHandler.reportSemantic(ReturnTypeMismatchError(funcName, semRetType, bodyType.getOrElse(?), func.pos))
        //             None
        //     }
        //     case None =>
        //         ErrorHandler.reportSemantic(ReturnTypeMismatchError(funcName, semRetType, bodyType.getOrElse(?), func.pos))
        //         None
        // }
        bodyType
    }

    def checkTypeStmt(stmt: Stmt, retType: Option[SemType]): Option[SemType] =
        stmt match {
        case Stmts(stmts) => 
            val intermediateResults = stmts.map { s => checkTypeStmt(s, retType) }.filter {
                case Some(NoReturnValue) => false
                case None => false
                case _ => true
            }
            intermediateResults.headOption match {
                case Some(retT) => retT
                case None => None
            }

        

        // the actual return type can be None if the expr is not valid itself,
        // Some(wrong type) that doesnt verify to c,
        // or Some(right Type) that verify to c, this would be confirmed in checkTypeFunc    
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
                case None => None // Should not touch this case
        }
        
        // exit should alway be provided with an int but not sure if we should check it here
        case e@ExitStmt(expr) => checkTypeExpr(expr) match {
            case Some(KnownType.Int) => Some(NoReturnValue)
            case Some(t) =>
                ErrorHandler.reportSemantic(ExitTypeMismatchError(t, e.pos))
                None
            case None => None
        }

        case ifstmt@IfStmt(cond, thenStmt, elseStmt) =>
            val condType = checkTypeExpr(cond)
            condType match {
                case Some(KnownType.Bool) =>     
                case Some(t) => ErrorHandler.reportSemantic(IfConditionTypeMismatchError(t, ifstmt.pos)) 
                case None => 
                    // do nothing
            }
            val thenType = checkTypeStmt(thenStmt, retType)
            val elseType = checkTypeStmt(elseStmt, retType)
            (thenType, elseType) match {
                // wrong types are passed up 
                case (Some(NoReturnValue), Some(NoReturnValue)) =>
                    Some(NoReturnValue)
                case (res1@Some(t1), res2@Some(t2)) =>
                    Some(mostSpecific(res1, res2))  

                // case (Some(t1), Some(t2)) if t1.satisfies(c).isDefined =>
                //     Some(t2)  // one branch is right one branch is wrong, return wrong
                    
                // case (Some(t1), Some(t2)) if t2.satisfies(c).isDefined =>
                //     Some(t1)
                case _ =>
                    None 
            }
            
            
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

        case f@FreeStmt(expr) => checkTypeExpr(expr) match {
            case Some(actualType) if actualType.satisfies(Constraint.IsFreeable).isEmpty =>
                ErrorHandler.reportSemantic(FreeTypeMismatchError(actualType, f.pos))
                None
            case Some(_) => Some(NoReturnValue)
            case None => None
        }

        case BlockStmt(stmt) => checkTypeStmt(stmt, retType)

        case v@VarDeclStmt(varType, vid@Ident(QualName(qn)), value) =>
            val lhsTypeOpt = Some(mapToSem(Some(varType)))
            val rhsTypeOpt = checkTypeRvalue(value)
            (lhsTypeOpt, rhsTypeOpt) match {
            case (_, None) =>
                None

            case (Some(lhsType), Some(rhsType)) =>
            lhsType match {

            // -- A) Both sides are pairs
            case KnownType.Pair(a1, b1) =>
                rhsType match {
                case KnownType.Pair(a2, b2) =>
                    // unify sub-components explicitly
                    val leftUnif  = (a1 ~ a2)
                    val rightUnif = (b1 ~ b2)

                    (leftUnif, rightUnif) match {
                    case (Some(AnyPairType), Some(AnyPairType)) =>
                        ErrorHandler.reportSemantic(
                        PairSubComponentBothErasedError(a1, b1, a2, b2, v.pos)
                        )
                        None
                    case (Some(AnyPairType), Some(_)) =>
                        ErrorHandler.reportSemantic(
                        PairSubComponentSingleErasedError(a1, b1, v.pos)
                        )
                        None
                    case (Some(_), Some(AnyPairType)) => 
                        ErrorHandler.reportSemantic(
                        PairSubComponentSingleErasedError(a2, b2, v.pos)
                        )
                        None
                    case (Some(_), Some(_)) => 
                        // success => Some(NoReturnValue)
                        Some(NoReturnValue)
                    case _ =>
                        // sub-component mismatch => error
                        ErrorHandler.reportSemantic(
                        PairSubComponentMismatch(a1, b1, a2, b2, v.pos)
                        )
                        None
                    }

                case _ =>
                    // lhs is a pair, rhs is not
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
                        ErrorHandler.reportSemantic(
                        ErasedPairTypeError(v.pos))
                        None
                    case Some(_) => Some(NoReturnValue)
            }
            // -- B) The LHS is not a typed pair
            case _ =>
                // fallback to normal unification
                (lhsType ~ rhsType) match {
                case None =>
                    ErrorHandler.reportSemantic(VarDeclTypeMismatchError(lhsType, rhsType, v.pos))
                    None
                case Some(AnyPairType) => 
                    ErrorHandler.reportSemantic(
                    ErasedPairTypeError(v.pos))
                    None
                case Some(_) => Some(NoReturnValue)
                }
            }
        }
            // case Some(t) => (t ~ mapToSem(Some(varType))) match {
            //     case Some(_) => Some(NoReturnValue)
            //     case None =>
            //         ErrorHandler.reportSemantic(TypeMismatchError(mapToSem(Some(varType)), t, v.pos))
            //         None
            // }
            // case None => 
            //     ErrorHandler.reportSemantic(UnknownTypeError(SymbolTable.lookUpName(qn).get, vid.pos))
            //     None 
        // }

        case a@AssignmentStmt(lhs, rhs) =>
            val lhsTypeOpt = checkTypeLvalue(lhs)
            val rhsTypeOpt = checkTypeRvalue(rhs)
            (lhsTypeOpt, rhsTypeOpt) match {
            case (None, _) | (_, None) =>
            None

            case (Some(lhsType), Some(rhsType)) => lhsType match {

            // -- A) Both sides are pairs
                case KnownType.Pair(a1, b1) =>
                    rhsType match {
                    case KnownType.Pair(a2, b2) =>
                        // unify sub-components explicitly
                        val leftUnif  = (a1 ~ a2)
                        val rightUnif = (b1 ~ b2)

                        (leftUnif, rightUnif) match {
                        case (Some(AnyPairType), Some(AnyPairType)) =>
                            ErrorHandler.reportSemantic(
                            PairSubComponentBothErasedError(a1, b1, a2, b2, a.pos)
                            )
                            None
                        case (Some(AnyPairType), Some(_)) =>
                            ErrorHandler.reportSemantic(
                            PairSubComponentSingleErasedError(a1, b1, a.pos)
                            )
                            None
                        case (Some(_), Some(AnyPairType)) => 
                            ErrorHandler.reportSemantic(
                            PairSubComponentSingleErasedError(a2, b2, a.pos)
                            )
                            None
                        case (Some(_), Some(_)) => 
                            // success => Some(NoReturnValue)
                            Some(NoReturnValue)
                        case _ =>
                            // sub-component mismatch => error
                            ErrorHandler.reportSemantic(
                            PairSubComponentMismatch(a1, b1, a2, b2, a.pos)
                            )
                            None
                        }

                    case _ =>
                        // lhs is a pair, rhs is not
                        (lhsType ~ rhsType) match {
                        case None =>
                            ErrorHandler.reportSemantic(AssignmentTypeMismatchError(lhsType, rhsType, a.pos))
                            None
                        case Some(_) => Some(NoReturnValue)
                        }
                    }

                // -- B) The LHS is not a typed pair
                case _ =>
                    // fallback to normal unification
                    (lhsType ~ rhsType) match {
                    case None =>
                        ErrorHandler.reportSemantic(AssignmentTypeMismatchError(lhsType, rhsType, a.pos))
                        None
                    case Some(AnyPairType) => 
                        ErrorHandler.reportSemantic(
                        ErasedPairTypeError(a.pos))
                        None
                    case Some(_) => Some(NoReturnValue)
                    }
            }
        }
            // lhsTypeOpt match {
            //     // couldn't type-check LHS, the assignment is invalid
            //     case None => None

            //     case Some(lhsType) =>
            //     val rhsTypeOpt = checkTypeRvalue(rhs, Constraint.Unconstrained)
            //     rhsTypeOpt match {
            //         case None =>
            //         // RHS invalid => entire assignment invalid
            //         None

            //         case Some(rhsType) =>
            //         (lhsType ~ rhsType) match {
            //             case None =>
            //             ErrorHandler.reportSemantic(
            //                 AssignmentTypeMismatchError(lhsType, rhsType, a.pos)
            //             )
            //             None

            //             case Some(unifiedType) => unifiedType.satisfies(Constraint.IsAErasedPair) match {
            //                 case None => unifiedType.satisfies(Constraint.IsAnyPairType) match {
            //                     case None => Some(NoReturnValue)
            //                     case Some(_) =>  ErrorHandler.reportSemantic(
            //                                 ErasedPairTypeError(a.pos)
            //                                 )
            //                                 None
            //                 }
            //                 case Some(_) => ErrorHandler.reportSemantic(
            //                 ErasedTypeInPairError(a.pos)
            //                 )
            //                 None
            //             }
            //         }
            //     }
            // }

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
   
    def checkTypeLvalue(lvalue: Lvalue): Option[SemType] = lvalue match {
        case LvalueIdent(expr) => checkTypeExpr(expr)
        case LvalueArrayElem(expr) => checkTypeExpr(expr)
        case LvaluePairElem(expr) => checkTypePairElem(expr)
    }

    def checkTypeRvalue(rvalue: Rvalue): Option[SemType] = rvalue match {
        case RvalueExpr(expr) => checkTypeExpr(expr)

        case al@ArrayLiteral(elems) =>
            val elemTypes = elems.map(expr => checkTypeExpr(expr))
            if (elemTypes.contains(None)) then return None
            if (elemTypes.isEmpty) then return Some(KnownType.Array(?, 1)) // Handle empty arrays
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

        case fc@FunctionCall(Ident(QualName(qn)), args) => 
            SymbolTable.lookUpFunc(qn) match {
            case None => None
            // should not be the case

            case Some((funcName, retType, params)) =>
            if (args.length != params.length) {
                ErrorHandler.reportSemantic(
                ArgCountMismatchError(funcName, params.length, args.length, fc.pos)
                )
                None
            } else {
                val paramTypes = params.map{ case Param(t, _) => 
                    mapToSem(Some(t))}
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
                    Some(retType)
                }
          }
          
        }

        case _ => throw new IllegalStateException("Unexpected case encountered")
    }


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


    def checkTypeExpr(expr: Expr): Option[SemType] = expr match {
        // Atoms
        case IntExpr(_)     => Option(KnownType.Int)
        case Bool(_)        => Option(KnownType.Bool)
        case Ch(_)          => Option(KnownType.Char)
        case Str(_)         => Option(KnownType.String)
        case PairLiteral    => Option(KnownType.Pair(AnyPairType, AnyPairType))
        case Ident(QualName(name))    => (name >= 0) match {
            case true => SymbolTable.lookUpVar(name)
            case false => None 
        }   
        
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
                    // should have been reported
                    assert(false, s"Internal Error: Array '$name' should have been declared in `SemanticAnalyser`, but was not found.")
            }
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

        case add@Add(x, y) => checkBinaryInt(x, y,add.pos)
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

    def checkBinaryInt(x: Expr, y: Expr, pos: (Int, Int)): Option[SemType] = {
        val lhsOpt = checkTypeExpr(x)
        lhsOpt match {
            case None =>
            checkTypeExpr(y)
            None

            case Some(lhsTy) =>
            val rhsOpt = checkTypeExpr(y)
            rhsOpt match {
                case None =>
                None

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

    // def checkTypePairElem(elem: PairElem, constraint: Constraint): Option[SemType] = elem match {
    //     case f@Fst(lvalue) => 
    //         val pairTypeOpt = checkTypeLvalue(lvalue, Constraint.IsPair)
    //         pairTypeOpt match {
    //             case Some(KnownType.Pair(t1, _)) => 
    //                 t1.satisfies(constraint) 
    //             case _ => 
    //                 ErrorHandler.reportSemantic(ReadUnknownTypeError(f.pos))
    //                 None
    //         }
    //     case s@Snd(lvalue) => 
    //         val pairTypeOpt = checkTypeLvalue(lvalue, Constraint.IsPair)
    //         pairTypeOpt match {
    //             case Some(KnownType.Pair(_, t2)) => 
    //                 t2.satisfies(constraint) 
    //             case _ => 
    //                 ErrorHandler.reportSemantic(ReadUnknownTypeError(s.pos))
    //                 None
    //         }
    // } 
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

    def mostSpecific(ty1: Option[SemType], ty2: Option[SemType]): SemType = (ty1, ty2) match {
    case (Some(NoReturnValue), Some(t)) => t
    case (Some(t), Some(NoReturnValue)) => t
    case (Some(?), Some(t)) => t
    case (Some(t), _)       => t
    case (None, t)          => t.getOrElse(?)
    }

}