package wacc

import scala.collection.immutable.Stream.Cons
import wacc.Constraint.Unconstrained

enum Constraint {
    case Is(expectedType: SemType)       
    case IsArray                 
    case IsPair 
    case IsIntOrChar                
    case IsFreeable
}

object Constraint {
    val Unconstrained = Is(?)
    val UnconstrainedReturn = Is(NoReturnValue)
    // val IsArray = Is(KnownType.Array(?))
}
extension (ty: SemType) def ~(refTy: SemType): Option[SemType] = (ty, refTy) match
    case (?, refTy)                 => Some(refTy)
    case (ty, ?)                    => Some(ty)
    case (KnownType.Array(ty), KnownType.Array(refTy))  => (ty ~ refTy)
    case (ty, refTy) if ty == refTy => Some(ty)
    case _                          => None

extension (ty: SemType) def satisfies(c: Constraint): Option[SemType] = (ty, c) match {
    case (ty, Constraint.Unconstrained) => Some(ty)
    case (NoReturnValue, Constraint.UnconstrainedReturn) => Some(NoReturnValue)
    case (_, Constraint.UnconstrainedReturn) => None
    case (ty, Constraint.Is(expected)) => (ty ~ expected)
    // other contraints give no single specific type, so ? matches them with no additional info?
    case (?, _) => Some(?)
    case (KnownType.Array(_), Constraint.IsArray) => Some(ty)
    case (_, Constraint.IsArray) => None
    case (kty@(KnownType.Pair(_, _)), Constraint.IsPair) => Some(kty)
    case (_, Constraint.IsPair) => None
    case (kty@(KnownType.Int | KnownType.Char), Constraint.IsIntOrChar) => Some(kty) 
    case (_, Constraint.IsIntOrChar) => None
    case (kty@(KnownType.Array(_) | KnownType.Pair(_,_)), Constraint.IsFreeable) => Some(kty)
    case (_, Constraint.IsFreeable) => None
    case _ => None 
}

object TypeChecker {
    def checkTypeProgram(prog: Program): Unit = {
        val Program(funcs, mainStmt) = prog
        funcs.foreach{ func => checkTypeFunc(func) }
        val retType = checkTypeStmt(mainStmt, Constraint.UnconstrainedReturn)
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

    // i think the param types are checked when the function is actually called 
    def checkTypeFunc(func: Func): Option[SemType] = {
        val Func(_, Ident(QualName(qn)), _, body) = func
        val (funcName, semRetType) = SymbolTable.lookUpFunc(qn) match {
            case Some((name, retType,_)) => (name, retType)
            // None should never be the case since it is a reported 
            // as a scope error, so we ignore it by returning None
            case None => return None
        }
        val bodyType = checkTypeStmt(body, Constraint.Is(semRetType))
        bodyType.flatMap(_.satisfies(Constraint.Is(semRetType))) match {
            case Some(_) => Some(semRetType) 
            case None =>
                ErrorHandler.reportSemantic(ReturnTypeMismatchError(funcName, semRetType, bodyType.getOrElse(?), func.pos))
                None
        }
    }

    def checkTypeStmt(stmt: Stmt, c: Constraint): Option[SemType] =
        stmt match {
        case Stmts(stmts) => 
            val intermediateResults = stmts.init.map { s =>
            checkTypeStmt(s, Constraint.UnconstrainedReturn).flatMap(_.satisfies(Constraint.UnconstrainedReturn))
            }
            val lastType = checkTypeStmt(stmts.last, c)
            lastType.flatMap(_.satisfies(c))
            if intermediateResults.contains(None) then return None
            else lastType

        

        // the actual return type can be None if the expr is not valid itself,
        // Some(wrong type) that doesnt verify to c,
        // or Some(right Type) that verify to c, this would be confirmed in checkTypeFunc    
        case ReturnStmt(expr) => checkTypeExpr(expr, c)
        
        // exit should alway be provided with an int but not sure if we should check it here
        case e@ExitStmt(expr) => checkTypeExpr(expr, Constraint.Unconstrained) match {
            case Some(KnownType.Int) => Some(NoReturnValue)
            case Some(t) =>
                ErrorHandler.reportSemantic(ExitTypeMismatchError(t, e.pos))
                None
            case None => None
        }

        case ifstmt@IfStmt(cond, thenStmt, elseStmt) =>
            val condType = checkTypeExpr(cond, Constraint.Unconstrained)
            condType match {
                case Some(KnownType.Bool) =>     
                case Some(t) => ErrorHandler.reportSemantic(IfConditionTypeMismatchError(t, ifstmt.pos)) 
                case None => 
                    // do nothing
            }
            val thenType = checkTypeStmt(thenStmt, c)
            val elseType = checkTypeStmt(elseStmt, c)
            (thenType, elseType) match {
                // wrong types are passed up 
                case (Some(NoReturnValue), Some(NoReturnValue)) =>
                    Some(NoReturnValue)

                case (res1@Some(t1), res2@Some(t2)) if t1.satisfies(c).isDefined && t2.satisfies(c).isDefined =>
                    Some(mostSpecific(res1, res2))  

                case (Some(t1), Some(t2)) if t1.satisfies(c).isDefined =>
                    Some(t2)  // one branch is right one branch is wrong, return wrong
                    
                case (Some(t1), Some(t2)) if t2.satisfies(c).isDefined =>
                    Some(t1)
                case _ =>
                    None 
            }
            
            
        case whilestmt@WhileStmt(cond, body) =>
            val condType = checkTypeExpr(cond, Constraint.Unconstrained)
            condType match {
                case Some(KnownType.Bool) =>
                case Some(t) => ErrorHandler.reportSemantic(WhileConditionTypeMismatchError(t, whilestmt.pos))
                case None =>
                    // do nothing   
            }  
            val bodyType = checkTypeStmt(body, c)  
            bodyType

        case SkipStmt => Some(NoReturnValue)

        case r@ReadStmt(value) => checkTypeLvalue(value, Constraint.Unconstrained) match {
            case Some(KnownType.Int) => Some(NoReturnValue)
            case Some(KnownType.Char) => Some(NoReturnValue)
            case Some(t) =>
                ErrorHandler.reportSemantic(ReadTypeMismatchError(t, r.pos))
                None
            case None => None
        }

        case f@FreeStmt(expr) => checkTypeExpr(expr, Constraint.IsFreeable) match {
            case Some(actualType) if actualType.satisfies(Constraint.IsFreeable).isEmpty =>
                ErrorHandler.reportSemantic(FreeTypeMismatchError(actualType, f.pos))
                None
            case Some(_) => Some(NoReturnValue)
            case None => None
        }

        case BlockStmt(stmt) => checkTypeStmt(stmt, c)

        case v@VarDeclStmt(varType, vid@Ident(QualName(qn)), value) => checkTypeRvalue(value, Unconstrained) match {
            case Some(t) => (mapToSem(Some(varType)) ~ t) match {
                case Some(_) => Some(NoReturnValue)
                case None =>
                    ErrorHandler.reportSemantic(TypeMismatchError(mapToSem(Some(varType)), t, v.pos))
                    None
            }
            case None => 
                ErrorHandler.reportSemantic(UnknownTypeError(SymbolTable.lookUpName(qn).get, vid.pos))
                None 

        }

        case a@AssignmentStmt(lhs, rhs) =>
            val lhsTypeOpt = checkTypeLvalue(lhs, Constraint.Unconstrained)
            lhsTypeOpt match {
                case Some(lhsType) => checkTypeRvalue(rhs, Constraint.Is(lhsType)) match {
                    case Some(_) => Some(NoReturnValue)
                    case None =>
                        ErrorHandler.reportSemantic(TypeMismatchError(lhsType, ?, a.pos))
                        None
                }
                case None => checkTypeRvalue(rhs, Constraint.Unconstrained) match {
                    case Some(t) =>
                        ErrorHandler.reportSemantic(TypeMismatchError(?, t, a.pos))
                        None
                    case None => sys.exit(200)
                }
            }

        case p@PrintStmt(expr) => checkTypeExpr(expr, Constraint.Unconstrained) match {
            case Some(t) => Some(NoReturnValue)
            case None => sys.exit(200)
        } 
        case PrintlnStmt(expr) => checkTypeExpr(expr, Constraint.Unconstrained) match {
            case Some(t) => Some(NoReturnValue)
            case None => sys.exit(200)
        }

        case _ => None
        
       

        
    }
   
    def checkTypeLvalue(lvalue: Lvalue, constraint: Constraint): Option[SemType] = lvalue match {
        case LvalueIdent(expr) => checkTypeExpr(expr, constraint)
        case LvalueArrayElem(expr) => checkTypeExpr(expr, constraint)
        case LvaluePairElem(expr) => checkTypePairElem(expr, constraint)
    }

    def checkTypeRvalue(rvalue: Rvalue, constraint: Constraint): Option[SemType] = rvalue match {
        case RvalueExpr(expr) => checkTypeExpr(expr, constraint)
        case ArrayLiteral(elems) =>
            val types = elems.map(checkTypeExpr(_, constraint)).collect { case Some(t) => t }

            if (types.isEmpty) Some(?) // Handle empty arrays
            else if (types.distinct.length == 1) Some(KnownType.Array(types.head)) // Uniform type
            else None // Mixed types, so invalid
        case NewPair(first, second) =>
            val firstTypeOpt = checkTypeExpr(first, constraint)
            firstTypeOpt match {
                case Some(ft) => checkTypeExpr(second, constraint) match {
                    case Some(rt) => Some(KnownType.Pair(ft, rt))
                    case None => None
                }
                case None => checkTypeExpr(second, constraint) match {
                    case Some(rt) => None
                    case None => None
                }
            }
        case PairElement(pairElem) => checkTypePairElem(pairElem, constraint)
        case FunctionCall(Ident(QualName(qn)), args) => SymbolTable.lookUpFuncRetType(qn)
    }

    // def checkTypePairElem(pe: PairElem, constraint: Constraint): Option[SemType] = pe match {
    //     case Fst(lv) => checkTypeLvalue(lv, constraint)
    //     case Snd(lv) => checkTypeLvalue(lv, constraint)
    // }

    def checkTypeExpr(expr: Expr, c: Constraint): Option[SemType] = expr match {
        // Atoms
        case IntExpr(_)     => KnownType.Int.satisfies(c)
        case Bool(_)        => KnownType.Bool.satisfies(c)
        case Ch(_)          => KnownType.Char.satisfies(c)
        case Str(_)         => KnownType.String.satisfies(c)
        // i think pair literal needs changing 
        case PairLiteral    => ?.satisfies(c)
        case Ident(QualName(name))    => 
            SymbolTable.lookUpVar(name).flatMap(_.satisfies(c))

        // this arrayelem is not correct because i copied it from my bottom up version without modificatioin
        
        case ArrayElem(i@Ident(QualName(name)), indices) =>
        SymbolTable.lookUpVar(name) match {
            case Some(KnownType.Array(elemType)) =>
                indices.foreach { index =>
                    val indexType = checkTypeExpr(index, Unconstrained)
                    indexType match {
                        case Some(KnownType.Int) => 
                        case Some(t) => ErrorHandler.reportSemantic(ArrayIndexTypeError(t, i.pos))
                        case None => ErrorHandler.reportSemantic(ArrayIndexTypeError(?, i.pos))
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
            checkTypeExpr(e, Constraint.Is(KnownType.Bool)).flatMap(_.satisfies(c))
        case Neg(e) =>
            checkTypeExpr(e, Constraint.Is(KnownType.Int)).flatMap(_.satisfies(c))
        case Len(e) =>
            checkTypeExpr(e, Constraint.IsArray).map(_ => KnownType.Int).flatMap(_.satisfies(c))
        case Ord(e) =>
            checkTypeExpr(e, Constraint.Is(KnownType.Char)).map(_ => KnownType.Int).flatMap(_.satisfies(c))
        case Chr(e) =>
            checkTypeExpr(e, Constraint.Is(KnownType.Int)).map(_ => KnownType.Char).flatMap(_.satisfies(c))

        case Add(x, y) => checkBinaryInt(x, y, c)
        case Sub(x, y) => checkBinaryInt(x, y, c)
        case Mul(x, y) => checkBinaryInt(x, y, c)
        case Div(x, y) => checkBinaryInt(x, y, c)
        case Mod(x, y) => checkBinaryInt(x, y, c)
        case Gt(x, y) => checkComparison(x, y, c)
        case Gte(x, y) => checkComparison(x, y, c)
        case Lt(x, y) => checkComparison(x, y, c)
        case Lte(x, y) => checkComparison(x, y, c)
        case Eq(x, y) => checkComparisonEq(x, y, c)
        case Neq(x, y) => checkComparisonEq(x, y, c)
        case And(x, y) => checkBinaryBool(x, y, c)
        case Or(x, y) => checkBinaryBool(x, y, c)
    }

    def checkBinaryInt(x: Expr, y: Expr, c: Constraint): Option[SemType] = {
        val lhsTyp = checkTypeExpr(x, Constraint.Is(KnownType.Int))
        val rhsTyp = checkTypeExpr(y, Constraint.Is(KnownType.Int))
        (lhsTyp, rhsTyp) match
            case (None, _) => None 
            case (_, None) => None  
            case (res1, res2) =>
                val ty = mostSpecific(res1, res2)
                ty.satisfies(c)
    }

    def checkBinaryBool(x: Expr, y: Expr, c: Constraint): Option[SemType] = {
        val lhsTyp = checkTypeExpr(x, Constraint.Is(KnownType.Bool))
        val rhsTyp = checkTypeExpr(y, Constraint.Is(KnownType.Bool))
        (lhsTyp, rhsTyp) match
            case (None, _) => None 
            case (_, None) => None  
            case (res1, res2) =>
                val ty = mostSpecific(res1, res2)
                ty.satisfies(c)
    }

    def checkTypePairElem(elem: PairElem, constraint: Constraint): Option[SemType] = elem match {
        case Fst(lvalue) => 
            val pairTypeOpt = checkTypeLvalue(lvalue, Constraint.IsPair)
            pairTypeOpt match {
                case Some(KnownType.Pair(t1, _)) => 
                    t1.satisfies(constraint) 
            }
        case Snd(lvalue) => 
            val pairTypeOpt = checkTypeLvalue(lvalue, Constraint.IsPair)
            pairTypeOpt match {
                case Some(KnownType.Pair(_, t2)) => 
                    t2.satisfies(constraint) 
            }
    }
    def checkComparison(x: Expr, y: Expr, c: Constraint) = {
        checkTypeExpr(x, Constraint.IsIntOrChar) match
        case None =>
            checkTypeExpr(y, Constraint.IsIntOrChar)
            None
        case res1@Some(lhsTy) => checkTypeExpr(y, Constraint.Is(lhsTy)) match
            case None => None
            case res2@Some(rhsT) => 
                val ty = mostSpecific(res1, res2)
                ty match
                    case (KnownType.Int) | (KnownType.Char) => 
                        (KnownType.Bool).satisfies(c)
                    case _ => None 
    }

    def checkComparisonEq(x: Expr, y: Expr, c: Constraint) = {
        checkTypeExpr(x, Unconstrained) match
        case None =>
            checkTypeExpr(y, Unconstrained)
            None
        case Some(lhsTy) => checkTypeExpr(y, Constraint.Is(lhsTy)) match
            case None => None
            case Some(rhsT) => (KnownType.Bool).satisfies(c)
    }

    def mostSpecific(ty1: Option[SemType], ty2: Option[SemType]): SemType = (ty1, ty2) match {
    case (Some(?), Some(t)) => t
    case (Some(t), _)       => t
    case (None, t)          => t.getOrElse(?)
    }

}