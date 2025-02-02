package wacc
import scala.collection.mutable

class SemanticAnalyser {
    val st = SymbolTable
  
    def analyseProgram(prog:Program): Unit = {

        val topLevelTable = ScopeMap(mutable.Map.empty, parent = None)


        for (func <- prog.functions) {
            val Func(retType, Ident(funcName), params, _) = func
            val paramTypes = params.map(_.paramType)
            if (!topLevelTable.insertFunc(funcName, paramTypes, retType)) {
                println(s"Semantic Error: FUnction '$funcName' already declared : (")
                sys.exit(200)
            }
            st.addFunc(funcName, retType, params)
        }

        for (func <- prog.functions) {
            val Func(retType, Ident(funcName), params, funcBody) = func

            val funcParent = ScopeMap(mutable.Map.empty, Some(topLevelTable))
        
            params.foreach { 
                case Param(paramType, Ident(paramName)) =>
                    if (!funcParent.insertVar(paramName, paramType)) {
                        print(s"semantic error: parameter '$paramName' is already defined")
                        sys.exit(200)

                    }
                
                case Param(_, otherExpr) =>
                    println(s"Semantic Error: Invalid parameter identifier: $otherExpr")
                    sys.exit(200)              
            }

            val functionScope = ScopeMap(mutable.Map.empty, Some(funcParent))

            analyseStmt(funcBody, functionScope)
        }
        analyseStmt(prog.stmt, topLevelTable)
    }


    def analyseStmt(stmt: Stmt, currScopeMap: ScopeMap): Unit = stmt match {
        case Stmts(stmts) =>
            stmts.foreach(s => analyseStmt(s, currScopeMap))

        case VarDeclStmt(varType, Ident(name), value) =>
        if (currScopeMap.lookupVarInCurrScope(name).isDefined) {
            println(s"Semantic Error: Variable '$name' already declared.")
            sys.exit(200)
        }
        else {
            currScopeMap.insertVar(name, varType)
            st.addVar(name, varType)
        }
        analyseRvalue(value, currScopeMap)

        case AssignmentStmt(lhs, rhs) =>
        analyseLvalue(lhs, currScopeMap)            
        analyseRvalue(rhs, currScopeMap)         

        case ReadStmt(lv) =>
        analyseLvalue(lv, currScopeMap)

        case PrintStmt(expr)      => analyseExpr(expr, currScopeMap)
        case PrintlnStmt(expr)    => analyseExpr(expr, currScopeMap)
        case FreeStmt(expr)       => analyseExpr(expr, currScopeMap)
        case ReturnStmt(expr)     => analyseExpr(expr, currScopeMap)
        case ExitStmt(expr)       => analyseExpr(expr, currScopeMap)

        case IfStmt(cond, thenBranch, elseBranch) =>
            analyseExpr(cond, currScopeMap)
            val thenScope = ScopeMap(mutable.Map.empty, Some(currScopeMap))
            analyseStmt(thenBranch, thenScope)
            val elseScope = ScopeMap(mutable.Map.empty, Some(currScopeMap))
            analyseStmt(elseBranch, elseScope)

         case WhileStmt(cond, body) =>
            analyseExpr(cond, currScopeMap)
            val loopScope = ScopeMap(mutable.Map.empty, Some(currScopeMap))
            analyseStmt(body, loopScope)

        case BlockStmt(subStmt) =>
            val blockScope = ScopeMap(mutable.Map.empty, Some(currScopeMap))
            analyseStmt(subStmt, blockScope)
        
        case SkipStmt =>
            // Do nothing

        
        case _ =>
            ()
    }

    def analyseExpr(expr: Expr, currScopeMap: ScopeMap): Unit = expr match {

        case Ident(name) =>
            if (currScopeMap.lookupVar(name).isEmpty && currScopeMap.lookupFunc(name).isEmpty) {
                println(s"Semantic Error: '$name' is not declared as variable or function")
                sys.exit(200)
                
            }
        
        
        case IntExpr(_) | Bool(_) | Ch(_) | Str(_) | PairLiteral =>
            // Literals dont need to be checked in the symbol table
            ()

        case ArrayElem(base, indices) =>
            analyseExpr(base, currScopeMap)
            indices.foreach(ix => analyseExpr(ix, currScopeMap))
        
        case Not(e) =>
            analyseExpr(e, currScopeMap)
        case Neg(e) =>
            analyseExpr(e, currScopeMap)
        case Len(e) =>
            analyseExpr(e, currScopeMap)
        case Ord(e) =>
            analyseExpr(e, currScopeMap)
        case Chr(e) =>
            analyseExpr(e, currScopeMap)
        
        case Add(l, r) =>
        analyseExpr(l, currScopeMap)
        analyseExpr(r, currScopeMap)
        case Sub(l, r) =>
            analyseExpr(l, currScopeMap)
            analyseExpr(r, currScopeMap)
        case Mul(l, r) =>
            analyseExpr(l, currScopeMap)
            analyseExpr(r, currScopeMap)
        case Div(l, r) =>
            analyseExpr(l, currScopeMap)
            analyseExpr(r, currScopeMap)
        case Mod(l, r) =>
            analyseExpr(l, currScopeMap)
            analyseExpr(r, currScopeMap)
        case Gt(l, r) =>
            analyseExpr(l, currScopeMap)
            analyseExpr(r, currScopeMap)
        case Gte(l, r) =>
            analyseExpr(l, currScopeMap)
            analyseExpr(r, currScopeMap)
        case Lt(l, r) =>
            analyseExpr(l, currScopeMap)
            analyseExpr(r, currScopeMap)
        case Lte(l, r) =>
            analyseExpr(l, currScopeMap)
            analyseExpr(r, currScopeMap)
        case Eq(l, r) =>
            analyseExpr(l, currScopeMap)
            analyseExpr(r, currScopeMap)
        case Neq(l, r) =>
            analyseExpr(l, currScopeMap)
            analyseExpr(r, currScopeMap)
        case And(l, r) =>
            analyseExpr(l, currScopeMap)
            analyseExpr(r, currScopeMap)
        case Or(l, r) =>
            analyseExpr(l, currScopeMap)
            analyseExpr(r, currScopeMap)
        
        // case FunctionCall(funcExpr, args) =>
        //     analyseExpr(funcExpr, currScopeMap)
        //     args.foreach(arg => analyseExpr(arg, currScopeMap))
        
        // case NewPair(fst, snd) =>
        //     analyseExpr(fst, currScopeMap)
        //     analyseExpr(snd, currScopeMap)    
        
        // case PairElement(pairElem) =>
        //     analysePairElem(pairElem, currScopeMap)
        
        // case _ =>
        //     println(s"Unhandled expression type: $expr")
    }

    def analysePairElem(pairElem: PairElem, currScopeMap: ScopeMap): Unit = pairElem match {
        case Fst(lvalue) =>
            analyseLvalue(lvalue, currScopeMap)
        case Snd(lvalue) =>
            analyseLvalue(lvalue, currScopeMap)
    }

    def analyseLvalue(lv: Lvalue, currScopeMap: ScopeMap): Unit = lv match {
        case LvalueIdent(Ident(name)) =>
            if (currScopeMap.lookupVar(name).isEmpty) {
            println(s"Semantic Error: variable '$name' not declared.")
            sys.exit(200)
            }

        case LvalueArrayElem(ArrayElem(base, indices)) =>
            analyseExpr(base, currScopeMap)
            indices.foreach(ix => analyseExpr(ix, currScopeMap))

        case LvaluePairElem(pairElem) =>
            analysePairElem(pairElem, currScopeMap)
        }
    
    def analyseRvalue(rv: Rvalue, currScopeMap: ScopeMap): Unit = rv match {
        case RvalueExpr(expr) =>
            analyseExpr(expr, currScopeMap)

        case ArrayLiteral(elems) =>
            elems.foreach(e => analyseExpr(e, currScopeMap))

        case NewPair(fst, snd) =>
            analyseExpr(fst, currScopeMap)
            analyseExpr(snd, currScopeMap)

        case PairElement(pairElem) =>
            analysePairElem(pairElem, currScopeMap)

        case FunctionCall(Ident(funcName), args) =>
            currScopeMap.lookupFunc(funcName) match {
                case Some((paramTypes, retType)) =>
                    args.foreach(arg => analyseExpr(arg, currScopeMap))
                case None =>
                    println(s"Semantic Error: function '$funcName' not declared.")
                    sys.exit(200)
                }

        case FunctionCall(otherExpr, args) =>
            analyseExpr(otherExpr, currScopeMap)
            args.foreach(arg => analyseExpr(arg, currScopeMap))
    }
}