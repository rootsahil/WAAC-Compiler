package wacc
import scala.collection.mutable

class SemanticAnalyser {
    val st = SymbolTable
  
    def analyseProgram(prog:Program): Program = {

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
        
        val analysedFuncs = prog.functions.map { func =>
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

            Func(retType, Ident(funcName), params, analyseStmt(funcBody, functionScope))
        }
        Program(analysedFuncs, analyseStmt(prog.stmt, topLevelTable))
    }


    def analyseStmt(stmt: Stmt, currScopeMap: ScopeMap): Stmt = stmt match {
        case Stmts(stmts) =>
            Stmts(stmts.map(s => analyseStmt(s, currScopeMap)))

        case VarDeclStmt(varType, Ident(name), value) =>
        if (currScopeMap.lookupVarInCurrScope(name).isDefined) {
            println(s"Semantic Error: Variable '$name' already declared.")
            sys.exit(200)
        }
        else {
            currScopeMap.insertVar(name, varType)
            st.addVar(name, varType)
        }
        VarDeclStmt(varType, Ident(name), analyseRvalue(value, currScopeMap)) 

        case AssignmentStmt(lhs, rhs) =>
        AssignmentStmt(analyseLvalue(lhs, currScopeMap), analyseRvalue(rhs, currScopeMap))          
           
        case ReadStmt(lv) =>
        ReadStmt(analyseLvalue(lv, currScopeMap))

        case PrintStmt(expr)      => PrintStmt(analyseExpr(expr, currScopeMap))
        case PrintlnStmt(expr)    => PrintlnStmt(analyseExpr(expr, currScopeMap))
        case FreeStmt(expr)       => FreeStmt(analyseExpr(expr, currScopeMap))
        case ReturnStmt(expr)     => ReturnStmt(analyseExpr(expr, currScopeMap))
        case ExitStmt(expr)       => ExitStmt(analyseExpr(expr, currScopeMap))

        case IfStmt(cond, thenBranch, elseBranch) =>
            val condAnalyse = analyseExpr(cond, currScopeMap)
            val thenScope = ScopeMap(mutable.Map.empty, Some(currScopeMap))
            val thenBranchAnalyse = analyseStmt(thenBranch, thenScope)
            val elseScope = ScopeMap(mutable.Map.empty, Some(currScopeMap))
            val elseBranchAnalyse = analyseStmt(elseBranch, elseScope)
            IfStmt(condAnalyse, thenBranchAnalyse, elseBranchAnalyse)

         case WhileStmt(cond, body) =>
            val condAnalyse = analyseExpr(cond, currScopeMap)
            val loopScope = ScopeMap(mutable.Map.empty, Some(currScopeMap))
            val bodyAnalyse = analyseStmt(body, loopScope)
            WhileStmt(condAnalyse, bodyAnalyse)

        case BlockStmt(subStmt) =>
            val blockScope = ScopeMap(mutable.Map.empty, Some(currScopeMap))
            BlockStmt(analyseStmt(subStmt, blockScope))
        
        case SkipStmt =>
            // Do nothing
            SkipStmt
        
        case _ =>
            sys.exit(200)
    }

    def analyseExpr(expr: Expr, currScopeMap: ScopeMap): Expr = expr match {

        case Ident(name) =>
            if (currScopeMap.lookupVar(name).isEmpty && currScopeMap.lookupFunc(name).isEmpty) {
                println(s"Semantic Error: '$name' is not declared as variable or function")
                sys.exit(200)
                
            }
            Ident(name)
        
        
        case literal@(IntExpr(_) | Bool(_) | Ch(_) | Str(_) | PairLiteral) =>
            // Literals dont need to be checked in the symbol table
            literal

        case ArrayElem(base, indices) =>
            val analysedBase: Expr = analyseExpr(base, currScopeMap)
            val analysedIndices: List[Expr] = indices.map(ix => analyseExpr(ix, currScopeMap))
            ArrayElem(analysedBase, analysedIndices)
        
        case Not(e) =>
            Not(analyseExpr(e, currScopeMap))
        case Neg(e) =>
            Neg(analyseExpr(e, currScopeMap))
        case Len(e) =>
            Len(analyseExpr(e, currScopeMap))
        case Ord(e) =>
            Ord(analyseExpr(e, currScopeMap))
        case Chr(e) =>
            Chr(analyseExpr(e, currScopeMap))
        
        case Add(l, r) =>
            Add(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))
        case Sub(l, r) =>
            Sub(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))
        case Mul(l, r) =>
            Mul(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))
        case Div(l, r) =>
            Div(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))
        case Mod(l, r) =>
            Mod(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))
        case Gt(l, r) =>
            Gt(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))
        case Gte(l, r) =>
            Gte(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))
        case Lt(l, r) =>
            Lt(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))
        case Lte(l, r) =>
            Lte(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))
        case Eq(l, r) =>
            Eq(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))
        case Neq(l, r) =>
            Neq(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))
        case And(l, r) =>
            And(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))
        case Or(l, r) =>
            Or(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))
        
        case _ =>
            sys.exit(200)
    }

    def analysePairElem(pairElem: PairElem, currScopeMap: ScopeMap): PairElem = pairElem match {
        case Fst(lvalue) =>
            Fst(analyseLvalue(lvalue, currScopeMap))
        case Snd(lvalue) =>
            Snd(analyseLvalue(lvalue, currScopeMap))
    }

    def analyseLvalue(lv: Lvalue, currScopeMap: ScopeMap): Lvalue = lv match {
        case LvalueIdent(Ident(name)) =>
            if (currScopeMap.lookupVar(name).isEmpty) {
                println(s"Semantic Error: variable '$name' not declared.")
                sys.exit(200)
            }
            LvalueIdent(Ident(name))

        case LvalueArrayElem(ArrayElem(base, indices)) =>
            val analysedBase = analyseExpr(base, currScopeMap)
            val analysedIndices = indices.map(ix => analyseExpr(ix, currScopeMap))
            LvalueArrayElem(ArrayElem(analysedBase, analysedIndices))

        case LvaluePairElem(pairElem) =>
            LvaluePairElem(analysePairElem(pairElem, currScopeMap))
        }
    
    def analyseRvalue(rv: Rvalue, currScopeMap: ScopeMap): Rvalue = rv match {
        case RvalueExpr(expr) =>
            RvalueExpr(analyseExpr(expr, currScopeMap))

        case ArrayLiteral(elems) =>
            ArrayLiteral(elems.map(e => analyseExpr(e, currScopeMap)))

        case NewPair(fst, snd) =>
            NewPair(analyseExpr(fst, currScopeMap), analyseExpr(snd, currScopeMap))

        case PairElement(pairElem) =>
            PairElement(analysePairElem(pairElem, currScopeMap))

        case FunctionCall(Ident(funcName), args) =>
            currScopeMap.lookupFunc(funcName) match {
                case Some((paramTypes, retType)) =>
                    FunctionCall(Ident(funcName), args.map(arg => analyseExpr(arg, currScopeMap)))
                case None =>
                    println(s"Semantic Error: function '$funcName' not declared.")
                    sys.exit(200)
                }

        case FunctionCall(otherExpr, args) =>
            val otherExprAnalyse = analyseExpr(otherExpr, currScopeMap)
            val argsAnalyse = args.map(arg => analyseExpr(arg, currScopeMap))
            FunctionCall(otherExprAnalyse, argsAnalyse)
    }
}