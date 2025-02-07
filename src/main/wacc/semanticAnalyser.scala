package wacc
import scala.collection.mutable

object SemanticAnalyser {
  
    def analyseProgram(prog:Program): Program = {
        val topLevelTable = ScopeMap(mutable.Map.empty, parent = None, inFunc = false)


        for (func <- prog.functions) {
            val Func(retType, i@Ident(StrName(funcName)), params, _) = func
            val semParams = params.map(_.paramType)
            if (topLevelTable.lookupFunc(funcName).isDefined) {
                val iqn = SymbolTable.addInvalidFunc(funcName, mapToSem(Some(retType)), params)
                ErrorHandler.reportSemantic(DoubleDeclarationError(funcName, IdentType.FUNC, i.pos))
            }
            else {
                val qn = SymbolTable.addFunc(funcName, mapToSem(Some(retType)), params)
                topLevelTable.insertFunc(funcName, qn)
            }
        }
        
        val analysedFuncs = prog.functions.map { func =>
            val Func(retType, funcId@Ident(StrName(funcName)), params, funcBody) = func

            val funcParent = ScopeMap(mutable.Map.empty, Some(topLevelTable), inFunc = true)
        
            val analysedParams = params.map { param =>
                param match {
                    case p@Param(paramType, pid@Ident(StrName(paramName))) =>
                        if (funcParent.lookupVar(paramName).isDefined) {
                            val iqn = SymbolTable.addInvalidVar(paramName, mapToSem(Some(paramType)))
                            ErrorHandler.reportSemantic(DoubleDeclarationError(paramName, IdentType.PARAM, pid.pos))
                            Param(paramType, Ident(QualName(iqn))(pid.pos))(p.pos)
                        }
                        else {
                            val qn = SymbolTable.addVar(paramName, mapToSem(Some(paramType)))
                            funcParent.insertVar(paramName, qn)
                            Param(paramType, Ident(QualName(qn))(pid.pos))(p.pos)
                        }
                    
                    case Param(_, otherExpr) =>
                        println(s"Semantic Error: Invalid parameter identifier: $otherExpr")
                        sys.exit(200)    
                }          
            }

            val functionScope = ScopeMap(mutable.Map.empty, Some(funcParent), inFunc = true)
            val qn = topLevelTable.lookupFunc(funcName) match {
                case Some(n) => n
                case None =>
                println(s"func $funcName not found")
                sys.exit(200)
            }
            Func(retType, Ident(QualName(qn))(funcId.pos), analysedParams, analyseStmt(funcBody, functionScope))(func.pos)
        }
        Program(analysedFuncs, analyseStmt(prog.stmt, topLevelTable))(prog.pos)
    }


    def analyseStmt(stmt: Stmt, currScopeMap: ScopeMap): Stmt = stmt match {
        case s@Stmts(stmts) =>
            Stmts(stmts.map(s => analyseStmt(s, currScopeMap)))(s.pos)

        case v@VarDeclStmt(varType, vid@Ident(StrName(name)), value) =>
        if (currScopeMap.lookupVarInCurrScope(name).isDefined) {
            val iqn = SymbolTable.addInvalidVar(name, mapToSem(Some(varType)))
            ErrorHandler.reportSemantic(DoubleDeclarationError(name, IdentType.VAR, vid.pos))
            VarDeclStmt(varType, Ident(QualName(iqn))(vid.pos), analyseRvalue(value, currScopeMap))(v.pos)
        }
        else {
            val qn = SymbolTable.addVar(name, mapToSem(Some(varType)))
            currScopeMap.insertVar(name, qn)
            VarDeclStmt(varType, Ident(QualName(qn))(vid.pos), analyseRvalue(value, currScopeMap))(v.pos)
        }
        

        case a@AssignmentStmt(lhs, rhs) =>
        AssignmentStmt(analyseLvalue(lhs, currScopeMap), analyseRvalue(rhs, currScopeMap))(a.pos)         
           
        case r@ReadStmt(lv) =>
        ReadStmt(analyseLvalue(lv, currScopeMap))(r.pos)

        case p@PrintStmt(expr)      => PrintStmt(analyseExpr(expr, currScopeMap))(p.pos)
        case p@PrintlnStmt(expr)    => PrintlnStmt(analyseExpr(expr, currScopeMap))(p.pos)
        case f@FreeStmt(expr)       => FreeStmt(analyseExpr(expr, currScopeMap))(f.pos)
        case r@ReturnStmt(expr)     => 
            if(!currScopeMap.inFunc) { ErrorHandler.reportSemantic(ReturnPlacementError(r.pos)) }
            ReturnStmt(analyseExpr(expr, currScopeMap))(r.pos)
        case e@ExitStmt(expr)       => ExitStmt(analyseExpr(expr, currScopeMap))(e.pos)

        case i@IfStmt(cond, thenBranch, elseBranch) =>
            val condAnalyse = analyseExpr(cond, currScopeMap)
            val thenScope = ScopeMap(mutable.Map.empty, Some(currScopeMap), currScopeMap.inFunc)
            val thenBranchAnalyse = analyseStmt(thenBranch, thenScope)
            val elseScope = ScopeMap(mutable.Map.empty, Some(currScopeMap), currScopeMap.inFunc)
            val elseBranchAnalyse = analyseStmt(elseBranch, elseScope)
            IfStmt(condAnalyse, thenBranchAnalyse, elseBranchAnalyse)(i.pos)

         case w@WhileStmt(cond, body) =>
            val condAnalyse = analyseExpr(cond, currScopeMap)
            val loopScope = ScopeMap(mutable.Map.empty, Some(currScopeMap), currScopeMap.inFunc)
            val bodyAnalyse = analyseStmt(body, loopScope)
            WhileStmt(condAnalyse, bodyAnalyse)(w.pos)

        case b@BlockStmt(subStmt) =>
            val blockScope = ScopeMap(mutable.Map.empty, Some(currScopeMap), currScopeMap.inFunc)
            BlockStmt(analyseStmt(subStmt, blockScope))(b.pos)
        
        case SkipStmt =>
            // Do nothing
            SkipStmt
        
        case _ =>
            sys.exit(200)
    }

    def analyseExpr(expr: Expr, currScopeMap: ScopeMap): Expr = expr match {

        case i@Ident(StrName(name)) =>
            if (currScopeMap.lookupVar(name).isEmpty && currScopeMap.lookupFunc(name).isEmpty) {
                val iqn = SymbolTable.addInvalidVar(name, mapToSem(None))
                ErrorHandler.reportSemantic(UndeclaredError(name, IdentType.VAR, i.pos))   
                Ident(QualName(-1))(i.pos)
            }
            else {
                val qn = currScopeMap.lookupVar(name) match {
                        case Some(n) => n
                        case None => currScopeMap.lookupFunc(name) match {
                            case Some(n) => n
                            case None => -1
                        }
                    }
                Ident(QualName(qn))(i.pos)
            }
        
        
        case literal@(IntExpr(_) | Bool(_) | Ch(_) | Str(_) | PairLiteral) =>
            // Literals dont need to be checked in the symbol table
            literal

        case a@ArrayElem(base, indices) =>
            val analysedBase: Expr = analyseExpr(base, currScopeMap)
            val analysedIndices: List[Expr] = indices.map(ix => analyseExpr(ix, currScopeMap))
            ArrayElem(analysedBase, analysedIndices)(a.pos)
        
        case n@Not(e) =>
            Not(analyseExpr(e, currScopeMap))(n.pos)
        case n@Neg(e) =>
            Neg(analyseExpr(e, currScopeMap))(n.pos)
        case l@Len(e) =>
            Len(analyseExpr(e, currScopeMap))(l.pos)
        case o@Ord(e) =>
            Ord(analyseExpr(e, currScopeMap))(o.pos)
        case c@Chr(e) =>
            Chr(analyseExpr(e, currScopeMap))(c.pos)
        
        case a@Add(l, r) =>
            Add(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(a.pos)
        case s@Sub(l, r) =>
            Sub(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(s.pos)
        case m@Mul(l, r) =>
            Mul(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(m.pos)
        case d@Div(l, r) =>
            Div(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(d.pos)
        case m@Mod(l, r) =>
            Mod(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(m.pos)
        case g@Gt(l, r) =>
            Gt(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(g.pos)
        case g@Gte(l, r) =>
            Gte(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(g.pos)
        case lt@Lt(l, r) =>
            Lt(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(lt.pos)
        case lt@Lte(l, r) =>
            Lte(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(lt.pos)
        case e@Eq(l, r) =>
            Eq(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(e.pos)
        case n@Neq(l, r) =>
            Neq(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(n.pos)
        case a@And(l, r) =>
            And(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(a.pos)
        case o@Or(l, r) =>
            Or(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(o.pos)
        
        case _ =>
            sys.exit(200)
    }

    def analysePairElem(pairElem: PairElem, currScopeMap: ScopeMap): PairElem = pairElem match {
        case f@Fst(lvalue) =>
            Fst(analyseLvalue(lvalue, currScopeMap))(f.pos)
        case s@Snd(lvalue) =>
            Snd(analyseLvalue(lvalue, currScopeMap))(s.pos)
    }

    def analyseLvalue(lv: Lvalue, currScopeMap: ScopeMap): Lvalue = lv match {
        case l@LvalueIdent(i@Ident(StrName(name))) => 
        val qn = currScopeMap.lookupVar(name) match {
            case Some(n) => n
            case None => {
                ErrorHandler.reportSemantic(UndeclaredError(name, IdentType.VAR, i.pos))
                -1
            }
        }
            LvalueIdent(Ident(QualName(qn))(i.pos))(l.pos)

        case l@LvalueArrayElem(a@ArrayElem(base, indices)) =>
            val analysedBase = analyseExpr(base, currScopeMap)
            val analysedIndices = indices.map(ix => analyseExpr(ix, currScopeMap))
            LvalueArrayElem(ArrayElem(analysedBase, analysedIndices)(a.pos))(l.pos)

        case l@LvaluePairElem(pairElem) =>
            LvaluePairElem(analysePairElem(pairElem, currScopeMap))(l.pos)
        }
    
    def analyseRvalue(rv: Rvalue, currScopeMap: ScopeMap): Rvalue = rv match {
        case r@RvalueExpr(expr) =>
            RvalueExpr(analyseExpr(expr, currScopeMap))(r.pos)

        case a@ArrayLiteral(elems) =>
            ArrayLiteral(elems.map(e => analyseExpr(e, currScopeMap)))(a.pos)

        case n@NewPair(fst, snd) =>
            NewPair(analyseExpr(fst, currScopeMap), analyseExpr(snd, currScopeMap))(n.pos)

        case p@PairElement(pairElem) =>
            PairElement(analysePairElem(pairElem, currScopeMap))(p.pos)

        case f@FunctionCall(i@Ident(StrName(funcName)), args) =>
            currScopeMap.lookupFunc(funcName) match {
                case Some(qn) =>
                    FunctionCall(Ident(QualName(qn))(i.pos), args.map(arg => analyseExpr(arg, currScopeMap)))(f.pos)
                case None =>
                    ErrorHandler.reportSemantic(UndeclaredError(funcName, IdentType.FUNC, i.pos))
                    FunctionCall(Ident(QualName(-1))(i.pos), args.map(arg => analyseExpr(arg, currScopeMap)))(f.pos)
                }

        case f@FunctionCall(otherExpr, args) =>
            val otherExprAnalyse = analyseExpr(otherExpr, currScopeMap)
            val argsAnalyse = args.map(arg => analyseExpr(arg, currScopeMap))
            FunctionCall(otherExprAnalyse, argsAnalyse)(f.pos)
    }
}