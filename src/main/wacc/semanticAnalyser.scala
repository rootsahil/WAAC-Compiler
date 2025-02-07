package wacc

import scala.collection.mutable

object SemanticAnalyser {
  
    // Analyzes the entire program for semantic correctness
    def analyseProgram(prog: Program): Program = {
        // Initialize top-level scope for variable and function declarations
        val topLevelTable = ScopeMap(mutable.Map.empty, parent = None, inFunc = false)

        // Iterate through each function in the program
        for (func <- prog.functions) {
            val Func(retType, i@Ident(StrName(funcName)), params, _) = func : @unchecked
            
            // Check for double declarations of functions
            if (topLevelTable.lookupFunc(funcName).isDefined) {
                ErrorHandler.reportSemantic(DoubleDeclarationError(funcName, IdentType.FUNC, i.pos))
            } else {
                // Add the function to the symbol table and scope map
                val qn = SymbolTable.addFunc(funcName, mapToSem(Some(retType)), params)
                topLevelTable.insertFunc(funcName, qn)
            }
        }
        
        // Process each function for semantic analysis
        val analysedFuncs = prog.functions.map { func =>
            val Func(retType, funcId@Ident(StrName(funcName)), params, funcBody) = func : @unchecked

            // Create a new scope for the function
            val funcParent = ScopeMap(mutable.Map.empty, Some(topLevelTable), inFunc = true)
        
            // Analyze function parameters
            val analysedParams = params.map { param =>
                param match {
                    case p@Param(paramType, pid@Ident(StrName(paramName))) =>
                        // Check for double declarations of parameters
                        if (funcParent.lookupVar(paramName).isDefined) {
                            val iqn = SymbolTable.addInvalidVar(paramName, mapToSem(Some(paramType)))
                            ErrorHandler.reportSemantic(DoubleDeclarationError(paramName, IdentType.PARAM, pid.pos))
                            Param(paramType, Ident(QualName(iqn))(pid.pos))(p.pos)
                        } else {
                            // Add parameter to the symbol table and current function's scope
                            val qn = SymbolTable.addVar(paramName, mapToSem(Some(paramType)))
                            funcParent.insertVar(paramName, qn)
                            Param(paramType, Ident(QualName(qn))(pid.pos))(p.pos)
                        }
                    
                    case Param(_, otherExpr) =>
                        println(s"Semantic Error: Invalid parameter identifier: $otherExpr")
                        sys.exit(200)    
                }          
            }

            // Prepare to analyze the function body
            val functionScope = ScopeMap(mutable.Map.empty, Some(funcParent), inFunc = true)
            val qn = topLevelTable.lookupFunc(funcName) match {
                case Some(n) => n
                case None =>
                    println(s"func $funcName not found")
                    sys.exit(200)
            }
            // Create a new function with analyzed parameters and body
            Func(retType, Ident(QualName(qn))(funcId.pos), analysedParams, analyseStmt(funcBody, functionScope))(func.pos)
        }

        // Return a new program with analyzed functions and statements
        Program(analysedFuncs, analyseStmt(prog.stmt, topLevelTable))(prog.pos)
    }

    // Analyzes a statement for semantic correctness
    def analyseStmt(stmt: Stmt, currScopeMap: ScopeMap): Stmt = stmt match {
        case s@Stmts(stmts) =>
            // Recursively analyze each statement in a block
            Stmts(stmts.map(s => analyseStmt(s, currScopeMap)))(s.pos)

        case v@VarDeclStmt(varType, vid@Ident(StrName(name)), value) =>
            // Check for variable declaration conflicts
            if (currScopeMap.lookupVarInCurrScope(name).isDefined) {
                val iqn = SymbolTable.addInvalidVar(name, mapToSem(Some(varType)))
                ErrorHandler.reportSemantic(DoubleDeclarationError(name, IdentType.VAR, vid.pos))
                VarDeclStmt(varType, Ident(QualName(iqn))(vid.pos), analyseRvalue(value, currScopeMap))(v.pos)
            } else {
                // Add variable to the symbol table and current scope
                val qn = SymbolTable.addVar(name, mapToSem(Some(varType)))
                currScopeMap.insertVar(name, qn)
                VarDeclStmt(varType, Ident(QualName(qn))(vid.pos), analyseRvalue(value, currScopeMap))(v.pos)
            }

        case a@AssignmentStmt(lhs, rhs) =>
            // Analyze left-hand side and right-hand side expressions for assignments
            AssignmentStmt(analyseLvalue(lhs, currScopeMap), analyseRvalue(rhs, currScopeMap))(a.pos)         
           
        case r@ReadStmt(lv) =>
            // Analyze read statement's left value
            ReadStmt(analyseLvalue(lv, currScopeMap))(r.pos)

        // Analyze print statements
        case p@PrintStmt(expr) => PrintStmt(analyseExpr(expr, currScopeMap))(p.pos)
        case p@PrintlnStmt(expr) => PrintlnStmt(analyseExpr(expr, currScopeMap))(p.pos)
        case f@FreeStmt(expr) => FreeStmt(analyseExpr(expr, currScopeMap))(f.pos)
        
        // Analyze return statements, ensuring they are within a function
        case r@ReturnStmt(expr) => 
            if (!currScopeMap.inFunc) {
                ErrorHandler.reportSemantic(ReturnPlacementError(r.pos))
            }
            ReturnStmt(analyseExpr(expr, currScopeMap))(r.pos)

        case e@ExitStmt(expr) =>
            // Analyze exit statements
            ExitStmt(analyseExpr(expr, currScopeMap))(e.pos)

        // Analyze if statements, including branches
        case i@IfStmt(cond, thenBranch, elseBranch) =>
            val condAnalyse = analyseExpr(cond, currScopeMap)
            val thenScope = ScopeMap(mutable.Map.empty, Some(currScopeMap), currScopeMap.inFunc)
            val thenBranchAnalyse = analyseStmt(thenBranch, thenScope)
            val elseScope = ScopeMap(mutable.Map.empty, Some(currScopeMap), currScopeMap.inFunc)
            val elseBranchAnalyse = analyseStmt(elseBranch, elseScope)
            IfStmt(condAnalyse, thenBranchAnalyse, elseBranchAnalyse)(i.pos)

        // Analyze while statements
        case w@WhileStmt(cond, body) =>
            val condAnalyse = analyseExpr(cond, currScopeMap)
            val loopScope = ScopeMap(mutable.Map.empty, Some(currScopeMap), currScopeMap.inFunc)
            val bodyAnalyse = analyseStmt(body, loopScope)
            WhileStmt(condAnalyse, bodyAnalyse)(w.pos)

        // Analyze block statements
        case b@BlockStmt(subStmt) =>
            val blockScope = ScopeMap(mutable.Map.empty, Some(currScopeMap), currScopeMap.inFunc)
            BlockStmt(analyseStmt(subStmt, blockScope))(b.pos)

        // Handle skip statements
        case SkipStmt =>
            // Do nothing
            SkipStmt
        
        case _ =>
            // Exit on unexpected cases
            sys.exit(200)
    }

    // Analyze expressions for semantic correctness
    def analyseExpr(expr: Expr, currScopeMap: ScopeMap): Expr = expr match {
        case i@Ident(StrName(name)) =>
            // Check for undeclared variables or functions
            if (currScopeMap.lookupVar(name).isEmpty && currScopeMap.lookupFunc(name).isEmpty) {
                SymbolTable.addInvalidVar(name, mapToSem(None))
                ErrorHandler.reportSemantic(UndeclaredError(name, IdentType.VAR, i.pos))   
                Ident(QualName(-1))(i.pos)
            } else {
                // Retrieve the qualified name of the variable or function
                val qn = currScopeMap.lookupVar(name) match {
                    case Some(n) => n
                    case None => currScopeMap.lookupFunc(name) match {
                        case Some(n) => n
                        case None => -1
                    }
                }
                Ident(QualName(qn))(i.pos)
            }
        
        // Handle literal values
        case literal@(IntExpr(_) | Bool(_) | Ch(_) | Str(_) | PairLiteral) =>
            // Literals don't need to be checked in the symbol table
            literal

        // Handle array element access
        case a@ArrayElem(base, indices) =>
            val analysedBase: Expr = analyseExpr(base, currScopeMap)
            val analysedIndices: List[Expr] = indices.map(ix => analyseExpr(ix, currScopeMap))
            ArrayElem(analysedBase, analysedIndices)(a.pos)
        
        // Handle negation expressions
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
        
        // Handle binary operations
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
            // Exit on unexpected cases
            sys.exit(200)
    }

    // Analyze pair elements for correctness
    def analysePairElem(pairElem: PairElem, currScopeMap: ScopeMap): PairElem = pairElem match {
        case f@Fst(lvalue) =>
            Fst(analyseLvalue(lvalue, currScopeMap))(f.pos)
        case s@Snd(lvalue) =>
            Snd(analyseLvalue(lvalue, currScopeMap))(s.pos)
    }

    // Analyze left-value expressions for correctness
    def analyseLvalue(lv: Lvalue, currScopeMap: ScopeMap): Lvalue = lv match {
        case l@LvalueIdent(i@Ident(StrName(name))) => 
            // Look up the variable in the current scope
            val qn = currScopeMap.lookupVar(name) match {
                case Some(n) => n
                case None => {
                    ErrorHandler.reportSemantic(UndeclaredError(name, IdentType.VAR, i.pos))
                    -1
                }
            }
            LvalueIdent(Ident(QualName(qn))(i.pos))(l.pos)

        case l@LvalueArrayElem(a@ArrayElem(base, indices)) =>
            // Analyze array base and indices
            val analysedBase = analyseExpr(base, currScopeMap)
            val analysedIndices = indices.map(ix => analyseExpr(ix, currScopeMap))
            LvalueArrayElem(ArrayElem(analysedBase, analysedIndices)(a.pos))(l.pos)

        case l@LvaluePairElem(pairElem) =>
            // Analyze pair elements
            LvaluePairElem(analysePairElem(pairElem, currScopeMap))(l.pos)
        
        case _ => throw new IllegalStateException("Unexpected case encountered")
    }
    
    // Analyze right-value expressions for correctness
    def analyseRvalue(rv: Rvalue, currScopeMap: ScopeMap): Rvalue = rv match {
        case r@RvalueExpr(expr) =>
            RvalueExpr(analyseExpr(expr, currScopeMap))(r.pos)

        case a@ArrayLiteral(elems) =>
            ArrayLiteral(elems.map(e => analyseExpr(e, currScopeMap)))(a.pos)

        case n@NewPair(fst, snd) =>
            NewPair(analyseExpr(fst, currScopeMap), analyseExpr(snd, currScopeMap))(n.pos)

        case p@PairElement(pairElem) =>
            PairElement(analysePairElem(pairElem, currScopeMap))(p.pos)

        // Handle function calls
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
