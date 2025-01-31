package wacc
import scala.collection.mutable

class SemanticAnalyser {
  
    def analyseProgram(prog:Program): Unit = {

        val topLevelTable = SymbolTable(mutable.Map.empty, parent = None)


        for (func <- prog.functions) {
            val Func(retType, Ident(funcName), params, _) = func
            val paramTypes = params.map(_.paramType)
            if (!topLevelTable.insertFunc(funcName, paramTypes, retType)) {
                println(s"Semantic Error: FUnction '$funcName' already declared : (")

            }
        }

        for (func <- prog.functions) {
            val Func(retType, Ident(funcName), params, funcBody) = func

            val functionScope = SymbolTable(mutable.Map.empty, Some(topLevelTable))

            params.foreach { 
                case Param(paramType, Ident(paramName)) =>
                    if (!functionScope.insertVar(paramName, paramType)) {
                        print(s"semantic error: parameter '$paramName' is already defined")

                    }
                
                case Param(_, otherExpr) =>
                    println(s"Semantic Error: Invalid parameter identifier: $otherExpr")              
            }
            analyseStmt(funcBody, functionScope)
        }
        analyseStmt(prog.stmt, topLevelTable)
    }


    def analyseStmt(stmt: Stmt, symTab: SymbolTable): Unit = stmt match {
        case Stmts(stmts) =>
            stmts.foreach(s => analyseStmt(s, symTab))

        case VarDeclStmt(varType, Ident(name), value) =>
        if (!symTab.insertVar(name, varType)) {
            println(s"Semantic Error: Variable '$name' already declared.")
        }
        analyseRvalue(value, symTab)

        case AssignmentStmt(lhs, rhs) =>
        analyseLvalue(lhs, symTab)            
        analyseRvalue(rhs, symTab)         

        case ReadStmt(lv) =>
        analyseLvalue(lv, symTab)

        case PrintStmt(expr)      => analyseExpr(expr, symTab)
        case PrintlnStmt(expr)    => analyseExpr(expr, symTab)
        case FreeStmt(expr)       => analyseExpr(expr, symTab)
        case ReturnStmt(expr)     => analyseExpr(expr, symTab)
        case ExitStmt(expr)       => analyseExpr(expr, symTab)

        case IfStmt(cond, thenBranch, elseBranch) =>
            analyseExpr(cond, symTab)
            val thenScope = SymbolTable(mutable.Map.empty, Some(symTab))
            analyseStmt(thenBranch, thenScope)
            val elseScope = SymbolTable(mutable.Map.empty, Some(symTab))
            analyseStmt(elseBranch, elseScope)

         case WhileStmt(cond, body) =>
            analyseExpr(cond, symTab)
            val loopScope = SymbolTable(mutable.Map.empty, Some(symTab))
            analyseStmt(body, loopScope)

        case BlockStmt(subStmt) =>
            val blockScope = SymbolTable(mutable.Map.empty, Some(symTab))
            analyseStmt(subStmt, blockScope)
        
        case SkipStmt =>
            // Do nothing

        
        case _ =>
            ()
    }

    def analyseExpr(expr: Expr, symTab: SymbolTable): Unit = expr match {

        case Ident(name) =>
            if (symTab.lookupVar(name).isEmpty && symTab.lookupFunc(name).isEmpty) {
                println(s"Semantic Error: '$name' is not declared as variable or function")
            }
        
        
        case Int(_) | Bool(_) | Ch(_) | Str(_) | PairLiteral =>
            // Literals dont need to be checked in the symbol table
            ()

        case ArrayElem(base, indices) =>
            analyseExpr(base, symTab)
            indices.foreach(ix => analyseExpr(ix, symTab))
        
        case Not(e) =>
            analyseExpr(e, symTab)
        case Neg(e) =>
            analyseExpr(e, symTab)
        case Len(e) =>
            analyseExpr(e, symTab)
        case Ord(e) =>
            analyseExpr(e, symTab)
        case Chr(e) =>
            analyseExpr(e, symTab)
        
        case Add(l, r) =>
        analyseExpr(l, symTab)
        analyseExpr(r, symTab)
        case Sub(l, r) =>
            analyseExpr(l, symTab)
            analyseExpr(r, symTab)
        case Mul(l, r) =>
            analyseExpr(l, symTab)
            analyseExpr(r, symTab)
        case Div(l, r) =>
            analyseExpr(l, symTab)
            analyseExpr(r, symTab)
        case Mod(l, r) =>
            analyseExpr(l, symTab)
            analyseExpr(r, symTab)
        case Gt(l, r) =>
            analyseExpr(l, symTab)
            analyseExpr(r, symTab)
        case Gte(l, r) =>
            analyseExpr(l, symTab)
            analyseExpr(r, symTab)
        case Lt(l, r) =>
            analyseExpr(l, symTab)
            analyseExpr(r, symTab)
        case Lte(l, r) =>
            analyseExpr(l, symTab)
            analyseExpr(r, symTab)
        case Eq(l, r) =>
            analyseExpr(l, symTab)
            analyseExpr(r, symTab)
        case Neq(l, r) =>
            analyseExpr(l, symTab)
            analyseExpr(r, symTab)
        case And(l, r) =>
            analyseExpr(l, symTab)
            analyseExpr(r, symTab)
        case Or(l, r) =>
            analyseExpr(l, symTab)
            analyseExpr(r, symTab)
        
        // case FunctionCall(funcExpr, args) =>
        //     analyseExpr(funcExpr, symTab)
        //     args.foreach(arg => analyseExpr(arg, symTab))
        
        // case NewPair(fst, snd) =>
        //     analyseExpr(fst, symTab)
        //     analyseExpr(snd, symTab)    
        
        // case PairElement(pairElem) =>
        //     analysePairElem(pairElem, symTab)
        
        // case _ =>
        //     println(s"Unhandled expression type: $expr")
    }

    def analysePairElem(pairElem: PairElem, symTab: SymbolTable): Unit = pairElem match {
        case Fst(lvalue) =>
            analyseLvalue(lvalue, symTab)
        case Snd(lvalue) =>
            analyseLvalue(lvalue, symTab)
    }

    def analyseLvalue(lv: Lvalue, symTab: SymbolTable): Unit = lv match {
        case LvalueIdent(Ident(name)) =>
            if (symTab.lookupVar(name).isEmpty) {
            println(s"Semantic Error: variable '$name' not declared.")
            }

        case LvalueArrayElem(ArrayElem(base, indices)) =>
            analyseExpr(base, symTab)
            indices.foreach(ix => analyseExpr(ix, symTab))

        case LvaluePairElem(pairElem) =>
            analysePairElem(pairElem, symTab)
        }
    
    def analyseRvalue(rv: Rvalue, symTab: SymbolTable): Unit = rv match {
        case RvalueExpr(expr) =>
            analyseExpr(expr, symTab)

        case ArrayLiteral(elems) =>
            elems.foreach(e => analyseExpr(e, symTab))

        case NewPair(fst, snd) =>
            analyseExpr(fst, symTab)
            analyseExpr(snd, symTab)

        case PairElement(pairElem) =>
            analysePairElem(pairElem, symTab)

        case FunctionCall(Ident(funcName), args) =>
            symTab.lookupFunc(funcName) match {
                case Some((paramTypes, retType)) =>
                    args.foreach(arg => analyseExpr(arg, symTab))
                case None =>
                    println(s"Semantic Error: function '$funcName' not declared.")
                }

        case FunctionCall(otherExpr, args) =>
            analyseExpr(otherExpr, symTab)
            args.foreach(arg => analyseExpr(arg, symTab))
    }
}