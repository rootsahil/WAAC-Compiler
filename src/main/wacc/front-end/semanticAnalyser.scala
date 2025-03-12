package wacc

import scala.collection.mutable
import parsley.{Success, Failure}
import scala.collection.mutable.ListBuffer

class SemanticAnalyser {

  // Analyzes the entire program for semantic correctness
  def analyseProgram(
      prog: Program,
      file: String,
      visitedFiles: mutable.Set[String]
  ): Program = {
    // Initialize top-level scope for variable and function declarations
    val topLevelTable =
      ScopeMap(
        mutable.Map.empty,
        mutable.Map.empty,
        parent = None,
        inFunc = false
      )

    val importedFuncs: ListBuffer[Func] =
      computeImports(visitedFiles, prog.imports, file)

    val allFuncs = importedFuncs ++ prog.functions

    val analysedFuncs = analyseFuncs(allFuncs.toList, topLevelTable)

    // Return a new program with analyzed functions and statements
    Program(prog.imports, analysedFuncs, analyseStmt(prog.stmt, topLevelTable))(
      prog.pos
    )
  }

  // Analyzes a statement for semantic correctness
  def analyseStmt(stmt: Stmt, currScopeMap: ScopeMap): Stmt = stmt match {
    case s @ Stmts(stmts) =>
      // Recursively analyze each statement in a block
      Stmts(stmts.map(s => analyseStmt(s, currScopeMap)))(s.pos)

    case v @ VarDeclStmt(varType, vid @ Ident(StrName(name)), value) =>
      // Check for variable declaration conflicts
      if (currScopeMap.lookupVarInCurrScope(s"v$name").isDefined) {
        val iqn = SymbolTable.addInvalidVar(name, mapToSem(Some(varType)))
        ErrorHandler.reportSemantic(
          DoubleDeclarationError(name, IdentType.VAR, vid.pos)
        )
        VarDeclStmt(
          varType,
          Ident(QualName(iqn))(vid.pos),
          analyseRvalue(value, currScopeMap, Some(mapToSem(Some(varType))))
        )(v.pos)
      } else {
        // Add variable to the symbol table and current scope
        val qn = SymbolTable.addVar(name, mapToSem(Some(varType)))
        val analaysedRvalue =
          analyseRvalue(value, currScopeMap, Some(mapToSem(Some(varType))))
        currScopeMap.insertVar(s"v$name", qn)
        VarDeclStmt(
          varType,
          Ident(QualName(qn))(vid.pos),
          analaysedRvalue
        )(v.pos)
      }

    case a @ AssignmentStmt(lhs, rhs) =>
      // Analyze left-hand side and right-hand side expressions for assignments
      AssignmentStmt(
        analyseLvalue(lhs, currScopeMap),
        analyseRvalue(rhs, currScopeMap, getLvalueType(lhs, currScopeMap))
      )(a.pos)

    case r @ ReadStmt(lv) =>
      // Analyze read statement's left value
      ReadStmt(analyseLvalue(lv, currScopeMap))(r.pos)

    // Analyze print statements
    case p @ PrintStmt(expr) =>
      PrintStmt(analyseExpr(expr, currScopeMap))(p.pos)
    case p @ PrintlnStmt(expr) =>
      PrintlnStmt(analyseExpr(expr, currScopeMap))(p.pos)
    case f @ FreeStmt(expr) => FreeStmt(analyseExpr(expr, currScopeMap))(f.pos)

    // Analyze return statements, ensuring they are within a function
    case r @ ReturnStmt(expr) =>
      if (!currScopeMap.inFunc) {
        ErrorHandler.reportSemantic(ReturnPlacementError(r.pos))
      }
      ReturnStmt(analyseExpr(expr, currScopeMap))(r.pos)

    case e @ ExitStmt(expr) =>
      // Analyze exit statements
      ExitStmt(analyseExpr(expr, currScopeMap))(e.pos)

    // Analyze if statements, including branches
    case i @ IfStmt(cond, thenBranch, elseBranch) =>
      val condAnalyse = analyseExpr(cond, currScopeMap)
      val thenScope =
        ScopeMap(
          mutable.Map.empty,
          mutable.Map.empty,
          Some(currScopeMap),
          currScopeMap.inFunc
        )
      val thenBranchAnalyse = analyseStmt(thenBranch, thenScope)
      val elseScope =
        ScopeMap(
          mutable.Map.empty,
          mutable.Map.empty,
          Some(currScopeMap),
          currScopeMap.inFunc
        )
      val elseBranchAnalyse = analyseStmt(elseBranch, elseScope)
      IfStmt(condAnalyse, thenBranchAnalyse, elseBranchAnalyse)(i.pos)

    // Analyze while statements
    case w @ WhileStmt(cond, body) =>
      val condAnalyse = analyseExpr(cond, currScopeMap)
      val loopScope =
        ScopeMap(
          mutable.Map.empty,
          mutable.Map.empty,
          Some(currScopeMap),
          currScopeMap.inFunc
        )
      val bodyAnalyse = analyseStmt(body, loopScope)
      WhileStmt(condAnalyse, bodyAnalyse)(w.pos)

    // Analyze block statements
    case b @ BlockStmt(subStmt) =>
      val blockScope =
        ScopeMap(
          mutable.Map.empty,
          mutable.Map.empty,
          Some(currScopeMap),
          currScopeMap.inFunc
        )
      BlockStmt(analyseStmt(subStmt, blockScope))(b.pos)

    // Handle skip statements
    case SkipStmt =>
      // Do nothing
      SkipStmt

    case u @ UncheckedStmt(stmt) =>
      UncheckedStmt(analyseStmt(stmt, currScopeMap))(u.pos)

    case _ => throw new IllegalStateException("Should not hit this case")
  }

  // Analyze expressions for semantic correctness
  def analyseExpr(expr: Expr, currScopeMap: ScopeMap): Expr = expr match {
    case i @ Ident(StrName(name)) =>
      // Check for undeclared variables or functions
      if (currScopeMap.lookupVar(s"v$name").isEmpty) {
        val qn = SymbolTable.addInvalidVar(name, mapToSem(None))
        ErrorHandler.reportSemantic(UndeclaredError(name, IdentType.VAR, i.pos))
        Ident(QualName(qn))(i.pos)
      } else {
        // Retrieve the qualified name of the variable or function
        val qn = currScopeMap.lookupVar(s"v$name").get
        Ident(QualName(qn))(i.pos)
      }

    // Handle literal values
    case literal @ (IntExpr(_) | Bool(_) | Ch(_) | Str(_) | PairLiteral) =>
      // Literals don't need to be checked in the symbol table
      literal

    // Handle array element access
    case a @ ArrayElem(base, indices) =>
      val analysedBase: Expr = analyseExpr(base, currScopeMap)
      val analysedIndices: List[Expr] =
        indices.map(ix => analyseExpr(ix, currScopeMap))
      ArrayElem(analysedBase, analysedIndices)(a.pos)

    // Handle negation expressions
    case n @ Not(e) =>
      Not(analyseExpr(e, currScopeMap))(n.pos)
    case n @ BNot(e) =>
      BNot(analyseExpr(e, currScopeMap))(n.pos)
    case n @ Neg(e) =>
      Neg(analyseExpr(e, currScopeMap))(n.pos)
    case l @ Len(e) =>
      Len(analyseExpr(e, currScopeMap))(l.pos)
    case o @ Ord(e) =>
      Ord(analyseExpr(e, currScopeMap))(o.pos)
    case c @ Chr(e) =>
      Chr(analyseExpr(e, currScopeMap))(c.pos)

    // Handle binary operations
    case a @ Add(l, r) =>
      Add(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(a.pos)
    case s @ Sub(l, r) =>
      Sub(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(s.pos)
    case m @ Mul(l, r) =>
      Mul(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(m.pos)
    case d @ Div(l, r) =>
      Div(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(d.pos)
    case m @ Mod(l, r) =>
      Mod(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(m.pos)
    case g @ Gt(l, r) =>
      Gt(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(g.pos)
    case g @ Gte(l, r) =>
      Gte(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(g.pos)
    case lt @ Lt(l, r) =>
      Lt(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(lt.pos)
    case lt @ Lte(l, r) =>
      Lte(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(lt.pos)
    case e @ Eq(l, r) =>
      Eq(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(e.pos)
    case n @ Neq(l, r) =>
      Neq(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(n.pos)
    case a @ And(l, r) =>
      And(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(a.pos)
    case o @ Or(l, r) =>
      Or(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(o.pos)
    case a @ BAnd(l, r) =>
      BAnd(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(a.pos)
    case o @ BOr(l, r) =>
      BOr(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(o.pos)
    case x @ BXor(l, r) =>
      BXor(analyseExpr(l, currScopeMap), analyseExpr(r, currScopeMap))(x.pos)

    case _ => throw new IllegalStateException("Should not hit this case")
  }

  // Analyze pair elements for correctness
  def analysePairElem(pairElem: PairElem, currScopeMap: ScopeMap): PairElem =
    pairElem match {
      case f @ Fst(lvalue) =>
        Fst(analyseLvalue(lvalue, currScopeMap))(f.pos)
      case s @ Snd(lvalue) =>
        Snd(analyseLvalue(lvalue, currScopeMap))(s.pos)
    }

  // Analyze left-value expressions for correctness
  def analyseLvalue(lv: Lvalue, currScopeMap: ScopeMap): Lvalue = lv match {
    case l @ LvalueIdent(i @ Ident(StrName(name))) =>
      // Look up the variable in the current scope
      val qn = currScopeMap.lookupVar(s"v$name") match {
        case Some(n) => n
        case None => {
          ErrorHandler.reportSemantic(
            UndeclaredError(name, IdentType.VAR, i.pos)
          )
          ERROR_EXIT_CODE
        }
      }
      LvalueIdent(Ident(QualName(qn))(i.pos))(l.pos)

    case l @ LvalueArrayElem(a @ ArrayElem(base, indices)) =>
      // Analyze array base and indices
      val analysedBase = analyseExpr(base, currScopeMap)
      val analysedIndices = indices.map(ix => analyseExpr(ix, currScopeMap))
      LvalueArrayElem(ArrayElem(analysedBase, analysedIndices)(a.pos))(l.pos)

    case l @ LvaluePairElem(pairElem) =>
      // Analyze pair elements
      LvaluePairElem(analysePairElem(pairElem, currScopeMap))(l.pos)

    case _ => throw new IllegalStateException("Unexpected case encountered")
  }

  // Analyze right-value expressions for correctness
  def analyseRvalue(
      rv: Rvalue,
      currScopeMap: ScopeMap,
      retType: Option[SemType] = None
  ): Rvalue = rv match {
    case r @ RvalueExpr(expr) =>
      RvalueExpr(analyseExpr(expr, currScopeMap))(r.pos)

    case a @ ArrayLiteral(elems) =>
      ArrayLiteral(elems.map(e => analyseExpr(e, currScopeMap)))(a.pos)

    case n @ NewPair(fst, snd) =>
      NewPair(analyseExpr(fst, currScopeMap), analyseExpr(snd, currScopeMap))(
        n.pos
      )

    case p @ PairElement(pairElem) =>
      PairElement(analysePairElem(pairElem, currScopeMap))(p.pos)

    // Handle function calls
    case f @ FunctionCall(i @ Ident(StrName(funcName)), args) =>
      val argTypes = args.map { case arg =>
        getSemTypeFromExpr(arg, currScopeMap).getOrElse(?)
      }
      currScopeMap.lookupFunc(funcName, argTypes, retType.get) match {
        case Some(qn) =>
          FunctionCall(
            Ident(QualName(qn))(i.pos),
            args.map(arg => analyseExpr(arg, currScopeMap))
          )(f.pos)
        case None =>
          ErrorHandler.reportSemantic(
            UndeclaredError(funcName, IdentType.FUNC, i.pos)
          )
          FunctionCall(
            Ident(QualName(ERROR_EXIT_CODE))(i.pos),
            args.map(arg => analyseExpr(arg, currScopeMap))
          )(f.pos)
      }

    case f @ FunctionCall(otherExpr, args) =>
      val otherExprAnalyse = analyseExpr(otherExpr, currScopeMap)
      val argsAnalyse = args.map(arg => analyseExpr(arg, currScopeMap))
      FunctionCall(otherExprAnalyse, argsAnalyse)(f.pos)
  }

  def getLvalueType(lv: Lvalue, currScopeMap: ScopeMap): Option[SemType] =
    lv match {
      case LvalueIdent(ident) => getSemTypeFromExpr(ident, currScopeMap)
      case LvalueArrayElem(arrayElem) =>
        getSemTypeFromExpr(arrayElem, currScopeMap)
      case LvaluePairElem(pairElem) =>
        getSemTypeFromPairElem(pairElem, currScopeMap)
    }

  def getSemTypeFromPairElem(pe: PairElem, currScopeMap: ScopeMap) = pe match {
    case Fst(lv) =>
      getLvalueType(lv, currScopeMap) match {
        case Some(KnownType.Pair(typ1, _)) => Some(typ1)
        case _                             => None
      }
    case Snd(lv) =>
      getLvalueType(lv, currScopeMap) match {
        case Some(KnownType.Pair(_, typ2)) => Some(typ2)
        case _                             => None
      }
  }

  def getSemTypeFromExpr(expr: Expr, currScopeMap: ScopeMap): Option[SemType] =
    expr match {
      case Ident(StrName(name)) =>
        val qn = currScopeMap.lookupVar(s"v$name") match {
          case Some(qualN) => qualN
          case None        => ERROR_EXIT_CODE
        }
        SymbolTable.lookUpVar(qn)
      case ArrayElem(base, indices) =>
        getSemTypeFromExpr(base, currScopeMap).flatMap { typ =>
          getArrayType(typ, indices.length)
        }
      case IntExpr(_)  => Some(KnownType.Int)
      case Bool(_)     => Some(KnownType.Bool)
      case Ch(_)       => Some(KnownType.Char)
      case Str(_)      => Some(KnownType.String)
      case PairLiteral => Some(AnyPairType)
      case Neg(_) | Len(_) | Ord(_) | Add(_, _) | Sub(_, _) | Mul(_, _) |
          Div(_, _) | Mod(_, _) =>
        Some(KnownType.Int)
      case Gt(_, _) | Gte(_, _) | Lt(_, _) | Lte(_, _) | And(_, _) | Or(_, _) |
          Not(_) =>
        Some(KnownType.Bool)
      case BAnd(_, _) | BOr(_, _) | BXor(_, _) | BNot(_) => Some(KnownType.Int)
      case Chr(_)                                        => Some(KnownType.Char)
      case _                                             => Some(?)
    }

  def getArrayType(typ: SemType, size: Int): Option[SemType] = {
    if (size < 0) {
      None
    } else {
      typ match {
        case KnownType.Array(inner, _) if size > 0 =>
          getArrayType(inner, size - 1)
        case other => Some(other)
      }
    }
  }

  def computeImports(
      visited: mutable.Set[String],
      imports: List[Import],
      currFile: String
  ): ListBuffer[Func] = {
    val funcs = ListBuffer[Func]()
    if (!visited.contains(currFile)) {
      visited += currFile
      for (Import(file) <- imports) {
        if (!visited.contains(file)) {
          val fileContent =
            try {
              scala.io.Source.fromFile(file).mkString
            } catch {
              case e: Exception =>
                ErrorHandler.reportSyntactic(
                  NoFileError(file)
                )
                ErrorHandler.printErrors(file)
                sys.exit(SYNTAX_ERROR_CODE) // Exit with error code 100
            }

          parser.parseFuncs(fileContent) match {
            case Success(importProgram) =>
              val p @ Program(imps, fs, stmt) = importProgram

              // Recursively compute functions from imports
              funcs ++= importProgram.functions
              funcs ++= computeImports(visited, importProgram.imports, file)

              val analyseFuncTable =
                ScopeMap(
                  mutable.Map.empty,
                  mutable.Map.empty,
                  parent = None,
                  inFunc = false
                )

              val checkedFuncs = analyseFuncs(funcs.toList, analyseFuncTable)
              checkedFuncs.foreach { cf =>
                TypeChecker.checkTypeFunc(cf)
              }
              if (!ErrorHandler.noErrors()) {
                ErrorHandler.printErrors(file)
                sys.exit(SEMANTIC_ERROR_CODE) // Exit with error code 200
              }

            case Failure(msg) =>
              ErrorHandler.reportSyntactic(GenericSyntaxError(msg))
              ErrorHandler.printErrors(file)
              sys.exit(SYNTAX_ERROR_CODE) // Exit with error code 100
          }
        }
      }
    }
    funcs
  }

  def analyseFuncs(
      allFuncs: List[Func],
      analyseFuncTable: ScopeMap
  ): List[Func] = {

    allFuncs.map { func =>
      val Func(retType, i @ Ident(StrName(funcName)), params, _) =
        func: @unchecked

      val paramTypes = params.map { case Param(paramType, _) =>
        mapToSem(Some(paramType))
      }

      val retSemType = mapToSem(Some(retType))

      // Check for double declarations of functions
      if (
        analyseFuncTable.lookupFunc(funcName, paramTypes, retSemType).isDefined
      ) {
        ErrorHandler.reportSemantic(
          DoubleDeclarationError(funcName, IdentType.FUNC, i.pos)
        )
      } else {
        // Add the function to the symbol table and scope map
        val qn = SymbolTable.addFunc(funcName, mapToSem(Some(retType)), params)
        analyseFuncTable.insertFunc(funcName, paramTypes, retSemType, qn)
      }
    }

    // Process each function for semantic analysis
    val analysedFuncs = allFuncs.map { func =>
      val Func(retType, funcId @ Ident(StrName(funcName)), params, funcBody) =
        func: @unchecked

      // Create a new scope for the function
      val funcParent =
        ScopeMap(
          mutable.Map.empty,
          mutable.Map.empty,
          Some(analyseFuncTable),
          inFunc = true
        )

      // Analyze function parameters
      val analysedParams = params.map { param =>
        param match {
          case p @ Param(paramType, pid @ Ident(StrName(paramName))) =>
            // Check for double declarations of parameters
            if (funcParent.lookupVar(s"v$paramName").isDefined) {
              val iqn =
                SymbolTable.addInvalidVar(paramName, mapToSem(Some(paramType)))
              ErrorHandler.reportSemantic(
                DoubleDeclarationError(paramName, IdentType.PARAM, pid.pos)
              )
              Param(paramType, Ident(QualName(iqn))(pid.pos))(p.pos)
            } else {
              // Add parameter to the symbol table and current function's scope
              val qn = SymbolTable.addVar(paramName, mapToSem(Some(paramType)))
              funcParent.insertVar(s"v$paramName", qn)
              Param(paramType, Ident(QualName(qn))(pid.pos))(p.pos)
            }

          case Param(_, otherExpr) =>
            throw new IllegalStateException("Should not hit this case")
        }
      }

      // Prepare to analyze the function body
      val functionScope =
        ScopeMap(
          mutable.Map.empty,
          mutable.Map.empty,
          Some(funcParent),
          inFunc = true
        )
      val paramTypes = analysedParams.map { case Param(paramType, _) =>
        mapToSem(Some(paramType))
      }
      val retSemType = mapToSem(Some(retType))
      val qn =
        analyseFuncTable.lookupFunc(funcName, paramTypes, retSemType) match {
          case Some(n) => n
          case None =>
            throw new IllegalStateException("Should not hit this case")
        }
      // Create a new function with analyzed parameters and body
      Func(
        retType,
        Ident(QualName(qn))(funcId.pos),
        analysedParams,
        analyseStmt(funcBody, functionScope)
      )(func.pos)
    }.toList
    analysedFuncs
  }

}
