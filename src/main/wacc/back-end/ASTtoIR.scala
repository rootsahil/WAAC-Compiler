// package wacc

// object ASTToIRGenerator {

//   // ------------------------------------------------------------------
//   // 2.1 - Entry Point: generateIRProgram
//   // ------------------------------------------------------------------
//   /**
//    * Converts an entire Program AST into IR instructions plus a TempVarTable.
//    *  - Translates each Func in `program.functions`
//    *  - Translates the main statement in `program.stmt`
//    */
//   def generateIRProgram(program: Program): (List[IRInstr], TempVarTable) = {
//     val tempVarTable = new TempVarTable()

//     // Generate IR for each user-defined function
//     val funcIRs: List[IRInstr] =
//       program.functions.flatMap { func =>
//         generateIRFunc(func, tempVarTable)
//       }

//     // Generate IR for the main statement
//     val mainIR: List[IRInstr] =
//       generateIRStmt(program.stmt, tempVarTable)

//     // The final IR is all function definitions plus the IR for main
//     (funcIRs ++ mainIR, tempVarTable)
//   }

//   // ------------------------------------------------------------------
//   // 2.2 - Generating IR for a single function
//   // ------------------------------------------------------------------
//   /**
//    * Generates IR instructions that define a function: 
//    *   - IRFuncDef with the function name, parameters, and body instructions.
//    */
//   def generateIRFunc(func: Func, tempVarTable: TempVarTable): List[IRInstr] = {
//     // 1) Extract the function name string from `func.ident`
//     val fnName = func.ident match {
//       case Ident(StrName(name))  => name             // e.g. "f"
//       case Ident(QualName(qnum)) => s"fn_$qnum"      // or some naming scheme
//       case _ => "anonymousFunction"
//     }

//     // 2) Convert parameters to IRVar(...) 
//     //    (We do not track these in the TempVarTable because 
//     //     they may be loaded from e.g. function-call stack. 
//     //     But if you want, you can map them to temps.)
//     val irParams: List[IRVar] = func.params.map { param =>
//       param.ident match {
//         case Ident(StrName(pName))  => IRVar(QualifiedName(-1, pName)) 
//           // Some compilers might store the string in a special structure 
//         case Ident(QualName(qn))    => IRVar(QualifiedName(qn, s"param_$qn"))
//         case _ => IRVar(QualifiedName(-1, "paramUnknown"))
//       }
//     }

//     // 3) Generate IR for the function body (a Stmt)
//     val bodyIR: List[IRInstr] = generateIRStmt(func.stmt, tempVarTable)

//     // 4) Construct a single IRFuncDef instruction to represent this function
//     val funcDef = IRFuncDef(fnName, irParams, bodyIR)

//     // Return a list of IR instructions. 
//     // For many compilers, it’s simply one IRFuncDef node. 
//     List(funcDef)
//   }

//   // ------------------------------------------------------------------
//   // 2.3 - Generating IR for a Statement
//   // ------------------------------------------------------------------
//   /**
//    * Generate a list of IRInstr from a Stmt.
//    */
//   def generateIRStmt(stmt: Stmt, table: TempVarTable): List[IRInstr] = stmt match {

//     // A list of statements: just flatten them
//     case Stmts(stmts) =>
//       stmts.flatMap(s => generateIRStmt(s, table))

//     // A do-nothing statement
//     case SkipStmt =>
//       Nil

//     // A variable declaration: e.g.  int x = <rvalue>
//     case VarDeclStmt(_, Ident(QualName(qn)), rhs) =>
//       // 1) Generate IR to produce the rvalue
//       val (rhsInstrs, rhsOp) = generateIRRvalue(rhs, table)
//       // 2) Map this QualName -> IRTemp in the table
//       val lhsTemp = table.getOrAdd(qn)
//       // 3) Create an IRAssign instruction
//       val assign = IRAssign(lhsTemp, rhsOp)
//       rhsInstrs :+ assign

//     // If ident is a string name, not a QualName
//     case VarDeclStmt(_, Ident(StrName(_)), rhs) =>
//       // We don’t have an integer-based QN, so we can just create a new IRTemp
//       val (rhsInstrs, rhsOp) = generateIRRvalue(rhs, table)
//       val lhsTemp = table.newAnonymousTemp()
//       val assign = IRAssign(lhsTemp, rhsOp)
//       rhsInstrs :+ assign

//     // An assignment to an LHS
//     case AssignmentStmt(lhs, rhs) =>
//       val (rhsInstrs, rhsOp) = generateIRRvalue(rhs, table)
//       val (lhsInstrs, lhsOp) = generateIRLvalue(lhs, table)

//       // If LHS is an array reference or a variable, we handle differently
//       val assignInstr = lhsOp match {
//         case IRArrayRef(base, idx) =>
//           // storing into an array element
//           IRArrayStore(base, idx, rhsOp)
//         case _ =>
//           // storing into a normal variable (IRTemp/IRVar)
//           IRAssign(lhsOp, rhsOp)
//       }
//       rhsInstrs ++ lhsInstrs :+ assignInstr

//     // Reading into an LHS
//     case ReadStmt(lv) =>
//       val (lvInstrs, lvOp) = generateIRLvalue(lv, table)
//       // Possibly also check if lvOp is IRArrayRef => IRArrayStore
//       // For simplicity, assume IRRead can handle it:
//       lvInstrs :+ IRRead(lvOp)

//     // Freeing a pair
//     case FreeStmt(expr) =>
//       val (exInstrs, exOp) = generateIRExpr(expr, table)
//       exInstrs :+ IRFree(exOp)

//     // Return statement
//     case ReturnStmt(expr) =>
//       val (exInstrs, exOp) = generateIRExpr(expr, table)
//       exInstrs :+ IRReturn(exOp)

//     // Exit statement
//     case ExitStmt(expr) =>
//       val (exInstrs, exOp) = generateIRExpr(expr, table)
//       exInstrs :+ IRExit(exOp)

//     // Print
//     case PrintStmt(expr) =>
//       val (exInstrs, exOp) = generateIRExpr(expr, table)
//       exInstrs :+ IRPrint(exOp)

//     // Println
//     case PrintlnStmt(expr) =>
//       val (exInstrs, exOp) = generateIRExpr(expr, table)
//       // Also print a newline
//       val printNL = IRPrint(IRString("\n"))
//       exInstrs :+ IRPrint(exOp) :+ printNL

//     // If statements
//     case IfStmt(cond, thenS, elseS) =>
//       val (condInstrs, condOp) = generateIRExpr(cond, table)

//       // fresh labels for else & end
//       val elseLabel = IRLabel(newLabel("if_else"))
//       val endLabel  = IRLabel(newLabel("if_end"))

//       // IRJumpZero(cond, elseLabelName)
//       val jumpZero = IRJumpZero(condOp, elseLabel.label)

//       val thenIR = generateIRStmt(thenS, table)
//       val jumpEnd = IRJump(endLabel.label)

//       val elseIR = generateIRStmt(elseS, table)

//       condInstrs ++
//         List(jumpZero) ++
//         thenIR ++
//         List(jumpEnd, elseLabel) ++
//         elseIR :+
//         endLabel

//     // While statements
//     case WhileStmt(cond, body) =>
//       val condLabel = IRLabel(newLabel("while_cond"))
//       val bodyLabel = IRLabel(newLabel("while_body"))
//       val endLabel  = IRLabel(newLabel("while_end"))

//       val (condInstrs, condOp) = generateIRExpr(cond, table)
//       val jumpZero = IRJumpZero(condOp, endLabel.label)
//       val bodyIR   = generateIRStmt(body, table)
//       val jumpBack = IRJump(condLabel.label)

//       List(condLabel) ++
//         condInstrs ++
//         List(jumpZero, bodyLabel) ++
//         bodyIR ++
//         List(jumpBack, endLabel)

//     // A block statement is basically a single sub-statement
//     case BlockStmt(sub) =>
//       generateIRStmt(sub, table)
//   }

//   // A simple label generator (monotonically increasing ID)
//   private var labelCounter = 0
//   private def newLabel(prefix: String): String = {
//     labelCounter += 1
//     s"${prefix}_$labelCounter"
//   }

//   // ------------------------------------------------------------------
//   // 2.4 - Generate IR from an Expression
//   // ------------------------------------------------------------------
//   /**
//    * Returns (List[IRInstr], Operand) for a given Expr.
//    * The List[IRInstr] is the code needed to produce the final Operand.
//    */
//   def generateIRExpr(expr: Expr, table: TempVarTable): (List[IRInstr], Operand) = expr match {
//     // -------------- simple literals --------------
//     case IntExpr(x) =>
//       (Nil, IRInt(x))

//     case Bool(b) =>
//       (Nil, IRBool(b))

//     case Ch(c) =>
//       (Nil, IRChar(c))

//     case Str(s) =>
//       (Nil, IRString(s))

//     case PairLiteral =>
//       // Could represent "null" as IRInt(0) or IRNull if you define it
//       (Nil, IRInt(0))

//     // -------------- identifiers --------------
//     case Ident(StrName(s)) =>
//       // If not renamed, we don't have a QN => produce a new temp or IRVar?
//       // Usually you won't see raw StrName after name resolution, but let's do something:
//       val fresh = table.newAnonymousTemp()
//       // We do not have a real location for "s", but let's just produce a new temp:
//       (Nil, fresh)

//     case Ident(QualName(qn)) =>
//       // If we've seen this variable, return the IRTemp mapped; otherwise create it
//       val op = table.getOrAdd(qn)
//       (Nil, op)

//     // -------------- arrays --------------
//     case ArrayElem(baseExpr, indices) =>
//       // (Assume 1D for simplicity. If multi-dim, you'd chain them.)
//       if (indices.size != 1) {
//         sys.error("Multi-dim array not shown in example.")
//       }
//       val (bInstr, bOp) = generateIRExpr(baseExpr, table)
//       val (iInstr, iOp) = generateIRExpr(indices.head, table)
//       val fresh = table.newAnonymousTemp()
//       val load = IRArrayLoad(fresh, bOp, iOp)
//       (bInstr ++ iInstr :+ load, fresh)

//     // -------------- unary ops --------------
//     case Not(e) =>  genUnaryOp(IROp.Not, e, table)
//     case Neg(e) =>  genUnaryOp(IROp.Neg, e, table)
//     case Len(e) =>  genUnaryOp(IROp.Len, e, table)
//     case Ord(e) =>  genUnaryOp(IROp.Ord, e, table)
//     case Chr(e) =>  genUnaryOp(IROp.Chr, e, table)

//     // -------------- binary ops --------------
//     case Add(l, r) => genBinaryOp(IROp.Add, l, r, table)
//     case Sub(l, r) => genBinaryOp(IROp.Sub, l, r, table)
//     case Mul(l, r) => genBinaryOp(IROp.Mul, l, r, table)
//     case Div(l, r) => genBinaryOp(IROp.Div, l, r, table)
//     case Mod(l, r) => genBinaryOp(IROp.Mod, l, r, table)
//     case Gt(l, r)  => genBinaryOp(IROp.Gt,  l, r, table)
//     case Gte(l, r) => genBinaryOp(IROp.Gte, l, r, table)
//     case Lt(l, r)  => genBinaryOp(IROp.Lt,  l, r, table)
//     case Lte(l, r) => genBinaryOp(IROp.Lte, l, r, table)
//     case Eq(l, r)  => genBinaryOp(IROp.Eq,  l, r, table)
//     case Neq(l, r) => genBinaryOp(IROp.Neq, l, r, table)
//     case And(l, r) => genBinaryOp(IROp.And, l, r, table)
//     case Or(l, r)  => genBinaryOp(IROp.Or,  l, r, table)
//   }

//   // Helper for unary ops
//   private def genUnaryOp(op: IROp, expr: Expr, table: TempVarTable)
//     : (List[IRInstr], Operand) = {
//     val (exInstrs, exOp) = generateIRExpr(expr, table)
//     val fresh = table.newAnonymousTemp()
//     val instr = op match {
//       case IROp.Not => IRNot(fresh, exOp)
//       case IROp.Neg => IRNeg(fresh, exOp)
//       case IROp.Len => IRLen(fresh, exOp)
//       case IROp.Ord => IROrd(fresh, exOp)
//       case IROp.Chr => IRChr(fresh, exOp)
//       case _        => sys.error(s"Unrecognized unary op $op")
//     }
//     (exInstrs :+ instr, fresh)
//   }

//   // Helper for binary ops
//   private def genBinaryOp(op: IROp, left: Expr, right: Expr, table: TempVarTable)
//     : (List[IRInstr], Operand) = {
//     val (lInstrs, lOp) = generateIRExpr(left, table)
//     val (rInstrs, rOp) = generateIRExpr(right, table)
//     val fresh = table.newAnonymousTemp()
//     val instr = op match {
//       case IROp.Add => IRAdd(fresh, lOp, rOp)
//       case IROp.Sub => IRSub(fresh, lOp, rOp)
//       case IROp.Mul => IRMul(fresh, lOp, rOp)
//       case IROp.Div => IRDiv(fresh, lOp, rOp)
//       case IROp.Mod => IRMod(fresh, lOp, rOp)
//       case IROp.Gt  => IRGt(fresh, lOp, rOp)
//       case IROp.Gte => IRGte(fresh, lOp, rOp)
//       case IROp.Lt  => IRLt(fresh, lOp, rOp)
//       case IROp.Lte => IRLte(fresh, lOp, rOp)
//       case IROp.Eq  => IREq(fresh, lOp, rOp)
//       case IROp.Neq => IRNeq(fresh, lOp, rOp)
//       case IROp.And => IRAnd(fresh, lOp, rOp)
//       case IROp.Or  => IROr(fresh, lOp, rOp)
//       case _        => sys.error(s"Unknown binary op $op")
//     }
//     (lInstrs ++ rInstrs :+ instr, fresh)
//   }

//   // ------------------------------------------------------------------
//   // 2.5 - Generating IR from a Rvalue
//   // ------------------------------------------------------------------
//   def generateIRRvalue(rval: Rvalue, table: TempVarTable)
//     : (List[IRInstr], Operand) = rval match {

//     // RvalueExpr is just an expression
//     case RvalueExpr(expr) =>
//       generateIRExpr(expr, table)

//     // Array literal e.g. [1,2,3]
//     case ArrayLiteral(elems) =>
//       // 1) Evaluate each element
//       val (allInstrs, allOps) = elems.foldLeft((List.empty[IRInstr], List.empty[Operand])) {
//         case ((accInstrs, accOps), e) =>
//           val (i, o) = generateIRExpr(e, table)
//           (accInstrs ++ i, accOps :+ o)
//       }
//       // 2) Allocate the array
//       val freshArr = table.newAnonymousTemp()
//       // for now, just do single dimension array
//       val allocSize = IRInt(elems.size)
//       val allocInstr = IRArrayAlloc(freshArr, allocSize)
//       // 3) Store each element
//       val storeInstrs = allOps.zipWithIndex.map { case (op, idx) =>
//         IRArrayStore(freshArr, IRInt(idx), op)
//       }
//       (allInstrs :+ allocInstr ++ storeInstrs, freshArr)

//     // newpair(expr1, expr2)
//     case NewPair(e1, e2) =>
//       val (i1, o1) = generateIRExpr(e1, table)
//       val (i2, o2) = generateIRExpr(e2, table)
//       val fresh = table.newAnonymousTemp()
//       val newp  = IRNewPair(fresh, o1, o2)
//       (i1 ++ i2 :+ newp, fresh)

//     // pairElem(...) e.g. fst(somePair)
//     case PairElement(pe) =>
//       // We can reuse the same logic as if it were an Expr-level PairElem 
//       // (some compilers do that). Or define a separate function. 
//       generateIRPairElem(pe, table)

//     // function call
//     case FunctionCall(fnExpr, args) =>
//       // 1) Evaluate the function expression to get function name
//       val (fnInstrs, fnOp) = generateIRExpr(fnExpr, table)
//       // 2) Evaluate each argument
//       val (argInstrs, argOps) = args.foldLeft((List.empty[IRInstr], List.empty[Operand])) {
//         case ((accI, accO), argE) =>
//           val (ai, ao) = generateIRExpr(argE, table)
//           (accI ++ ai, accO :+ ao)
//       }
//       // 3) Make a fresh temp for the call result
//       val fresh = table.newAnonymousTemp()

//       // Typically, you want a real function name string, not `fnOp.toString`.
//       // If `fnOp` is IRTemp or IRVar, you'd have to do some link to your IRFuncDef name. 
//       // We'll do a hack:
//       val nameStr = fnOp match {
//         case IRTemp(n) => s"fnTemp_$n"
//         case IRVar(q)  => s"fnVar_${q.id}"
//         case IRString(s) => s  // e.g. you had Str("foo") => IRString("foo")
//         case _ => "unknownFn"
//       }
//       val callInstr = IRCall(fresh, nameStr, argOps)

//       (fnInstrs ++ argInstrs :+ callInstr, fresh)
//   }

//   // ------------------------------------------------------------------
//   // 2.6 - Generating IR from an Lvalue
//   // ------------------------------------------------------------------
//   /**
//    * Returns the instructions needed to "resolve" an Lvalue 
//    * (like x, arr[3], or fst(p)) plus the final Operand that 
//    * designates the storage location in IR.
//    */
//   def generateIRLvalue(lv: Lvalue, table: TempVarTable)
//     : (List[IRInstr], Operand) = lv match {

//     case LvalueIdent(Ident(QualName(qn))) =>
//       // This means an LHS that is effectively a local variable
//       val op = table.getOrAdd(qn)
//       (Nil, op)

//     case LvalueIdent(Ident(StrName(s))) =>
//       // No QN => produce a new anonymous
//       val op = table.newAnonymousTemp()
//       (Nil, op)

//     case LvalueArrayElem(ArrayElem(base, indices)) =>
//       // For 1D array
//       if (indices.size != 1) {
//         sys.error("Multi-dim not shown.")
//       }
//       val (bInstr, bOp) = generateIRExpr(base, table)
//       val (iInstr, iOp) = generateIRExpr(indices.head, table)
//       // Instead of loading the value, we return an IRArrayRef to indicate
//       // a "reference to array element (base, index)" so that 
//       // an assignment can do IRArrayStore.
//       val arrRef = IRArrayRef(bOp, iOp)
//       (bInstr ++ iInstr, arrRef)

//     case LvaluePairElem(pairElem) =>
//       // If your language allows assignment to fst(p), 
//       // you'd need IRStoreFst / IRStoreSnd. 
//       // But your IR only has IRLoadFst / IRLoadSnd. 
//       // So let's do the read version. 
//       // We'll produce instructions to load the pair elem. 
//       // That won't let you store to it, so you'd need a bigger IR design if you want that.
//       generateIRPairElem(pairElem, table)
//   }

//   // ------------------------------------------------------------------
//   // 2.7 - Generating IR from a PairElem
//   // ------------------------------------------------------------------
//   def generateIRPairElem(pe: PairElem, table: TempVarTable)
//     : (List[IRInstr], Operand) = pe match {
//     case Fst(lv) =>
//       val (lvInstrs, lvOp) = generateIRLvalue(lv, table)
//       val fresh = table.newAnonymousTemp()
//       val loadFst = IRLoadFst(fresh, lvOp)
//       (lvInstrs :+ loadFst, fresh)

//     case Snd(lv) =>
//       val (lvInstrs, lvOp) = generateIRLvalue(lv, table)
//       val fresh = table.newAnonymousTemp()
//       val loadSnd = IRLoadSnd(fresh, lvOp)
//       (lvInstrs :+ loadSnd, fresh)
//   }
// }
