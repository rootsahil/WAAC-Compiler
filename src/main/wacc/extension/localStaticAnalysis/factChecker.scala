package wacc

object FactChecker {
  def generateWarningsProgram(prog: Program): Unit = {
    val Program(funcs, stmt) = prog
    
    funcs.map { case func =>
      generateWarningsFunc(func)
    }
    generateWarningsStmt(stmt)
  }

  def generateWarningsFunc(func: Func): Unit = {
    val Func(_, Ident(QualName(qn)), params, stmt) = func: @unchecked 
    generateWarningsStmt(stmt)
  }

  def generateWarningsStmt(stmt: Stmt): Unit = stmt match {
    case Stmts(stmts) => stmts.foreach { case stmt =>
      generateWarningsStmt(stmt)
    }
    case VarDeclStmt(varType, ident, value) => generateWarningsRvalue(value)
    case AssignmentStmt(lhs, rhs) => generateWarningsRvalue(rhs)
    case SkipStmt => 
    case ReadStmt(lv) =>
    case FreeStmt(expr) => eval(expr)
    case ReturnStmt(expr) => eval(expr)
    case ExitStmt(expr) => eval(expr)
    case PrintStmt(expr) => eval(expr)
    case PrintlnStmt(expr) => eval(expr)
    case IfStmt(cond, thenBranch, elseBranch) =>
      eval(cond)
      generateWarningsStmt(thenBranch)
      generateWarningsStmt(elseBranch)
    case WhileStmt(cond, body) =>  
      eval(cond)
      generateWarningsStmt(body)
    case BlockStmt(stmt) => generateWarningsStmt(stmt)
  }

  def generateWarningsLvalue(lvalue: Lvalue): Unit = lvalue match {
    case LvalueIdent(ident) =>
    case LvalueArrayElem(arrayElem) =>
    case LvaluePairElem(pe) =>
  }

  def generateWarningsRvalue(rvalue: Rvalue): Unit = rvalue match {
     case RvalueExpr(expr) => eval(expr)
     case ArrayLiteral(elems) =>
     case NewPair(first, second) =>
     case PairElement(pairElem) => 
     case FunctionCall(ident, args) =>   
  }

  def generateWarningsPairElem(pe: PairElem): Unit = pe match {
    case Fst(value) => 
    case Snd(value) => 
  }
  
  def generateWarningsExpr(expr: Expr): Unit = expr match {
    case IntExpr(x) =>
    case Bool(value) =>
    case Ch(value) =>
    case Str(value) => 
    case PairLiteral => 
    case Ident(v) => 
    case ArrayElem(name, indices) =>
    case Not(x) => 
    case Neg(x) => 
    case Len(x) => 
    case Ord(x) => 
    case Chr(x) => 
    case Mul(x, y) => 
    case Div(x, y) => 
    case Mod(x, y) => 
    case Add(x, y) =>
    case Sub(x, y) =>
    case Gt(x, y) =>
    case Gte(x, y) =>
    case Lt(x, y) =>
    case Lte(x, y) =>
    case Eq(x, y) =>
    case Neq(x, y) =>
    case And(x, y) =>
    case Or(x, y) => 
    case BAnd(x, y) =>
    case BOr(x, y) =>
    case BXor(x, y) =>
    case BNot(x) =>
  }

  def eval(expr: Expr): Option[ValueInfo] = expr match {
    case IntExpr(x) => Some(ConstInt(x)) 
    case Neg(x) =>
      eval(x) match {
        case (Some(ConstInt(a))) => Some(ConstInt(-a))
        case _ => None
      }
    case Mul(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstInt(a * b))
        case _ => None 
      }
    case d @ Div(x, y) => 
      (eval(x), eval(y)) match {
        case (_, Some(ConstInt(0))) =>
          ErrorHandler.reportWarning(DivByZeroWarning(d.pos))
          None
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstInt(a / b))
        case _ => None 
      }
    case m @ Mod(x, y) =>    
    (eval(x), eval(y)) match {
        case (_, Some(ConstInt(0))) =>
          ErrorHandler.reportWarning(DivByZeroWarning(m.pos))
          None
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstInt(a % b))
        case _ => None 
      }
    case Add(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstInt(a + b))
        case _ => None 
      }
    case Sub(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstInt(a - b))
        case _ => None 
      }
    case BAnd(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstInt(a & b))
        case _ => None 
      }
    case BOr(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstInt(a | b))
        case _ => None 
      }
    case BXor(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstInt(a ^ b))
        case _ => None 
      }
    case BNot(x) =>
      eval(x) match {
        case (Some(ConstInt(a))) => Some(ConstInt(~a))
        case _ => None
      }
    case _ => None
  }
}