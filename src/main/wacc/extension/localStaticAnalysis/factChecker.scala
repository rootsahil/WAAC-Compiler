package wacc

object FactChecker {
  def generateWarningsProgram(prog: Program): Unit = {
    val Program(_, funcs, stmt) = prog

    funcs.foreach { case func =>
      generateWarningsFunc(func)
    }
    generateWarningsStmt(stmt)

    FactMap.generateUnusedWarnings()
    FactMap.printFactMap()
  }

  def generateWarningsFunc(func: Func): Unit = {
    val f @ Func(_, Ident(QualName(qn)), params, stmt) = func: @unchecked
    FactMap.addFact(
      qn,
      VariableInfo(
        used = false,
        declaredPos = f.pos,
        idt = IdentType.FUNC,
        value = None
      )
    )
    params.foreach {
      case Param(_, i @ Ident(QualName(qn))) =>
        FactMap.addFact(
          qn,
          VariableInfo(
            used = false,
            declaredPos = i.pos,
            idt = IdentType.PARAM,
            value = None
          )
        )
      case _ => ()
    }
    generateWarningsStmt(stmt)
  }

  def generateWarningsStmt(stmt: Stmt): Unit = stmt match {
    case Stmts(stmts) =>
      stmts.foreach { case stmt =>
        generateWarningsStmt(stmt)
      }
    case VarDeclStmt(_, i @ Ident(QualName(qn)), value) =>
      FactMap.addFact(
        qn,
        VariableInfo(
          used = false,
          declaredPos = i.pos,
          idt = IdentType.VAR,
          value = generateWarningsRvalue(value)
        )
      )
    case AssignmentStmt(LvalueIdent(Ident(QualName(qn))), rhs) =>
      FactMap.updateValue(qn, generateWarningsRvalue(rhs))
    case AssignmentStmt(l @ LvaluePairElem(pe), rhs) =>
      val qn = getIdentFromLvalue(l)
      FactMap.updateNestedPair(
        qn,
        getPeList(l),
        generateWarningsRvalue(rhs),
        l.pos
      )
    case AssignmentStmt(
          LvalueArrayElem(a @ ArrayElem(Ident(QualName(qn)), indices)),
          rhs
        ) =>
      eval(a) match {
        case Some(_) =>
          FactMap.updateArray(
            qn,
            indices.map(eval),
            generateWarningsRvalue(rhs)
          )
        case None =>
      }
    case SkipStmt => ()
    case ReadStmt(LvalueIdent(Ident(QualName(qn)))) =>
      FactMap.removeValue(qn)
    case f @ FreeStmt(expr)    =>
      eval(expr) match {
        case Some(NullValue) => ErrorHandler.reportWarning(NullPointerWarning(f.pos))
        case _ => ()
      }
    case ReturnStmt(expr)  => eval(expr)
    case ExitStmt(expr)    => eval(expr)
    case PrintStmt(expr)   => eval(expr)
    case PrintlnStmt(expr) =>
      eval(expr)
    case IfStmt(cond, thenBranch, elseBranch) =>
      eval(cond) match {
        case Some(ConstBool(true)) => generateWarningsStmt(thenBranch)
        case _                     => generateWarningsStmt(elseBranch)
      }
    case WhileStmt(cond, body) =>
      eval (cond) match {
        case Some(ConstBool(true)) => generateWarningsStmt(body)
        case _ => ()
      }
    case BlockStmt(stmt) => generateWarningsStmt(stmt)
    case UncheckedStmt(stmt) =>
      ErrorHandler.setCheckWarnings(false)
      generateWarningsStmt(stmt)
      ErrorHandler.setCheckWarnings(true)
    case _ => ()
  }

  def generateWarningsLvalue(lvalue: Lvalue): Option[ValueInfo] = lvalue match {
    case LvalueIdent(Ident(QualName(qn))) =>
      FactMap.lookUpValue(qn)
    case LvalueArrayElem(arrayElem) => eval(arrayElem)
    case LvaluePairElem(pe)         => generateWarningsPairElem(pe)
    case _                          => None
  }

  def generateWarningsRvalue(rvalue: Rvalue): Option[ValueInfo] = rvalue match {
    case RvalueExpr(expr) => eval(expr)
    case ArrayLiteral(elems) =>
      val evalElems = elems.map { elem =>
        eval(elem)
      }
      Some(ArrayInfo(elems.length, evalElems))
    case NewPair(first, second) =>
      Some(PairInfo(eval(first), eval(second)))
    case PairElement(pairElem) =>
      val lval = pairElem match {
        case Fst(lv) => lv
        case Snd(lv) => lv
      }
      FactMap.setUsed(getIdentFromLvalue(lval))
      generateWarningsPairElem(pairElem)
    case FunctionCall(Ident(QualName(qn)), args) =>
      FactMap.setUsed(qn)
      args.foreach { arg =>
        eval(arg)
      }
      None
    case _ => None
  }

  def generateWarningsPairElem(pe: PairElem): Option[ValueInfo] = {
    pe match {
      case f @ Fst(value) =>
        generateWarningsLvalue(value) match {
          case Some(PairInfo(f, _)) => f
          case _ =>
            ErrorHandler.reportWarning(NullPointerWarning(f.pos))
            None
        }
      case s @ Snd(value) =>
        generateWarningsLvalue(value) match {
          case Some(PairInfo(_, s)) => s
          case _ =>
            ErrorHandler.reportWarning(NullPointerWarning(s.pos))
            None
        }
    }
  }

  def eval(expr: Expr): Option[ValueInfo] = expr match {
    case IntExpr(x) => Some(ConstInt(x))
    case Bool(x)    => Some(ConstBool(x))
    case Ch(x)      => Some(ConstChar(x))
    case Ident(QualName(qn)) =>
      FactMap.setUsed(qn)
      FactMap.lookUpValue(qn)
    case ArrayElem(id @ Ident(QualName(qn)), indices: List[Expr]) =>
      FactMap.setUsed(qn)

      eval(id) match {
        case Some(ArrayInfo(length, initialValues)) =>
          var values = initialValues // Mutable values for traversal
          var i = 0 // Index variable
          var retElem: Option[ValueInfo] = None
          var currLength = length
          while (i < indices.length) {
            eval(indices(i)) match {
              case Some(ConstInt(index)) if index < 0 || index >= currLength =>
                ErrorHandler.reportWarning(
                  ArrayIndexOutOfBoundsWarning(index.toInt, currLength, id.pos)
                )
                retElem = None
                i = indices.length
              case Some(ConstInt(index)) =>
                values.lift(index.toInt) match {
                  case Some(o @ Some(ArrayInfo(innerLength, innerValues))) =>
                    values = innerValues // Update values for next dimension
                    currLength = innerLength
                    retElem = o
                  case Some(v) => retElem = v
                  case None    => None
                }

              case _ => // Ignore non-constant index cases
            }
            i += 1
          }
          retElem
        case _ => None
      }

    case PairLiteral => Some(NullValue)
    case Not(x) =>
      eval(x) match {
        case (Some(ConstBool(a))) => Some(ConstBool(!a))
        case _                    => None
      }
    case n @ Neg(x) =>
      eval(x) match {
        case (Some(ConstInt(a))) => checkOverflow(Some(ConstInt(-a)), n.pos)
        case _                   => None
      }
    case Ord(x) =>
      eval(x) match {
        case (Some(ConstChar(a))) => Some(ConstInt(a.toInt))
        case _                    => None
      }
    case Chr(x) =>
      eval(x) match {
        case (Some(ConstInt(a))) => Some(ConstChar(a.toChar))
        case _                   => None
      }
    case m @ Mul(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) =>
          checkOverflow(Some(ConstInt(a * b)), m.pos)
        case _ => None
      }
    case d @ Div(x, y) =>
      (eval(x), eval(y)) match {
        case (_, Some(ConstInt(0))) =>
          ErrorHandler.reportWarning(DivByZeroWarning(d.pos))
          None
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstInt(a / b))
        case _                                      => None
      }
    case m @ Mod(x, y) =>
      (eval(x), eval(y)) match {
        case (_, Some(ConstInt(0))) =>
          ErrorHandler.reportWarning(DivByZeroWarning(m.pos))
          None
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstInt(a % b))
        case _                                      => None
      }
    case ad @ Add(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) =>
          checkOverflow(Some(ConstInt(a + b)), ad.pos)
        case _ => None
      }
    case s @ Sub(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) =>
          checkOverflow(Some(ConstInt(a - b)), s.pos)
        case _ => None
      }
    case Gt(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstBool(a > b))
        case _                                      => None
      }
    case Gte(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstBool(a >= b))
        case _                                      => None
      }
    case Lt(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstBool(a < b))
        case _                                      => None
      }
    case Lte(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstBool(a <= b))
        case _                                      => None
      }
    case Eq(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstBool(a == b))
        case _                                      => None
      }
    case Neq(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstBool(a != b))
        case _                                      => None
      }
    case And(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstBool(a)), Some(ConstBool(b))) => Some(ConstBool(a && b))
        case _                                        => None
      }
    case Or(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstBool(a)), Some(ConstBool(b))) => Some(ConstBool(a || b))
        case _                                        => None
      }
    case BAnd(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstInt(a & b))
        case _                                      => None
      }
    case BOr(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstInt(a | b))
        case _                                      => None
      }
    case BXor(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstInt(a ^ b))
        case _                                      => None
      }
    case BNot(x) =>
      eval(x) match {
        case (Some(ConstInt(a))) => Some(ConstInt(~a))
        case _                   => None
      }
    case _ => None
  }

  def getIdentFromLvalue(lv: Lvalue): QualifiedName = lv match {
    case LvalueIdent(Ident(QualName(qn)))                   => qn
    case LvalueArrayElem(ArrayElem(Ident(QualName(qn)), _)) => qn
    case LvaluePairElem(Fst(lv)) => getIdentFromLvalue(lv)
    case LvaluePairElem(Snd(lv)) => getIdentFromLvalue(lv)
    case _ => throw IllegalStateException("Should not get here")
  }

  def getPeList(lv: Lvalue): List[PEE] = lv match {
    case LvaluePairElem(Fst(lv)) => PEE.FST :: getPeList(lv)
    case LvaluePairElem(Snd(lv)) => PEE.SND :: getPeList(lv)
    case _                       => Nil
  }

  def checkOverflow(
      value: Option[ConstInt],
      pos: (Int, Int)
  ): Option[ConstInt] = {
    value match {
      case Some(ConstInt(v)) if (v < MIN_INT || v > MAX_INT) =>
        ErrorHandler.reportWarning(OverflowWarning(pos))
        None
      case o => o
    }
  }
}
