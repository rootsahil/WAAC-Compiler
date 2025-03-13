package wacc

// FactChecker object handles the generation of warnings related to program structure and variable use
object FactChecker {

  // Main entry point for generating warnings in the program
  def generateWarningsProgram(prog: Program): Unit = {
    val Program(_, funcs, stmt) =
      prog // Destructure the Program to extract functions and statements

    // Generate warnings for each function in the program
    funcs.foreach { case func =>
      generateWarningsFunc(func)
    }

    // Generate warnings for the main program statement
    generateWarningsStmt(stmt)

    // After processing, generate warnings for any unused variables in the fact map
    FactMap.generateUnusedWarnings()
  }

  // Generate warnings related to a specific function
  def generateWarningsFunc(func: Func): Unit = {
    val f @ Func(_, Ident(QualName(qn)), params, stmt) = func: @unchecked
    // Register the function in the fact map as not yet used
    FactMap.addFact(
      qn,
      VariableInfo(
        used = false,
        declaredPos = f.pos,
        idt = IdentType.FUNC, // Identifying this variable as a function
        value = None
      )
    )

    // Register each parameter of the function to track usage
    params.foreach {
      case Param(_, i @ Ident(QualName(qn))) =>
        FactMap.addFact(
          qn,
          VariableInfo(
            used = false,
            declaredPos = i.pos,
            idt = IdentType.PARAM, // Identify parameter type
            value = None
          )
        )
      case _ => () // Do nothing for unsupported parameter types
    }

    // Generate warnings for the function's statements
    generateWarningsStmt(stmt)
  }

  // Recursive function to generate warnings for a statement based on its type
  def generateWarningsStmt(stmt: Stmt): Unit = stmt match {
    case Stmts(stmts) =>
      // If multiple statements, process each one recursively
      stmts.foreach { case stmt =>
        generateWarningsStmt(stmt)
      }

    case VarDeclStmt(_, i @ Ident(QualName(qn)), value) =>
      // Declare variable and add it to the fact map
      FactMap.addFact(
        qn,
        VariableInfo(
          used = false,
          declaredPos = i.pos,
          idt = IdentType.VAR, // Identify as a variable
          value = generateWarningsRvalue(
            value
          ) // Generate warnings for assigned value
        )
      )

    case AssignmentStmt(LvalueIdent(Ident(QualName(qn))), rhs) =>
      // Handle assignment to a variable
      FactMap.updateValue(qn, generateWarningsRvalue(rhs))

    case AssignmentStmt(l @ LvaluePairElem(pe), rhs) =>
      // Handle assignment to a pair element
      val qn = getIdentFromLvalue(l) // Retrieve qualified name
      FactMap.updateNestedPair(
        qn,
        getPeList(l), // Get positions in the pair
        generateWarningsRvalue(rhs), // Generate warning for assigned value
        l.pos // Use current position for error reporting
      )

    case AssignmentStmt(
          LvalueArrayElem(a @ ArrayElem(Ident(QualName(qn)), indices)),
          rhs
        ) =>
      // Handle assignment to an array element
      eval(a) match {
        case Some(_) =>
          // If the base array evaluates successfully, update the value
          FactMap.updateArray(
            qn,
            indices.map(eval), // Map evaluated indices
            generateWarningsRvalue(rhs) // Generate warning for assigned value
          )
        case None => // Do nothing if evaluation fails
      }

    // Handle Skip Statement: No operations should be performed
    case SkipStmt => ()

    // Handle reading input into a variable
    case ReadStmt(LvalueIdent(Ident(QualName(qn)))) =>
      FactMap.removeValue(qn) // Remove existing value from mapping

    // Freeing dynamically allocated memory
    case f @ FreeStmt(expr) =>
      eval(expr) match {
        case Some(NullValue) =>
          ErrorHandler.reportWarning(
            NullPointerWarning(f.pos)
          ) // Report null pointer warning
        case _ => // Do nothing
      }

    // Handle function returns and exits
    case ReturnStmt(expr) => eval(expr)
    case ExitStmt(expr)   => eval(expr)

    // Handle print statements
    case PrintStmt(expr)   => eval(expr)
    case PrintlnStmt(expr) => eval(expr)

    // Handle conditional branching in if-statements
    case IfStmt(cond, thenBranch, elseBranch) =>
      eval(cond) match {
        case Some(ConstBool(true)) =>
          generateWarningsStmt(
            thenBranch
          ) // If condition true, process then branch
        case _ =>
          generateWarningsStmt(elseBranch) // Otherwise, process else branch
      }

    // Handle loops with while-statements
    case WhileStmt(cond, body) =>
      eval(cond) match {
        case Some(ConstBool(true)) =>
          generateWarningsStmt(
            body
          ) // Continue processing loop body if condition true
        case _ => // Do nothing if condition false
      }

    // Handle block statements (scope management)
    case BlockStmt(stmt) => generateWarningsStmt(stmt)

    // Handle unchecked statement blocks
    case UncheckedStmt(stmt) =>
      ErrorHandler.setCheckWarnings(false) // Disable warning checks temporarily
      generateWarningsStmt(stmt) // Process the contained statements
      ErrorHandler.setCheckWarnings(true) // Re-enable warning checks

    // Handle unsupported statement types
    case _ => ()
  }

  // Generate warnings and evaluate lvalue expressions
  def generateWarningsLvalue(lvalue: Lvalue): Option[ValueInfo] = lvalue match {
    case LvalueIdent(Ident(QualName(qn))) =>
      FactMap.lookUpValue(qn) // Look up the value of a variable
    case LvalueArrayElem(arrayElem) => eval(arrayElem) // Evaluate array element
    case LvaluePairElem(pe) =>
      generateWarningsPairElem(pe) // Handle pair elements
    case _ => None // Default case
  }

  // Generate warnings and evaluate rvalue expressions
  def generateWarningsRvalue(rvalue: Rvalue): Option[ValueInfo] = rvalue match {
    case RvalueExpr(expr)    => eval(expr) // Evaluate expression directly
    case ArrayLiteral(elems) =>
      // Evaluate each element in the array literal
      val evalElems = elems.map { elem =>
        eval(elem)
      }
      Some(ArrayInfo(elems.length, evalElems)) // Return array information

    case NewPair(first, second) =>
      // Create a new pair and evaluate its elements
      Some(PairInfo(eval(first), eval(second)))

    case PairElement(pairElem) =>
      // Handle pair element extraction
      val lval = pairElem match {
        case Fst(lv) => lv // Get the first element
        case Snd(lv) => lv // Get the second element
      }
      FactMap.setUsed(getIdentFromLvalue(lval)) // Mark this lvalue as used
      generateWarningsPairElem(
        pairElem
      ) // Generate warnings for the pair element

    case FunctionCall(Ident(QualName(qn)), args) =>
      // Handle function calls
      FactMap.setUsed(qn) // Mark function as used
      args.foreach { arg =>
        eval(arg) // Evaluate each argument
      }
      None // No return value for function call

    case _ => None // Default case
  }

  // Generate warnings for pair elements
  def generateWarningsPairElem(pe: PairElem): Option[ValueInfo] = {
    pe match {
      case f @ Fst(value) =>
        // Handle first element of a pair
        generateWarningsLvalue(value) match {
          case Some(PairInfo(f, _)) => f // Return first element
          case _ =>
            ErrorHandler.reportWarning(
              NullPointerWarning(f.pos)
            ) // Report null pointer warning
            None
        }
      case s @ Snd(value) =>
        // Handle second element of a pair
        generateWarningsLvalue(value) match {
          case Some(PairInfo(_, s)) => s // Return second element
          case _ =>
            ErrorHandler.reportWarning(
              NullPointerWarning(s.pos)
            ) // Report null pointer warning
            None
        }
    }
  }

  // Evaluate expressions to determine their values or produce warnings
  def eval(expr: Expr): Option[ValueInfo] = expr match {
    case IntExpr(x)          => Some(ConstInt(x)) // Handle integer literals
    case Bool(x)             => Some(ConstBool(x)) // Handle boolean literals
    case Ch(x)               => Some(ConstChar(x)) // Handle character literals
    case Ident(QualName(qn)) =>
      // Handle identifiers, marking them as used
      FactMap.setUsed(qn)
      FactMap.lookUpValue(qn) // Look up variable value

    case ArrayElem(id @ Ident(QualName(qn)), indices: List[Expr]) =>
      FactMap.setUsed(qn) // Mark the array as used
      eval(id) match {
        case Some(ArrayInfo(length, initialValues)) =>
          // Evaluate array element accesses
          var values = initialValues // Mutable copy for traversal
          var i = 0 // Index variable
          var retElem: Option[ValueInfo] = None
          var currLength = length // Track current dimension length
          while (i < indices.length) {
            eval(indices(i)) match {
              // Check bounds for the current index
              case Some(ConstInt(index)) if index < 0 || index >= currLength =>
                ErrorHandler.reportWarning(
                  ArrayIndexOutOfBoundsWarning(index.toInt, currLength, id.pos)
                )
                retElem = None // Outside bounds, set return value to None
                i = indices.length // Exit loop on error
              case Some(ConstInt(index)) =>
                // Update current values for the next dimension based on index
                values.lift(index.toInt) match {
                  case Some(o @ Some(ArrayInfo(innerLength, innerValues))) =>
                    values = innerValues // Update values for the next dimension
                    currLength = innerLength // Update the length
                    retElem = o // Set return element to the current sub-array
                  case Some(v) => retElem = v // Directly return element
                  case None    => None // Handle error for invalid access
                }
              case _ => // Ignore non-constant index cases
            }
            i += 1 // Increment index
          }
          retElem // Return the evaluated element from the array

        case _ => None // Return None if not an array
      }

    // Handle pair literal expressions
    case PairLiteral => Some(NullValue)

    // Handle logical negation
    case Not(x) =>
      eval(x) match {
        case (Some(ConstBool(a))) => Some(ConstBool(!a)) // Negate boolean value
        case _                    => None // Return None for invalid operations
      }

    // Handle negation of integers
    case n @ Neg(x) =>
      eval(x) match {
        case (Some(ConstInt(a))) =>
          checkOverflow(Some(ConstInt(-a)), n.pos) // Check for overflow
        case _ => None // Return None for invalid operations
      }

    case Ord(x) =>
      // Convert character to its corresponding integer value
      eval(x) match {
        case (Some(ConstChar(a))) => Some(ConstInt(a.toInt))
        case _                    => None // Return None for invalid operations
      }

    case Chr(x) =>
      // Convert integer to its corresponding character value
      eval(x) match {
        case (Some(ConstInt(a))) => Some(ConstChar(a.toChar))
        case _                   => None // Return None for invalid operations
      }

    // Handle multiplication
    case m @ Mul(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) =>
          checkOverflow(Some(ConstInt(a * b)), m.pos)
        case _ => None // Return None for invalid operations
      }

    // Handle division with special case for division by zero
    case d @ Div(x, y) =>
      (eval(x), eval(y)) match {
        case (_, Some(ConstInt(0))) =>
          ErrorHandler.reportWarning(
            DivByZeroWarning(d.pos)
          ) // Report division by zero warning
          None
        case (Some(ConstInt(a)), Some(ConstInt(b))) =>
          Some(ConstInt(a / b)) // Return the result of division
        case _ => None // Return None for invalid operations
      }

    // Handle modulo operation with zero check
    case m @ Mod(x, y) =>
      (eval(x), eval(y)) match {
        case (_, Some(ConstInt(0))) =>
          ErrorHandler.reportWarning(
            DivByZeroWarning(m.pos)
          ) // Report division by zero warning
          None
        case (Some(ConstInt(a)), Some(ConstInt(b))) =>
          Some(ConstInt(a % b)) // Return result of modulo
        case _ => None // Return None for invalid inputs
      }

    // Handle addition with overflow check
    case ad @ Add(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) =>
          checkOverflow(Some(ConstInt(a + b)), ad.pos)
        case _ => None // Return None for invalid operations
      }

    // Handle subtraction with overflow check
    case s @ Sub(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) =>
          checkOverflow(Some(ConstInt(a - b)), s.pos)
        case _ => None // Return None for invalid operations
      }

    // Handle greater-than comparisons
    case Gt(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstBool(a > b))
        case _ => None // Return None for invalid comparisons
      }

    // Handle greater-than-or-equal comparisons
    case Gte(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstBool(a >= b))
        case _ => None // Return None for invalid comparisons
      }

    // Handle less-than comparisons
    case Lt(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstBool(a < b))
        case _ => None // Return None for invalid comparisons
      }

    // Handle less-than-or-equal comparisons
    case Lte(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstBool(a <= b))
        case _ => None // Return None for invalid comparisons
      }

    // Handle equality comparisons
    case Eq(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstBool(a == b))
        case _ => None // Return None for invalid comparisons
      }

    // Handle inequality comparisons
    case Neq(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstBool(a != b))
        case _ => None // Return None for invalid comparisons
      }

    // Handle logical AND
    case And(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstBool(a)), Some(ConstBool(b))) => Some(ConstBool(a && b))
        case _ => None // Return None for invalid operations
      }

    // Handle logical OR
    case Or(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstBool(a)), Some(ConstBool(b))) => Some(ConstBool(a || b))
        case _ => None // Return None for invalid operations
      }

    // Handle bitwise AND
    case BAnd(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstInt(a & b))
        case _ => None // Return None for invalid operations
      }

    // Handle bitwise OR
    case BOr(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstInt(a | b))
        case _ => None // Return None for invalid operations
      }

    // Handle bitwise XOR
    case BXor(x, y) =>
      (eval(x), eval(y)) match {
        case (Some(ConstInt(a)), Some(ConstInt(b))) => Some(ConstInt(a ^ b))
        case _ => None // Return None for invalid operations
      }

    // Handle bitwise NOT
    case BNot(x) =>
      eval(x) match {
        case (Some(ConstInt(a))) =>
          Some(ConstInt(~a)) // Return inverted integer value
        case _ => None // Return None for invalid operations
      }

    // Catch-all for unsupported or unrecognized expressions
    case _ => None
  }

  // Helper function to extract the qualified name from an Lvalue
  def getIdentFromLvalue(lv: Lvalue): QualifiedName = lv match {
    case LvalueIdent(Ident(QualName(qn))) =>
      qn // Directly return the qualified name for an identifier
    case LvalueArrayElem(ArrayElem(Ident(QualName(qn)), _)) =>
      qn // Return qualified name for array elements
    case LvaluePairElem(Fst(lv)) =>
      getIdentFromLvalue(lv) // Recursively get from first pair element
    case LvaluePairElem(Snd(lv)) =>
      getIdentFromLvalue(lv) // Recursively get from second pair element
    case _ =>
      throw IllegalStateException(
        "Should not get here"
      ) // Error handling for unexpected cases
  }

  // Helper function to extract the list of positions from a pair element
  def getPeList(lv: Lvalue): List[PEE] = lv match {
    case LvaluePairElem(Fst(lv)) =>
      PEE.FST :: getPeList(lv) // Append FST to position list
    case LvaluePairElem(Snd(lv)) =>
      PEE.SND :: getPeList(lv) // Append SND to position list
    case _ => Nil // Base case, return an empty list
  }

  // Checks for overflow on integer values during arithmetic operations
  def checkOverflow(
      value: Option[ConstInt],
      pos: (Int, Int)
  ): Option[ConstInt] = {
    value match {
      case Some(ConstInt(v)) if (v < MIN_INT || v > MAX_INT) =>
        ErrorHandler.reportWarning(
          OverflowWarning(pos)
        ) // Report overflow warning if value is out of bounds
        None // Return None to indicate overflow
      case o => o // Return the original value if valid
    }
  }
}
