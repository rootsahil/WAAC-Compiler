package wacc

/**
 * A pass that detects known constant values for IRTemp
 * and replaces instructions accordingly (constant folding).
 */
def localConstantFold(cfg: ControlFlowGraph): ControlFlowGraph = {
  val newNodes = cfg.nodes.map { node =>
    // Track known constants in this block
    var constMap = Map[IRTemp, BigInt | Boolean]()

    // Rewrite instructions
    val newInstrs = node.block.instructions.map {
      // (1) Assign a known integer
      case IRAssign(t, IRInt(n)) =>
        constMap = constMap + (t -> n)
        IRAssign(t, IRInt(n))

      // (2) Assign a known boolean
      case IRAssign(t, IRBool(b)) =>
        constMap = constMap + (t -> b)
        IRAssign(t, IRBool(b))

      // (3) Fold binary op with two integer literals
      case IRAssign(t, IRBinOp(op, IRInt(a), IRInt(b))) if canFold(op) =>
        val result = foldBinary(op, a, b)
        constMap = constMap + (t -> result)
        IRAssign(t, toIRBoolOrInt(result))

      // (4) Fold binary op if both operands are known temps
      case IRAssign(t, IRBinOp(op, leftT@IRTemp(_), rightT@IRTemp(_)))
        if constMap.contains(leftT) && constMap.contains(rightT) =>
        val leftVal  = constMap(leftT)
        val rightVal = constMap(rightT)
        val result = foldBinary(op, leftVal, rightVal)
        constMap = constMap + (t -> result)
        IRAssign(t, toIRBoolOrInt(result))

      // NEW CASE: Left is a temp with known value, right is a literal
      case IRAssign(t, IRBinOp(op, leftT@IRTemp(_), rightLit))
        if constMap.contains(leftT) && canFold(op) =>
        val leftVal = constMap(leftT)
        val rightVal = rightLit match {
          case IRInt(n) => n
          case IRBool(b) => b
          case _ => throw new RuntimeException("Unexpected literal type")
        }
        val result = foldBinary(op, leftVal, rightVal)
        constMap = constMap + (t -> result)
        IRAssign(t, toIRBoolOrInt(result))

      // NEW CASE: Right is a temp with known value, left is a literal
      case IRAssign(t, IRBinOp(op, leftLit, rightT@IRTemp(_)))
        if constMap.contains(rightT) && canFold(op) =>
        val leftVal = leftLit match {
          case IRInt(n) => n
          case IRBool(b) => b
          case _ => throw new RuntimeException("Unexpected literal type")
        }
        val rightVal = constMap(rightT)
        val result = foldBinary(op, leftVal, rightVal)
        constMap = constMap + (t -> result)
        IRAssign(t, toIRBoolOrInt(result))

      // (5) If we jump on a temp that is known to be a boolean
      case IRJumpTrue(cond, label) =>
        cond match {
          case x @ IRTemp(_) if constMap.contains(x) =>
            val boolVal = constMap(x).asInstanceOf[Boolean]
            IRJumpTrue(IRBool(boolVal), label)
          case _ => IRJumpTrue(cond, label)
        }

      // Default
      case other => other
    }

    // Return a new node with updated instructions
    node.copy(block = node.block.copy(instructions = newInstrs))
  }

  // Build a new CFG with updated nodes
  cfg.copy(nodes = newNodes)
}

// Decide which operations to fold
def canFold(op: IROp): Boolean = op match {
  case IROp.Add | IROp.Sub | IROp.Mul | IROp.Div | IROp.Mod |
       IROp.Gt  | IROp.Gte | IROp.Lt  | IROp.Lte | IROp.Eq | IROp.Neq |
       IROp.And | IROp.Or  => true
  case _ => false
}

/**
 * Perform binary op on two known values (BigInt or Boolean).
 */
def foldBinary(op: IROp, left: BigInt | Boolean, right: BigInt | Boolean): BigInt | Boolean = {
  (left, right) match {
    case (l: BigInt, r: BigInt) => op match {
      case IROp.Add  => l + r
      case IROp.Sub  => l - r
      case IROp.Mul  => l * r
      case IROp.Div  => if (r == 0) l else l / r  // Avoid divide-by-zero
      case IROp.Mod  => l % r
      case IROp.Gt   => l > r
      case IROp.Gte  => l >= r
      case IROp.Lt   => l < r
      case IROp.Lte  => l <= r
      case IROp.Eq   => l == r
      case IROp.Neq  => l != r
      case _ => throw new RuntimeException(s"Unsupported op $op on BigInt")
    }

    case (l: Boolean, r: Boolean) => op match {
      case IROp.And => l && r
      case IROp.Or  => l || r
      case IROp.Eq  => l == r
      case IROp.Neq => l != r
      case _ => throw new RuntimeException(s"Unsupported op $op on Boolean")
    }

    case _ => throw new RuntimeException("Type mismatch in foldBinary")
  }
}

/**
 * Convert a BigInt|Boolean to an IRInt or IRBool
 */
def toIRBoolOrInt(value: BigInt | Boolean): Operand = value match {
  case b: Boolean => IRBool(b)
  case n: BigInt  => IRInt(n)
}

