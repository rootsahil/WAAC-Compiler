package wacc

var moveNext = false

/**
 * A pass that detects known constant values for IRTemp
 * and replaces instructions accordingly (constant folding).
 */
def localConstantFold(cfg: ControlFlowGraph): (ControlFlowGraph, Boolean) = {
  val newNodes = cfg.nodes.map { node =>
    // Track known constants in this block
    var constMap = Map[IRTemp, Option[BigInt | Boolean]]()

    // Rewrite instructions
    val newInstrs = node.block.instructions.map {
      // (1) Assign a known integer
      case IRAssign(t, IRInt(n)) =>
        constMap = constMap + (t -> Some(n))
        IRAssign(t, IRInt(n))

      // (2) Assign a known boolean
      case IRAssign(t, IRBool(b)) =>
        constMap = constMap + (t -> Some(b))
        IRAssign(t, IRBool(b))

      // (3) Fold binary op with two integer literals
      case IRAssign(t, ibo @ IRBinOp(op, IRInt(a), IRInt(b))) if canFold(op) =>
        val result = foldBinary(op, Some(a), Some(b))
        constMap = constMap + (t -> result)
        IRAssign(t, toIRBoolOrInt(result).getOrElse(ibo))

      // (4) Fold binary op if both operands are known temps
      case IRAssign(t, ibo @ IRBinOp(op, leftT@IRTemp(_), rightT@IRTemp(_)))
        if constMap.contains(leftT) && constMap.contains(rightT) =>
        val leftVal  = constMap(leftT)
        val rightVal = constMap(rightT)
        val result = foldBinary(op, leftVal, rightVal)
        constMap = constMap + (t -> result)
        IRAssign(t, toIRBoolOrInt(result).getOrElse(ibo))

      // NEW CASE: Left is a temp with known value, right is a literal
      case IRAssign(t, ibo@ IRBinOp(op, leftT@IRTemp(_), rightLit))
        if constMap.contains(leftT) && canFold(op) =>
         println(s"$t, $ibo")
        val leftVal = constMap(leftT)
        val rightVal = rightLit match {
          case IRInt(n) => Some(n)
          case IRBool(b) => Some(b)
          case _ => throw new RuntimeException("Unexpected literal type")
        }
        println(s"$leftVal, $rightVal")
        val result = foldBinary(op, leftVal, rightVal)
        println(s"result: $result")
        constMap = constMap + (t -> result)
        IRAssign(t, toIRBoolOrInt(result).getOrElse(ibo))

      // NEW CASE: Right is a temp with known value, left is a literal
      case IRAssign(t, ibo @ IRBinOp(op, leftLit, rightT@IRTemp(_)))
        if constMap.contains(rightT) && canFold(op) =>
        val leftVal = leftLit match {
          case IRInt(n) => Some(n)
          case IRBool(b) => Some(b)
          case _ => throw new RuntimeException("Unexpected literal type")
        }
        val rightVal = constMap(rightT)
        val result = foldBinary(op, leftVal, rightVal)
        constMap = constMap + (t -> result)
        IRAssign(t, toIRBoolOrInt(result).getOrElse(ibo))

      // (5) If we jump on a temp that is known to be a boolean
      case IRJumpTrue(cond, label) =>
        cond match {
          case x @ IRTemp(_) if constMap.contains(x) =>
            val boolVal = constMap(x).get.asInstanceOf[Boolean]
            IRJumpTrue(IRBool(boolVal), label)
          case _ => IRJumpTrue(cond, label)
        }

      case IRAssignment(t : IRTemp, t2 : IRTemp) =>
        println(s"in this case with $t, $t2, $constMap")
        val result = constMap.get(t2).getOrElse(None)
        constMap = constMap + (t -> result)
        IRAssignment(t, toIRBoolOrInt(result).getOrElse(t2))

      // (1) Assign a known integer
      case IRAssignment(t : IRTemp, IRInt(n)) =>
        constMap = constMap + (t -> Some(n))
        IRAssignment(t, IRInt(n))

      // (2) Assign a known boolean
      case IRAssignment(t : IRTemp, IRBool(b)) =>
        constMap = constMap + (t -> Some(b))
        IRAssignment(t, IRBool(b))

      // (3) Fold binary op with two integer literals
      case IRAssignment(t : IRTemp, ibo @ IRBinOp(op, IRInt(a), IRInt(b))) if canFold(op) =>
        val result = foldBinary(op, Some(a), Some(b))
        constMap = constMap + (t -> result)
        IRAssignment(t, toIRBoolOrInt(result).getOrElse(ibo))

      // (4) Fold binary op if both operands are known temps
      case IRAssignment(t : IRTemp, ibo @ IRBinOp(op, leftT@IRTemp(_), rightT@IRTemp(_)))
        if constMap.contains(leftT) && constMap.contains(rightT) =>
        val leftVal  = constMap(leftT)
        val rightVal = constMap(rightT)
        val result = foldBinary(op, leftVal, rightVal)
        constMap = constMap + (t -> result)
        IRAssignment(t, toIRBoolOrInt(result).getOrElse(ibo))

      // NEW CASE: Left is a temp with known value, right is a literal
      case IRAssignment(t : IRTemp, ibo@ IRBinOp(op, leftT@IRTemp(_), rightLit))
        if constMap.contains(leftT) && canFold(op) =>
         println(s"$t, $ibo")
        val leftVal = constMap(leftT)
        val rightVal = rightLit match {
          case IRInt(n) => Some(n)
          case IRBool(b) => Some(b)
          case _ => throw new RuntimeException("Unexpected literal type")
        }
        println(s"$leftVal, $rightVal")
        val result = foldBinary(op, leftVal, rightVal)
        println(s"result: $result")
        constMap = constMap + (t -> result)
        IRAssignment(t, toIRBoolOrInt(result).getOrElse(ibo))

      // NEW CASE: Right is a temp with known value, left is a literal
      case IRAssignment(t : IRTemp, ibo @ IRBinOp(op, leftLit, rightT@IRTemp(_)))
        if constMap.contains(rightT) && canFold(op) =>
        val leftVal = leftLit match {
          case IRInt(n) => Some(n)
          case IRBool(b) => Some(b)
          case _ => throw new RuntimeException("Unexpected literal type")
        }
        val rightVal = constMap(rightT)
        val result = foldBinary(op, leftVal, rightVal)
        constMap = constMap + (t -> result)
        IRAssignment(t, toIRBoolOrInt(result).getOrElse(ibo))

      // Default
      case other => other
    }

    // Return a new node with updated instructions
    node.copy(block = node.block.copy(instructions = newInstrs))
  }

  // Build a new CFG with updated nodes
  (cfg.copy(nodes = newNodes), moveNext)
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
def foldBinary(op: IROp, left: Option[BigInt | Boolean], right: Option[BigInt | Boolean]): Option[BigInt | Boolean] = {
  (left, right) match {
    case (Some(l: BigInt), Some(r: BigInt)) => op match {
      case IROp.Add  => if inRange(l + r) then Some(l + r) else {
        moveNext = true
        None
      }
      case IROp.Sub  => if inRange (l - r) then Some(l - r) else {
        moveNext = true
        None
      } 
      case IROp.Mul  => if inRange(l * r) then Some(l * r) else {
        moveNext = true
        None 
      }
      case IROp.Div  => 
        if (r == 0) {
          moveNext = true 
          None 
        }
        else Some(l / r)  // Avoid divide-by-zero
      case IROp.Mod  => 
        if (r == 0) {
          moveNext = true
          None 
        }
        else Some(l % r) 
      case IROp.Gt   => Some(l > r)
      case IROp.Gte  => Some(l >= r)
      case IROp.Lt   => Some(l < r)
      case IROp.Lte  => Some(l <= r)
      case IROp.Eq   => Some(l == r)
      case IROp.Neq  => Some(l != r)
      case _ => throw new RuntimeException(s"Unsupported op $op on BigInt")
    }

    case (Some(l: Boolean), Some(r: Boolean)) => op match {
      case IROp.And => Some(l && r)
      case IROp.Or  => Some(l || r)
      case IROp.Eq  => Some(l == r)
      case IROp.Neq => Some(l != r)
      case _ => throw new RuntimeException(s"Unsupported op $op on Boolean")
    }

    case _ => 
      moveNext = true 
      None
  }
}

/**
 * Convert a BigInt|Boolean to an IRInt or IRBool
 */
def toIRBoolOrInt(value: Option[BigInt | Boolean]): Option[Operand] = value match {
  case Some(b: Boolean) => Some(IRBool(b))
  case Some(n: BigInt)  => Some(IRInt(n))
  case None => None
}

def inRange(value: BigInt) = value >= MIN_INT && value <= MAX_INT

