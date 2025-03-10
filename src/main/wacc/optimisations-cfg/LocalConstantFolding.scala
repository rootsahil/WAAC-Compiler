package wacc

// Constant Folding Pass: Propagate constant values through the CFG.
def localConstantFold(cfg: ControlFlowGraph): ControlFlowGraph = {
  val newNodes = cfg.nodes.map { node =>
    // A map to track constants: keys are IRTemp, values are either BigInt or Boolean.
    var constMap = Map[IRTemp, BigInt | Boolean]()

    // Process each instruction in the block.
    val newInstrs = node.block.instructions.map {
      // Case 1: Assignment of an integer constant.
      case IRAssign(t, IRInt(n)) =>
        constMap = constMap + (t -> n)
        IRAssign(t, IRInt(n))

      // Case 2: Assignment of a boolean constant.
      case IRAssign(t, IRBool(b)) =>
        constMap = constMap + (t -> b)
        IRAssign(t, IRBool(b))

      // Case 3: Binary operation where both operands are integer constants.
      case IRAssign(t, IRBinOp(op, IRInt(a), IRInt(b))) if canFold(op) =>
        val result = foldBinary(op, a, b)
        constMap = constMap + (t -> result)
        IRAssign(t, toIRBoolOrInt(result))

      // Case 4: Binary operation where both operands come from temps that have known constants.
      case IRAssign(t, IRBinOp(op, leftT @ IRTemp(_), rightT @ IRTemp(_)))
          if constMap.contains(leftT) && constMap.contains(rightT) =>
            val leftVal  = constMap(leftT)
            val rightVal = constMap(rightT)
            val result = foldBinary(op, leftVal, rightVal)
            constMap = constMap + (t -> result)
            IRAssign(t, toIRBoolOrInt(result))

      // Case 5: For a conditional jump, if the condition is stored in a temp with a known boolean, replace it.
      case IRJumpTrue(cond, label) =>
        cond match {
          case x @ IRTemp(_) if constMap.contains(x) =>
            val boolVal = constMap(x).asInstanceOf[Boolean]
            IRJumpTrue(IRBool(boolVal), label)
          case _ => IRJumpTrue(cond, label)
        }

      // Default: keep the instruction unchanged.
      case other => other
    }
    node.copy(block = node.block.copy(instructions = newInstrs))
  }
  cfg.copy(nodes = newNodes)
}

// Helper function: Determine if an operator can be folded.
def canFold(op: IROp): Boolean = op match {
  case IROp.Add | IROp.Sub | IROp.Mul | IROp.Div | IROp.Mod |
       IROp.Gt  | IROp.Gte | IROp.Lt  | IROp.Lte | IROp.Eq | IROp.Neq |
       IROp.And | IROp.Or  => true
  case _ => false
}

// Helper function: Perform constant folding on binary operations.
// This uses pattern matching on the union type (BigInt | Boolean) to ensure correct types.
def foldBinary(op: IROp, left: BigInt | Boolean, right: BigInt | Boolean): BigInt | Boolean = (left, right) match {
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
    case _ => throw new RuntimeException(s"Operation $op not defined on integers")
  }
  case (l: Boolean, r: Boolean) => op match {
    case IROp.And  => l && r
    case IROp.Or   => l || r
    case IROp.Eq   => l == r
    case IROp.Neq  => l != r
    case _ => throw new RuntimeException(s"Operation $op not defined on booleans")
  } 
  case _ => throw new RuntimeException("Mismatched operand types in constant folding")
}

// Helper function: Convert a value to an IRBool or IRInt.
def toIRBoolOrInt(value: BigInt | Boolean): Operand = value match {
  case b: Boolean => IRBool(b)
  case n: BigInt  => IRInt(n)
}
