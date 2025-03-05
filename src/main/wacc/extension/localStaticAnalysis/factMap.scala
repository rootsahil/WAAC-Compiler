package wacc

sealed trait ValueInfo
case class ConstInt(value: BigInt) extends ValueInfo
case class ArrayInfo(size: Int) extends ValueInfo
case object NullValue extends ValueInfo
case object Unknown extends ValueInfo  // If we don’t know the value at compile-time

case class VariableInfo(
  defined: Boolean,    // Has this variable been assigned a value?
  used: Boolean,       // Has this variable been used?
  value: Option[ValueInfo]  // Known constant value (if any)
)

type FactMap = Map[QualName, VariableInfo]