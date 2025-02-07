package wacc

sealed abstract class SemType 
case object ? extends SemType
case object NoReturnValue extends SemType
case object AnyPairType extends SemType
enum KnownType extends SemType {
  // Define the basic types
  case Int
  case Bool
  case Char
  case String
  // Define array types with a type and dimension
  case Array(ty: SemType, dim: Int)
  // Define pair types with two types
  case Pair(typ1: SemType, typ2: SemType)
}

// Function to map parsed types to semantic types
def mapToSem(tpe: Option[Type]): SemType = tpe match {
  case Some(IntType) => KnownType.Int
  case Some(BoolType) => KnownType.Bool
  case Some(CharType) => KnownType.Char
  case Some(StringType) => KnownType.String
  case Some(ArrayType(t, dim)) => KnownType.Array(mapToSem(Some(t)), dim)
  case Some(PairType(t1, t2)) => KnownType.Pair(pairMapToSem(Some(t1)), pairMapToSem(Some(t2)))
  case None => ?
}

// Function to map pair element types to semantic types
def pairMapToSem(tpe: Option[PairElemType]): SemType = tpe match {
  case Some(IntType) => KnownType.Int
  case Some(BoolType) => KnownType.Bool
  case Some(CharType) => KnownType.Char
  case Some(StringType) => KnownType.String
  case Some(ArrayType(t, dim)) => KnownType.Array(mapToSem(Some(t)), dim)
  case _ => KnownType.Pair(AnyPairType, AnyPairType)
}