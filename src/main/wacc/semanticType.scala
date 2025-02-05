package wacc

sealed abstract class SemType 
case object ? extends SemType
enum KnownType extends SemType {
  case Int
  case Bool
  case Char
  case String
  case Array(ty: SemType)
  case Pair(typ1: SemType, typ2: SemType)
}

def mapToSem(tpe: Option[Type]): SemType = tpe match {
  case Some(IntType)=> KnownType.Int
  case Some(BoolType) => KnownType.Bool
  case Some(CharType) => KnownType.Char
  case Some(StringType) => KnownType.String
  case Some(ArrayType(t)) => KnownType.Array(mapToSem(Some(t)))
  case Some(PairType(t1, t2)) => KnownType.Pair(pairMapToSem(Some(t1)), pairMapToSem(Some(t2)))
  case None => ?
}

def pairMapToSem(tpe: Option[PairElemType]): SemType = tpe match {
  case Some(IntType)=> KnownType.Int
  case Some(BoolType) => KnownType.Bool
  case Some(CharType) => KnownType.Char
  case Some(StringType) => KnownType.String
  case Some(ArrayType(t)) => KnownType.Array(mapToSem(Some(t)))
  case _ => ?
}
