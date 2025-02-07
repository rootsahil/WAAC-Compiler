package wacc

sealed abstract class SemType 
case object ? extends SemType
case object NoReturnValue extends SemType
case object AnyPairType extends SemType
enum KnownType extends SemType {
  case Int
  case Bool
  case Char
  case String
  case Array(ty: SemType, dim: Int)
  case Pair(typ1: SemType, typ2: SemType)
}

def mapToSem(tpe: Option[Type]): SemType = tpe match {
  case Some(IntType)=> KnownType.Int
  case Some(BoolType) => KnownType.Bool
  case Some(CharType) => KnownType.Char
  case Some(StringType) => KnownType.String
  case Some(ArrayType(t, dim)) => KnownType.Array(mapToSem(Some(t)), dim)
  case Some(PairType(t1, t2)) => KnownType.Pair(pairMapToSem(Some(t1)), pairMapToSem(Some(t2)))
  case None => ?
}

def pairMapToSem(tpe: Option[PairElemType]): SemType = tpe match {
  case Some(IntType)=> KnownType.Int
  case Some(BoolType) => KnownType.Bool
  case Some(CharType) => KnownType.Char
  case Some(StringType) => KnownType.String
  case Some(ArrayType(t, dim)) => KnownType.Array(mapToSem(Some(t)), dim)
  case _ => KnownType.Pair(AnyPairType, AnyPairType)
}

def weaken(source: SemType, target: SemType): Option[SemType] = 
  (source, target) match {

    case (s, t) if s == t => Some(t)

    case (KnownType.Array(srcElem, dim), KnownType.Array(tgtElem, _)) =>
      weaken(srcElem, tgtElem).map(weakenedElem => KnownType.Array(weakenedElem, dim))

    case (KnownType.Array(KnownType.Char, 1), KnownType.String) =>
      Some(KnownType.String)

    // Pair[A,B] -> Pair[C,D] if A->C and B->D
    case (KnownType.Pair(srcFst, srcSnd), KnownType.Pair(tgtFst, tgtSnd)) =>
      for {
        weakenedFst <- weaken(srcFst, tgtFst)
        weakenedSnd <- weaken(srcSnd, tgtSnd)
      } yield KnownType.Pair(weakenedFst, weakenedSnd)

    // Any type can be treated as '?'
    case (_, `?`) => Some(`?`)

    // '?' can ONLY be used where any type is allowed
    case (`?`, _) => None // Can't treat unknown as concrete type

    // No other implicit conversions allowed
    case _ => None
  }

def unifyLCA(t1: SemType, t2: SemType): Option[SemType] = {
  // Fast path for identical types
  if (t1 == t2) Some(t1)
  
  else {
    // Try both directions of weakening
    weaken(t1, t2).orElse(weaken(t2, t1)) match {
      case Some(commonTy) => Some(commonTy) // Found via subtyping
      
      case None =>
        // No direct subtyping - try structural unification
        (t1, t2) match {
          // For arrays, unify element types
          case (KnownType.Array(e1, dim), KnownType.Array(e2, _)) =>
            unifyLCA(e1, e2).map(weakenedElem => KnownType.Array(weakenedElem, dim))
            
          // For pairs, unify components
          case (KnownType.Pair(t1a, t1b), KnownType.Pair(t2a, t2b)) =>
            for {
              a <- unifyLCA(t1a, t2a)
              b <- unifyLCA(t1b, t2b)
            } yield KnownType.Pair(a, b)
            
          // Default: use '?' as fallback (top type)
          case _ => Some(`?`)
        }
    }
  }
}


  