package wacc

// Define the types of constraints that can be applied to types
enum Constraint {
    case Is(expectedType: SemType)       
    case IsArray                         
    case IsPair                          
    case IsIntOrChar                    
    case IsFreeable                      
    case IsAErasedPair                  
    case IsAnyPairType                  
}

object Constraint {
    // Define unconstrained types for general usage
    val Unconstrained = Is(?)
    val UnconstrainedReturn = Is(NoReturnValue)
}

val ONE_D: Int = 1

// Extension method for type unification
extension (ty: SemType) def ~(refTy: SemType): Option[SemType] = (ty, refTy) match
    case (?, refTy)                 => Some(refTy) 
    case (ty, ?)                    => Some(ty) 
    case (KnownType.Array(KnownType.Char, ONE_D), KnownType.String) => Some(KnownType.String) 
    case (KnownType.Array(ty, dim), KnownType.Array(refTy, _))  => (ty ~ refTy).map(r => KnownType.Array(r, dim)) 
    case (KnownType.Pair(a1, b1), KnownType.Pair(a2, b2)) =>
      for {
        ua <- (a1 ~ a2) 
        ub <- (b1 ~ b2) 
      } yield KnownType.Pair(ua, ub) 
    case (AnyPairType, p) => Some(p) 
    case (p, AnyPairType) => Some(p) 
    case (NoReturnValue, p) => Some(p) 
    case (ty, refTy) if ty == refTy => Some(ty) 
    case _                          => None 

// Extension method to check if a type satisfies a given constraint
extension (ty: SemType) def satisfies(c: Constraint): Option[SemType] = (ty, c) match {
    case (ty, Constraint.Is(expected)) => (ty ~ expected) 
    case (ty, Constraint.Unconstrained) => Some(ty) 
    case (NoReturnValue, Constraint.UnconstrainedReturn) => Some(NoReturnValue) 
    case (_, Constraint.UnconstrainedReturn) => None 
    case (?, _) => Some(?) 
    case (kty@KnownType.Pair(AnyPairType, AnyPairType), Constraint.IsAErasedPair) => Some(kty) 
    case (kty@KnownType.Pair(_, AnyPairType), Constraint.IsAErasedPair) => Some(kty) 
    case (kty@KnownType.Pair(AnyPairType, _), Constraint.IsAErasedPair) => Some(kty) 
    case (_, Constraint.IsAErasedPair) => None 
    case (kty@AnyPairType, Constraint.IsAnyPairType) => Some(kty) 
    case (_, Constraint.IsAnyPairType) => None 
    case (KnownType.Array(_, _), Constraint.IsArray) => Some(ty) 
    case (_, Constraint.IsArray) => None 
    case (kty@(KnownType.Pair(_, _)), Constraint.IsPair) => Some(kty) 
    case (_, Constraint.IsPair) => None 
    case (kty@(KnownType.Int | KnownType.Char), Constraint.IsIntOrChar) => Some(kty) 
    case (_, Constraint.IsIntOrChar) => None 
    case (kty@(KnownType.Array(_, _) | KnownType.Pair(_,_)), Constraint.IsFreeable) => Some(kty) 
    case (_, Constraint.IsFreeable) => None 
    case _ => None 
}

def getInnerType(elemType: SemType): SemType = elemType match {
  case KnownType.Array(ty, _) => getInnerType(ty)
  case t => t
}