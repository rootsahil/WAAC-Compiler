package wacc 

sealed abstract class SemType
case object ? extends SemType
case object AnyPair extends SemType
enum KnownType extends SemType {
    case IntTyp
    case BoolTyp
    case CharTyp
    case StringTyp
    case ArrayTyp(typ: SemType)
    case PairTyp(typ1: SemType, typ2: SemType)
}

