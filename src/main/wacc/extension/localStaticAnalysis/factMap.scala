package wacc

import scala.collection.mutable

sealed trait ValueInfo
case class ConstInt(value: BigInt) extends ValueInfo
case class ConstBool(value: Boolean) extends ValueInfo
case class ConstChar(value: Char) extends ValueInfo
case class ArrayInfo(length: Int, values: List[Option[ValueInfo]]) extends ValueInfo
case class PairInfo(v1: Option[ValueInfo], v2: Option[ValueInfo]) extends ValueInfo
case object NullValue extends ValueInfo

enum PEE {
  case FST, SND
}

case class VariableInfo(
  used: Boolean,       // Has this variable been used?
  declaredPos: (Int, Int),
  idt: IdentType,
  value: Option[ValueInfo]  // Known constant value (if any)
)

object FactMap {
  private val factMap: mutable.Map[QualifiedName, VariableInfo] = mutable.Map()

  def addFact(qn: QualifiedName, vi: VariableInfo) = {
    if (!factMap.contains(qn)) {
      factMap += (qn -> vi)
    }
  }

  def lookUpValue(qn: QualifiedName): Option[ValueInfo] = factMap.get(qn).flatMap(_.value)

  def setUsed(qn: QualifiedName): Unit =
    factMap.get(qn).foreach(vi => factMap.update(qn, vi.copy(used = true)))

  def removeValue(qn: QualifiedName): Unit =
    factMap.get(qn).foreach(vi => factMap.update(qn, vi.copy(value = None)))

  def updateValue(qn: QualifiedName, newVal: Option[ValueInfo]): Unit =
    factMap.get(qn).foreach(vi => factMap.update(qn, vi.copy(value = newVal)))

  def updateNestedPair(qn: QualifiedName, path: List[PEE], newValue: Option[ValueInfo], pos: (Int, Int)): Unit = {
    def updateHelper(valueInfo: Option[ValueInfo], path: List[PEE], newValue: Option[ValueInfo]): Option[ValueInfo] = valueInfo match {
      case Some(PairInfo(v1, v2)) =>
        path match {
          case PEE.FST :: rest => Some(PairInfo(updateHelper(v1, rest, newValue), v2))
          case PEE.SND :: rest => Some(PairInfo(v1, updateHelper(v2, rest, newValue)))
          case Nil => Some(PairInfo(v1, v2))
        }
      case Some(NullValue) if path.nonEmpty =>
        ErrorHandler.reportWarning(NullPointerWarning(pos))
        None
      case _ =>
        newValue // If we reach a non-pair or an empty slot, we cannot infer it
    }

    factMap.get(qn) match {
      case Some(vi) =>
        updateHelper(vi.value, path, newValue) match {
          case uv @ Some(_) => factMap.update(qn, vi.copy(value = uv)) // Update the map with the new structure
          case None => None
        }
      case None => () // Key not found, do nothing
    }
  }

  def updateArray(qn: QualifiedName, path: List[Option[ValueInfo]], newValue: Option[ValueInfo]): Unit = {
    def updateHelper(valueInfo: Option[ValueInfo], path: List[Option[ValueInfo]]): Option[ValueInfo] = valueInfo match {
      case Some(ArrayInfo(l, values)) =>
        path match {
          case Some(ConstInt(i)) :: rest =>
            Some(ArrayInfo(l, values.updated(i.toInt, updateHelper(values.lift(i.toInt).get, rest))))
          case _           => Some(ArrayInfo(l, values)) // Shouldn't happen, but ensures safety
        }
      case _ => newValue // If we reach a non-pair or an empty slot, replace it
    }

    factMap.get(qn) match {
      case Some(vi) =>
        val updatedValue = updateHelper(vi.value, path)
        factMap.update(qn, vi.copy(value = updatedValue)) // Update the map with the new structure
      case None => () // Key not found, do nothing
    }
  }
      
  def generateUnusedWarnings(): Unit = {
    factMap.foreach { case (qn, vi) =>
      if (!vi.used) {
        ErrorHandler.reportWarning(UnusedSymbolWarning(qn, vi.idt, vi.declaredPos))
      }
    }
  }

  def printFactMap(): Unit = {
  factMap.foreach { case (qn, vi) =>
    val valueStr = vi.value match {
      case Some(ConstInt(value)) => s"ConstInt($value)"
      case Some(ConstBool(value)) => s"ConstBool($value)"
      case Some(ConstChar(value)) => s"ConstChar($value)"
      case Some(ArrayInfo(size, vs)) => s"ArrayInfo($size) values: $vs"
      case Some(PairInfo(v1, v2)) => s"PairInfo ($v1, $v2)"
      case Some(NullValue) => "NullValue"
      case None => "None"
    }

    println(s"QualifiedName: $qn, Used: ${vi.used}, Value: $valueStr")
  }
}

}