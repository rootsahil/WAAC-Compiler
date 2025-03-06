package wacc

import scala.collection.mutable

sealed trait ValueInfo
case class ConstInt(value: BigInt) extends ValueInfo
case class ConstBool(value: Boolean) extends ValueInfo
case class ConstChar(value: Char) extends ValueInfo
case class ArrayInfo(size: Int) extends ValueInfo
case object NullValue extends ValueInfo

case class VariableInfo(
  used: Boolean,       // Has this variable been used?
  declaredPos: (Int, Int),
  value: Option[ValueInfo]  // Known constant value (if any)
)

object FactMap {
  private val factMap: mutable.Map[QualifiedName, VariableInfo] = mutable.Map()

  def addFact(qn: QualifiedName, vi: VariableInfo) = {
    factMap += (qn -> vi)
  }

  def isUsed(qn: QualifiedName): Option[Boolean] = factMap.get(qn).map(_.used)

  def lookUpValue(qn: QualifiedName): Option[ValueInfo] = factMap.get(qn).flatMap(_.value)

  def setUsed(qn: QualifiedName): Unit =
    factMap.get(qn).foreach(vi => factMap.update(qn, vi.copy(used = true)))

  def removeValue(qn: QualifiedName): Unit =
    factMap.get(qn).foreach(vi => factMap.update(qn, vi.copy(value = None)))

  def updateValue(qn: QualifiedName, newVal: Option[ValueInfo]): Unit =
    factMap.get(qn).foreach(vi => factMap.update(qn, vi.copy(value = newVal)))

  def generateUnusedWarnings(): Unit = {
    factMap.foreach { case (qn, vi) =>
      if (!vi.used) {
        ErrorHandler.reportWarning(UnusedVariableWarning(qn, vi.declaredPos))
      }
    }
  }

  def printFactMap(): Unit = {
  factMap.foreach { case (qn, vi) =>
    val valueStr = vi.value match {
      case Some(ConstInt(value)) => s"ConstInt($value)"
      case Some(ConstBool(value)) => s"ConstBool($value)"
      case Some(ConstChar(value)) => s"ConstChar($value)"
      case Some(ArrayInfo(size)) => s"ArrayInfo($size)"
      case Some(NullValue) => "NullValue"
      case None => "None"
    }

    println(s"QualifiedName: $qn, Used: ${vi.used}, Value: $valueStr")
  }
}

}