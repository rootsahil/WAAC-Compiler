package wacc

import scala.collection.mutable

case class TempInfo(temp: Option[QualifiedName], offset: Int)

object TempVarGenerator {
  private var tempCounter: Int = 0

  def newTemp(): Int = {
    tempCounter += 1
    tempCounter
  }
}

class TempVarTable {
  private val table: mutable.Map[Int, TempInfo] = mutable.Map()
  private var offset = -8

  def addTemp(varName: QualifiedName): IRTemp = {
    val tempVar = TempVarGenerator.newTemp()
    offset -= 8 
    val tempInfo = TempInfo(Some(varName), offset)
    table(tempVar) = tempInfo
    IRTemp(tempVar)
  }

  def addAnonymousTemp(): IRTemp = {
    val tempVar = TempVarGenerator.newTemp()
    offset -= 8
    val info = TempInfo(None, offset)
    table(tempVar) = info
    IRTemp(tempVar)
  }

  def lookupQualifiedName(varName: QualifiedName): Option[IRTemp] = {
    table.collectFirst {
      case (tempId, TempInfo(Some(name), _)) if name == varName => IRTemp(tempId)
    }
  }

  def getOffset(tempId: Int): Int = {
    table.get(tempId).map(_.offset)
      .getOrElse(throw new RuntimeException(s"Temporary variable $tempId not found"))
  }

  def getOffsetFromTemp(temp: IRTemp): Int = {
    getOffset(temp.id)
  }
}

  // Label generator
  private var labelCounter = 0
  private def genLabelName(prefix: String): IRLabel = {
    labelCounter += 1
    val labelName = s"${prefix}_$labelCounter"
    IRLabel(labelName)
  }

