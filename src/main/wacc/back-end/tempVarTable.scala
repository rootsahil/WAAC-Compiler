package wacc

import scala.collection.mutable

case class TempInfo(temp: IRTemp, offset: Int)

object TempVarGenerator {
  private var tempCounter: Int = 0

  def newTemp(): IRTemp = {
    tempCounter += 1
    IRTemp(tempCounter)
  }
}

class TempVarTable {
  private val table: mutable.Map[QualifiedName, TempInfo] = mutable.Map()
  private var offset = 0

  def addTemp(varName: QualifiedName): IRTemp = {
    val tempVar = TempVarGenerator.newTemp()
    offset -= 8 
    val tempInfo = TempInfo(tempVar, offset)
    table(varName) = tempInfo
    tempVar
  }

  def addAnonymousTemp(): IRTemp = {
    val tempVar = TempVarGenerator.newTemp()
    offset -= 8
    val info = TempInfo(tempVar, offset)
    table(-tempVar.id) = info
    tempVar
  }

  def getTemp(varName: QualifiedName): Option[IRTemp] =
    table.get(varName).map(_.temp)
}

  // Label generator
  private var labelCounter = 0
  private def genLabelName(prefix: String): IRLabel = {
    labelCounter += 1
    val labelName = s"${prefix}_$labelCounter"
    IRLabel(labelName)
  }

