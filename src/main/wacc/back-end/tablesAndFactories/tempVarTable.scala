package wacc

import scala.collection.mutable

case class TempInfo(temp: Option[QualifiedName], offset: Int, typ: SemType)

object TempVarGenerator {
  private var tempCounter: Int = COUNT_INIT

  def newTemp(): Int = {
    tempCounter += 1
    tempCounter
  }
}

class TempVarTable(startOffset: Option[Int] = None) {
  private val table: mutable.Map[Int, TempInfo] = mutable.Map()
  private var offset = startOffset match {
    case Some(n) => n
    case None    => EIGHT_BYTES_OFFSET
  }

  def addTemp(varName: QualifiedName): IRTemp = {
    lookupQualifiedName(varName) match {
      case Some(irTemp) => irTemp
      case None =>
        val tempVar = TempVarGenerator.newTemp()
        offset -= 8
        val tempInfo = TempInfo(
          Some(varName),
          offset,
          SymbolTable.lookUpVar(varName) match {
            case Some(typ) => typ
            case None =>
              val (_, tp, _) = SymbolTable.lookUpFunc(varName).get
              tp
          }
        )
        table(tempVar) = tempInfo
        IRTemp(tempVar)
    }
  }

  def addAnonymousTemp(typ: SemType): IRTemp = {
    val tempVar = TempVarGenerator.newTemp()
    offset -= 8
    // if typ == KnownType.Int then
    //   offset -= 4
    // else
    //   offset -= 8
    val info = TempInfo(None, offset, typ)
    table(tempVar) = info
    IRTemp(tempVar)
  }

  def lookupQualifiedName(varName: QualifiedName): Option[IRTemp] = {
    table.collectFirst {
      case (tempId, TempInfo(Some(name), _, _)) if name == varName =>
        IRTemp(tempId)
    }
  }

  def lookupType(tempAtom: IRAtom): Option[SemType] = {
    tempAtom match {
      case IRTemp(id) => table.get(id).map(_.typ)
      case _          => None
    }
  }

  def getOffset(tempId: Int): Int = {
    table
      .get(tempId)
      .map(_.offset)
      .getOrElse(
        throw new RuntimeException(s"Temporary variable $tempId not found")
      )
  }

  def getOffsetFromTemp(temp: IRTemp): Int = {
    getOffset(temp.id)
  }
  def getStackSize(): Int = {
    if (offset % SIXTEEN_BYTES == ZERO_OFFSET) offset
    else (offset - EIGHT_BYTES)
  }

  def updateTempType(atom: IRAtom, newType: SemType): Unit = atom match {
    case temp: IRTemp =>
      table.get(temp.id) match {
        case Some(tempInfo) =>
          table.update(temp.id, tempInfo.copy(typ = newType))
        case None =>
          throw new RuntimeException(s"Temporary variable ${temp.id} not found")
      }
    case _ =>
  }
  // if the target temp has ? type, update it with the type of sourceTemp
  // used in assignments and vardecl while the type might be tied to the lhs
  def unifyTempType(source: IRAtom, target: IRAtom): Unit =
    (source, target) match {
      case (sourceTemp: IRTemp, targetTemp: IRTemp) =>
        (table.get(sourceTemp.id), table.get(targetTemp.id)) match {
          case (Some(sourceInfo), Some(targetInfo)) =>
            if (targetInfo.typ == ? || targetInfo.typ == AnyPairType) {
              table.update(targetTemp.id, targetInfo.copy(typ = sourceInfo.typ))
            }
          case (None, _) =>
            throw new RuntimeException(
              s"Source temporary variable ${sourceTemp.id} not found"
            )
          case (_, None) =>
            throw new RuntimeException(
              s"Target temporary variable ${targetTemp.id} not found"
            )
        }
      case _ =>
    }

  def printTable() = {
    println(s"TABLE:")
    table.foreach {
      case (tn, TempInfo(Some(qn), off, typ)) =>
        println(s"entry: temp $tn -> $qn, $off, $typ")
      case (tn, TempInfo(None, off, typ)) =>
        println(s"entry: $tn -> anon, $off, $typ")
    }
  }
  def cleanTable(unusedTemps: Set[Int]): Unit = {
  
  // Filter out unused temps
  val cleanedTable = table.filter {
    case (tempId, _) => !(unusedTemps.contains(tempId))
  }

  // Recalculate offsets and rebuild the table
  var currentOffset = startOffset match {
    case Some(n) => n
    case None    => OFFSET_SIXTEEN
  }
  val rebuiltTable = mutable.Map[Int, TempInfo]()

  cleanedTable.toList.sortBy(_._1).foreach {
    case (tempId, TempInfo(name, _, typ)) =>
      rebuiltTable(tempId) = TempInfo(name, currentOffset, typ)
      currentOffset -= 8 
  }

  // Update the internal table and offset
  table.clear()
  table ++= rebuiltTable
  offset = currentOffset
}

  def cleanTableWithUsedTemps(usedTemps: Set[Int]): Unit = {
  
    // Filter out unused temps
    val cleanedTable = table.filter {
      case (tempId, _) => (usedTemps.contains(tempId))
    }

    // Recalculate offsets and rebuild the table
    var currentOffset = startOffset match {
      case Some(n) => n
      case None    => OFFSET_SIXTEEN
    }
    val rebuiltTable = mutable.Map[Int, TempInfo]()

    cleanedTable.toList.sortBy(_._1).foreach {
      case (tempId, TempInfo(name, _, typ)) =>
        rebuiltTable(tempId) = TempInfo(name, currentOffset, typ)
        currentOffset -= 8 
    }

    // Update the internal table and offset
    table.clear()
    table ++= rebuiltTable
    offset = currentOffset
  }
}

