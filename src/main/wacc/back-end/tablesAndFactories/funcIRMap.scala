package wacc

import scala.collection.mutable.Map

case class FuncIRInfo(
    retType: SemType,
    bodyInstr: List[IRInstr],
    bodyTable: TempVarTable,
    paramTable: IRParamTable
)

object FuncIRMap {
  var funcIRMap: Map[IRLabel, FuncIRInfo] = Map()

  def addFuncToIRMap(label: IRLabel, funcIRInfo: FuncIRInfo): Unit = {
    funcIRMap += (label -> funcIRInfo)
  }

  def updateIRFuncMap(label: IRLabel, newBodyInstr: List[IRInstr], newBodyTable: TempVarTable): Unit = {
    funcIRMap.get(label) match {
      case Some(FuncIRInfo(retType, _, _, paramTable)) =>
        // Update only the bodyInstr and bodyTable, keeping retType and paramTable the same
        funcIRMap += (label -> FuncIRInfo(retType, newBodyInstr, newBodyTable, paramTable))
      case None =>
        throw new NoSuchElementException(s"Function with label $label does not exist in the IR map.")
    }
  }

  def cleanAndUpdateFuncIRMap(keepLabels: Set[IRLabel], usedTempIds: Set[Int]): Unit = {
    funcIRMap = funcIRMap.collect {
      case (label, FuncIRInfo(retType, bodyInstr, bodyTable, paramTable)) if keepLabels.contains(label) =>
        // Clean the TempVarTable using the provided usedTempIds
        bodyTable.cleanTable(usedTempIds)
        label -> FuncIRInfo(retType, bodyInstr, bodyTable, paramTable)
    }
  }

  def lookUp(nameLab: IRLabel): FuncIRInfo = funcIRMap(nameLab)

  def lookUpRetType(nameLab: IRLabel): SemType = {
    val FuncIRInfo(retType, _, _, _) = funcIRMap(nameLab)
    retType
  }

  def lookUpBodyInstr(nameLab: IRLabel): List[IRInstr] = {
    val FuncIRInfo(_, bodyInstr, _, _) = funcIRMap(nameLab)
    bodyInstr
  }

  def lookUpBodyTable(nameLab: IRLabel): TempVarTable = {
    val FuncIRInfo(_, _, bodyTable, _) = funcIRMap(nameLab)
    bodyTable
  }

  def lookUpParamTable(nameLab: IRLabel): IRParamTable = {
    val FuncIRInfo(_, _, _, paramTable) = funcIRMap(nameLab)
    paramTable
  }
  def printFuncIRMap(): Unit = {
    if (funcIRMap.isEmpty) {
      println("FuncIRMap is empty.")
    } else {
      println("=== FuncIRMap Contents ===")
      funcIRMap.foreach { case (label, FuncIRInfo(retType, bodyInstr, bodyTable, paramTable)) =>
        println(s"Function Label: $label")

        println("  Body Instructions:")
        if (bodyInstr.nonEmpty) {
          bodyInstr.foreach(instr => println(s"    - $instr"))
        } else {
          println("    (No instructions)")
        }
        println("-" * 50)
      }
    }
  }
}
