package wacc

import scala.collection.mutable.Map

case class FuncIRInfo( 
     retType: SemType, 
     bodyInstr: List[IRInstr], 
     bodyTable: TempVarTable, 
     paramTable: IRParamTable
)
     
object FuncIRMap {
     val funcIRMap: Map[IRLabel, FuncIRInfo] = Map()
     
     def addFuncToIRMap(label: IRLabel, funcIRInfo: FuncIRInfo): Unit = {
          funcIRMap += (label -> funcIRInfo)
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
}
