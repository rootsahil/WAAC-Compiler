package wacc

import scala.collection.mutable
import javax.management.RuntimeErrorException

case class ParamInfo(qname: Option[QualifiedName], offset: Int, typ: SemType)

object ParamGenerator {
  private var paramCounter: Int = 0

  def newParam(): Int = {
    paramCounter += 1
    paramCounter
  }
}

class IRParamTable {
  private val table: mutable.Map[Int, ParamInfo] = mutable.Map()
  private var offset = -8

  def addParam(paramName: QualifiedName): IRParam = {
    val paramAtom = ParamGenerator.newParam()
    offset -= 8 
    val paramInfo = ParamInfo(Some(paramName), offset, SymbolTable.lookUpVar(paramName).get)
    table(paramAtom) = paramInfo
    IRParam(paramAtom)      
    // lookupQualifiedName(varName) match {
    //   case Some(irParam) => irParam
    //   case None => 
    //     val tempVar = TempVarGenerator.newTemp()
    //     offset -= 8 
    //     val tempInfo = TempInfo(Some(varName), offset, SymbolTable.lookUpVar(varName).get)
    //     table(tempVar) = tempInfo
    //     IRParam(tempVar)      
    // }
  }

//   def addAnonymousTemp(typ: SemType): IRTemp = {
//     val tempVar = TempVarGenerator.newTemp()
//     if typ == KnownType.Int then
//       offset -= 4
//     else
//       offset -= 8
//     val info = TempInfo(None, offset, typ)
//     table(tempVar) = info
//     IRTemp(tempVar)
//   }

  def lookupQualifiedName(varName: QualifiedName): Option[IRParam] = {
    table.collectFirst {
      case (paramId, ParamInfo(Some(name), _, _)) if name == varName => IRParam(paramId)
    }
  }

//   def lookupType(tempAtom: IRAtom): Option[SemType] = {
//     tempAtom match {
//       case IRTemp(id) => table.get(id).map(_.typ)
//       case _ => None
//     }
//   }

  def getOffset(paramId: Int): Int = {
    table.get(paramId).map(_.offset)
      .getOrElse(throw new RuntimeException(s"IRParam $paramId not found"))
  }

  def getOffsetFromIRParam(param: IRParam): Int = {
    getOffset(param.id)
  }
//   def getStackSize(): Int = {
//     if (offset % 16  == 0) offset
//     else (offset - 8)
//   }

//   def updateTempType(atom: IRAtom, newType: SemType): Unit = atom match {
//     case temp: IRTemp =>
//       table.get(temp.id) match {
//         case Some(tempInfo) =>
//           table.update(temp.id, tempInfo.copy(typ = newType))
//         case None =>
//           throw new RuntimeException(s"Temporary variable ${temp.id} not found")
//       }
//     case _ =>
//   }
  // if the target temp has ? type, update it with the type of sourceTemp
  // used in assignments and vardecl while the type might be tied to the lhs 
//   def unifyTempType(source: IRAtom, target: IRAtom): Unit = (source, target) match {
//     case (sourceTemp: IRTemp, targetTemp: IRTemp) =>
//       (table.get(sourceTemp.id), table.get(targetTemp.id)) match {
//         case (Some(sourceInfo), Some(targetInfo)) =>
//           if (targetInfo.typ == ?) { 
//             table.update(targetTemp.id, targetInfo.copy(typ = sourceInfo.typ))
//           }
//         case (None, _) =>
//           throw new RuntimeException(s"Source temporary variable ${sourceTemp.id} not found")
//         case (_, None) =>
//           throw new RuntimeException(s"Target temporary variable ${targetTemp.id} not found")
//       }
//     case _ =>
//   } 

  def printTable() = {
    println(s"PARAM TABLE:")
    table.foreach {
      case (tn, ParamInfo(Some(qn), off, typ)) =>
        println(s"entry: param $tn -> $qn, $off, $typ")
      case (tn, ParamInfo(None, off, typ)) =>
        println(s"entry: $tn -> anon, $off, $typ")
    }
  }

}