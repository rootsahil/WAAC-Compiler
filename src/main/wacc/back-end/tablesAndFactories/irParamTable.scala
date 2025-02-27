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
  private var offset = 0

  def addParam(paramName: QualifiedName): IRParam = {
    val paramAtom = ParamGenerator.newParam()
    val paramInfo = ParamInfo(Some(paramName), offset, SymbolTable.lookUpVar(paramName).get)
    offset += 8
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

  def lookupType(param: IRParam): Option[SemType] = {
    table.get(param.id).map(_.typ)
  }

  def getOffset(paramId: Int): Int = {
    table.get(paramId).map(_.offset)
      .getOrElse(throw new RuntimeException(s"IRParam $paramId not found"))
  }

  def getOffsetFromIRParam(param: IRParam): Int = {
    getOffset(param.id)
  }
  def getParamListLength(): Int = table.size

  def printTable() = {
    println(s"PARAM TABLE:")
    table.foreach {
      case (tn, ParamInfo(Some(qn), off, typ)) =>
        println(s"entry: param $tn -> $qn, $off, $typ")
      case (tn, ParamInfo(None, off, typ)) =>
        println(s"entry: $tn -> anon, $off, $typ")
    }
  }

  def size() = table.size

}