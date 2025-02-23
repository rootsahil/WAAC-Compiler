package wacc
import scala.collection.mutable

class FunctionMap() {
  private var functions: mutable.Map[Label, List[AsmInstr]] = mutable.Map()

  def addFunction(label: Label, instrs: List[AsmInstr]): Unit = {
    if (!functions.contains(label)) {
      functions += label -> instrs
    }
  }

  def addFunctions(funcs: List[(Label, List[AsmInstr])]): Unit = {
    for ((label, instrs) <- funcs) {
      addFunction(label, instrs)  
    }
  }


  def getFunction(label: Label): Option[List[AsmInstr]] = functions.get(label)

  def getAllFunctions(): List[AsmInstr] = functions.values.flatten.toList
}

type FuncDefs = List[(Label, List[AsmInstr])]