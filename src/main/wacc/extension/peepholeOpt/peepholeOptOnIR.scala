package wacc
import scala.collection.mutable

object PeepholeOptOnIR {
  def peepholeOptOnIR(
      ir: List[IRInstr],
      table: TempVarTable
  ): (List[IRInstr], TempVarTable) = {

    val replacements: mutable.Map[Int, Int] = mutable.Map()
    val unusedTemps: mutable.Set[Int] = mutable.Set()

    val newIR = ir.flatMap {
      case IRAssign(d @ IRTemp(dest), s @ IRTemp(src)) =>
        // Check if this is a redundant copy
        val originalSrc = replacements.getOrElse(src, src)
        if (dest == originalSrc) {
          // Redundant self-assignment, skip it
          None
        } else if (replacements.contains(dest)) {
          replacements += (src -> replacements(dest))
          unusedTemps += src
          None
        } else {
          // Record the replacement for future references
          replacements += (dest -> originalSrc)
          unusedTemps += dest
          val srcType = table.lookupType(s).get
          val destType = table.lookupType(d).get

          if (srcType != ? || srcType != AnyPairType) {
            table.unifyTempType(s, d)
          } else if (
            srcType == ? && destType != ? || srcType == AnyPairType && destType != AnyPairType
          ) {
            table.unifyTempType(d, s)
          }
          None // Skip redundant assignments
        }

      case instr => Some(instr)
    }
    val finalIR = newIR.map { case instr =>
      PeepholeHelper.replaceTemps(instr, replacements.toMap)
    }
    val finalTemps: mutable.Set[Int] = mutable.Set()
    finalIR.foreach { instr =>
      val (temps, _) = extractTempFromIRInstr(instr)
      finalTemps ++= temps
    }
    table.cleanTableWithUsedTemps(finalTemps.toSet)
    (finalIR, table)
  }
}
