package wacc
import scala.collection.mutable

// maps string literals to IRStringLabel
object stringTable {
    val stringTable: mutable.Map[String, IRStringLabel] = mutable.Map()
    var stringCounter: Int = 0

    // get a unique label for string literals and add to table
    def getStringLabel(value: String): IRStringLabel = {
    stringTable.getOrElseUpdate(value, {
        val label = IRStringLabel(s".L.str$stringCounter")
        stringCounter += 1
        label
        })
    }

    def generateDataSection(): String = {
        val mapped = stringTable.map { case (value, IRStringLabel(label)) =>
            val length = value.length
            s"""
            | .word $length
            | $label:
            | .asciz "$value"
            """.stripMargin
        }.mkString("\n")
        val res = ".data\n" + mapped 
        res
    }
}