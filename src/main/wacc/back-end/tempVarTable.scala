package wacc

import scala.collection.mutable
// data structure that holds info (IRTemp, Offset)
case class TempInfo(temp: IRTemp, offset: Int)

object TempVarGenerator {
    private var tempCounter: Int = 0  // Global counter

    def newTemp(): IRTemp = {
        tempCounter += 1
        IRTemp(tempCounter)  // Create a new temp variable
    }
}

// Symbol Table of var qualified name -> TempVarInfo 
// A class is used for encapsulating per-function stack frames
class TempVarTable() {
    private val table: mutable.Map[QualifiedName, TempInfo] = mutable.Map()

    // Tracks stack pointer dynamically
    private var offset = 0  

    def addTemp(varName: QualifiedName): IRTemp = {
        val tempVar = TempVarGenerator.newTemp()  // Generate new temp variable
        offset -= 8  // Move stack pointer down (8-byte alignment)
        val tempInfo = TempInfo(tempVar, offset)
        table(varName) = tempInfo
        tempVar
    }

    def addAnonymousTemp(): IRTemp = {
        val t = TempVarGenerator.newTemp()
        offset -= 8
        val info = TempInfo(t, offset)
        table(-1) = info  // or store in a separate structure
        t
    }

    def getTemp(varName: QualifiedName): Option[IRTemp] = 
        table.get(varName).map(_.temp)

}

// package wacc

// import scala.collection.mutable

// /**
//  * A simple table that maps QualName(value: Int) to IRTemp.
//  * Also allows creation of fresh IRTemp for expression results.
//  */
// class TempVarTable {
//   private val qnToTemp = mutable.Map[Int, IRTemp]()  // map from QN -> IRTemp
//   private var tempCounter: Int = 0

//   /** 
//     * Returns an existing IRTemp for the given QN if it exists,
//     * otherwise allocates a new one and records it. 
//     */
//   def getOrAdd(qn: Int): IRTemp = {
//     qnToTemp.getOrElseUpdate(qn, {
//       val newTemp = IRTemp(tempCounter)
//       tempCounter += 1
//       newTemp
//     })
//   }

//   /**
//    * Returns a brand-new IRTemp for use in intermediate calculations.
//    */
//   def newAnonymousTemp(): IRTemp = {
//    val t = IRTemp(tempCounter)
//     tempCounter += 1
//     t
//   }
// }
