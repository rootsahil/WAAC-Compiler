package peepholeOptTest

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers.*
import wacc._

class PeepholeOptSpec extends AnyFlatSpec {
    val ir = List(
        IRAssign(IRTemp(1),IRInt(0)),
        IRAssign(IRTemp(2),IRTemp(1)),
        IRAssign(IRTemp(3),IRTemp(2)),
        IRAssign(IRTemp(4),IRTemp(3)),
        IRPrintln(IRTemp(4))
    )
    val qn1 = 0
    val qn2 = 1
    val qn3 = 2
    val qn4 = 3

    val intType = KnownType.Int

    // Create a new TempVarTable
    val tempVarTable = new TempVarTable()

    // Manually add entries to the table with predefined offsets
    tempVarTable.table += (1 -> TempInfo(Some(qn1), -16, intType))
    tempVarTable.table += (2 -> TempInfo(Some(qn2), -24, intType))
    tempVarTable.table += (3 -> TempInfo(Some(qn3), -32, intType))
    tempVarTable.table += (4 -> TempInfo(Some(qn4), -40, intType))

    tempVarTable.printTable()
    val (newIR, newTable) = peepholeOptimise(ir, tempVarTable)

    newIR.foreach{instr => println(instr)}
    newTable.printTable()
    1
}