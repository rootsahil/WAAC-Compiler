package wacc

import scala.collection.mutable // Import mutable collections for dynamic data management

// Representing different types of constant values
sealed trait ValueInfo
case class ConstInt(value: BigInt) extends ValueInfo // Integer constant
case class ConstBool(value: Boolean) extends ValueInfo // Boolean constant
case class ConstChar(value: Char) extends ValueInfo // Character constant
case class ArrayInfo(length: Int, values: List[Option[ValueInfo]])
    extends ValueInfo // Array information, including length and values
case class PairInfo(v1: Option[ValueInfo], v2: Option[ValueInfo])
    extends ValueInfo // Pair information with two optional values
case object NullValue extends ValueInfo // Represents a null value

// Enum representing positions in a pair (First or Second)
enum PEE {
  case FST, SND
}

// Class to hold information about variables
case class VariableInfo(
    used: Boolean, // Flag indicating if the variable has been used
    declaredPos: (Int, Int), // Position of declaration for diagnostic purposes
    idt: IdentType, // The type of the identifier (e.g., integer, boolean, etc.)
    value: Option[ValueInfo] // The actual value of the variable, if available
)

// Object to manage facts about variables
object FactMap {

  // Using a mutable map to store variable information keyed by qualified names
  private val factMap: mutable.Map[QualifiedName, VariableInfo] = mutable.Map()

  // Method to add a variable's information into the fact map
  def addFact(qn: QualifiedName, vi: VariableInfo) = {
    if (!factMap.contains(qn)) { // Only add if it doesn't already exist
      factMap += (qn -> vi) // Insert the variable information into the map
    }
  }

  // Method to look up the value of a variable by its qualified name
  def lookUpValue(qn: QualifiedName): Option[ValueInfo] =
    factMap.get(qn).flatMap(_.value)

  // Marks a variable as used
  def setUsed(qn: QualifiedName): Unit =
    factMap.get(qn).foreach(vi => factMap.update(qn, vi.copy(used = true)))

  // Remove the value of a variable from the map
  def removeValue(qn: QualifiedName): Unit =
    factMap.get(qn).foreach(vi => factMap.update(qn, vi.copy(value = None)))

  // Update the value of a variable in the fact map
  def updateValue(qn: QualifiedName, newVal: Option[ValueInfo]): Unit =
    factMap.get(qn).foreach(vi => factMap.update(qn, vi.copy(value = newVal)))

  // Update nested values of a pair in the fact map based on a given path
  def updateNestedPair(
      qn: QualifiedName,
      path: List[PEE],
      newValue: Option[ValueInfo],
      pos: (Int, Int)
  ): Unit = {
    // Helper function to recursively update nested pairs
    def updateHelper(
        valueInfo: Option[ValueInfo],
        path: List[PEE],
        newValue: Option[ValueInfo]
    ): Option[ValueInfo] = valueInfo match {
      case Some(PairInfo(v1, v2)) =>
        path match {
          case PEE.FST :: rest =>
            Some(
              PairInfo(updateHelper(v1, rest, newValue), v2)
            ) // Update the first element
          case PEE.SND :: rest =>
            Some(
              PairInfo(v1, updateHelper(v2, rest, newValue))
            ) // Update the second element
          case Nil =>
            Some(PairInfo(v1, v2)) // If path is empty, return current pair
        }
      case Some(NullValue) if path.nonEmpty =>
        // If we encounter a null value while traversing, report warning
        ErrorHandler.reportWarning(NullPointerWarning(pos))
        None
      case _ =>
        newValue // If we cannot traverse further, replace with new value
    }

    // If the variable exists, update its value based on the specified path
    factMap.get(qn) match {
      case Some(vi) =>
        updateHelper(vi.value, path, newValue) match {
          case uv @ Some(_) =>
            factMap.update(
              qn,
              vi.copy(value = uv)
            ) // Update the variable in the fact map
          case None => () // Do nothing if update was not successful
        }
      case None => () // Variable not found; do nothing
    }
  }

  // Update the values of an array stored in the fact map
  def updateArray(
      qn: QualifiedName,
      path: List[Option[ValueInfo]],
      newValue: Option[ValueInfo]
  ): Unit = {
    // Helper function to recursively update array values
    def updateHelper(
        valueInfo: Option[ValueInfo],
        path: List[Option[ValueInfo]]
    ): Option[ValueInfo] = valueInfo match {
      case Some(ArrayInfo(l, values)) =>
        path match {
          case Some(ConstInt(i)) :: rest =>
            Some(
              ArrayInfo(
                l,
                values.updated(
                  i.toInt,
                  updateHelper(values.lift(i.toInt).get, rest)
                )
              )
            ) // Update specific array index
          case _ =>
            Some(ArrayInfo(l, values)) // Return original if unexpected path
        }
      case _ => newValue // Replace with new value if not an array
    }

    // If the variable exists, update its array value based on the specified path
    factMap.get(qn) match {
      case Some(vi) =>
        val updatedValue = updateHelper(vi.value, path)
        factMap.update(
          qn,
          vi.copy(value = updatedValue)
        ) // Store the updated array in the fact map
      case None => () // Variable not found; do nothing
    }
  }

  // Generate warnings for unused variables in the fact map
  def generateUnusedWarnings(): Unit = {
    factMap.foreach { case (qn, vi) =>
      if (!vi.used) {
        // Report a warning if the variable was never used
        ErrorHandler.reportWarning(
          UnusedSymbolWarning(qn, vi.idt, vi.declaredPos)
        )
      }
    }
  }
}
