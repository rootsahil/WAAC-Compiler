package wacc

import scala.collection.mutable

// Type aliases for easier reference
type Name = String
type QualifiedName = Int

object SymbolTable {
  // Unique identifiers for qualified names
  private var qName: QualifiedName = 0 // For valid variable and function names
  private var iqName: QualifiedName =
    -1 // For invalid variable and function names

  // Maps to store variable and function definitions
  private val varMap: mutable.Map[QualifiedName, (Name, SemType)] =
    mutable.Map()
  private val funcMap
      : mutable.Map[QualifiedName, (Name, SemType, List[Param])] = mutable.Map()

  // Adds a new variable to the symbol table and returns its qualified name
  def addVar(name: Name, tpe: SemType): QualifiedName = {
    varMap += (SymbolTable.qName -> (name, tpe))
    val ret = SymbolTable.qName
    SymbolTable.qName += 1
    return ret
  }

  // Adds a new function to the symbol table and returns its qualified name
  def addFunc(
      name: Name,
      retType: SemType,
      params: List[Param]
  ): QualifiedName = {
    funcMap += (SymbolTable.qName -> (name, retType, params))
    val ret = SymbolTable.qName
    SymbolTable.qName += 1
    return ret
  }

  // Adds an invalid variable to the symbol table for error handling and returns its qualified name
  def addInvalidVar(name: Name, tpe: SemType): QualifiedName = {
    varMap += (SymbolTable.iqName -> (name, tpe))
    val ret = SymbolTable.iqName
    SymbolTable.iqName -= 1
    return ret
  }

  // Adds an invalid function to the symbol table for error handling and returns its qualified name
  def addInvalidFunc(
      name: Name,
      retType: SemType,
      params: List[Param]
  ): QualifiedName = {
    funcMap += (SymbolTable.iqName -> (name, retType, params))
    val ret = SymbolTable.iqName
    SymbolTable.iqName -= 1
    return ret
  }

  // Prints the current state of the symbol table, including functions and variables
  def printSymbols(): Unit = {
    println(s"Funcs: ${funcMap.size}, Vars: ${varMap.size}")
    funcMap.foreach { case (qName, (name, retType, params)) =>
      // Print each function's qualified name, return type, and parameters
      println(
        s"$qName -> $name: $retType(${params.map(_.ident).mkString(", ")})"
      )
    }
    varMap.foreach { case (qName, (name, tpe)) =>
      // Print each variable's qualified name and type
      println(s"$qName -> $name: $tpe")
    }
  }

  // Lookup functions for retrieving variable or function information by qualified name
  def lookUpVar(qn: QualifiedName): Option[SemType] = {
    varMap.get(qn).map(_._2)
  }

  def lookUpFunc(qn: QualifiedName): Option[(Name, SemType, List[Param])] = {
    funcMap.get(qn).map { case (name, retType, params) =>
      (name, retType, params)
    }
  }

  def lookUpFuncRetType(qn: QualifiedName): Option[SemType] = {
    funcMap.get(qn).map { case (_, retType, _) =>
      retType // Return the return type of the function, if found
    }
  }

  def lookUpName(qn: QualifiedName): Option[Name] = {
    varMap.get(qn) match {
      case Some((name, _)) => Some(name) // Return the variable name if found
      case None            => None // Return None if not found
    }
  }

  def lookUpFuncName(qn: QualifiedName): Option[Name] = {
   funcMap.get(qn).map { case (name, _, _) =>
      name // Return the name of the function, if found
    }
  }

  def lookUpSymbolName(qn: QualifiedName): Option[Name] = {
    varMap.get(qn).map { case (name, _) => name } // First check varMap
      .orElse(funcMap.get(qn).map { case (name, _, _) => name }) // If not found, check funcMap
  }

}
