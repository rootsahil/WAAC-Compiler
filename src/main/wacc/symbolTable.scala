package wacc

import scala.collection.mutable

type Name = String
type QualifiedName = Int

object SymbolTable {
  var qName: Int = 1

  val varMap: mutable.Map[QualifiedName, (Name, Type)] = mutable.Map()

  val funcMap: mutable.Map[QualifiedName, (Name, Type, List[Param])] = mutable.Map()

  def addVar(name: Name, tpe: Type): QualifiedName = {
    varMap += (SymbolTable.qName -> (name, tpe))
    val ret = SymbolTable.qName
    SymbolTable.qName += 1
    return ret
  }

  def addFunc(name: Name, retType: Type, params: List[Param]): QualifiedName = {
    funcMap += (SymbolTable.qName -> (name, retType, params))
    val ret = SymbolTable.qName
    SymbolTable.qName += 1
    return ret
  }

  def printSymbols(): Unit = {
    println(s"Funcs: ${funcMap.size}, Vars: ${varMap.size}")
    funcMap.foreach { case (qName, (name, retType, params)) =>
      println(s"$qName -> $name: $retType(${params.map(_.ident).mkString(", ")})")
    }
    varMap.foreach { case (qName, (name, tpe)) => println(s"$qName -> $name: $tpe") }
  }

  //  // Stack of scopes: each scope is a map of var names to qualified names 
  // private var scopes: List[Map[String, String]] = List(Map())

  // def enterScope(): Unit = {
  //   // The head of the list is the most recently added scope 
  //   scopes = Map() :: scopes
  // }

  // def exitScope(): Unit = {
  //   scopes = scopes.tail
  // }

  // def define(name: String, qualifiedName: String): Unit = {
  //   scopes = scopes.head + (name -> qualifiedName) :: scopes.tail
  // }

  // def lookup(name: String): Option[String] = {
  //   scopes.collectFirst { case scope if scope.contains(name) => scope(name) }
  // }
}
