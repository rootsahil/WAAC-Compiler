package wacc

import scala.collection.mutable

type Name = String
type QualifiedName = Int

object SymbolTable {
  private var qName: QualifiedName = 0
  private var iqName: QualifiedName = -1

  private def getNextqName: QualifiedName = {
    val current = qName
    qName += 1
    current
  }

  private val varMap: mutable.Map[QualifiedName, (Name, SemType)] = mutable.Map()
  private val funcMap: mutable.Map[QualifiedName, (Name, SemType, List[Param])] = 
    mutable.Map()

  def addVar(name: Name, tpe: SemType): QualifiedName = {
    varMap += (SymbolTable.qName -> (name, tpe))
    val ret = SymbolTable.qName
    SymbolTable.qName += 1
    return ret
  }

  def addFunc(name: Name, retType: SemType, params: List[Param]): QualifiedName = {
    funcMap += (SymbolTable.qName -> (name, retType, params))
    val ret = SymbolTable.qName
    SymbolTable.qName += 1
    return ret
  }

  def addInvalidVar(name: Name, tpe: SemType): QualifiedName = {
    varMap += (SymbolTable.iqName -> (name, tpe))
    val ret = SymbolTable.iqName
    SymbolTable.iqName -= 1
    return ret
  }

  def addInvalidFunc(name: Name, retType: SemType, params: List[Param]): QualifiedName = {
    funcMap += (SymbolTable.iqName -> (name, retType, params))
    val ret = SymbolTable.iqName
    SymbolTable.iqName -= 1
    return ret
  }

  def printSymbols(): Unit = {
    println(s"Funcs: ${funcMap.size}, Vars: ${varMap.size}")
    funcMap.foreach { case (qName, (name, retType, params)) =>
       println(s"$qName -> $name: $retType(${params.map(_.ident).mkString(", ")})")
    }
    varMap.foreach { case (qName, (name, tpe)) => println(s"$qName -> $name: $tpe") }
  }

  // lookup functions
  def lookUpVar(qn: QualifiedName): Option[SemType] = {
    varMap.get(qn).map(_._2)
  }
  def lookUpFunc(qn: QualifiedName): Option[(Name, SemType, List[Param])] = {
    funcMap.get(qn).map { 
      case (name, retType, params) =>  (name, retType, params) 
    }
  }
  def lookUpFuncRetType(qn: QualifiedName): Option[SemType] = {
    funcMap.get(qn).map { 
      case (_, retType, _) => retType
    }
  }
  def lookUpName(qn: QualifiedName): Option[Name] = {
    varMap.get(qn) match {
      case Some(name, _) => Some(name)
      case None => None
    }
  }


  // read only access to vars and func (uncomment if needed)
  // def getVars: Map[QualifiedName, (Name, SemType)] = varMap.toMap
  // def getFuncs: Map[QualifiedName, (Name, SemType, List[Param])] = funcMap.toMap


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
