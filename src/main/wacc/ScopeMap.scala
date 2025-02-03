package wacc

import scala.collection.mutable

sealed trait ScopeMapEntry

case class VarEntry(tpe: Type) extends ScopeMapEntry
case class FuncEntry(paramTypes: List[Type], returnType: Type) extends ScopeMapEntry

case class ScopeMap(
  entries: mutable.Map[String, ScopeMapEntry],
  parent: Option[ScopeMap]
) {

  def insert(name: String, entry: ScopeMapEntry): Boolean = {
    if (entries.contains(name)) false
    else {
      entries(name) = entry
      true
    }
  }

  def lookup(name: String): Option[ScopeMapEntry] = {
    entries.get(name) match {
      case Some(entry) => Some(entry)
      case None        => parent.flatMap(_.lookup(name)) // recursion yay : )
    }
  }

  def lookupVar(name: String): Option[Type] = {
    lookup(name) match {
      case Some(VarEntry(tpe)) => Some(tpe)
      case _                   => None
    }
  }

  def lookupVarInCurrScope(name: String): Option[Type] = {
    entries.get(name) match {
      case Some(VarEntry(tpe)) => Some(tpe)
      case _                   => None
    }
  }

  def lookupFunc(name: String): Option[(List[Type], Type)] = {
    lookup(name) match {
      case Some(FuncEntry(params, ret)) => Some((params, ret))
      case _                            => None
    }
  }

  // Convenience for adding variables
  def insertVar(name: String, tpe: Type): Boolean =
    insert(name, VarEntry(tpe))

  // Convenience for adding functions
  def insertFunc(name: String, paramTypes: List[Type], returnType: Type): Boolean =
    insert(name, FuncEntry(paramTypes, returnType))
}
