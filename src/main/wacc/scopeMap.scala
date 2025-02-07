package wacc

import scala.collection.mutable

sealed trait ScopeMapEntry

case class VarEntry(qn: QualifiedName) extends ScopeMapEntry
case class FuncEntry(qn: QualifiedName) extends ScopeMapEntry

case class ScopeMap(
  entries: mutable.Map[String, ScopeMapEntry],
  parent: Option[ScopeMap],
  inFunc: Boolean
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

  def lookupVar(name: String): Option[QualifiedName] = {
    lookup(name) match {
      case Some(VarEntry(qn)) => Some(qn)
      case _                   => None
    }
  }

  def lookupVarInCurrScope(name: String): Option[QualifiedName] = {
    entries.get(name) match {
      case Some(VarEntry(qn)) => Some(qn)
      case _                   => None
    }
  }

  def lookupFunc(name: String): Option[QualifiedName] = {
    lookup(name) match {
      case Some(FuncEntry(qn)) => Some(qn)
      case _                            => None
    }
  }

  // Convenience for adding variables
  def insertVar(name: String, qn: QualifiedName): Boolean =
    insert(name, VarEntry(qn))

  // Convenience for adding functions
  def insertFunc(name: String, qn: QualifiedName): Boolean =
    insert(name, FuncEntry(qn))
}
