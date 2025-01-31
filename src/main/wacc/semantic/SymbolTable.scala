package wacc

import scala.collection.mutable

sealed trait SymbolEntry

case class VarEntry(tpe: Type) extends SymbolEntry
case class FuncEntry(paramTypes: List[Type], returnType: Type) extends SymbolEntry

case class SymbolTable(
  symbols: mutable.Map[String, SymbolEntry],
  parent: Option[SymbolTable]
) {

  def insert(name: String, entry: SymbolEntry): Boolean = {
    if (symbols.contains(name)) false
    else {
      symbols(name) = entry
      true
    }
  }

  def lookup(name: String): Option[SymbolEntry] = {
    symbols.get(name) match {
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
