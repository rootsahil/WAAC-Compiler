package wacc

import scala.collection.mutable

// Base trait for scope map entries
sealed trait ScopeMapEntry

// Represents a variable entry in the scope
case class VarEntry(qn: QualifiedName) extends ScopeMapEntry

// Represents a function entry in the scope
case class FuncEntry(qn: QualifiedName) extends ScopeMapEntry

// ScopeMap manages symbol resolution for variables and functions
case class ScopeMap(
    varEntries: mutable.Map[
      String,
      ScopeMapEntry
    ], // Stores symbols for the current scope
    funcEntries: mutable.Map[
      (String, List[SemType], SemType),
      ScopeMapEntry
    ],
    parent: Option[ScopeMap], // Reference to the parent scope, if any
    inFunc: Boolean // Indicates if this scope is inside a function
) {

  // Inserts a new entry into the scope, returns false if the name already exists
  def insert(name: String, entry: ScopeMapEntry): Boolean = {
    if (varEntries.contains(name)) false
    else {
      varEntries(name) = entry
      true
    }
  }

  // Looks up an entry in the current scope or parent scopes recursively
  def lookup(name: String): Option[ScopeMapEntry] = {
    varEntries.get(name) match {
      case Some(entry) => Some(entry)
      case None        => parent.flatMap(_.lookup(name))
    }
  }

  // Retrieves a variable's qualified name if it exists in any scope
  def lookupVar(name: String): Option[QualifiedName] = {
    lookup(name) match {
      case Some(VarEntry(qn)) => Some(qn)
      case _                  => None
    }
  }

  // Retrieves a variable's qualified name only if it exists in the current scope
  def lookupVarInCurrScope(name: String): Option[QualifiedName] = {
    varEntries.get(name) match {
      case Some(VarEntry(qn)) => Some(qn)
      case _                  => None
    }
  }

  // Retrieves a function's qualified name if it exists in any scope
  def lookupFunc(name: String, paramTypes: List[SemType], retType: SemType): Option[QualifiedName] = {
    funcEntries.collectFirst {
      case ((fnName, fnParams, fnRet), FuncEntry(qn))
          if fnName == name &&
            (fnRet ~ retType).isDefined &&
            fnParams.length == paramTypes.length &&
            fnParams.zip(paramTypes).forall { case (f, p) => (f ~ p).isDefined } =>
        qn
    }.orElse(parent.flatMap(_.lookupFunc(name, paramTypes, retType)))
  }

  // Convenience method for inserting a variable into the scope
  def insertVar(name: String, qn: QualifiedName): Boolean =
    insert(name, VarEntry(qn))

  // Convenience method for inserting a function into the scope
  def insertFunc(name: String, paramTypes: List[SemType], retType: SemType, qn: QualifiedName): Boolean =
    if (funcEntries.contains((name, paramTypes, retType))) false
    else {
      funcEntries((name, paramTypes, retType)) = FuncEntry(qn)
      true
    }
}
