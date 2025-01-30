package wacc

class SymbolTable {
   // Stack of scopes: each scope is a map of var names to qualified names 
  private var scopes: List[Map[String, String]] = List(Map())

  def enterScope(): Unit = {
    // The head of the list is the most recently added scope 
    scopes = Map() :: scopes
  }

  def exitScope(): Unit = {
    scopes = scopes.tail
  }

  def define(name: String, qualifiedName: String): Unit = {
    scopes = scopes.head + (name -> qualifiedName) :: scopes.tail
  }

  def lookup(name: String): Option[String] = {
    scopes.collectFirst { case scope if scope.contains(name) => scope(name) }
  }
}
