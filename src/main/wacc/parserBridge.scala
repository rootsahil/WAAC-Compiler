package wacc

import parsley.Parsley
import parsley.position._
import parsley.combinator._
import parsley.ap._

// parser bridges for type checking

// abstract class UnaryBridge extends (Parsley[Expr] => Parsley[Expr]) {
//  abstract class UnaryBridge {
//   def apply(x: Expr): Expr
//   def checkType(x: Expr): Boolean
//   def errorMessage: String

//   def apply(x: Parsley[Expr]): Parsley[Expr] = 
//     pos <**> x.map { expr =>
//       if (checkType(expr)) apply(expr)
//       else {
//         println(s"Semantic Error: $errorMessage") 
//         sys.exit(200) 
//         expr // Won't be used, but needed for return type
//       }
//     }
//   def from(op: Parsley[_]): Parsley[Expr => Expr] =
//     op.as(_ => apply)
// }
// }


trait ParserBridgePos1[-A, +B] {
    def apply(x: A)(pos: (Int, Int)): B
    private def con(pos: (Int, Int)): A => B = this.apply(_)(pos)

    def apply(x: Parsley[A]): Parsley[B] = ap1(pos.map(con), x)
    def from(op: Parsley[Unit]): Parsley[A => B] = pos.map(con) <~ op
    final def <#(op: Parsley[Unit]): Parsley[A => B] = this from op

}

trait ParserBridgePos3[-A, +B] {
    def apply(x: A): B  
    private val con: Parsley[A => B] = Parsley.pure(this.apply) // Convert function to Parsley[A => B]
    def apply(x: Parsley[A]): Parsley[B] = ap1(con, x) // Apply function inside Parsley
    def from(op: Parsley[Unit]): Parsley[A => B] = con <~ op
    final def <#(op: Parsley[Unit]): Parsley[A => B] = this from op
}

trait ParserBridgePos2[-A, -B, +C] {
    def apply(x: A, y: B)(pos: (Int, Int)): C
    private def con(pos: (Int, Int)): (A, B) => C = this.apply(_, _)(pos)

    def apply(x: Parsley[A], y: =>Parsley[B]): Parsley[C] = ap2(pos.map(con), x, y)
    def from(op: Parsley[Unit]): Parsley[(A, B) => C] = pos.map(con) <* op
    final def <#(op: Parsley[Unit]): Parsley[(A, B) => C] = this from op
}

//A generic type-checking parser bridge for unary expressions
trait TypeCheckingBridge[-A, +B] {
  def apply(x: A): B // AST constructor
  private def con: Parsley[A => B] = Parsley.pure { x =>
    if (checkType(x)) this.apply(x) // Type check before constructing AST
    else {
        println(s"Semantic Error: $errorMessage") 
        sys.exit(200) 
      }
  }
  def checkType(x: A): Boolean // Type checking logic
  def errorMessage: String // Error message when type checking fails

  def apply(x: Parsley[A]): Parsley[B] = ap1(con, x)
  def from(op: Parsley[Unit]): Parsley[A => B] = con <~ op
  final def <#(op: Parsley[Unit]): Parsley[A => B] = this from op
}

trait TypeCheckingBridge2[-A, +B] {
  def apply(x: A): B // AST constructor
  private def con(x: A): B = this.apply(x)
  def checkType(x: A): Boolean // Type checking logic
  def errorMessage: String // Error message when type checking fails
  def apply(x: Parsley[A]): Parsley[B] =
    x.flatMap { expr =>
      if (checkType(expr)) Parsley.pure(this.apply(expr)) 
      else {
        println(s"Semantic Error: $errorMessage at position: $pos") 
        sys.exit(200) 
      }
    }
  def from(op: Parsley[Unit]): Parsley[A => B] = Parsley.pure(con) <~ op
  final def <#(op: Parsley[Unit]): Parsley[A => B] = this from op
}
