package wacc

import parsley.Parsley
import parsley.position._
import parsley.combinator._
import parsley.ap._

// parser bridges for type checking
trait UnaryTypeCheckingBridge[-A, +B] {
  def apply(x: A): B // AST constructor
  private def con: Parsley[A => B] = Parsley.pure { x =>
    if (checkType(x)) this.apply(x)
    else {
        println(s"Semantic Error: $errorMessage") 
        sys.exit(200) 
      }
  }
  def checkType(x: A): Boolean 
  def errorMessage: String 

  def apply(x: Parsley[A]): Parsley[B] = ap1(con, x)
  def from(op: Parsley[Unit]): Parsley[A => B] = con <~ op
  final def <#(op: Parsley[Unit]): Parsley[A => B] = this from op
}

trait BinaryTypeCheckingBridge[-A, -B, +C] {
  def apply(x: A, y: B): C
  private def con: Parsley[(A, B) => C] = Parsley.pure { (x, y) =>
    if (checkType(x, y)) this.apply(x, y) 
    else {
        println(s"Semantic Error: $errorMessage") 
        sys.exit(200) 
      }
  }
  def checkType(x: A, y: B): Boolean 
  def errorMessage: String 

  def apply(x: Parsley[A], y: =>Parsley[B]): Parsley[C] = ap2(con, x, y)
  def from(op: Parsley[Unit]): Parsley[(A, B) => C] = con <* op
  final def <#(op: Parsley[Unit]): Parsley[(A, B) => C] = this from op
}

// for reference
// trait ParserBridgePos1[-A, +B] {
//     def apply(x: A)(pos: (Int, Int)): B
//     private def con(pos: (Int, Int)): A => B = this.apply(_)(pos)

//     def apply(x: Parsley[A]): Parsley[B] = ap1(pos.map(con), x)
//     def from(op: Parsley[Unit]): Parsley[A => B] = pos.map(con) <~ op
//     final def <#(op: Parsley[Unit]): Parsley[A => B] = this from op

// }

// trait ParserBridgePos2[-A, -B, +C] {
//     def apply(x: A, y: B)(pos: (Int, Int)): C
//     private def con(pos: (Int, Int)): (A, B) => C = this.apply(_, _)(pos)

//     def apply(x: Parsley[A], y: =>Parsley[B]): Parsley[C] = ap2(pos.map(con), x, y)
//     def from(op: Parsley[Unit]): Parsley[(A, B) => C] = pos.map(con) <* op
//     final def <#(op: Parsley[Unit]): Parsley[(A, B) => C] = this from op
// }
