package wacc

import parsley.Parsley
import parsley.position._
import parsley.ap._
import parsley.generic

// Base trait for position-aware parsing with error handling
trait ParserSingletonBridgePos[+A] extends generic.ErrorBridge {
  protected def con(
      pos: (Int, Int)
  ): A // Constructs an instance of A with position info
  def from[B](op: Parsley[B]): Parsley[A] = error(pos.map(this.con(_)) <* op)
  final def <#[B](op: Parsley[B]): Parsley[A] = this `from` op
}

// Bridge for a function taking one argument with position tracking
trait ParserBridgePos1[-A, +B] extends ParserSingletonBridgePos[A => B] {
  def apply(x: A)(pos: (Int, Int)): B // Apply function with position info
  def apply(x: Parsley[A]): Parsley[B] = error(ap1(pos.map(con), x))

  override final def con(pos: (Int, Int)): A => B = this.apply(_)(pos)
}

// Bridge for a function taking two arguments with position tracking
trait ParserBridgePos2[-A, -B, +C]
    extends ParserSingletonBridgePos[(A, B) => C] {
  def apply(x: A, y: B)(pos: (Int, Int)): C
  def apply(x: Parsley[A], y: => Parsley[B]): Parsley[C] = error(
    ap2(pos.map(con), x, y)
  )

  override final def con(pos: (Int, Int)): (A, B) => C = this.apply(_, _)(pos)
}

// Bridge for a function taking three arguments with position tracking
trait ParserBridgePos3[-A, -B, -C, +D]
    extends ParserSingletonBridgePos[(A, B, C) => D] {
  def apply(x: A, y: B, z: C)(pos: (Int, Int)): D
  def apply(x: Parsley[A], y: => Parsley[B], z: => Parsley[C]): Parsley[D] =
    error(ap3(pos.map(con), x, y, z))

  override final def con(pos: (Int, Int)): (A, B, C) => D =
    this.apply(_, _, _)(pos)
}

// Bridge for a function taking four arguments with position tracking
trait ParserBridgePos4[-A, -B, -C, -D, +E]
    extends ParserSingletonBridgePos[(A, B, C, D) => E] {
  def apply(x: A, y: B, z: C, m: D)(pos: (Int, Int)): E
  def apply(
      x: Parsley[A],
      y: => Parsley[B],
      z: => Parsley[C],
      m: => Parsley[D]
  ): Parsley[E] = error(ap4(pos.map(con), x, y, z, m))

  override final def con(pos: (Int, Int)): (A, B, C, D) => E =
    this.apply(_, _, _, _)(pos)
}
