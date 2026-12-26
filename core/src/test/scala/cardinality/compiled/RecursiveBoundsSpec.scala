package cardinality.compiled

import cardinality.Compiled
import cardinality.analysis.inhabitation.Inhabitation.Count
import org.specs2.Specification

/** A type parameter whose upper bound names it again (`A <: Comparable[A]`): read where the bound
  * is open, as the members of the bound given as functions of a value of the parameter.
  */
class RecursiveBoundsSpec extends Specification {

  def is = s2"""
  A bound that names its own parameter
    to an open trait is its members, as functions of the value     $derived
    counts as the same functions passed as parameters              $passed
    to a class of known values, or beside a proof, is not read     $refused
  """

  private lazy val report = Compiled.report("Rec.scala" -> """package r
    |trait Same[A] { def same(that: A): Boolean }
    |trait Next[A] { def next: A; def on: Boolean }
    |trait To[X] { def to: X }
    |final case class Box[A](x: A)
    |sealed trait Shut[A]
    |final case class Shut1[A](of: A) extends Shut[A]
    |trait Asks[-A] { def ask(that: A): Boolean }
    |enum Flag extends Asks[Any] { case On, Off; def ask(that: Any): Boolean = true }
    |final class Kept[A <: Same[A]](x: A) { def ask(y: A): Boolean = ??? }
    |trait Peer[A] { def peer: Option[A] }
    |trait Node[A <: Node[A]] { def near(y: A): Boolean; def go(x: A): Boolean = ??? }
    |object U {
    |  def peer[A <: Peer[A]](a: A): Boolean = ???
    |  def compare[A <: Comparable[A]](x: A, y: A): Int = ???
    |  def self[A <: Comparable[A]](x: A): Int = ???
    |  def ask[A <: Same[A]](x: A, y: A): Boolean = ???
    |  def pick[A <: Same[A]](x: A, y: A): A = ???
    |  def none[A <: Same[A]]: A = ???
    |  def up[A <: Same[A]](x: A): Same[A] = ???
    |  def step[A <: Next[A]](a: A): A = ???
    |  def there[A <: To[B], B <: To[A]](a: A): B = ???
    |  def chain[B <: A, A <: Same[A]](b: B, a: A): Boolean = ???
    |  def fun[A <: (A => Boolean)](x: A, y: A): Boolean = ???
    |}
    |object V {
    |  def peer[A](of: A => Option[A])(a: A): Boolean = ???
    |  def step[A](next: A => A, on: A => Boolean)(a: A): A = ???
    |  def there[A, B](f: A => B, g: B => A)(a: A): B = ???
    |}
    |object N {
    |  def box[A <: Box[A]](a: A): Boolean = ???
    |  def option[A <: Option[A]](a: A): Boolean = ???
    |  def shut[A <: Shut[A]](a: A): Boolean = ???
    |  def low[A >: Flag <: Asks[A]](a: A): Boolean = ???
    |  def proof[A <: Same[A], B](a: A)(using A <:< B): Boolean = ???
    |}
    |""".stripMargin)

  private def count(name: String): String =
    report.methods.filter(_.name == s"r.$name").head.count.render

  // `x` and `y` show `compareTo` at four pairs, (2^32)^4 = 2^128 inputs, each with one of 2^32
  // answers: 2^(32·2^128) = 2^(2^133); `x` alone at one, 2^(32·2^32) = 2^(2^37). `same` at four
  // pairs is 2^4 inputs, each with 2 answers: 2^16, a Boolean or one of x and y, and so for `Kept`'s
  // x beside y, for b read as an A beside a, and for a function. No A is given to `none`: 0. `up`
  // gives a `Same[A]`, `A => Boolean`: at each `that` it reads the four pairs of x and that, 2^16.
  // `Node.go` reads `near(x)` on its receiver and on x: 2^(2^2).
  def derived = (List("compare", "self", "ask", "pick", "none", "up", "chain", "fun")
    .map(name => name -> count(s"U.$name")) === List(
    "compare" -> "2^(2^133)",
    "self" -> "2^(2^37)",
    "ask" -> "2^16",
    "pick" -> "2^16",
    "none" -> "0",
    "up" -> "2^16",
    "chain" -> "2^16",
    "fun" -> "2^16"
  )).and(List("Kept.ask", "Node.go").map(count) === List("2^16", "16"))

  // A value reached again and again, ω of them: as with the functions themselves.
  def passed = (List("step", "there", "peer").map(n => count(s"U.$n")) ===
    List("step", "there", "peer").map(n => count(s"V.$n"))).and(count("U.there") === "ω")

  // The program knows how a `Flag` answers `ask`, so `low`'s is no free function.
  def refused = {
    val names = List("box", "option", "shut", "low", "proof")
    names.map(n => report.methods.filter(_.name == s"r.N.$n").head.count) ===
      names.map(n => Count.Unresolved(List(s"recursive bound not read: r.N.$n[A]")))
  }

}
