package cardinality.compiled

import cardinality.Compiled
import cardinality.analysis.inhabitation.Card
import cardinality.analysis.inhabitation.Inhabitation.Count
import org.specs2.Specification

/** Recursive data over no type parameter is one value space, its least fixed point (register D51).
  */
class RecursiveDataSpec extends Specification with cardinality.Tables {

  def is = s2"""
  Recursive data over no type parameter
    is as many values as its finite unfoldings reach   $spaces
    is a choice for each value where it is given       $given_
    is read with what the site sees of it              $observed
    is what its cases are at the types written         $applied
    is not read where its space is no least one        $refused
  """

  private lazy val found = Compiled.counts(
    List(
      Compiled.Input(
        "R.scala",
        """package r
    |enum Nat { case Z; case S(n: Nat) }
    |enum Bin { case L; case N(l: Bin, r: Bin) }
    |enum Str { case E; case C(h: String, t: Str) }
    |enum Rose { case R(kids: List[Rose]) }
    |enum Lab { case E; case N(k: Nat, t: Lab) }
    |sealed trait Even
    |case object Zero extends Even
    |final case class SuccE(o: Odd) extends Even
    |final case class Odd(e: Even)
    |final class Sec(private val s: String, val next: Option[Sec])
    |final class Vis(val s: String, val next: Option[Vis])
    |enum Box[A] { case B(a: A) }
    |enum Via { case E; case C(b: Box[Via]) }
    |enum Tree[A] { case Leaf(a: A); case Node(l: Tree[A], r: Tree[A]) }
    |enum Expr[A] { case B(b: Boolean) extends Expr[Boolean]; case U() extends Expr[Unit]
    |  case Not(e: Expr[A]); case If(c: Expr[Boolean], t: Expr[A], e: Expr[A]) }
    |enum Only[A] { case B(b: Boolean) extends Only[Boolean]; case W(o: Only[A]) }
    |enum Two { case A, B }
    |enum Lz { case E; case C(h: Boolean, t: () => Lz) }
    |enum Name { case E; case C(h: Boolean, t: Hold) }
    |abstract class Hold { def get: Name }
    |trait Self { def self: Self; def b: Boolean }
    |enum SetR { case N(kids: Set[SetR]) }
    |enum Neg { case N(f: Neg => Boolean) }
    |enum Top { case E; case C(h: Any, t: Top) }
    |enum Bad { case B(b: Bad) }
    |enum More[A] { case E(); case C(a: A, m: More[(A, A)]) }
    |object U {
    |  def nat: Nat = ???
    |  def bin: Bin = ???
    |  def str: Str = ???
    |  def rose: Rose = ???
    |  def lab: Lab = ???
    |  def even: Even = ???
    |  def via: Via = ???
    |  def pair: (Nat, Nat) = ???
    |  def opt: Option[Nat] = ???
    |  def isZ(n: Nat): Boolean = ???
    |  def both(n: Nat, m: Nat): Boolean = ???
    |  def suc(n: Nat): Nat = ???
    |  def isE(s: Str): Boolean = ???
    |  def maybe(o: Option[Nat]): Boolean = ???
    |  def pred(f: Nat => Boolean): Boolean = ???
    |  def same[A](n: Nat, a: A): A = ???
    |  def pick[A](n: Nat, a: A, b: A): A = ???
    |  def size[A](f: A => Nat, a: A): Boolean = ???
    |  def at[A](f: Nat => A): A = ???
    |  def sec(s: Sec): Boolean = ???
    |  def vis(s: Vis): Boolean = ???
    |  def treeB(t: Tree[Boolean]): Boolean = ???
    |  def treeS: Tree[String] = ???
    |  def treeN: Tree[Nothing] = ???
    |  def evalB(e: Expr[Boolean]): Boolean = ???
    |  def only2(o: Only[Two]): Boolean = ???
    |  def onlyB(o: Only[Boolean]): Boolean = ???
    |  def lz(l: Lz): Boolean = ???
    |  def name(n: Name): Boolean = ???
    |  def self(s: Self): Boolean = ???
    |  def set(s: SetR): Boolean = ???
    |  def neg(n: Neg): Boolean = ???
    |  def top(t: Top): Boolean = ???
    |  def bad(b: Bad): Boolean = ???
    |  def more(m: More[Boolean]): Boolean = ???
    |}
    |""".stripMargin
      )
    )
  )

  private def count(name: String) = found(s"r.U.$name")

  // The finite unfoldings from 0. `Nat` 1 + X: 1, 2, 3, …, ω. `Bin` 1 + X²: 1, 2, 5, 26, …, finite each, ω.
  // `Str` 1 + ω·X: 1, 1 + ω, 1 + ω + ω², …, the degree without bound, ε₀, and `Lab` likewise over
  // ω `Nat`s. `Rose` lists of X: 1, ω, ε₀. `Even` 1 + `Odd`, `Odd` = `Even`: ω. `Via` 1 + |Box[Via]|:
  // ω. A product and a sum of them are over the settled values: ω² and 1 + ω.
  def spaces = counted(count)(
    Count.Countable -> "nat bin even via",
    Count.Epsilon -> "str rose lab",
    Count.Infinite(Card.Power) -> "pair",
    Count.Infinite(Card.Omega + Card.one) -> "opt"
  )

  // One answer for each value: 2^ω = ω for a `Nat`, 2^(ω²) = (2^ω)^ω = ε₀ for two, ω^ω = ε₀ for a
  // `Nat` to a `Nat`, 2^ε₀ = ε₀ for a `Str`, 2^(1 + ω) = 2ω for an option, and 2^(2^ω) = 2^ω = ω for a
  // predicate. `a` is the one `A` at each `Nat` (1), or one of two (2^ω = ω). `f(a)` is one `Nat`,
  // told apart as `n` is (ω), and `f: Nat => A` gives an `A` for each literal (ω).
  def given_ = counted(count)(
    Count.Countable -> "isZ pred pick size at",
    Count.Epsilon -> "suc isE both",
    Count.Infinite(Card.Omega + Card.Omega) -> "maybe",
    1 -> "same"
  )

  // Nothing at the site reads `Sec.s`, so a `Sec` is its length, ω, and 2^ω = ω; `Vis.s` is read, so
  // a `Vis` is a list of Strings, ε₀.
  def observed = counted(count)(Count.Countable -> "sec", Count.Epsilon -> "vis")

  // `Tree[Boolean]` 2 + X² is ω, `Tree[String]` ω + X² ε₀. `Expr[Boolean]` 2 + X + X³ (no `U`) is ω.
  // `Two` has two values, as `Boolean` has, and is another type: `Only[Boolean]` 2 + X is ω, and
  // `Only[Two]`, with no value, is not read.
  def applied = counted(count)(
    Count.Countable -> "treeB evalB onlyB",
    Count.Epsilon -> "treeS",
    Count.Unresolved(List("recursive type not read: r.Only")) -> "only2",
    Count.Unresolved(List("recursive type not read: r.Tree")) -> "treeN"
  )

  // A cycle through a function or a record's member may be tied lazily, one
  // through a set or a function's domain is no list of fields, a top counts by its place, an empty
  // class may stand for a field nothing reads, and `More` names itself with ever new arguments.
  def refused = counted(count)(
    List(
      "lz" -> "Lz",
      "self" -> "Self",
      "set" -> "SetR",
      "neg" -> "Neg",
      "top" -> "Top",
      "bad" -> "Bad",
      "more" -> "More",
      "name" -> "Name"
    )
      .map((name, cls) => Count.Unresolved(List(s"recursive type not read: r.$cls")) -> name)*
  )

}
