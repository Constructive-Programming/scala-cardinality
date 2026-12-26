package cardinality.compiled

import cardinality.Compiled
import cardinality.analysis.inhabitation.Card
import cardinality.analysis.inhabitation.Inhabitation.Count
import org.specs2.Specification

/** Recursive data is its least fixed point: over no type parameter one value space (register D51),
  * over one a sequence before an end (register D52).
  */
class RecursiveDataSpec extends Specification with cardinality.Tables {

  def is = s2"""
  Recursive data over no type parameter
    is as many values as its finite unfoldings reach   $spaces
    is a choice for each value where it is given       $given_
    is read with what the site sees of it              $observed
    is what its cases are at the types written         $applied
    is not read where its space is no least one        $refused
  Recursive data over a type parameter
    is read as the list it is                          $listed
    is as many values as its trees                     $trees
    is a choice for each tree where it is given        $treesGiven
    is built by its constructors                       $constructed
    is not read through a proof, a function or ever new arguments $notRegular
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
    |final case class Wide(n: Nat, i: Int)
    |enum Has { case E; case C(w: Wide, h: Has) }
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
    |  def has(h: Has): Boolean = ???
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
  // told apart as `n` is (ω), and `f: Nat => A` gives an `A` for each literal (ω). `Has`, lists of ω
  // `Wide`s, is ε₀, whatever is rounded in the size of a `Wide`.
  def given_ = counted(count)(
    Count.Countable -> "isZ pred pick size at",
    Count.Epsilon -> "suc isE both has",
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

  private lazy val open = Compiled.counts(
    List(
      Compiled.Input(
        "O.scala",
        """package o
    |enum Nat { case Z; case S(n: Nat) }
    |enum L[A] { case E(); case C(h: A, t: L[A]) }
    |enum T[A] { case Leaf(a: A); case Node(l: T[A], r: T[A]) }
    |enum B[A] { case E(); case N(l: B[A], a: A, r: B[A]) }
    |enum R[A] { case N(a: A, kids: List[R[A]]) }
    |enum Fl[A] { case F(b: Boolean); case N(a: A, l: Fl[A], r: Fl[A]) }
    |enum S[A] { case F(s: String); case N(a: A, l: S[A]) }
    |enum K[A] { case E(a: A); case N(l: K[A]) }
    |enum Ev[A] { case E(); case C(a: A, o: Od[A]) }
    |enum Od[A] { case C(a: A, e: Ev[A]) }
    |enum Lab[A] { case E(a: A); case N(n: Nat, l: Lab[A]) }
    |enum More[A] { case E(); case C(a: A, m: More[(A, A)]) }
    |enum Expr[A] { case B(b: Boolean) extends Expr[Boolean]
    |  case If(c: Expr[Boolean], t: Expr[A], e: Expr[A]) }
    |enum Fn[A] { case E(a: A); case C(n: Boolean => Fn[A]) }
    |enum Bad[A] { case C(a: A, n: Bad[A]) }
    |final class Tag(val on: Boolean)
    |trait Up[E] { def up(t: Tag)(ev: Tag <:< E): E }
    |object U {
    |  def head[A](l: L[A]): A = ???
    |  def last[A](l: L[A]): Option[A] = ???
    |  def size[A](l: L[A]): Boolean = ???
    |  def reverse[A](l: L[A]): L[A] = ???
    |  def map[A, C](l: L[A], f: A => C): L[C] = ???
    |  def nil[A]: L[A] = ???
    |  def one[A](a: A): L[A] = ???
    |  def leafless[A]: T[A] = ???
    |  def tree[A](a: A, b: A): T[A] = ???
    |  def empty[A]: B[A] = ???
    |  def rose[A](a: A): R[A] = ???
    |  def flags[A]: Fl[A] = ???
    |  def flagged[A](a: A): Fl[A] = ???
    |  def names[A]: S[A] = ???
    |  def named[A](a: A): S[A] = ???
    |  def first[A](t: T[A]): A = ???
    |  def unit[A](t: T[A]): Unit = ???
    |  def both[A](t: T[A], u: T[A]): A = ???
    |  def root[A](t: B[A]): A = ???
    |  def top[A](t: R[A]): A = ???
    |  def flag[A](t: Fl[A]): Boolean = ???
    |  def name[A](t: S[A]): Boolean = ???
    |  def depth[A](t: K[A]): Boolean = ???
    |  def even[A](t: Ev[A]): A = ???
    |  def odd[A](t: Od[A]): A = ???
    |  def label[A](t: Lab[A]): Boolean = ???
    |  def more[A](t: More[A]): Boolean = ???
    |  def eval[A](e: Expr[A]): A = ???
    |  def lazily[A](t: Fn[A]): Boolean = ???
    |  def bad[A](t: Bad[A]): Boolean = ???
    |  def above[E](x: Boolean): Up[E] = ???
    |}
    |""".stripMargin
      )
    )
  )

  private def opened(name: String) = open(s"o.U.$name")

  // `L[A]` is `List[A]`: no A of an empty one (0), an A or none at each length (ω), a Boolean at
  // each (ω), a list of what each holds, ω^ω, and of their images likewise.
  def listed = counted(opened)(
    0 -> "head",
    Count.Countable -> "last size one",
    Count.Epsilon -> "reverse map",
    1 -> "nil"
  )

  // Without an A a `T[A]` has no leaf (0), a `B[A]` is the empty tree (1), an `Fl[A]` a Boolean leaf (2)
  // and an `S[A]` a String (ω). With one, the trees of each size: finitely many (ω), from ω leaves
  // `S = ω + S` (ωⁿ), and for `R[A]`, a list of itself, ε₀.
  def trees = counted(opened)(
    0 -> "leafless",
    1 -> "empty",
    2 -> "flags",
    Count.Countable -> "tree flagged names",
    Count.Infinite(Card.Power) -> "named",
    Count.Epsilon -> "rose"
  )

  // A tree of n leaves gives one of n As, two at two: ω. Two trees are ω² inputs, `2^(ω²)`: ε₀, as
  // for two `Nat`s. An empty tree has none: 0, for `Ev`, whose
  // `Od` has one or more, too. A Boolean of each tree is ω for finitely many of each size, `K[A]`,
  // one tree at each depth, included, and ε₀ where the leaves (`S`) or the nodes (`Lab`) hold
  // ω values, as for `R[A]`. A Unit is one.
  def treesGiven = counted(opened)(
    Count.Countable -> "first flag depth odd",
    0 -> "root even",
    Count.Epsilon -> "both top name label",
    1 -> "unit"
  )

  // From the trees a constructor is given, a tree of their As: ω^ω. `Fl.N`'s position holds Booleans
  // the caller does not supply beside As, so it is its space: one unit, ω, for each of the two.
  def constructed = counted(name => open(s"o.$name.<init>"))(
    Count.Epsilon -> "L.C T.Node B.N R.N",
    1 -> "L.E T.Leaf",
    Count.Infinite(Card.Power) -> "Fl.N"
  )

  // A case pinned to a type holds a proof, `Fn`'s cycle may be tied lazily, `More` has no end of
  // instances and `Bad` no value. A proof of a type read for an equation is read at its values: `up`
  // gives `ev` of either Boolean of `t` and of `x`, 2^(2 · 2).
  def notRegular = counted(opened)(
    (16 -> "above") ::
      List("more" -> "More", "eval" -> "Expr", "lazily" -> "Fn", "bad" -> "Bad")
        .map((name, cls) => Count.Unresolved(List(s"recursive type not read: o.$cls")) -> name)*
  )

}
