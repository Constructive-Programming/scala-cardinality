package cardinality.compiled

import cardinality.Compiled
import org.specs2.Specification

/** The library traits read as their one abstract member (register D47), and what the model reads of
  * cats: `Eval` as its value (D58), and the collections that have an element (D59).
  */
class LawfulTraitsSpec extends Specification {

  def is = s2"""
  A library trait its one abstract member decides is that member
    as a stored value and as a constructor's parameter   $values
    as an input and as a result                          $methods
    whatever a class of the program overrides            $overridden
  `cats.Eval` is what it computes
    stored, taken and given                              $evaluated
    inside a member the applicative laws define          $sequenced
  A collection cats keeps from being empty has an element
    stored                                               $filled
    taken and given                                      $elements
    in its own class                                     $inside
  A member whose body restates the others of its class adds nothing
    where it has a body to agree with                    $composed
    whatever the result is of that constructor           $ran
    in its own class too                                 $owned
    or a new instance of its class                       $remade
    but not one it may hold                              $held
    and else stays a capability                          $chosen
  """

  private def rows(code: String, others: (String, String)*): Map[String, String] = {
    val report = Compiled.report(("L.scala" -> s"package l\n$code") +: others*)
    (report.methods.map(row => row.name.stripPrefix("l.") -> row.count.render) ++
      report.definitionRows.map(row =>
        row.definition.name.stripPrefix("l.") -> row.size.stripPrefix("≤")
      )).toMap
  }

  // At Boolean, two arguments are 4 inputs and one is 2: Int^4 = 2^128, 2^4 = 16, Int^2 = 2^64.
  // A `Callable[Boolean]` is a Boolean, and a Java function of Booleans 2^2 = 4. A definition prints
  // a wide capacity as a bound.
  def values = {
    val types = List(
      "Ordering[Boolean]" -> "2^128",
      "java.util.Comparator[Boolean]" -> "2^128",
      "Equiv[Boolean]" -> "16",
      "scala.util.hashing.Hashing[Boolean]" -> "2^64",
      "Comparable[Boolean]" -> "2^64",
      "java.util.concurrent.Callable[Boolean]" -> "2",
      "java.util.function.Function[Boolean, Boolean]" -> "4"
    )
    val found = rows(
      types.zipWithIndex
        .map { case ((tpe, _), i) => s"final case class C$i(x: $tpe)" }
        .mkString("\n")
    )
    types.indices.toList.flatMap(i => List(s"C$i", s"C$i.<init>")).map(found) ===
      types.flatMap((_, size) => List(size, size))
  }

  // `same` reads `equiv(x, x)`, one Boolean: 2^2. `flip` builds one from an `Equiv[A]` over any A:
  // at each pair (a, b) it reads `equiv` at the four pairs of a and b, 2^(2^4). `by` has one
  // `B` to compare for each `A`: the same.
  def methods = {
    val found = rows("""object M {
      |  def same[A](e: Equiv[A], x: A): Boolean = ???
      |  def flip[A](e: Equiv[A]): Equiv[A] = ???
      |  def by[A, B](f: A => B)(e: Equiv[B]): Equiv[A] = ???
      |}
      |""".stripMargin)
    List("M.same", "M.flip", "M.by").map(found) === List("4", "2^16", "2^16")
  }

  // `Loud` overrides `lt`: assumed to agree with `compare`.
  def overridden = rows("""final class Loud extends Ordering[Boolean] {
    |  def compare(x: Boolean, y: Boolean): Int = 0
    |  override def lt(x: Boolean, y: Boolean): Boolean = true
    |}
    |final case class Held(o: Ordering[Boolean])
    |""".stripMargin)("Held") === "2^128"

  private val eval = "Eval.scala" -> """package cats
    |sealed abstract class Eval[+A] { def value: A; def memoize: Eval[A] }
    |final case class Now[+A](value: A) extends Eval[A] { def memoize: Eval[A] = this }
    |final class Always[+A](f: () => A) extends Eval[A] {
    |  def value: A = f()
    |  def memoize: Eval[A] = new Later(f)
    |}
    |final class Later[+A](f: () => A) extends Eval[A] {
    |  lazy val value: A = f()
    |  def memoize: Eval[A] = this
    |}
    |""".stripMargin

  // An `Eval[Boolean]` is a Boolean, 2. `force` and `delay` are the identity, 1, `either` is `x` or `y`,
  // 2. `fold` gives `z` where there is no `a`, and else `f(a, ·)` of it any number of times: ω.
  def evaluated = {
    val found = rows(
      """import cats.Eval
      |final case class Held(e: Eval[Boolean])
      |object M {
      |  def force[A](e: Eval[A]): A = ???
      |  def delay[A](a: => A): Eval[A] = ???
      |  def either[A](x: Eval[A], y: Eval[A]): Eval[A] = ???
      |  def fold[A, B](a: Option[A], z: Eval[B])(f: (A, Eval[B]) => Eval[B]): Eval[B] = ???
      |}
      |""".stripMargin,
      eval
    )
    List("Held", "Held.<init>", "M.force", "M.delay", "M.either", "M.fold").map(found) ===
      List("2", "2", "1", "1", "2", "ω")
  }

  // `map2Eval` is `map2` at an `Eval`: `pure(a)` is the one `F[A]`, and `fa` and `fb` run in any order,
  // any number of times: ω.
  def sequenced = {
    val found = rows(
      """import cats.Eval
      |trait Ap[F[_]] {
      |  def pure[A](a: A): F[A]
      |  def ap[A, B](ff: F[A => B])(fa: F[A]): F[B]
      |  def map2Eval[A, B, Z](fa: F[A], fb: Eval[F[B]])(f: (A, B) => Z): Eval[F[Z]]
      |}
      |object N {
      |  def lift[F[_], A](a: A)(using F: Ap[F]): F[A] = ???
      |  def both[F[_], A, B](a: F[A], b: Eval[F[B]])(using F: Ap[F]): Eval[F[(A, B)]] = ???
      |}
      |""".stripMargin,
      eval
    )
    List("N.lift", "N.both").map(found) === List("1", "ω")
  }

  private val nonEmpty = "NonEmpty.scala" -> """package cats.data
    |final class NonEmptySeq[+A] private (val toSeq: Seq[A]) extends AnyVal {
    |  def head: A = toSeq.head
    |  def append[B >: A](b: B): NonEmptySeq[B] = new NonEmptySeq(toSeq :+ b)
    |}
    |object NonEmptySeq {
    |  def fromSeqUnsafe[A](xs: Seq[A]): NonEmptySeq[A] = new NonEmptySeq(xs)
    |}
    |object NonEmptyChainImpl { private[data] type Base; type Type[+A] <: Base }
    |object NonEmptySetImpl { private[data] type Base; type Type[A] <: Base }
    |object NonEmptyMapImpl { private[data] type Base; type Type[K, +A] <: Base }
    |type NonEmptyChain[+A] = NonEmptyChainImpl.Type[A]
    |type NonEmptySet[A] = NonEmptySetImpl.Type[A]
    |type NonEmptyMap[K, +A] = NonEmptyMapImpl.Type[K, A]
    |""".stripMargin

  // A first element and a list of others: 2 of a Boolean, before ω lists. A set of Booleans that is not
  // empty is one of 2^2 - 1, a map to Booleans one of 3^2 - 1. Over any `A` the set is one of 2^|A| - 1.
  def filled = {
    val found = rows(
      """import cats.data.*
      |final case class Seqs(x: NonEmptySeq[Boolean])
      |final case class Chains(x: NonEmptyChain[Boolean])
      |final case class Sets(x: NonEmptySet[Boolean])
      |final case class Maps(x: NonEmptyMap[Boolean, Boolean])
      |final case class Any[A](x: NonEmptySet[A])
      |final case class Both[A](x: NonEmptySet[A], y: Boolean)
      |""".stripMargin,
      nonEmpty
    )
    List("Seqs", "Chains", "Sets", "Sets.<init>", "Maps", "Maps.<init>", "Any", "Both").map(
      found
    ) ===
      List("2ω", "2ω", "3", "3", "8", "8", "2^|A| - 1", "2·(2^|A| - 1)")
  }

  // `first` and `chain` are `list`, an element and others. `ask` is called at one of the 3 sets of
  // Booleans that are not empty; `tell` is 2 for each of them, 2^3.
  def elements = {
    val found = rows(
      """import cats.data.*
      |object M {
      |  def list[A](x: A, xs: List[A]): A = ???
      |  def first[A](xs: NonEmptySeq[A]): A = ???
      |  def chain[A](xs: NonEmptyChain[A]): A = ???
      |  def ask[A](f: NonEmptySet[Boolean] => A): A = ???
      |  def tell(s: NonEmptySet[Boolean]): Boolean = ???
      |}
      |""".stripMargin,
      nonEmpty
    )
    (List("M.first", "M.chain").map(found).distinct === List(found("M.list")))
      .and(List("M.ask", "M.tell").map(found) === List("3", "8"))
  }

  // `head` is `list`, on the instance. `append` makes a sequence of more elements, and a sequence that
  // may be empty makes none.
  def inside = {
    val found = rows(
      """object M {
      |  def list[A](x: A, xs: List[A]): A = ???
      |  def more[A, B >: A](x: A, xs: List[A], b: B): (B, List[B]) = ???
      |}
      |""".stripMargin,
      nonEmpty
    )
    List("head", "append", "fromSeqUnsafe").map(m => found(s"cats.data.NonEmptySeq.$m")) ===
      List(found("M.list"), found("M.more"), "0")
  }

  // A trait of `pure` and `ap`, with `member` beside them and an override of it.
  private def composing(member: String, over: String) = rows(s"""
    |trait Show1[F[_]] { def show: F[Unit] => String }
    |trait Ap[F[_]] {
    |  def pure[A](a: A): F[A]
    |  def ap[A, B](ff: F[A => B])(fa: F[A]): F[B]
    |  $member
    |}
    |trait Alt[F[_]] extends Ap[F] { $over }
    |object N {
    |  def lift[F[_], A](a: A)(using F: Ap[F]): F[A] = ???
    |  def both[F[_], A, B](a: F[A], b: F[B])(using F: Ap[F]): F[(A, B)] = ???
    |}
    |""".stripMargin)

  // The composed instance is built from `pure` and `ap`: `lift` is `pure(a)`, 1, and `both` is ω, as
  // without the member.
  def composed = {
    val compose = """def compose[G[_]](using G: Ap[G]): Ap[[A] =>> F[G[A]]] =
      |    new Ap[[A] =>> F[G[A]]] {
      |      def pure[A](a: A) = ???
      |      def ap[A, B](ff: F[G[A => B]])(fa: F[G[A]]) = ???
      |    }""".stripMargin
    val found = composing(compose, s"override $compose")
    List("N.lift", "N.both").map(found) === List("1", "ω")
  }

  // As above: what `run` gives is a term of its arguments, `pure` and `ap`. One that gives a value of the
  // class's own `F` around the caller's constructor is not ruled on.
  def ran = {
    val run = "def run[G[_], A, B](fa: F[A], f: A => G[B])(using G: Ap[G]): G[B]"
    val inner = "def run[G[_], A](fga: G[F[A]])(using G: Ap[G]): F[G[A]]"
    val found = composing(s"$run = ???", s"override $run = ???")
    (List("N.lift", "N.both").map(found) === List("1", "ω")).and(
      List(composing(run, ""), composing(s"$inner = ???", s"override $inner = ???"))
        .map(_("N.lift")) === List("?", "?")
    )
  }

  // `one` is `unit`, whatever class the instance is of: its `run` is the one here.
  def owned = rows("""
    |trait Own[F[_]] {
    |  def unit: F[Boolean]
    |  def run[G[_], A](ga: G[A]): G[A] = ga
    |  def one: F[Boolean] = unit
    |}
    |object Sub extends Own[Option] {
    |  def unit = None
    |  override def run[G[_], A](ga: G[A]): G[A] = ga
    |}
    |""".stripMargin)("Own.one") === "1"

  private val op = """
    |trait Op[A] {
    |  def on(x: A): Boolean
    |  def negated: Op[A] = new Op[A] { def on(x: A) = !Op.this.on(x) }
    |  def and(that: Boolean): Op[A] = x => on(x) && that
    |  def asks(x: A): Boolean = on(x)
    |}
    |trait Same[A] extends Op[A] { override def negated: Same[A] = this }
    |object Sub extends Same[Int] {
    |  def on(x: Int) = true
    |  override def negated: Same[Int] = this
    |  override def and(that: Boolean): Op[Int] = this
    |}
    |object N {
    |  def test[A](x: A)(using O: Op[A]): Boolean = ???
    |  def same[A](x: A)(using O: Same[A]): Boolean = ???
    |}
    |""".stripMargin

  // `on(x)` is all an `Op` tells of `x`: 2^2 bodies. An override of `negated` agrees with the first body,
  // whichever class declares it.
  def remade = {
    val found = rows(op)
    List("N.test", "N.same", "Op.asks").map(found) === List("4", "4", "4")
  }

  // `next` is this node where nothing else is said, and an override gives another: a list of nodes.
  def held = rows("""
    |trait Node { def on: Boolean; def next: Node = this }
    |final class Link(val on: Boolean, override val next: Node) extends Node
    |object N { def test(n: Node): Boolean = ??? }
    |""".stripMargin)("N.test") === "?"

  // An abstract one says nothing of what it gives, and an instance of another trait is not composed of
  // this one's members.
  def chosen = {
    val open = composing("def compose[G[_]](using G: Ap[G]): Ap[[A] =>> F[G[A]]]", "")
    val other = composing(
      "def shown[G[_]](using G: Ap[G]): Show1[[A] =>> F[G[A]]] = ???",
      "override def shown[G[_]](using G: Ap[G]): Show1[[A] =>> F[G[A]]] = ???"
    )
    List(open, other).map(_("N.lift")) === List("?", "?")
  }

}
