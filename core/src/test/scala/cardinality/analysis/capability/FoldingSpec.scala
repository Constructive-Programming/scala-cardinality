package cardinality.analysis.capability

import cardinality.Compiled
import cardinality.analysis.inhabitation.*
import org.specs2.Specification
import org.specs2.execute.Result

// PB9 (register D62): a member with the type of `foldLeft` gives the elements of a value in order, by
// parametricity a list, and the fold laws say that every such member gives the same. A value of its
// constructor is then that list and itself. A count is the product over the list's length n of the
// counts at n. Each is derived above its check.
class FoldingSpec extends Specification {
  import Inhabitation.Count

  def is = s2"""
    A member with the type of foldLeft, assumed lawful (PB9)
      leaves its constructor's values as they are           $kept
      and tells what they hold                              $read
      by a reduceLeftTo, an element at least                $filled
      beside a map, they are mapped                         $mapped
      a callable gives such values too                      $made
      a function takes them                                 $taken
      a value holds others                                  $nested
      through the bound of an abstract type                 $bounded
      a member with a body agrees with it                   $agreed
    No fold
      beside a member that gives values at any type         $free
      a monad's laws or another mapping's                   $beside
      nor where an override may read more                   $apart
  """

  private val code = """package folds
    |trait FoldL[F[_]] { def foldLeft[A, B](fa: F[A], b: B)(f: (B, A) => B): B }
    |trait Fold[F[_]] extends FoldL[F] {
    |  def foldRight[A, B](fa: F[A], b: B)(f: (A, B) => B): B
    |  def size[A](fa: F[A]): Int = foldLeft(fa, 0)((n, _) => n + 1)
    |}
    |trait Red[F[_]] extends Fold[F] {
    |  def reduceLeftTo[A, B](fa: F[A])(f: A => B)(g: (B, A) => B): B
    |  override def size[A](fa: F[A]): Int = 1
    |}
    |trait Odd[F[_]] {
    |  def odd[A](fa: F[A]): Boolean
    |  def even[A](fa: F[A]): Boolean = !odd(fa)
    |}
    |trait Loud[F[_]] extends Odd[F] { override def even[A](fa: F[A]): Boolean = true }
    |trait Fun[F[_]] { def map[A, B](fa: F[A])(f: A => B): F[B] }
    |trait Inv[F[_]] { def imap[A, B](fa: F[A])(f: A => B)(g: B => A): F[B] }
    |trait One[F[_]] { def one[A](a: A): F[A] }
    |trait Mon[F[_]] extends Fun[F] {
    |  def pure[A](a: A): F[A]
    |  def flatMap[A, B](fa: F[A])(f: A => F[B]): F[B]
    |}
    |trait Ops[F[_], A] {
    |  type C <: FoldL[F]
    |  def self: F[A]
    |  val laws: C
    |}
    |trait Maps[F[_], A] {
    |  type C <: Fun[F]
    |  def self: F[A]
    |  val laws: C
    |}
    |object T {
    |  def same[F[_], A](fa: F[A])(using F: Fold[F]): F[A] = ???
    |  def pick[F[_], A](fa: F[A], fb: F[A])(using F: Fold[F]): F[A] = ???
    |  def other[F[_], A, B](fa: F[A])(using F: Fold[F]): F[B] = ???
    |  def some[F[_], A](fa: F[A])(using F: Fold[F]): A = ???
    |  def head[F[_], A](fa: F[A])(using F: Fold[F]): Option[A] = ???
    |  def flag[F[_], A](fa: F[A])(using F: Fold[F]): Boolean = ???
    |  def list[F[_], A](fa: F[A])(using F: Fold[F]): List[A] = ???
    |  def first[F[_], A](fa: F[A])(using F: Red[F]): A = ???
    |  def none[F[_], A, B](fa: F[A])(using F: Red[F]): B = ???
    |  def redo[F[_], A](fa: F[A])(using F: Fold[F], M: Fun[F]): F[A] = ???
    |  def unit[F[_], A](fa: F[A])(using F: Fold[F], M: Fun[F]): F[Unit] = ???
    |  def lists[F[_], A, B](fa: F[A], f: A => B)(using F: Fold[F], M: Fun[F]): List[B] = ???
    |  def call[F[_], A, B](k: A => F[B], a: A)(using F: Fold[F]): Option[B] = ???
    |  def callFull[F[_], A, B](k: A => F[B], a: A)(using F: Red[F]): B = ???
    |  def many[F[_], A](k: String => F[A])(using F: Fold[F]): A = ???
    |  def manyFull[F[_], A](k: String => F[A])(using F: Red[F]): A = ???
    |  def eats[F[_], A](fa: F[A], g: F[A] => A)(using F: Fold[F]): A = ???
    |  def eatsNone[F[_], A, B](fa: F[A], g: F[B] => A)(using F: Fold[F]): B = ???
    |  def both[F[_], G[_], A](fga: F[G[A]])(using F: Red[F], G: Red[G]): A = ???
    |  def inner[F[_], G[_], A](fga: F[G[A]])(using F: Fold[F], G: Fun[G]): Option[G[Unit]] = ???
    |  def opsHead[F[_], A](ops: Ops[F, A]): Option[A] = ???
    |  def opsMap[F[_], A, B](ops: Maps[F, A], f: A => B): F[B] = ???
    |  def lone[F[_], A](a: A)(using O: One[F], F: Fold[F], M: Fun[F]): Option[A] = ???
    |  def monad[F[_], A](fa: F[A])(using F: Fold[F], M: Mon[F]): Option[A] = ???
    |  def inv[F[_], A](fa: F[A])(using F: Fold[F], M: Inv[F]): Option[A] = ???
    |  def odd[F[_], A](fa: F[A])(using F: Odd[F]): Boolean = ???
    |}
    |""".stripMargin

  private lazy val found: Map[String, Count] =
    Compiled.counts(List(Compiled.Input("Folds.scala", code)))

  private def all(expected: (String, String)*): Result = expected
    .map((name, count) => (found(s"folds.T.$name").render.aka(name) must beEqualTo(count)): Result)
    .reduce(_ and _)

  // `same` has `fa` alone: 1. `pick` has two for each pair of lengths, a choice for infinitely many m at
  // each of infinitely many n: ε₀, as two lists and two tokens have. `other` has none: 0.
  def kept = all("same" -> "1", "pick" -> "ε₀", "other" -> "0")

  // `some` finds nothing in an empty value: 0. `head` has n + 1 answers, `flag` 2: ω. `list` is any list
  // of the n: ω at n = 1, ε₀ in all.
  def read = all("some" -> "0", "head" -> "ω", "flag" -> "ω", "list" -> "ε₀")

  // From n = 1: `first` is one of n, ω. `none` has no `B` to give: 0.
  def filled = all("first" -> "ω", "none" -> "0")

  // `redo` maps an element to itself or to one of the n: n + 1, ω, where `map` alone gives 1. `unit` has
  // one function to map by: 1. `lists` is any list of the n images: ε₀.
  def mapped = all("redo" -> "ω", "unit" -> "1", "lists" -> "ε₀")

  // `k(a)` is one value of n elements: `call` n + 1, and `callFull` n from n = 1. Every `k(s)` of `many`
  // may be empty: 0. `manyFull` chooses among infinitely many values in infinitely many ways: ε₀.
  def made = all("call" -> "ω", "callFull" -> "ω", "many" -> "0", "manyFull" -> "ε₀")

  // `eats` is one of n elements or `g(fa)`: n + 1. `eatsNone` has no `F[B]` for `g`: 0.
  def taken = all("eats" -> "ω", "eatsNone" -> "0")

  // `both` is one element of n lists of m ≥ 1: n·m, chosen for infinitely many m at each n: ε₀. `inner`
  // maps one of n values of `G`, or gives none: n + 1.
  def nested = all("both" -> "ε₀", "inner" -> "ω")

  // `laws` is read as its type's bound: `head`, and `map` by `f` alone.
  def bounded = all("opsHead" -> "ω", "opsMap" -> "1")

  // `size` is overridden (`Red`) and takes an `F[A]`. That no count above has a reason says that it adds
  // nothing, nor does `foldRight`.
  def agreed = found.collect {
    case (name, Count.Unresolved(_)) if name.startsWith("folds.T.") => name.drop(8)
  }.toSet === Set("lone", "monad", "inv")

  private def reasons(name: String): List[String] = found(s"folds.T.$name") match {
    case Count.Unresolved(reasons) => reasons
    case count                     => List(count.render)
  }

  private def unread(name: String) = reasons(name) must contain(contain("folds.Fold.fold"))

  // `one(a)` holds `a` some number of times, by naturality, and `None` is not `a` where it is more than
  // none: the count is not the 2 of a context that says nothing of what it holds.
  def free = unread("lone")

  def beside = unread("monad").and(unread("inv"))

  // `Odd` folds nothing: `even`, overridden, may say more than `odd`, two flags in all, 2^4.
  def apart = all("odd" -> "16")
}
