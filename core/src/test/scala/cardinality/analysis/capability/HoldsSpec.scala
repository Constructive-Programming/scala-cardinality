package cardinality.analysis.capability

import cardinality.analysis.inhabitation.*
import cardinality.{Compiled, EstimatesSpec}
import org.specs2.Specification
import org.specs2.execute.Result

// PB10 (register D63): the laws of a fold or a traversal and those of a monad or an applicative of the
// same constructor are assumed apart, and none says what a run of several sources holds. So `fa`, `fa`
// twice, … hold lists of lengths that say nothing of each other, and `pure(a)` holds `a` some number of
// times, the same for every `a`. Each count is derived above its check.
class HoldsSpec extends Specification {
  import Inhabitation.Count

  def is = s2"""
    A fold or a traversal beside the laws of a monad or an applicative (PB10)
      each run holds a list of its own                      $runs
      one that may be empty gives no element                $empty
      a fold that takes an element gives one                $filled
      a value of the constructor is one of the runs         $built
      with a traversal, one of them with other elements     $rebuilt
      pure holds copies of its value                        $lifted
      no count above has a reason                           $told
      runs in another applicative are a lower bound         $walked
      a member that adds values is left out                 $guessed
  """

  private val code = """package holds
    |trait Fold[F[_]] { def foldLeft[A, B](fa: F[A], b: B)(f: (B, A) => B): B }
    |trait Red[F[_]] extends Fold[F] { def reduceLeftTo[A, B](fa: F[A])(f: A => B)(g: (B, A) => B): B }
    |trait Fun[F[_]] { def map[A, B](fa: F[A])(f: A => B): F[B] }
    |trait Ap[F[_]] extends Fun[F] {
    |  def pure[A](a: A): F[A]
    |  def ap[A, B](ff: F[A => B])(fa: F[A]): F[B]
    |}
    |trait FlatM[F[_]] extends Fun[F] { def flatMap[A, B](fa: F[A])(f: A => F[B]): F[B] }
    |trait Mon[F[_]] extends Ap[F] with FlatM[F]
    |trait Trav[F[_]] extends Fun[F] with Fold[F] {
    |  def traverse[G[_], A, B](fa: F[A])(f: A => G[B])(using G: Ap[G]): G[F[B]]
    |}
    |trait Alt[F[_]] extends Ap[F] { def combineK[A](x: F[A], y: F[A]): F[A] }
    |object T {
    |  def head[F[_], A](fa: F[A])(using F: Fold[F], M: Mon[F]): Option[A] = ???
    |  def headFlat[F[_], A](fa: F[A])(using F: Fold[F], M: FlatM[F]): Option[A] = ???
    |  def headAp[F[_], A](fa: F[A])(using F: Fold[F], M: Ap[F]): Option[A] = ???
    |  def flag[F[_], A](fa: F[A])(using F: Fold[F], M: Mon[F]): Boolean = ???
    |  def call[F[_], A, B](k: A => F[B], a: A)(using F: Fold[F], M: Mon[F]): Option[B] = ???
    |  def some[F[_], A](fa: F[A])(using F: Fold[F], M: Mon[F]): A = ???
    |  def first[F[_], A](fa: F[A])(using F: Red[F], M: Mon[F]): A = ???
    |  def same[F[_], A](fa: F[A])(using F: Fold[F], M: Mon[F]): F[A] = ???
    |  def unit[F[_], A](fa: F[A])(using F: Fold[F], M: Mon[F]): F[Unit] = ???
    |  def other[F[_], A, B](fa: F[A])(using F: Fold[F], M: Mon[F]): F[B] = ???
    |  def sameTrav[F[_], A](fa: F[A])(using F: Trav[F], M: Mon[F]): F[A] = ???
    |  def otherTrav[F[_], A, B](fa: F[A])(using F: Trav[F], M: Mon[F]): F[B] = ???
    |  def lift[F[_], A](a: A)(using F: Fold[F], M: Mon[F]): F[A] = ???
    |  def liftTrav[F[_], A](a: A)(using F: Trav[F], M: Mon[F]): F[A] = ???
    |  def copies[F[_], A](a: A)(using F: Fold[F], M: Mon[F]): Option[A] = ???
    |  def copy[F[_], A](a: A)(using F: Red[F], M: Mon[F]): A = ???
    |}
    |object U {
    |  def walk[F[_], G[_], A, B, C](fa: F[A], fb: F[B])(f: (A, B) => G[C])(
    |    using M: FlatM[F], F: Trav[F], G: Ap[G]): G[F[C]] = ???
    |  def part[F[_], A, B, C](fa: F[A])(f: A => Either[B, C])(
    |    using F: Fold[F], M: Alt[F]): (F[B], F[C]) = ???
    |}
    |""".stripMargin

  private lazy val found: Map[String, Count] =
    Compiled.counts(List(Compiled.Input("Holds.scala", code)))

  private lazy val estimated: Map[String, Count] = EstimatesSpec.counts(code)

  private def all(expected: (String, String)*): Result = expected
    .map((name, count) => (found(s"holds.T.$name").render.aka(name) must beEqualTo(count)): Result)
    .reduce(_ and _)

  private def reasons(name: String): List[String] = estimated(s"holds.U.$name") match {
    case Count.Estimate(count, reasons) => count.render :: reasons
    case count                          => List(count.render)
  }

  // `fa` run k times holds n(k) elements, for every k, so an answer is chosen for each sequence of
  // lengths: ε₀, where two answers are at hand. `head` has none and an element, `flag` two, and `call`
  // runs `k(a)`. An applicative's laws, or `flatMap` alone, run `fa` again too.
  def runs =
    all("head" -> "ε₀", "headFlat" -> "ε₀", "headAp" -> "ε₀", "flag" -> "ε₀", "call" -> "ε₀")

  // Where every value of `F` is empty no `A` is at hand: 0.
  def empty = all("some" -> "0")

  // Every run holds one, so `first` chooses among them for each sequence of lengths: ε₀.
  def filled = all("first" -> "ε₀")

  // `same` runs `fa` as often as it chooses, by the lengths too: ε₀. So does `unit`. `other` has no `B`
  // to give where `fa` holds one: 0.
  def built = all("same" -> "ε₀", "unit" -> "ε₀", "other" -> "0")

  // `otherTrav` has nothing to put in one place: 0.
  def rebuilt = all("sameTrav" -> "ε₀", "otherTrav" -> "0")

  // No source, so one length m. `lift` is `pure(a)`, run once or often, as is `liftTrav`, which puts `a`
  // in each place: 1. `copies` is none or `a` for each m: 2^ω, ω. `copy` is `a`: 1.
  def lifted = all("lift" -> "1", "liftTrav" -> "1", "copies" -> "ω", "copy" -> "1")

  def told = found.collect {
    case (name, Count.Unresolved(_)) if name.startsWith("holds.T.") => name
  }.toList === Nil

  // `f` gives values of `G` for the elements of infinitely many runs: ε₀ at least.
  def walked = reasons("walk") must contain(beEqualTo("ε₀"), contain("a lower bound"))

  // `combineK` has no law here: a guess leaves it out.
  def guessed = reasons("part") must contain(contain("read as absent: holds.Alt.combineK"))
}
