package cardinality

import cardinality.EstimatesSpec.{counts, estimate}
import cardinality.analysis.inhabitation.Inhabitation.Count
import org.specs2.Specification

/** The estimates of a type the exact reading refuses, as `EstimatesSpec` pins them. */
class EstimatedTypesSpec extends Specification with cardinality.Tables {

  def is = s2"""
  A type with a fallback reading is a marked estimate
    a class beside a type parameter in a union is told apart      $openUnion
    a match type no reduction reads is one opaque value           $stuckMatch
    an abstract type met with a class is a value of each          $abstractMeet
    a class nested in a class is read by itself                   $nestedClass
    a subtype's parameter is the parent's argument that names it  $namedSlot
  """

  // `Bad | T`: `of` keeps `t` or makes a `Bad` of one Boolean, 3; `is` answers each `Bad` and any `T`,
  // 2^3. A guess: where `T` holds a `Bad` too, no test tells its value from a refusal.
  def openUnion = {
    val found = counts("""package e
      |final class Bad(val b: Boolean)
      |object U {
      |  def of[T](t: T): Bad | T = ???
      |  def is[T](r: Bad | T): Boolean = ???
      |}
      |""".stripMargin)
    List("of", "is").map(n => found(s"e.U.$n")) === List(3, 8).map(n =>
      estimate(Count.Finite(n), "a guess, a union's alternatives read as told apart: e.Bad | T")
    )
  }

  // `F[A]` may be any type, a pair or not, so `Fst[F[A]]` is a value of its own. `pick` gives `x` or
  // `y`, 2; `keep` gives `x`, since `z` is of the other component, 1.
  def stuckMatch = {
    val rows = counts("""package e
      |type Fst[T] = T match { case (f, s) => f }
      |type Snd[T] = T match { case (f, s) => s }
      |object U {
      |  def pick[F[_], A](x: Fst[F[A]], y: Fst[F[A]]): Fst[F[A]] = ???
      |  def keep[F[_], A](x: Fst[F[A]], z: Snd[F[A]]): Fst[F[A]] = ???
      |}
      |""".stripMargin)
    def guess(part: String) =
      s"a guess, a match type read as one opaque value: (F[A] match { case scala.Tuple2[f, s] => $part })"
    counted(rows)(
      estimate(Count.Finite(2), guess("f")) -> "e.U.pick",
      estimate(Count.Finite(1), guess("f"), guess("s")) -> "e.U.keep"
    )
  }

  // `x` is the one `C[A]`, and its `b` gives a Boolean four ways: 1 * 2^2.
  def abstractMeet =
    counts("""package e
      |trait Has { def b: Boolean }
      |object U { def both[C[_], A](x: C[A] & Has): (C[A], Boolean) = ??? }
      |""".stripMargin)("e.U.both") === estimate(
      Count.Finite(4),
      "a guess, an intersection with an abstract type read as a value of each part: C[A] & e.Has"
    )

  // `In` is its field `b`, 2 values: 2^2. A guess: `m` shows the `n` of the instance around `x`, so
  // the exact count is 2^4.
  def nestedClass =
    counts("""package e
      |trait Around { val n: Boolean; final class In(val b: Boolean) { def m: Boolean = n } }
      |object U { def read(x: Around#In): Boolean = ??? }
      |""".stripMargin)("e.U.read") === estimate(
      Count.Finite(4),
      "a guess, a class nested in a class or a body read by itself: e.Around.In"
    )

  // `Same` passes X to two contravariant slots, S and T, each below X: read as S, the first. `f(s)` and `g(s)` give an A, 2.
  def namedSlot =
    counts("""package e
      |sealed trait Q[-S, -T, A]
      |final case class Same[X, Y](f: X => Y, g: X => Y) extends Q[X, X, Y]
      |object U { def get[S, T, A](q: Q[S, T, A], s: S): A = ??? }
      |""".stripMargin)("e.U.get") === estimate(
      Count.Finite(2),
      "a sealed subtype's parameters read as its parent's arguments: e.Same"
    )

}
