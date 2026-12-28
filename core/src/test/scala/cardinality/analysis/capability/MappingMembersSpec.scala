package cardinality.analysis.capability

import cardinality.analysis.inhabitation.*
import cardinality.{Compiled, EstimatesSpec}
import org.specs2.Specification
import org.specs2.execute.Result

// PB6 (register D56): a member with the type of `map` is assumed to satisfy the identity law, so a
// value is a source mapped once. Each count is derived above its check.
class MappingMembersSpec extends Specification with cardinality.Tables {
  import Inhabitation.Count

  def is = s2"""
    Members with the type of map, assumed lawful (PB6)
      a value is one source mapped once                              $mapped
      contramap and dimap move their arguments the other way         $contravariant
      all such members of one constructor are one action             $oneAction
      a member natural in what it takes adds what it gives           $natural
      a member that is not natural keeps its reason                  $unnatural
      no law is asked of the code counted                            $asked
      one met after the marking is left out, as a guess              $absent
    Members no law is assumed of
      a member that keeps its types opens no instantiation           $keeps
  """

  private lazy val found: Map[String, Count] =
    Compiled.counts(List(Compiled.Input("Mapping.scala", code)))

  private def code = """package laws
    |trait Fun[F[_]] { def map[A, B](fa: F[A])(f: A => B): F[B] }
    |trait Lif[F[_]] {
    |  def map[A, B](fa: F[A])(f: A => B): F[B]
    |  def lift[A, B](f: A => B): F[A] => F[B]
    |  def imap[A, B](fa: F[A])(f: A => B)(g: B => A): F[B]
    |}
    |trait Inv[F[_]] { def imap[A, B](fa: F[A])(f: A => B)(g: B => A): F[B] }
    |trait Con[F[_]] { def contramap[A, B](fa: F[A])(f: B => A): F[B] }
    |trait Pro[F[_, _]] {
    |  def dimap[A, B, C, D](fab: F[A, B])(f: C => A)(g: B => D): F[C, D]
    |  def lmap[A, B, C](fab: F[A, B])(f: C => A): F[C, B]
    |  def rmap[A, B, C](fab: F[A, B])(f: B => C): F[A, C]
    |}
    |trait Pt[F[_]] extends Fun[F] { def pure[A](a: A): F[A] }
    |trait Vd[F[_]] extends Fun[F] { def void[A](fa: F[A]): F[Unit] }
    |trait Get[F[_]] extends Fun[F] { def get[A](fa: F[A]): A }
    |trait Mon[F[_]] extends Fun[F] { def flatMap[A, B](fa: F[A])(f: A => F[B]): F[B] }
    |trait Prd[F[_]] extends Fun[F] { def product[A, B](fa: F[A], fb: F[B]): F[(A, B)] }
    |trait Cat[F[_, _]] { def compose[A, B, C](f: F[B, C], g: F[A, B]): F[A, C] }
    |trait Up[F[_]] { def up[A](fa: F[A]): F[A] }
    |trait Flat[F[_]] { def flatten[A](ffa: F[F[A]]): F[A] }
    |object U {
    |  def one[F[_], A, B](fa: F[A], f: A => B)(using F: Fun[F]): F[B] = ???
    |  def two[F[_], A, B](fa: F[A], f: A => B, g: A => B)(using F: Fun[F]): F[B] = ???
    |  def none[F[_], A, B](fa: F[A])(using F: Fun[F]): F[B] = ???
    |  def same[F[_], A](fa: F[A])(using F: Fun[F]): F[A] = ???
    |  def unit[F[_], A](fa: F[A])(using F: Fun[F]): F[Unit] = ???
    |  def flag[F[_], A](fa: F[A])(using F: Fun[F]): F[Boolean] = ???
    |  def flags[F[_]](x: F[Boolean])(using F: Fun[F]): F[Boolean] = ???
    |  def sources[F[_], A, B, C](fa: F[A], fb: F[B], f: A => C, g: B => C)(using F: Fun[F]): F[C] = ???
    |  def made[F[_], A, B](k: A => F[A], a: A, f: A => B)(using F: Fun[F]): F[B] = ???
    |  def nested[F[_], A](fa: F[A])(using F: Fun[F]): F[F[A]] = ???
    |  def back[F[_], A, B](fa: F[A], f: B => A)(using F: Con[F]): F[B] = ???
    |  def halves[F[_], A](fa: F[A])(using F: Con[F]): F[(A, A)] = ???
    |  def both[F[_, _], A, B, C, D](fa: F[A, B], f: C => A, g: B => D)(using F: Pro[F]): F[C, D] = ???
    |  def ends[F[_, _], A, B](fa: F[A, B])(using F: Pro[F]): F[(A, A), Boolean] = ???
    |  def lifted[F[_], A, B](fa: F[A], f: A => B)(using F: Lif[F]): F[B] = ???
    |  def pointed[F[_], A, B](a: A, fa: F[A], f: A => B)(using F: Pt[F]): F[B] = ???
    |  def voided[F[_], A](fa: F[A])(using F: Vd[F]): F[Unit] = ???
    |  def got[F[_], A, B](fa: F[A], f: A => B)(using F: Get[F]): B = ???
    |  def inv[F[_], A, B](fa: F[A], f: A => B, g: B => A)(using F: Inv[F]): F[B] = ???
    |  def bound[F[_], A, B](fa: F[A], f: A => B)(using F: Mon[F]): F[B] = ???
    |  def paired[F[_], A, B](fa: F[A], f: A => B)(using F: Prd[F]): F[B] = ???
    |  def composed[F[_, _], A, B, C](g: F[A, B], f: F[B, C])(using F: Cat[F]): F[A, C] = ???
    |  def composedSame[F[_, _], A](g: F[A, A], f: F[A, A])(using F: Cat[F]): F[A, A] = ???
    |  def upped[F[_], A](fa: F[A])(using F: Up[F]): F[A] = ???
    |  def flat[F[_], A](ffa: F[F[A]])(using F: Flat[F]): F[A] = ???
    |}
    |""".stripMargin

  private def all(expected: (String, Count)*): Result =
    expected
      .map((name, count) => ((found(s"laws.$name").aka(name)) must beEqualTo(count)): Result)
      .reduce(_ and _)

  private def finite(expected: (String, Int)*): Result =
    all(expected.map((name, count) => s"U.$name" -> Count.Finite(count))*)

  private def refused(names: String*): Result = names
    .map(name =>
      (found(s"laws.$name").aka(name)) must beLike {
        case Count.Unresolved(reasons) =>
          reasons.exists(_.contains("instantiations not closed")) must beTrue
      }: Result
    )
    .reduce(_ and _)

  // The count of `F[B]` is the ways to a source `F[X]` times the functions `X => B`. From `fa: F[A]`:
  // `one` f, `two` f or g, `none` nothing; `same` the identity alone, `unit` the constant, `flag` true
  // or false (nothing reads an `A`). `flags` the 2^2 functions of a Boolean. `sources` `map(fa)(f)` or
  // `map(fb)(g)`. `made` maps `k(a)` by f or by `_ => f(a)`. `nested` maps `fa` by a function
  // `x => map(fa)(k)`, `k: A => A` the identity or the constant `x`: 2.
  def mapped = finite(
    "one" -> 1,
    "two" -> 2,
    "none" -> 0,
    "same" -> 1,
    "unit" -> 1,
    "flag" -> 2,
    "flags" -> 4,
    "sources" -> 2,
    "made" -> 2,
    "nested" -> 2
  )

  // `back` f; `halves` either half of the pair, 2; `both` f and g; `ends` a half and a constant, 2 · 2.
  def contravariant = finite("back" -> 1, "halves" -> 2, "both" -> 1, "ends" -> 4)

  // `map`, `lift` and `imap` are one action, as are `dimap`, `lmap` and `rmap`: `lifted` is `map(fa)(f)`. Each
  // implemented by the others is 1.
  def oneAction = finite("lifted" -> 1)
    .and(all("Lif.lift" -> Count.Finite(1), "Lif.map" -> Count.Finite(1)))
    .and(all("Pro.dimap" -> Count.Finite(1), "Pro.lmap" -> Count.Finite(1)))

  // `pure(b)` mapped is `pure` of the mapped value, so `pointed` is `pure(f(a))`, or `fa` mapped by f
  // or by `_ => f(a)`: 3. `get(map(fa)(f))` is `f(get(fa))`: 1. `void(map(fa)(f))` is `void(fa)`, but
  // `void` may be applied to its own result again: ω, and `fa` mapped to the constant, 1 more.
  def natural = finite("pointed" -> 3, "got" -> 1)
    .and(all("U.voided" -> Count.Infinite(Card.Omega + Card.one)))

  // `imap` alone, `flatMap` and `product` have laws of their own, not assumed.
  def unnatural = refused("U.inv", "U.bound", "U.paired")

  // `Lif.imap` built from `map`: the function back gives `g ∘ f: A => A`, so `fa` is mapped by any
  // `f ∘ (g ∘ f)ⁿ`: ω. The identity law asked of the body would leave `f` alone.
  def asked = all("Lif.imap" -> Count.Countable)

  // The goal's own `Bin[F]` joins a context already marked, and `zip` takes a mapped value at a type
  // it does not keep. It is left out: `fa` mapped by f, `~1`.
  def absent =
    EstimatesSpec.counts("""package late
      |trait Fun[F[_]] { def map[A, B](fa: F[A])(f: A => B): F[B] }
      |trait Bin[F[_]] { def zip[A, B](fa: F[A], fb: F[B]): F[(A, B)] }
      |object U {
      |  def f[F[_], A, B](fa: F[A], f: A => B)(using F: Fun[F]): Bin[F] => F[B] = ???
      |}
      |""".stripMargin)("late.U.f") === EstimatesSpec.estimate(
      Count.Finite(1),
      "a guess, a member that takes a mapped value at a type it does not keep, beside one already mapped read as absent"
    )

  // `compose` and `flatten` give types their arguments fix, so they never build at a type they choose:
  // `f ∘ g` alone, 1, and one `F[A]`, 1. On two arrows of `A` every word of them is distinct, ω, as is
  // `up` applied again and again.
  def keeps = finite("composed" -> 1, "flat" -> 1)
    .and(all("U.composedSame" -> Count.Countable, "U.upped" -> Count.Countable))

}
