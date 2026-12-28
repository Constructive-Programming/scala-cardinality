package cardinality.analysis.capability

import cardinality.analysis.inhabitation.*
import cardinality.capacity.Tier
import cardinality.{Compiled, EstimatesSpec}
import org.specs2.Specification
import org.specs2.execute.Result

// PB7 (register D57): the laws of a monad and of an applicative are assumed of the members a context
// gives, so a value is `pure` of a value or sources run in order. Each count is derived above its
// check. A source may run any number of times, so a goal with one is built in no way or without end.
class SequencingSpec extends Specification with cardinality.Tables {
  import Inhabitation.Count

  def is = s2"""
    A monad's members, assumed lawful (PB7)
      with no source to run a value is `pure` of one               $lifted
      a source runs again and again                                $running
      what a source gives may be needed to go on                   $needed
      what each source gives is chosen for each value              $chosen
      a member that gives a value of any type from none ends    $ended
      a `map` beside `flatMap` and no `pure`                       $unlifted
      the goals of other types are counted as they were            $others
    An applicative's members, assumed lawful (PB7)
      the rest cannot use what a source gives to choose another    $applicative
      the members both have by definition add nothing              $defined
      so do `ifA`, `whenA` and `map2Eval`                          $derived
      one that loses what a source gives has no laws by itself     $losing
    What the laws do not settle
      a tier that hangs on how often a value was given             $unsettled
      a member no law defines keeps the reason                     $lawless
      one that joins later is refused, or left out as a guess      $late
      members left out as a guess                                  $absent
  """

  private val Undefined = "a member the laws of its monad or applicative do not define"

  private lazy val found: Map[String, Count] =
    Compiled.counts(List(Compiled.Input("Sequencing.scala", code)))

  private def code = """package laws
    |trait Mon[F[_]] { def pure[A](a: A): F[A]; def flatMap[A, B](fa: F[A])(f: A => F[B]): F[B] }
    |trait Bnd[F[_]] {
    |  def map[A, B](fa: F[A])(f: A => B): F[B]
    |  def flatMap[A, B](fa: F[A])(f: A => F[B]): F[B]
    |  def flatten[A](ffa: F[F[A]]): F[A]
    |}
    |trait Prd[F[_]] {
    |  def map[A, B](fa: F[A])(f: A => B): F[B]
    |  def product[A, B](fa: F[A], fb: F[B]): F[(A, B)]
    |}
    |trait Apv[F[_]] { def pure[A](a: A): F[A]; def ap[A, B](ff: F[A => B])(fa: F[A]): F[B] }
    |trait All[F[_]] {
    |  def pure[A](a: A): F[A]
    |  def map[A, B](fa: F[A])(f: A => B): F[B]
    |  def ap[A, B](ff: F[A => B])(fa: F[A]): F[B]
    |  def ap2[A, B, C](ff: F[(A, B) => C])(fa: F[A], fb: F[B]): F[C]
    |  def map2[A, B, C](fa: F[A], fb: F[B])(f: (A, B) => C): F[C]
    |  def productL[A, B](fa: F[A], fb: F[B]): F[A]
    |  def productR[A, B](fa: F[A], fb: F[B]): F[B]
    |  def void[A](fa: F[A]): F[Unit]
    |}
    |final case class Later[A](value: () => A)
    |trait Ifs[F[_]] extends All[F] {
    |  def ifA[A](c: F[Boolean])(t: F[A], e: F[A]): F[A]
    |  def whenA[A](c: Boolean)(fa: => F[A]): F[Unit]
    |  def map2Eval[A, B, Z](fa: F[A], fb: Later[F[B]])(f: (A, B) => Z): Later[F[Z]]
    |}
    |trait Rec[F[_]] extends Mon[F] { def tailRecM[A, B](a: A)(f: A => F[Either[A, B]]): F[B] }
    |trait Fun[F[_]] { def map[A, B](fa: F[A])(f: A => B): F[B] }
    |trait Left[F[_]] extends Fun[F] { def productL[A, B](fa: F[A], fb: F[B]): F[A] }
    |trait Tap[F[_]] extends Fun[F] { def flatTap[A, B](fa: F[A])(f: A => F[B]): F[A] }
    |trait In[F[_], G[_]] extends Prd[F] {
    |  def in[A, B, Z](fa: F[A], gb: G[F[B]])(f: (A, B) => Z): G[F[Z]]
    |}
    |trait Err[F[_]] extends Mon[F] { def attempt[A](fa: F[A]): F[Option[A]] }
    |trait Fail[F[_]] extends Mon[F] { def fail[A]: F[A]; def raise[A](e: Boolean): F[A] }
    |trait Emp[F[_]] extends Apv[F] { def empty[A]: F[A] }
    |trait Get[F[_]] { def get[A](fa: F[A]): A }
    |object M {
    |  def lift[F[_], A](a: A)(using F: Mon[F]): F[A] = ???
    |  def unit[F[_], A](a: A)(using F: Mon[F]): F[Unit] = ???
    |  def flag[F[_], A](a: A)(using F: Mon[F]): F[Boolean] = ???
    |  def two[F[_], A](t: A, e: A)(using F: Mon[F]): F[A] = ???
    |  def pairs[F[_], A](b: Boolean, t: A, e: A)(using F: Mon[F]): F[(A, A)] = ???
    |  def applied[F[_], A, B](a: A, k: A => B)(using F: Mon[F]): F[B] = ???
    |  def same[F[_], A](fa: F[A])(using F: Mon[F]): F[A] = ???
    |  def step[F[_], A, B](fa: F[A], f: A => F[B])(using F: Mon[F]): F[B] = ???
    |  def call[F[_], A, B](a: A, f: A => F[B])(using F: Mon[F]): F[B] = ???
    |  def steps[F[_], A, B, C](a: A, f: A => F[B], g: B => F[C])(using F: Mon[F]): F[C] = ???
    |  def nested[F[_], A](ffa: F[F[A]])(using F: Mon[F]): F[A] = ???
    |  def none[F[_], A, B](fa: F[A])(using F: Mon[F]): F[B] = ???
    |  def maybe[F[_], A](o: F[Option[A]])(using F: Mon[F]): F[A] = ???
    |  def orElse[F[_], A](o: F[Option[A]], d: F[A])(using F: Mon[F]): F[A] = ???
    |  def stuck[F[_], A, B](o: F[Option[A]], k: A => F[B])(using F: Mon[F]): F[B] = ???
    |  def texts[F[_], A](s: F[String], fa: F[A])(using F: Mon[F]): F[A] = ???
    |  def text[F[_], A](fa: F[A])(using F: Mon[F]): F[String] = ???
    |  def read[F[_], A](fa: F[A], g: A => String)(using F: Mon[F]): F[String] = ???
    |  def err[F[_], A](fa: F[A])(using F: Err[F]): F[A] = ???
    |}
    |object E {
    |  def ends[F[_], A](using F: Fail[F]): F[A] = ???
    |  def lift[F[_], A](a: A)(using F: Fail[F]): F[A] = ???
    |  def same[F[_], A](fa: F[A])(using F: Fail[F]): F[A] = ???
    |  def zip[F[_], A](using F: Emp[F]): F[A] = ???
    |}
    |object B {
    |  def lift[F[_], A](a: A)(using F: Bnd[F]): F[A] = ???
    |  def same[F[_], A](fa: F[A])(using F: Bnd[F]): F[A] = ???
    |  def step[F[_], A, B](fa: F[A], f: A => F[B])(using F: Bnd[F]): F[B] = ???
    |}
    |object O {
    |  def ite[F[_], A](b: Boolean, t: A, e: A)(using F: Mon[F]): A = ???
    |  def iteRun[F[_], A](b: Boolean, t: A, e: A, c: F[Boolean], x: F[A])(using F: Mon[F]): A = ???
    |  def iteZip[F[_], A](b: Boolean, t: A, e: A, c: F[Boolean], x: F[A])(using F: Prd[F]): A = ???
    |  def out[F[_], A](fa: F[A])(using F: Mon[F]): A = ???
    |}
    |object P {
    |  def both[F[_], A, B, C](a: F[A], b: F[B], f: (A, B) => C)(using F: Prd[F]): F[C] = ???
    |  def none[F[_], A, B](a: F[A])(using F: Prd[F]): F[B] = ???
    |  def step[F[_], A, B](a: F[A], k: A => F[B])(using F: Prd[F]): F[B] = ???
    |  def lift[F[_], A](a: A)(using F: Apv[F]): F[A] = ???
    |  def maybe[F[_], A](o: F[Option[A]])(using F: Apv[F]): F[A] = ???
    |  def orElse[F[_], A](o: F[Option[A]], d: A)(using F: Apv[F]): F[A] = ???
    |  def allLift[F[_], A](a: A)(using F: All[F]): F[A] = ???
    |  def allBoth[F[_], A, B, C](a: F[A], b: F[B], f: (A, B) => C)(using F: All[F]): F[C] = ???
    |}
    |object D {
    |  def lift[F[_], A](a: A)(using F: Ifs[F]): F[A] = ???
    |  def unit[F[_]](c: Boolean)(using F: Ifs[F]): F[Unit] = ???
    |  def pick[F[_], A](c: F[Boolean], t: F[A], e: F[A])(using F: Ifs[F]): F[A] = ???
    |  def maybe[F[_], A](o: F[Option[A]])(using F: Ifs[F]): F[A] = ???
    |  def same[F[_]](using F: Ifs[F]): Ifs[F] = ???
    |  def left[F[_], A, B](a: F[A], b: F[B])(using F: Left[F]): F[(A, B)] = ???
    |  def tap[F[_], A, B](a: F[A], b: A => F[B])(using F: Tap[F]): F[B] = ???
    |  def in[F[_], G[_], A, B](a: F[A], b: G[F[B]])(using F: In[F, G]): G[F[(A, B)]] = ???
    |  def rec[F[_]](using F: Rec[F]): Rec[F] = ???
    |}
    |object L {
    |  def later[F[_], A](fa: F[A])(using F: Mon[F]): Get[F] => F[A] = ???
    |}
    |""".stripMargin

  private def all(owner: String, count: Count)(names: String*): Result =
    names
      .map(name => ((found(s"laws.$owner.$name").aka(name)) must beEqualTo(count)): Result)
      .reduce(_ and _)

  private def refused(name: String, reason: String): Result =
    (found(s"laws.$name").aka(name)) must beLike {
      case Count.Unresolved(reasons) => reasons.exists(_.contains(reason)) must beTrue
    }

  // `flatMap(pure(a))(k)` is `k(a)`, so each is `pure` of a value: `a`; the unit; true or false; `t`
  // or `e`; a pair of those for each value of `b`, (2 · 2)^2; `k(a)`.
  def lifted = all("M", Count.Finite(1))("lift", "unit", "applied")
    .and(all("M", Count.Finite(2))("flag", "two"))
    .and(all("M", Count.Finite(16))("pairs"))

  // `same`: `fa` run n times, and any of the n values, one source. `step`: `fa`, then `f` of a value
  // it gave, again. `call` and `steps`: `f(a)` run n times before the last. `nested`: `ffa` run, then
  // what it gave. Each run gives finitely many choices: ω.
  def running = all("M", Count.Countable)("same", "step", "call", "steps", "nested")

  // No run gives a `B`, nor does `F[Option[A]]` give an `A` when it is empty, whatever ran: 0, and so
  // for `k`, which wants that `A`. With another source for the empty case, `orElse` goes on: ω.
  def needed = all("M", Count.Finite(0))("none", "maybe", "stuck")
    .and(all("M", Count.Countable)("orElse"))

  // `texts`: a run of `s` has a rest for each String, so T = 1 + T + T^ω: ε₀. `text`: `fa` run n
  // times, then one of ω texts that nothing given changes: ω each time, ωⁿ.
  def chosen = all("M", Count.Epsilon)("texts")
    .and(found("laws.M.text").tier must beSome(Tier.Power))

  // `fail[A]` is `fail[Nothing]` mapped, so whatever follows it is it: `ends` is `fail`, `raise(true)`
  // or `raise(false)`, 3, and `lift` those or `pure(a)`, 4. `fa` may run any number of times before: ω.
  // An applicative's `empty` run twice is not known to be `empty`: ω.
  def ended = all("E", Count.Finite(3))("ends")
    .and(all("E", Count.Finite(4))("lift"))
    .and(all("E", Count.Countable)("same", "zip"))

  // Without `pure`, `a` alone gives no `F[A]`: 0. A source mapped ends the runs: ω.
  def unlifted = all("B", Count.Finite(0))("lift").and(all("B", Count.Countable)("same", "step"))

  // `t` or `e` for each value of `b`, 2^2, whatever may run beside: nothing gives an `A` out of `F`.
  def others = all("O", Count.Finite(4))("ite", "iteRun", "iteZip")
    .and(all("O", Count.Finite(0))("out"))

  // `both`: `a` and `b` run any number of times in any order, and `f` maps what they gave: ω. `step`:
  // `k` wants an `A` that only a run gives, and an applicative's rest is chosen before: 0. `maybe` as a
  // monad's, 0; `orElse` maps the empty case to `d`: ω.
  def applicative = all("P", Count.Countable)("both", "orElse")
    .and(all("P", Count.Finite(0))("none", "step", "maybe"))
    .and(all("P", Count.Finite(1))("lift"))

  // `ap2`, `map2`, `productL`, `productR` and `void` are written with `ap` and `map`: the counts of `lift` and
  // `both`.
  def defined = all("P", Count.Finite(1))("allLift").and(all("P", Count.Countable)("allBoth"))

  // `ifA` runs all three and picks by the flag, `whenA` is `void` or `pure(())`, `map2Eval` is `map2`
  // inside a `Later`: `lift` is `pure(a)`, 1, `unit` the unit whatever `c` is, 1, `maybe` has no `A`
  // where the option is empty, 0, and `pick` is ω. `same` is ω for each member that is given a source,
  // several of them.
  def derived = all("D", Count.Finite(1))("lift", "unit")
    .and(all("D", Count.Finite(0))("maybe"))
    .and(all("D", Count.Countable)("pick"))
    .and(found("laws.D.same").tier must beSome(Tier.Power))

  // `productL` and `flatTap` never give what the second source gave: `left` has no `B`, 0. `in` maps
  // inside a `G` nothing else maps, and `rec` is its argument for one: a `tailRecM` from `flatMap`
  // alone may never end. Neither is read as built from the others.
  def losing = all("D", Count.Finite(0))("left").and(
    List("tap", "in", "rec")
      .map(name => refused(s"D.$name", "instantiations not closed"))
      .reduce(_ and _)
  )

  // `fa` run n times gives n texts `g(x)`, to choose among or to build with: how often a value was
  // given may move the tier.
  def unsettled = refused("M.read", "a source run again and again beside")

  // `attempt` is none of the members the laws define.
  def lawless = refused("M.err", "instantiations not closed")

  // The goal's own `Get[F]` joins a context read by the laws, and `get` is not one of theirs.
  def late = refused("L.later", Undefined)

  // `get` left out, `fa` runs again and again: `~ω`. `attempt` left out: `~ω` too.
  def absent = {
    val guessed = EstimatesSpec.counts(code)
    def guess(member: String) = EstimatesSpec.estimate(
      Count.Countable,
      s"a guess, $Undefined read as absent: laws.$member"
    )
    (guessed("laws.L.later") === guess("Get.get"))
      .and(guessed("laws.M.err") === guess("Err.attempt"))
  }

}
