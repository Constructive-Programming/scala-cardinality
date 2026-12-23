package cardinality.analysis.capability

import cardinality.analysis.inhabitation.*
import org.specs2.Specification
import org.specs2.execute.Result

// PB5: a polymorphic capability member's binders fixed by the applied values its environment
// supplies (docs/research/polymorphic-members-and-saturation.md). The fixture (valid Scala 3.9.0,
// compiled with scalac) is eo v1.1.1's ReadCompose cells and ForgetfulApplicative with the optic
// reduced to its read half (`to`), so the recursive `Optic` record (parked) does not hide the
// counts; each count is derived above its check.
class EnvironmentBinderSpec extends Specification {
  import Inhabitation.Count

  def is = s2"""
    Binders fixed by the applied values the environment supplies (PB5)
      a constructor's evidence fields: one get, None or getOption each    $evidence
      a composite read through the optics' results                        $composites
      a member no supplied value can be applied to builds nothing         $pure
      an instance's result supplies the next instantiation                $nested
      an open producer of the argument type keeps the refusal            $open
      a declared type's key is read at the type's values                 $declaredKeys
      a key no source writes is read as the type it names                $instanceKeys
      an instance that reads a sequence is refused                       $unreadKeys
  """

  private lazy val found: Map[String, Count] =
    cardinality.Compiled
      .analyze(List(cardinality.Compiled.Input("Env.scala", code)))
      .map(entry => entry.name -> entry.count)
      .toMap

  private def code = """package binders
    |trait Accessor[F[_, _]] { def get[X, A](fa: F[X, A]): A }
    |trait PartialAccessor[F[_, _]] { def getOption[X, A](fa: F[X, A]): Option[A] }
    |trait ForgetfulFunctor[F[_, _]] { def map[X, A, B](fa: F[X, A], f: A => B): F[X, B] }
    |trait ForgetfulApplicative[F[_, _]] extends ForgetfulFunctor[F] {
    |  def pure[X, A](a: A): F[X, A]
    |}
    |trait Optic[S, A, F[_, _]] { type X; def to(s: S): F[X, A] }
    |final class Getter[S, A](val read: S => A)
    |final class PickFold[S, A](val pick: S => Option[A])
    |trait ReadCompose[F[_, _], G[_, _]] {
    |  type Out[_, _]
    |  def compose[S, A, C](outer: Optic[S, A, F], inner: Optic[A, C, G]): Out[S, C]
    |}
    |object ReadCompose {
    |  given totalTotal[F[_, _], G[_, _]](using AO: Accessor[F], AI: Accessor[G]): ReadCompose[F, G] with
    |    type Out[S, C] = Getter[S, C]
    |    def compose[S, A, C](outer: Optic[S, A, F], inner: Optic[A, C, G]): Getter[S, C] =
    |      Getter(s => AI.get(inner.to(AO.get(outer.to(s)))))
    |  given totalPartial[F[_, _], G[_, _]](using AO: Accessor[F], PI: PartialAccessor[G]): ReadCompose[F, G] with
    |    type Out[S, C] = PickFold[S, C]
    |    def compose[S, A, C](outer: Optic[S, A, F], inner: Optic[A, C, G]): PickFold[S, C] =
    |      PickFold(s => PI.getOption(inner.to(AO.get(outer.to(s)))))
    |  given partialTotal[F[_, _], G[_, _]](using PO: PartialAccessor[F], AI: Accessor[G]): ReadCompose[F, G] with
    |    type Out[S, C] = PickFold[S, C]
    |    def compose[S, A, C](outer: Optic[S, A, F], inner: Optic[A, C, G]): PickFold[S, C] =
    |      PickFold(s => PO.getOption(outer.to(s)).map(a => AI.get(inner.to(a))))
    |  given partialPartial[F[_, _], G[_, _]](using PO: PartialAccessor[F], PI: PartialAccessor[G]): ReadCompose[F, G] with
    |    type Out[S, C] = PickFold[S, C]
    |    def compose[S, A, C](outer: Optic[S, A, F], inner: Optic[A, C, G]): PickFold[S, C] =
    |      PickFold(s => PO.getOption(outer.to(s)).flatMap(a => PI.getOption(inner.to(a))))
    |}
    |trait Get[F[_]] { def get[A](fa: F[A]): A }
    |trait Mk[F[_, _]] { def make[X, A](a: A): F[X, A] }
    |object U {
    |  def nested[F[_], B](ffb: F[F[B]], t: Get[F]): B = t.get(t.get(ffb))
    |  def two[F[_], B](x: F[B], y: F[B], t: Get[F]): B = t.get(x)
    |  def open[F[_, _], A](fa: F[Int, A], acc: Accessor[F], mk: Mk[F]): A = acc.get(fa)
    |}
    |""".stripMargin

  private def cell(name: String) = found(s"binders.ReadCompose.$name")

  // Each constructor builds its evidence fields from its own. An Accessor[F] is a get[X, A] for
  // fresh X, A with fa: F[X, A] bound: AO.get applies only at the type of a supplied F value,
  // fa's, so AO.get(fa) is the one A (AI.get has no G value: irrelevant) — 1. A
  // PartialAccessor[G] is None or PI.getOption(fa), whose Some(a) case gives Some(a) again — 2.
  // totalTotal 1·1, totalPartial 1·2, partialTotal 2·1, partialPartial 2·2.
  def evidence =
    (cell("totalTotal.<init>") === Count.Finite(1))
      .and(cell("totalPartial.<init>") === Count.Finite(2))
      .and(cell("partialTotal.<init>") === Count.Finite(2))
      .and(cell("partialPartial.<init>") === Count.Finite(4))

  // The F and G values are the optics' results, outer.to(s): F[outer.X, A] and
  // inner.to(a): G[inner.X, C], so get and getOption apply at those instantiations only. Total
  // reads give one C: AI.get(inner.to(AO.get(outer.to(s)))) — 1. Through a partial read the
  // composite is that read or None — 2; partialPartial cases the outer read (None: None; Some(a):
  // None or the inner read), which is None or the flatMap — 2.
  def composites =
    (cell("totalTotal.compose") === Count.Finite(1))
      .and(cell("totalPartial.compose") === Count.Finite(2))
      .and(cell("partialTotal.compose") === Count.Finite(2))
      .and(cell("partialPartial.compose") === Count.Finite(2))

  // pure[X, A](a: A): F[X, A] beside map: only map builds an F value, and only from one; the
  // environment holds none, so map is applied at no type — 0.
  def pure = found("binders.ForgetfulApplicative.pure") === Count.Finite(0)

  // get at A := F[B] gives an F[B], at which get applies again: get(get(ffb)) — 1. Two supplied
  // F[B] values give two B: get(x), get(y) — 2.
  def nested =
    (found("binders.U.nested") === Count.Finite(1))
      .and(found("binders.U.two") === Count.Finite(2))

  // make builds an F[X, A] for any X its caller picks, so the instantiations of get are not the
  // supplied ones alone (get(make(get(fa))), …): refused.
  def open: Result =
    found("binders.U.open") must beLike {
      case Count.Unresolved(reasons) =>
        reasons must contain(
          "polymorphic capability binder: X (instantiations not closed: a polymorphic producer " +
            "builds an argument of binders.Accessor.get)"
        )
    }

  // A member instantiated at a declared type takes and gives that type's values, and nothing takes
  // an F value beside `Mk`, so distinct arguments give distinct results.
  // - `lift`: a Boolean from a, 2^2 = 4, as the monomorphic `lifted`; `constant`: 2.
  // - `both`: pure((a, a)) — 1. `some`: pure(None), pure(Some(a)) — 2. `unit`: pure(()) — 1.
  // - `color`: one of three — 3. `inner`: pure(pure(true)), pure(pure(false)) — 2.
  // - `hidden`: a Hid is what `mk` builds, one of 2 (Rule B) — 2.
  // - `flag`: get(fa) is a Boolean, 2^2 = 4. `half`: get(fa)._1, get(fa)._2 — 2.
  // - `option`: None for None, None or Some(x) for Some(x) — 2.
  // - `iterate`: x, get(f)(x), get(f)(get(f)(x)), … — ω.
  // - `below`: `lift` through a bound — 4.
  // - `list`: pure(Nil), pure(List(a)), … — ω. `noList`: pure(Nil) — 1.
  // - `top`: pure takes a value of a top type, one value (rule P) — 1. `topGet`: get(fa) tells
  //   nothing, so the two constants — 2.
  private lazy val keys: Map[String, Count] = cardinality.Compiled
    .analyze(
      List(
        cardinality.Compiled.Input(
          "Keys.scala",
          """sealed trait Color
            |case object Red extends Color
            |case object Green extends Color
            |case object Blue extends Color
            |final class Hid private (val n: Boolean)
            |object Hid { def mk(b: Boolean): Hid = new Hid(b) }
            |trait Mk[F[_]] { def pure[A](a: A): F[A] }
            |trait MkB[F[_]] { def pure(a: Boolean): F[Boolean] }
            |trait Get[F[_]] { def get[A](fa: F[A]): A }
            |trait Opts[F[_], G[_]] { def via[A](x: G[Option[A]]): F[A] }
            |trait Pairs[F[_], G[_]] { def via[A](x: G[(A, A)]): F[A] }
            |object K {
            |  def lift[F[_]](a: Boolean, m: Mk[F]): F[Boolean] = ???
            |  def lifted[F[_]](a: Boolean, m: MkB[F]): F[Boolean] = ???
            |  def constant[F[_]](m: Mk[F]): F[Boolean] = ???
            |  def both[F[_], A](a: A, m: Mk[F]): F[(A, A)] = ???
            |  def some[F[_], A](a: A, m: Mk[F]): F[Option[A]] = ???
            |  def unit[F[_]](m: Mk[F]): F[Unit] = ???
            |  def color[F[_]](m: Mk[F]): F[Color] = ???
            |  def inner[F[_]](m: Mk[F]): F[F[Boolean]] = ???
            |  def hidden[F[_]](m: Mk[F]): F[Hid] = ???
            |  def flag[F[_]](fa: F[Boolean], g: Get[F]): Boolean = ???
            |  def half[F[_], A](fa: F[(A, A)], g: Get[F]): A = ???
            |  def option[F[_], A](fa: F[Option[A]], g: Get[F]): Option[A] = ???
            |  def iterate[F[_], A](f: F[A => A], x: A, g: Get[F]): A = ???
            |  def below[F[_], T <: Mk[F]](a: Boolean, m: T): F[Boolean] = ???
            |  def list[F[_], A](a: A, m: Mk[F]): F[List[A]] = ???
            |  def noList[F[_], A](m: Mk[F]): F[List[A]] = ???
            |  def top[F[_]](n: Boolean, m: Mk[F]): F[Any] = ???
            |  def topGet[F[_]](fa: F[Any], g: Get[F]): Boolean = ???
            |  def get[F[_], A](fa: F[List[A]], g: Get[F]): Option[A] = ???
            |  def none[F[_], G[_], B](v: Opts[F, G], m: Mk[G]): F[B] = ???
            |  def pair[F[_], G[_], B](b: B, v: Pairs[F, G], m: Mk[G]): F[B] = ???
            |  def noPair[F[_], G[_], B](v: Pairs[F, G], m: Mk[G]): F[B] = ???
            |}
            |""".stripMargin
        )
      )
    )
    .map(entry => entry.name -> entry.count)
    .toMap

  def declaredKeys: Result = {
    val expected = Map[String, Count](
      "lift" -> Count.Finite(4),
      "lifted" -> Count.Finite(4),
      "constant" -> Count.Finite(2),
      "both" -> Count.Finite(1),
      "some" -> Count.Finite(2),
      "unit" -> Count.Finite(1),
      "color" -> Count.Finite(3),
      "inner" -> Count.Finite(2),
      "hidden" -> Count.Finite(2),
      "flag" -> Count.Finite(4),
      "half" -> Count.Finite(2),
      "option" -> Count.Finite(2),
      "iterate" -> Count.Countable,
      "below" -> Count.Finite(4),
      "list" -> Count.Countable,
      "noList" -> Count.Finite(1),
      "top" -> Count.Finite(1),
      "topGet" -> Count.Finite(2)
    )
    expected.map((name, _) => name -> keys(s"K.$name")) === expected
  }

  // `via` at B takes a G[Option[B]] or a G[(B, B)], types written nowhere.
  // - `none`: via(pure(None)) — 1. `pair`: via(pure((b, b))) — 1. `noPair`: no B to pair — 0.
  def instanceKeys: Result =
    List("none", "pair", "noPair").map(name => keys(s"K.$name")) ===
      List(Count.Finite(1), Count.Finite(1), Count.Finite(0))

  // get(fa) is a list of As, which the search eliminates only where the environment holds it.
  def unreadKeys: Result = keys("K.get") must beLike { case Count.Unresolved(_) => ok }

}
