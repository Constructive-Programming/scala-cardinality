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
      a declared type's key gives none of its values                     $declaredKeys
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

  // The key of `F[Boolean]` names Boolean and holds none of its values.
  // - `lift`: pure at Boolean gives an F[Boolean] for each Boolean built from `a`, 2^2 = 4, as the
  //   monomorphic `lifted` reads: `lift` was 0, `pure` asked for a value of the key.
  // - `tag`: pure at (A, A) gives 1, pure((a, a)): 0 before.
  // - `flag`: get(fa) is a Boolean, 2^2 = 4: 2 before.
  // - `keyed`: pure at F's own argument A, an atom that is its values' type too: 1.
  // - `mapped`: map at A = Boolean, whose f is `_ => b`, the one B: 1, not read either.
  def declaredKeys: Result = {
    val counts = cardinality.Compiled
      .analyze(
        List(
          cardinality.Compiled.Input(
            "Keys.scala",
            """trait Mk[F[_]] { def pure[A](a: A): F[A] }
              |trait MkB[F[_]] { def pure(a: Boolean): F[Boolean] }
              |trait Get[F[_]] { def get[A](fa: F[A]): A }
              |trait Fun[F[_]] { def map[A, B](fa: F[A], f: A => B): F[B] }
              |object K {
              |  def lift[F[_]](a: Boolean, m: Mk[F]): F[Boolean] = m.pure(a)
              |  def lifted[F[_]](a: Boolean, m: MkB[F]): F[Boolean] = m.pure(a)
              |  def tag[F[_], A](a: A, m: Mk[F]): F[(A, A)] = m.pure((a, a))
              |  def flag[F[_]](fa: F[Boolean], g: Get[F]): Boolean = g.get(fa)
              |  def keyed[F[_], A](a: A, m: Mk[F]): F[A] = m.pure(a)
              |  def mapped[F[_], B](fa: F[Boolean], b: B, m: Fun[F]): F[B] = m.map(fa, _ => b)
              |}
              |""".stripMargin
          )
        )
      )
      .map(entry => entry.name -> entry.count)
      .toMap
    def unread(member: String) = Count.Unresolved(
      List(
        "polymorphic capability binder: A (a declared type's values are not read from its key " +
          s"for $member)"
      )
    )
    (counts("K.lift") === unread("Mk.pure"))
      .and(counts("K.lifted") === Count.Finite(4))
      .and(counts("K.tag") === unread("Mk.pure"))
      .and(counts("K.flag") must beAnInstanceOf[Count.Unresolved])
      .and(counts("K.keyed") === Count.Finite(1))
      .and(counts("K.mapped") must beAnInstanceOf[Count.Unresolved])
  }

}
