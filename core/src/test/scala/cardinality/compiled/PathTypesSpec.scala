package cardinality.compiled

import cardinality.analysis.inhabitation.Inhabitation.Count
import org.specs2.Specification

/** Types selected on paths and refined, in the compiled front end: an alias as its prefix sees it,
  * an abstract member of a parameter as that path's own atom (members M0), a refinement of type
  * members over a type whose values nothing tells apart, and the polymorphic identity. Every
  * expected count is derived in its example's comment.
  */
class PathTypesSpec extends Specification {

  def is = s2"""
  Types on paths and refinements
    an alias is read as its prefix sees it                    $aliases
    an abstract member of a parameter is the path's own atom  $paths
    a member constructor, a stuck projection of a path        $kinds
    a refinement naming its own value                         $recursive
    a refinement of type members that can be satisfied        $refinements
    a refinement not shown satisfiable, and one of a record  $unsatisfied
    a path of another method's parameter is not read          $otherPaths
    the polymorphic identity function type is one value       $identity
    any other polymorphic function type is its apply          $polyFunctions
    one read more than once keeps its parameters each time    $polyAgain
    one that applies a constructor to its own parameter       $polyApplied
  """

  private val text =
    """package pt
      |
      |trait R { type X }
      |trait Mk { type X; def mk: X }
      |trait T { type X = Int }
      |trait P[A] { type Y = (A, A); def get: Y }
      |trait Q[B] extends P[B] { def other: B = ??? }
      |trait BaseG[X] { type T = X }
      |object OG extends BaseG[Boolean]
      |final case class Dep(p: R, x: p.X, y: p.X)
      |final class Chooser[A](val f: [b] => (b, b) => b)
      |final class Concrete { type X = Int }
      |trait T2 { type X; type Y }
      |type Rf[A, B] = { type X = Y; type Y = A; type Z = B }
      |trait H { type F[_] }
      |trait Hc { type F[+_] }
      |type Fst[T] = T match { case (f, s) => f }
      |type Snd[T] = T match { case (f, s) => s }
      |object M {
      |  def g(p: R, x: p.X, y: p.X): p.X = x
      |  def f(p: R, q: R, x: p.X): q.X = ???
      |  def h(p: R)(q: p.type)(x: q.X, y: p.X): q.X = x
      |  def t(p: { type X }, x: p.X, y: p.X): p.X = x
      |  def k(p: Mk): p.X = p.mk
      |  def r[A](p: R { type X = A }, a: A, x: p.X): A = a
      |  def upper(p: R { type X <: Tuple }, b: Boolean): Boolean = b
      |  def conflict(p: T { type X = String }, b: Boolean): Boolean = b
      |  def record(p: Mk { type X = Int }, b: Boolean): Boolean = b
      |  def seen(t: OG.T): Boolean = t
      |  def u[A](id: [a] => a => a): A = ???
      |  def v[A](id: [a] => a => a, x: A, y: A): A = id(x)
      |  def w[A](id: [a] => (a, a) => a, x: A): A = x
      |  def sel[A](f: [a] => (a, a) => a, x: A, y: A): A = f(x, y)
      |  def opt[A](f: [b] => b => Option[b], a: A): Option[A] = f(a)
      |  def holder[A](f: [b] => (b, b) => b, x: A, y: A): A = { def held(z: A): A = z; held(x) }
      |  def boxes[A](p: Chooser[A], q: Chooser[A], x: A, y: A): A = x
      |  def nat[F[_], G[_], A](f: [b] => F[b] => G[b], x: F[A], y: F[A]): G[A] = f(x)
      |  def noNat[F[_], G[_], A](f: [b] => F[b] => G[b]): G[A] = ???
      |  def pures[F[_], A](f: [b] => (b, b) => F[b], x: A, y: A): F[A] = f(x, y)
      |  def after[F[_], G[_], H[_]](
      |      f: [b] => F[b] => G[b], g: [b] => G[b] => H[b]): [b] => F[b] => H[b] =
      |    [b] => (x: F[b]) => g(f(x))
      |  def picks[F[_]](b: Boolean): [b] => (F[b], F[b]) => F[b] = [b] => (x: F[b], y: F[b]) => x
      |  def two(a: Dep, b: Dep): Dep = a
      |  def onClass(p: Concrete { type X = Int }, b: Boolean): Boolean = b
      |  def both(p: R { type X >: Int <: AnyVal }, b: Boolean): Boolean = b
      |  def kind(p: H, x: p.F[Int], y: p.F[Boolean]): p.F[Int] = x
      |  def kinds(p: H, q: H, x: p.F[Int]): q.F[Int] = ???
      |  def covariant(p: Hc, x: p.F[Int]): p.F[Int] = x
      |  def fst(p: R, x: Fst[p.X], y: Snd[p.X]): Fst[p.X] = x
      |  def fsts(p: R, q: R, x: Fst[p.X]): Fst[q.X] = ???
      |  def self(p: T2 { type X = this.Y }, x: p.X, y: p.X): p.X = x
      |  def selfY(p: T2 { type X = this.Y }, x: p.X, b: Boolean): Boolean = b
      |  def sibling[A, B](x: Rf[A, B]#X, y: A, z: Rf[A, B]#Z): A = y
      |}
      |""".stripMargin

  private lazy val rows = TastyFrontEndSpec.rows("Paths.scala" -> text)

  private def count(name: String): Count =
    rows.sources
      .flatMap(_.toOption.toList.flatMap(_.methods))
      .find(_.name == s"pt.$name")
      .get
      .count

  // `Q`'s inherited `get: Y` is `(B, B)` as `Q` sees it: `other` has `get._1` or `get._2`, 2.
  // `OG.T` is `BaseG[Boolean]`'s alias at `Boolean`: `Boolean => Boolean`, 4.
  private def aliases =
    List("Q.other", "M.seen").map(count) === List(Count.Finite(2), Count.Finite(4))

  // `p.X` is an atom of the path p: `g` has x or y, 2; `f` has no `q.X`, 0; `q: p.type` is p's
  // path, so `h` has x or y, 2; `t` over a structural `{ type X }`, 2. A path whose type holds
  // members that may supply X (`Mk.mk`) is not read yet.
  private def paths =
    (List("M.g", "M.f", "M.h", "M.t").map(count) === List(
      Count.Finite(2),
      Count.Finite(0),
      Count.Finite(2),
      Count.Finite(2)
    )).and(count("M.k").toString must contain("a type: p.X"))

  // In `T2 { type X = this.Y }`, `this` is the refinement's own value: `p.X` is `p.Y`, an atom of
  // the path. `self` has x or y, 2; `selfY` is `Boolean => Boolean` beside an atom, 4.
  // `Rf[A, B]#X` is its sibling `Y`, which is A: `sibling` has x or y, 2.
  private def recursive =
    List("M.self", "M.selfY", "M.sibling").map(count) === List(
      Count.Finite(2),
      Count.Finite(4),
      Count.Finite(2)
    )

  // A member of kind `F[_]` of a path is the path's rigid constructor: `kind` has x alone (`y` is
  // `p.F[Boolean]`), 1; `kinds` has no `q.F[Int]`, 0. One declared `F[+_]` relates its
  // applications by subtyping: not read. A stuck projection of a path's atom is an atom too:
  // `fst` has x alone (y is the other component), 1; `fsts` has no `Fst[q.X]`, 0.
  private def kinds =
    (List("M.kind", "M.kinds", "M.fst", "M.fsts").map(count) === List(
      Count.Finite(1),
      Count.Finite(0),
      Count.Finite(1),
      Count.Finite(0)
    )).and(count("M.covariant").toString must contain("a type: p.F"))

  // `R { type X = A }` is one value, and `p.X` is A: `r` has a or x, 2. `R { type X <: Tuple }`
  // is one value: `upper` is `Boolean => Boolean`, 4.
  private def refinements =
    List("M.r", "M.upper").map(count) === List(Count.Finite(2), Count.Finite(4))

  // `T` fixes X to `Int`, so `T { type X = String }` is not shown satisfiable; nor a refinement
  // of a concrete class, or one bounding the member on both sides: not read. `Mk { type X = Int }`
  // supplies an Int, `mk`: `record` is one of 2^(2^32 · 2).
  private def unsatisfied =
    List("M.conflict", "M.onClass", "M.both")
      .map(count(_).toString)
      .must(contain(contain("a type:")).forall)
      .and(count("M.record").toString === "Symbolic(Pow(Lit(2),Lit(8589934592)))")

  // `Dep`'s fields name its constructor's `p`, one path per instance: `two` may not mix `a.x`
  // into `b`, so the field is not read as one atom shared by every `Dep`.
  private def otherPaths = count("M.two").toString must contain("a type:")

  // `[a] => a => a` has one implementation, the identity: `u` has no A, 0; `v` has x or y, 2.
  private def identity =
    List("M.u", "M.v").map(count) === List(Count.Finite(0), Count.Finite(2))

  // Any other polymorphic function type is its `apply`, a polymorphic capability.
  // `[a] => (a, a) => a` has two values (first or second): `w` has only x (`id(x, x)` is x), 1
  // (refused before); `sel` is a function of that choice into {x, y}, 2^2 = 4 (x, y, f(x, y),
  // f(y, x)). `[b] => b => Option[b]` has two values (None or Some): `opt` is a function of that
  // choice into Option[A] over a, 2^2 = 4.
  private def polyFunctions =
    List("M.w", "M.sel", "M.opt").map(count) ===
      List(Count.Finite(1), Count.Finite(4), Count.Finite(4))

  // A type read twice, as a captured parameter is and one two values hold, has a parameter of its
  // own each time. `held` maps `f`'s two values into {x, y, z}: 3^2 = 9 (it read 3: `f` answered
  // nothing). `boxes` maps two such choices into {x, y}: 2^(2 * 2) = 16 (it read 2).
  private def polyAgain =
    List("M.holder", "M.holder.held", "M.boxes").map(count) ===
      List(Count.Finite(4), Count.Finite(9), Count.Finite(16))

  // `F[b]` over the type's own `b`: `nat` is f(x) or f(y), 2; `noNat` has no F, 0; `pures` is
  // f over two of {x, y}, 4; `after` is g after f, 1; `picks` chooses one of two for each `b`,
  // 2^2 = 4.
  private def polyApplied =
    List("M.nat", "M.noNat", "M.pures", "M.after", "M.picks").map(count) ===
      List(2, 0, 4, 1, 4).map(Count.Finite(_))

}
