package cardinality.compiled

import cardinality.Compiled
import cardinality.analysis.inhabitation.Inhabitation.Count
import org.specs2.Specification

/** A refinement that sets abstract type members of an open template (`SetMembers`,
  * docs/research/type-members.md M6). Every expected count is derived in its example's comment.
  */
class SetMembersSpec extends Specification with cardinality.Tables {

  def is = s2"""
  A template refined by a type for its abstract type member
    supplies its members at that type                               $supplied
    is built from its members at that type                          $built
    leaves the members not set each value's own                     $partial
    is told apart from the instance the member runs on              $receiver
    is not read where the member is an alias or of another kind     $refused
  """

  private lazy val rows = Compiled
    .analyze(Compiled.inputs("Set.scala" -> """package s
      |trait Inv[F[_]] { def one: F[Unit] }
      |trait App[F[_]] extends Inv[F] { def two: F[Unit] }
      |trait Ops[F[_], A] { type T <: Inv[F]; def self: F[A]; val inst: T; def go: Boolean = true }
      |trait AllOps[F[_], A] extends Ops[F, A] { type T <: App[F] }
      |trait Box { type X; def get: X; def pick(x: X, y: X): Boolean }
      |trait Two { type X; type Y; def f: X; def g: Y }
      |trait Alias { type X = Boolean; def f: X }
      |trait Kind { type G[_]; def g: G[Boolean] }
      |trait Self {
      |  type X
      |  def f: X
      |  def again(o: Self { type X = Boolean }): X = ???
      |  def back(o: Self { type X = Boolean }): Boolean = ???
      |  def same(o: Self { type X = Self.this.X }): X = ???
      |}
      |object U {
      |  def mk[F[_], A](t: F[A])(tc: Inv[F]): Ops[F, A] { type T = Inv[F] } = ???
      |  def mkAll[F[_], A](t: F[A])(tc: App[F]): AllOps[F, A] { type T = App[F] } = ???
      |  def use[F[_], A](o: Ops[F, A] { type T = Inv[F] }): F[Unit] = ???
      |  def useAll[F[_], A](o: AllOps[F, A] { type T = App[F] }): F[Unit] = ???
      |  def boxIn(b: Box { type X = Boolean }): Boolean = ???
      |  def boxOut(b: Boolean): Box { type X = Boolean } = ???
      |  def boxTwo[A](b: Box { type X = A }, c: Box { type X = Boolean }): A = ???
      |  def two[A](t: Two { type X = A; type Y = Boolean }): Boolean = ???
      |  def half(t: Two { type X = Boolean }): Boolean = ???
      |  def extra(t: Two { type Z = Int; type X = Boolean; type Y = Boolean }): Boolean = ???
      |  def alias(t: Alias { type X = Boolean }): Boolean = ???
      |  def kind(t: Kind { type G[A] = Option[A] }): Boolean = ???
      |}
      |""".stripMargin))
    .map(entry => entry.name.stripPrefix("s.") -> entry.count)
    .toMap

  private def counted(expected: (String, Int | BigInt)*) =
    expected.map((name, _) => name -> rows(name)) === expected.map {
      case (name, n: Int)    => name -> Count.Finite(n)
      case (name, n: BigInt) => name -> Count.Finite(n)
    }

  // `use`: `o.inst.one`; `useAll`: `o.inst` is an `App`, `one` or `two`. `boxIn`: a `Box` over
  // Boolean is `get` (2) and `pick` (2^4), 2^5 values, 2^32 functions to a Boolean. `boxTwo`: an A
  // from `b.get` alone.
  private def supplied =
    counted("U.use" -> 1, "U.useAll" -> 2, "U.boxIn" -> BigInt(2).pow(32), "U.boxTwo" -> 1)

  // `mk`: `self` is `t` and `inst` an `Inv` of `tc.one`; `mkAll`: `one` and `two` of `inst` are
  // each `tc.one` or `tc.two`, 4. `boxOut`: one of 2^5 boxes for each `b`, 2^10.
  private def built = counted("U.mk" -> 1, "U.mkAll" -> 4, "U.boxOut" -> 1024)

  // `two` reads `t.g`, `half` `t.f`: 2^2. `Z` is no member of `Two`: `extra` reads both, 2^4.
  private def partial = counted("U.two" -> 4, "U.half" -> 4, "U.extra" -> 16)

  // `this.X` is the receiver's own type: `again` returns `f` alone, `back` reads `o.f`, 2^2, and
  // `same`, whose `o` has the receiver's type, returns `f` or `o.f`.
  private def receiver = counted("Self.again" -> 1, "Self.back" -> 4, "Self.same" -> 2)

  private def refused = List("U.alias", "U.kind").map(rows).forall {
    case Count.Unresolved(_) => true
    case _                   => false
  } must beTrue

}
