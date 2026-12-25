package cardinality.analysis.resolution

import cardinality.analysis.InventoryFixtures
import cardinality.analysis.inhabitation.*
import cardinality.{Exactly, Pending}
import org.specs2.Specification

/** What the higher-kinded reading does not count (docs/research/higher-kinded-binders.md): invalid
  * programs — Scala 3.9.0 rejects each fixture marked so — and valid ones whose identity or kind it
  * cannot establish, each with the reason naming it. Every valid fixture compiles with 3.9.0.
  */
class HigherKindedRefusalSpec extends Specification with InventoryFixtures {
  import Inhabitation.Count

  def is = s2"""
    Invalid programs
      a wrong arity is not counted ${Pending.rejectedFixture(arity)}
      a builtin applied at a wrong arity says so in both readings   ${Pending.rejectedFixture(
      builtinArity
    )}
      a kind mismatch is not counted ${Pending.rejectedFixture(kindMismatch)}
      a constructor argument of another kind is not counted         ${Pending.rejectedFixture(
      argumentKinds
    )}
      a higher-kinded name read as a type ${Pending.rejectedFixture(properUse)}
      a wildcard under a rigid binder is not counted ${Pending.rejectedFixture(wildcard)}
      a view bound is not Scala 3 ${Pending.rejectedFixture(viewBound)}
    Unreadable identities
      a wildcard where a constructor is expected ${Pending.knownLoss(wildConstructor)}
      a nested wildcard argument is the parameter's own type ${Pending.knownLoss(nestedWildcard)}
      an abstract F relates no union to one alternative             ${Pending.knownLoss(unionKeys)}
      variance on a rigid hole                                      $variant
      a bounded higher-kinded binder                                $boundedHk
      abstract members, paths and inherited members key as members  $members
      a structural bound beside a proof ${Pending.knownLoss(coercionBound)}
      a higher-kinded name or a lambda where a type is expected     ${Pending.rejectedFixture(
      constructorsAsTypes
    )}
      java.lang's boxed names under its wildcard import             $boxedNames
  """

  override protected def path = "Refusals.scala"
  private val box = "case class Box[F[_], A](value: F[A])\n"

  def arity =
    refused(
      count("object T { def f[F[_], A](x: F[A, A]): A = ??? }", "T.f"),
      "type argument arity: F"
    )

  def kindMismatch =
    refused(
      count(
        "case class Bi[F[_, _], A](value: F[A, A])\nobject T { def f[G[_], A](x: Bi[G, A]): A = ??? }",
        "T.f"
      ),
      "kind mismatch: G has kind (*) → *, expected (*, *) → *"
    )

  // `Either[A]` is no type: the shape reading said `unresolved type: Either`, the key reading
  // `type argument arity: Either`. Both say the arity now.
  def builtinArity = counted(rows("""
      object T {
        def direct[A](x: Either[A]): A = ???
        def keyed[F[_], A](x: F[Either[A]]): A = ???
        def ground[A](x: Int[A]): A = ???
      }
    """))(
    Exactly("type argument arity: Either") -> "T.direct T.keyed",
    Exactly("type argument arity: Int") -> "T.ground"
  )

  // 3.9.0: "Type argument Option does not have the same kind as its bound [_$1,_$2]", whether or
  // not the parameter is ever applied. Before: `Phantom[Option]` counted 1, `Box[Either, A]` was
  // `unresolved type: Either`.
  def argumentKinds = counted(rows(box + """
      final case class Phantom[F[_, _]]()
      object T {
        def make: Phantom[Option] = ???
        def make2: Phantom[Int] = ???
        def box[A](a: A): Box[Either, A] = ???
        def box2[A](a: A): Box[Int, A] = ???
        def lambda[A](a: A): Box[[x, y] =>> x, A] = ???
        def fits[A](a: A): Box[Option, A] = ???
      }
    """))(
    Exactly("kind mismatch: Option has kind (*) → *, expected (*, *) → *") -> "T.make",
    Exactly("kind mismatch: Int has kind *, expected (*, *) → *") -> "T.make2",
    Exactly("kind mismatch: Either has kind (*, *) → *, expected (*) → *") -> "T.box",
    Exactly("kind mismatch: Int has kind *, expected (*) → *") -> "T.box2",
    Exactly("kind mismatch: [x, y] =>> x has kind (*, *) → *, expected (*) → *") -> "T.lambda",
    2 -> "T.fits"
  )

  def properUse =
    refused(
      count("object T { def f[F[_]](x: F): Int = ??? }", "T.f"),
      "higher-kinded parameter used as a proper type: F"
    )

  // Scala 3.9.0 rejects an abstract constructor applied to a wildcard (E043), for a method's binder
  // and a class's alike. Before: counted 1.
  def wildcard = {
    val counts = rows("""
      object T { def w[F[_], A](x: F[?]): Option[A] = None }
      class C[F[_]] { def w[A](x: F[?]): Option[A] = None }
    """)
    def invalid(name: String) =
      counts(name) must beLike {
        case Count.Unresolved(reasons) =>
          reasons must contain("unreducible application of a higher-kinded binder to a wildcard: F")
      }
    invalid("T.w").and(invalid("C.w"))
  }

  // 3.9.0: "view bounds `<%' are no longer supported", used or not.
  def viewBound = {
    val counts = rows("""
      object V {
        def f[A <% Int](a: A): A = a
        def unused[A <% Int](n: Boolean): Boolean = n
      }
    """)
    val reason = "view bound is not Scala 3 (an invalid program): A <% Int"
    counted(counts)(Exactly(reason) -> "V.f V.unused")
  }

  def wildConstructor =
    refused(
      count(box + "object T { def f[A](x: Box[?, A]): A = ??? }", "T.f"),
      "existential type constructor requires witness-kind analysis"
    )

  // The goal is x's own type, and nothing else yields an F[Option[?]] for an abstract F: x — 1. The
  // front end refuses the wildcard argument today.
  def nestedWildcard =
    count("object T { def f[F[_]](x: F[Option[?]]): F[Option[?]] = ??? }", "T.f") ===
      Count.Finite(1)

  // An abstract F relates no two applications, so x is no F[A], and nothing else yields one: 0. The
  // front end refuses the union argument today.
  def unionKeys =
    count("object T { def f[F[_], A, B](x: F[A | B]): F[A] = ??? }", "T.f") === Count.Finite(0)

  // Exact count 1 once covariant views exist; the invariant twin is 0.
  def variant =
    refused(
      count("object T { def f[F[+_], A](x: F[Nothing]): F[A] = x }", "T.f"),
      "variant higher-kinded parameter"
    )

  def boundedHk = {
    val counts = rows("""
      object T {
        def f[CC[X] <: Seq[X], A](x: CC[A]): CC[A] = x
        def unused[CC[X] <: Seq[X], A](x: A): A = x
      }
    """)
    (counts("T.f") must beLike {
      case Count.Unresolved(reasons) =>
        reasons.exists(_.contains("bounded higher-kinded parameter")) must beTrue
    }).and(counts("T.unused") === Count.Finite(1))
  }

  // The members cluster's (B2): a key would need the member's owner or prefix.
  def members = {
    val counts = rows("""
      trait M { type X; def g[F[_]](x: F[X]): F[Int] }
      final class P { type T = Int }
      object Q { def f[F[_]](p: P)(x: F[p.T]): F[Int] = ??? }
      trait Base { type T = Int }
      trait D extends Base { def h[F[_]](x: F[T]): F[Int] }
    """)
    // Type members now key as their paths' (members M1/M2): `M.this.X` is an atom, so F[X] and
    // F[Int] are two keys and g has no F[Int] — 0, as for a class parameter X; `p.T` and the
    // inherited `T` are the alias Int, so F[Int] is x — 1 each.
    counted(counts)(0 -> "M.g", 1 -> "Q.f D.h")
  }

  def coercionBound =
    refused(
      count("object R { def c[A <: (B =:= C), B, C](a: A): B = ??? }", "R.c"),
      "bound to a structural type requires coercion analysis: A <: (B =:= C)"
    )

  def constructorsAsTypes = counted(rows("""
      object S { def k[F[_], A](x: F[A]): F[F] = ??? }
      object L { def l[A](x: [y] =>> y): A = ??? }
    """))(
    Exactly("higher-kinded parameter used as a proper type: F") -> "S.k",
    Exactly("unapplied type lambda used as a proper type") -> "L.l"
  )

  // Under `import java.lang.*`, `Boolean` is java.lang.Boolean (3.9.0 accepts `val b: Boolean =
  // null` there and rejects `F[Boolean]` as an `F[scala.Boolean]`): exact count 0, not the 1 the
  // two scala keys gave. The wildcard binds them by their rooted names, whose
  // values are the scalars' (v1.md §2): `plain` is a Boolean endomorphism, 4, while the keys stay
  // apart, so `boo`, `lng` and `dbl` are 0. It binds no other builtin name (java.lang has no
  // `Int`), so `int` is x alone (1). A renaming import binds no bare name.
  def boxedNames = {
    val counts = rows("""
      package boxed {
        import java.lang.*
        object T {
          def plain(x: Boolean): Boolean = x
          def boo[F[_]](x: F[Boolean]): F[scala.Boolean] = ???
          def lng[F[_]](x: F[Long]): F[scala.Long] = ???
          def int[F[_]](x: F[Int]): F[scala.Int] = x
        }
      }
      package rooted {
        import _root_.java.lang.*
        object T { def dbl[F[_], A](x: F[(Double, A)]): F[(scala.Double, A)] = ??? }
      }
    """)
    val renamed = count(
      "import java.lang.{Boolean => JB}\nobject T { def boo[F[_]](x: F[Boolean]): F[scala.Boolean] = x }",
      "T.boo"
    )
    counted(counts)(
      4 -> "boxed.T.plain",
      0 -> "boxed.T.boo boxed.T.lng rooted.T.dbl",
      1 -> "boxed.T.int"
    ).and(renamed === Count.Finite(1))
  }

}
