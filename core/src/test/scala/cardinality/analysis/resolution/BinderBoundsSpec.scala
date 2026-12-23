package cardinality.analysis.resolution

import cardinality.Pending
import cardinality.analysis.inhabitation.*
import org.specs2.Specification

/** Subtype bounds read together (docs/research/higher-kinded-binders.md, R5): a view's fields are
  * read through their own bounds, bounds that refer back to their binder are refused — as invalid
  * programs where Scala 3.9.0 rejects them (E140), as fixpoints the shapes do not decide where it
  * accepts them — `AnyRef`, `AnyVal` and `Matchable` above a structural lower bound are checked
  * against the bound's class, and the refusals of interactions the solver does not count. Every
  * fixture marked valid compiles with 3.9.0; the invalid ones were checked to fail.
  */
class BinderBoundsSpec extends Specification {
  import Inhabitation.Count

  def is = s2"""
    Views of views
      a view's field is read through its own bound                  $fieldViews
      the reading does not depend on a later goal                   $lateGoals
      a bound views a field that two values share as one case       $fieldCases
      a value's reading is marked apart from its path               $viewedPath
    Bounds that refer back
      an F-bound through a structure is refused                     $recursiveBounds
      a recursion through a subtype proof is refused                $evidenceRecursion
      an F-bound through a rigid application is a view              $keyedFBound
      bounds referring back through bounds alone are invalid        ${Pending.rejectedFixture(
      cyclicBounds
    )}
      an invalid clause refuses a one-valued result too             ${Pending.rejectedFixture(
      invalidTerminal
    )}
      an F-bound is a legal clause                                  $fBounded
      a sandwich and a structure below an F-bound stay counted      $legalReferences
    Class bounds
      AnyRef, AnyVal and Matchable against a lower bound's class    ${Pending.knownLoss(
      classBounds
    )}
      a class bound reached through a bound or a proof              ${Pending.knownLoss(
      reachedClassBounds
    )}
      a declared AnyRef is no class bound                           $declaredAnyRef
      a top bound a channel may rebind is a bound to read           $rebindableTops
    Interactions
      a subtype bound beside a callable                             $boundBesideCallable
      a subtype bound counts as the coercion it gives               $boundAsCoercion
      a Unit goal is not refused for what it never reads            $unitGoal
      a callable producing a structurally bounded value             $boundedProducer
      two structurally bounded values producing their own type      $sharedCase
      structural bounds above and below one binder                  $bothBounds
      structural bounds meeting through evidence                    $meetingBounds
      structural bounds no type satisfies                           $inconsistentBounds
      an upper bound to an open trait                               $openBound
      a bound to a record with a polymorphic member                 $polymorphicBound
      a bound to a record whose members take or give sequences      $sequenceBound
  """

  private def entries(code: String, path: String = "Bounds.scala"): Map[String, Count] =
    cardinality.Compiled
      .analyze(cardinality.Compiled.inputs(path -> code))
      .map(entry => entry.name -> entry.count)
      .toMap

  private def count(code: String, name: String): Count = entries(code)(name)

  private def unresolved(code: String, name: String, fragment: String) =
    count(code, name) must beLike {
      case Count.Unresolved(reasons) =>
        reasons.exists(_.contains(fragment)) must beTrue
    }

  private def refused(counts: Map[String, Count], name: String, reason: String) =
    counts(name) must beLike {
      case Count.Unresolved(reasons) => reasons must contain(reason)
    }

  private val flag =
    "sealed trait Flag\ncase object On extends Flag\ncase object Off extends Flag\n"

  private val products = "final case class P[X](x: X)\nfinal case class P2[X](x: X, n: Unit)\n"

  // `a` is `P2(b, ())` with `b` a B, so `a.x` is a C: exact 1 (before: 0, a.x kept B's bound
  // unread). Viewed as `P[B]` with `B <: Flag`, `a` is known by `a.x`'s case: |Flag → Flag| = 4
  // (before: 2); `(B, B)` gives every function {On, Off}² → Flag, 2^4 = 16 (before: 2).
  def fieldViews = {
    val counts = entries(flag + products + """
      object U {
        def viewEdge[A <: P2[B], B <: C, C](a: A): C = a.x
        def viewRigid[F[_], A <: P2[B], B <: F[Int]](a: A): F[Int] = a.x
        def unary[A <: P[B], B <: Flag](a: A): Flag = a.x
        def pairNested[A <: (B, B), B <: Flag](a: A): Flag = a._1
        def goalB[A <: P2[B], B <: Flag](a: A): B = a.x
        def sumNested[A <: Option[B], B <: Flag](a: A): Flag = On
      }
    """)
    (counts("U.viewEdge") === Count.Finite(1))
      .and(counts("U.viewRigid") === Count.Finite(1))
      .and(counts("U.unary") === Count.Finite(4))
      .and(counts("U.pairNested") === Count.Finite(16))
      .and(counts("U.goalB") === Count.Finite(1))
      .and(counts("U.sumNested") === Count.Finite(8))
  }

  // The field's view appeared only once a split or a product goal recorded another environment: a
  // Flag goal said 2, a (Flag, Boolean) goal 16 (= 4 · 4). Exact: 4 and 16.
  def lateGoals = {
    val counts = entries(flag + """
      object U {
        def lateUnit[A <: (B, Unit), B <: Flag](a: A): Flag = a._1
        def lateGoalPair[A <: (B, Unit), B <: Flag](a: A): (Flag, Boolean) = (a._1, true)
      }
    """)
    (counts("U.lateUnit") === Count.Finite(4)).and(counts("U.lateGoalPair") === Count.Finite(16))
  }

  // Two fields of one viewed type are one value whenever their cases agree (exact 4 for Flag, 1 for
  // P[Unit]); refused like two such parameters.
  def fieldCases = {
    val counts = entries(flag + products + """
      object U {
        def twoFields[A <: (B, B), B <: Flag](a: A): B = a._1
        def unitFields[A <: (B, B), B <: P[Unit]](a: A): B = a._1
      }
    """)
    val reason = "unsupported subtype evidence interaction: values a bound views as a structural " +
      "type may be the same case"
    refused(counts, "U.twoFields", reason).and(refused(counts, "U.unitFields", reason))
  }

  // A value's path starts with its binding id, which starts with the source path: a source named
  // `viewed…` read every input as already viewed (before: 2).
  def viewedPath = {
    val code = flag + "object U { def f[A <: Flag](a: A): Flag = a }"
    (entries(code, "viewedFlag.scala")("U.f") === Count.Finite(4))
      .and(entries(code, "viewed")("U.f") === Count.Finite(4))
  }

  // Every A holds a smaller A: for an invariant final P no value exists (the context is vacuous,
  // exact 1), `A <: Option[A]` admits None. Before: 2, 4, 2^32. The order-swapped chain is legal
  // Scala (`[A <: B, B <: Option[A]]` is E046 in 3.9.0, order-dependent). The reason names the
  // binders whose bounds refer back, each spelled with its owner.
  def recursiveBounds = {
    val counts = entries(products + """
      object R {
        def fbound[A <: P[A]](a: A): A = a.x
        def toBool[A <: P[A]](a: A, n: Boolean): Boolean = n
        def toInt[A <: P[A]](a: A): Int = 0
        def mutual[A <: P[B], B <: P[A]](a: A): A = a.x.x
        def option[A <: Option[A]](a: A): A = a
        def chain[B <: Option[A], A <: B](a: A): A = a
      }
    """)
    def recursive(name: String, binders: String) =
      refused(counts, s"R.$name", s"recursive bound not read: $binders")
    recursive("fbound", "R.fbound[A]")
      .and(recursive("toBool", "R.toBool[A]"))
      .and(recursive("toInt", "R.toInt[A]"))
      .and(recursive("mutual", "R.mutual[A], R.mutual[B]"))
      .and(recursive("option", "R.option[A]"))
      .and(recursive("chain", "R.chain[A], R.chain[B]"))
  }

  def evidenceRecursion =
    count(
      products + "object R { def f[B <: P[A], A](a: A)(using A <:< B): Boolean = true }",
      "R.f"
    ) must beLike {
      case Count.Unresolved(reasons) =>
        reasons must contain(
          "unsupported subtype evidence interaction: a structural view holds a value of its own type"
        )
    }

  // An application's arguments are keys: `A <: F[A]` views a value as F[A] and holds no A.
  def keyedFBound =
    count("object R { def f[F[_], A <: F[A]](a: A): F[A] = a }", "R.f") === Count.Finite(1)

  // 3.9.0: E140 for each (`illegal cyclic type reference`); the clause is invalid even where the
  // binder is never read. Before: 1, 1, ω, 4.
  def cyclicBounds = {
    val counts = entries("""
      object I {
        def eqCycle[A <: B, B <: A](a: A): B = a
        def mutualLow[A >: B, B >: A](a: A): B = a
        def lowOpt[A >: Option[A]](n: Boolean): A = None
        def unused[A >: Option[A]](n: Boolean): Boolean = n
        def union[A <: B | Int, B <: A](a: A): A = a
      }
    """)
    def cyclic(name: String, bound: String) =
      refused(counts, name, s"cyclic type bound (an invalid program): $bound")
    cyclic("I.eqCycle", "A <: B")
      .and(cyclic("I.mutualLow", "B >: A"))
      .and(cyclic("I.lowOpt", "A >: Option[A]"))
      .and(cyclic("I.unused", "A >: Option[A]"))
      .and(cyclic("I.union", "A <: B | Int"))
  }

  // An invalid clause makes the signature no program (3.9.0: E140 for `eqCycle` and `unused`, a
  // view bound is a syntax error), so a `Unit` result has no implementation to count either: the
  // one-value rule (D12) does not apply. A legal clause beside them still counts.
  def invalidTerminal = {
    val counts = entries("""
      object I {
        def eqCycle[A <: B, B <: A](a: A): Unit = ()
        def unused[A >: Option[A]](n: Boolean): Unit = ()
        def view[A <% Int](a: A): Unit = ()
        def fbound[A <: Option[A]](a: A): Unit = ()
      }
      class C[A >: Option[A]] { def k: Unit = () }
    """)
    refused(counts, "I.eqCycle", "cyclic type bound (an invalid program): A <: B")
      .and(refused(counts, "I.unused", "cyclic type bound (an invalid program): A >: Option[A]"))
      .and(refused(counts, "I.view", "view bound is not Scala 3 (an invalid program): A <% Int"))
      .and(refused(counts, "C.k", "cyclic type bound (an invalid program): A >: Option[A]"))
      .and(counts("I.fbound") === Count.Finite(1))
  }

  // An F-bound is legal, and a `Unit` goal has one value: 1, in a source that compiles.
  def fBounded =
    entries("object I { def fbound[A <: Option[A]](a: A): Unit = () }")("I.fbound") ===
      Count.Finite(1)

  // `[B, A >: B <: B]` refers from A to B twice and never back: A and B are one type, a or b (2).
  // A structural lower bound below an F-bound reads no view: `a` (1).
  def legalReferences = {
    val counts = entries(products + """
      object C {
        def sandwich[B, A >: B <: B](a: A, b: B): A = b
        def lowerOnly[A >: P[B], B <: P[A]](a: A): A = a
      }
    """)
    (counts("C.sandwich") === Count.Finite(2)).and(counts("C.lowerOnly") === Count.Finite(1))
  }

  // `[A >: Flag <: AnyVal]` and `[A >: Boolean <: AnyRef]`: 3.9.0 accepts both and rejects every
  // call (E057; 3.10.1 too), a vacuous context: 1 each (before: 3 each; the front end refuses both
  // today). A conforming lower bound leaves the class bound a no-op: x, On, Off (3); x, true, false
  // (3). A trait is an AnyRef through a parent that is one (`Sub` has no cases: x alone;
  // `Explicit`: x or E1). `U1 <: U0 <: Any` conforms to AnyRef too (3.10.1 compiles
  // `summon[U1 <:< AnyRef]` and `universal[U1](U1a)`; not `U0 <:< AnyRef`): x or U1a, 2 (the old
  // pin refused it). Without a lower bound: a or b.
  // A wildcard over a namespace no source supplies never rebinds a builtin name (the never-shadowed
  // assumption), so `<: AnyRef` and `<: Any` under `import zzz.*` are the root imports' tops, as
  // without the wildcard: the twins are the class bound and the no-op, x, On, Off (3). `zzz` is
  // withheld (compiled against, not analyzed); a bare `foreign` is `java.lang.foreign` on JDK 21+.
  def rebindableTops = {
    val code = flag + """
      object W {
        import zzz.*
        def ok[A >: Flag <: AnyRef](x: A): A = x
        def obj[A >: Flag <: Object](x: A): A = x
        def top[A >: Flag <: Any](x: A): A = x
      }
      object K {
        def ok[A >: Flag <: AnyRef](x: A): A = x
        def top[A >: Flag <: Any](x: A): A = x
      }
    """ + cardinality.Compiled.withheld("package zzz\nobject Unsupplied")
    val counts = entries(code)
    (counts("W.ok") === Count.Finite(3))
      .and(counts("W.obj") === Count.Finite(3))
      .and(counts("W.top") === Count.Finite(3))
      .and(counts("K.ok") === Count.Finite(3))
      .and(counts("K.top") === Count.Finite(3))
  }

  def classBounds = {
    val counts = entries(flag + """
      sealed trait Sub extends Flag
      sealed trait U0 extends Any
      sealed trait U1 extends U0
      case object U1a extends U1
      sealed trait Explicit extends AnyRef
      case object E1 extends Explicit
      object K {
        def anyval[A >: Flag <: AnyVal](x: A): A = x
        def anyref[A >: Boolean <: AnyRef](x: A): A = x
        def ok[A >: Flag <: AnyRef](x: A): A = x
        def boolVal[A >: Boolean <: AnyVal](x: A): A = x
        def matchable[A >: Flag <: Matchable](x: A): A = x
        def withParents[A >: Sub <: AnyRef](x: A): A = x
        def explicitRef[A >: Explicit <: AnyRef](x: A): A = x
        def universal[A >: U1 <: AnyRef](x: A): A = x
        def noLower[A <: AnyVal](a: A, b: A): A = a
      }
    """)
    (counts("K.anyval") === Count.Finite(1))
      .and(counts("K.anyref") === Count.Finite(1))
      .and(counts("K.ok") === Count.Finite(3))
      .and(counts("K.boolVal") === Count.Finite(3))
      .and(counts("K.matchable") === Count.Finite(3))
      .and(counts("K.withParents") === Count.Finite(1))
      .and(counts("K.explicitRef") === Count.Finite(2))
      .and(counts("K.universal") === Count.Finite(2))
      .and(counts("K.noLower") === Count.Finite(2))
  }

  // B >: Flag lies below A <: AnyVal through B's own bound (`cross`) or through the proof `B <:< A`
  // (`viaEv`, a lawful proof exists only where B <: A): Flag <: B <: A <: AnyVal, and the trait Flag
  // is no AnyVal, so no pair of types fits. A vacuous context, as `classBounds`' `anyval`: 1 each
  // (before: the deleted front end's class-analysis refusal).
  def reachedClassBounds = {
    val counts = entries(flag + """
      object K {
        def cross[A <: AnyVal, B >: Flag <: A](x: B): A = x
        def viaEv[A <: AnyVal, B >: Flag](x: B)(using ev: B <:< A): A = ev(x)
      }
    """)
    (counts("K.cross") === Count.Finite(1)).and(counts("K.viaEv") === Count.Finite(1))
  }

  // The source `AnyRef` is a capability record now; a structural bound beside a lower one is the
  // evidence analysis's limit, still refused.
  def declaredAnyRef =
    unresolved(
      flag + "class AnyRef { def get: Int = 0 }\nobject K { def f[A >: Flag <: AnyRef](x: A): A = x }",
      "K.f",
      "unsupported subtype evidence interaction: a structural lower bound meets an upper one"
    )

  // - `f`: g(a) — 1. `own`: a, g(a) — 2. `four`: r at each pair of a and b — 4.
  // - `asked`: p(a) and p(b) are Booleans, each of the 2^2 cases answers a or b — 2^4 = 16.
  // - `some`: None for None; None or Some(a) for Some(a) — 2.
  // - `loop`: a, f(a), f(f(a)), … — ω. `raised`: the same terms, read as B — ω.
  // - `fold`: b for an empty list; f(x, b), f(x, f(x, b)), … for any longer one — ε₀.
  // - `diamond`: x read as D by either way is one value — 1. `get`: g.get(fa) — 1.
  // - `again`: p(b) may give an A, which p takes again: refused.
  def boundBesideCallable = {
    val counts = entries("""
      trait Get[F[_]] { def get[A](fa: F[A]): A }
      object T {
        def f[A <: B, B, C](a: A, g: B => C): C = g(a)
        def own[A, B >: A](a: A, g: A => B): B = ???
        def four[A, B >: A, R](a: A, b: B, r: (B, B) => R): R = ???
        def asked[A, B >: A](a: A, b: B, p: B => Boolean): B = ???
        def some[A, B >: A](a: Option[A]): Option[B] = ???
        def loop[A, B >: A](a: A, f: B => A): B = ???
        def raised[A, B >: A](a: A, f: A => A): B = ???
        def fold[A, B >: A](xs: List[A], b: B, f: (A, B) => B): B = ???
        def diamond[A, B, C, D](x: Unit => A)(implicit
            ab: A <:< B, ac: A <:< C, bd: B <:< D, cd: C <:< D): D = ???
        def get[F[_], A, B >: A](fa: F[A], g: Get[F]): B = ???
        def again[A, B >: A](b: B, p: B => Option[A]): B = ???
      }
    """)
    val expected = Map[String, Count](
      "f" -> Count.Finite(1),
      "own" -> Count.Finite(2),
      "four" -> Count.Finite(4),
      "asked" -> Count.Finite(16),
      "some" -> Count.Finite(2),
      "loop" -> Count.Countable,
      "raised" -> Count.Countable,
      "fold" -> Count.Epsilon,
      "diamond" -> Count.Finite(1),
      "get" -> Count.Finite(1)
    )
    (expected.map((name, _) => name -> counts(s"T.$name")) === expected)
      .and(refused(counts, "T.again", "sum elimination over an unbounded argument space: p"))
  }

  // `B >: A` gives one coercion from A to B, whose results are told apart as its arguments are, so
  // a method counts as with a function `A => B` supplied for it.
  def boundAsCoercion = {
    val signatures = List(
      "(x: A, f: C => A): C",
      "(x: B, f: A => Option[C], y: A): C",
      "(e: Either[A, D], f: D => C): B",
      "(e: Either[A, B], f: C => R): R",
      "(h: (A => B) => R, x: A): R",
      "(x: A, y: B, z: C, d: D, r: (C, D) => R): R",
      "(p: C => Boolean, x: A, y: B): C",
      "(xs: List[A], ys: List[B]): List[C]",
      "(f: (C, C) => A, x: B): D",
      "(f: C => (A, B)): A => C",
      "(x: A): (B, Option[D])"
    ).zipWithIndex
    val counts = entries(
      signatures
        .map((signature, i) => s"""def bound$i[A, B >: A, C >: B, D >: A, R]$signature = ???
             |def given$i[A, B, C, D, R](ab: A => B, bc: B => C, ad: A => D)$signature = ???
             |""".stripMargin)
        .mkString("object S {\n", "", "}")
    )
    signatures.map((_, i) => counts(s"S.bound$i")) ===
      signatures.map((_, i) => counts(s"S.given$i"))
  }

  // One construction whatever the context holds (before: the callable refused it).
  def unitGoal = {
    val counts = entries(flag + """
      object U {
        def callable[A <: B, B](g: B => A): Unit = ()
        def shared[A <: Flag](a: A, b: A): Unit = ()
      }
    """)
    (counts("U.callable") === Count.Finite(1)).and(counts("U.shared") === Count.Finite(1))
  }

  // `k(())` is an A, eliminated as a Flag: an opaque output's case analysis, refused.
  def boundedProducer =
    unresolved(
      flag + "object U { def f[A <: Flag](k: Unit => A): Flag = ??? }",
      "U.f",
      "a callable produces a value its bound views as a structural type"
    )

  // Split by case, `a` and `b` are one value whenever their cases agree: the exact count is
  // 1 · 1 · 2 · 2 = 4, not the 2^4 two independent producers would give, for a goal above A too.
  // Refused.
  def sharedCase =
    List("def f[A <: Flag](a: A, b: A): A", "def f[A <: Flag, B >: A](a: A, b: A): B")
      .map(method =>
        unresolved(
          s"$flag object U { $method = a }",
          "U.f",
          "values a bound views as a structural type may be the same case"
        )
      )
      .reduce(_.and(_))

  private val meet =
    "unsupported subtype evidence interaction: a structural lower bound meets an upper one"

  private def meets(counts: Map[String, Count], name: String) =
    counts(name) must beLike {
      case Count.Unresolved(reasons) => reasons must contain(meet)
    }

  // A value viewed through the upper bound and a construction through the lower one can be the
  // same value. `[A >: Flag <: Flag](x: A): A` makes A Flag: |Flag → Flag| = 4, where reading x
  // beside On and Off gave 3^2 = 9 (before). With Big = {One, Two: Sub; Three}, A >: Sub <: Big
  // gives 2 · 2 · 3 = 12 (x is One or Two among the Sub constructions, or a third value), not 27.
  def bothBounds = {
    val counts = entries(
      flag + """
      sealed trait Big
      sealed trait Sub extends Big
      case object One extends Sub
      case object Two extends Sub
      case object Three extends Big
      object U {
        def both[A >: Flag <: Flag](x: A): A = x
        def between[A >: Sub <: Big](x: A): A = x
        def pinned[A >: Boolean <: Boolean](x: A): A = x
      }
    """
    )
    meets(counts, "U.both").and(meets(counts, "U.between")).and(meets(counts, "U.pinned"))
  }

  // The two bounds meet through an equality, or above both binders through subtype evidence (x is
  // P2(x.x, x.y), one of the four P2 constructions: exact 4, not 5).
  def meetingBounds = {
    val counts = entries(
      flag + """
      final case class P2[X](x: X, y: X)
      object U {
        def edge[B <: Flag, A >: Flag](b: B)(using B =:= A): A = ???
        def below[A <: P2[B], T >: P2[B], B](x: A)(using A <:< T): T = ???
      }
    """
    )
    meets(counts, "U.edge").and(meets(counts, "U.below"))
  }

  // No type lies between Flag and Boolean (3.9.0 accepts the declaration and rejects every call,
  // E057): the context is vacuous, exact count 1. Before: 4.
  def inconsistentBounds =
    unresolved(flag + "object U { def f[A >: Flag <: Boolean](x: A): Boolean = ??? }", "U.f", meet)

  // The bound is the record of Open (capabilities C3): a's `get` is an Int, and nothing builds an
  // A but a — 1.
  def openBound =
    count("trait Open { def get: Int }\nobject V { def f[A <: Open](a: A): A = a }", "V.f") ===
      Count.Finite(1)

  // A record's polymorphic member is read through the bound as beside the record itself.
  // - `out`: tc.get(self), the one A: 1. `flag`: from tc.on alone, 2^2 = 4. `given`, the same
  //   method over the record: 4.
  // - `own`: tc is the one T: 1. `none`: nothing builds a T: 0.
  // - `pick`: Pick is its two selections, beside a Boolean: 2^(2 * 2) = 16.
  // - `above`: a T is built as a Pick, 2 for each of b's values: 2^2 = 4.
  // - `void`: Void's member builds every type, so no x exists: 1.
  // - `twice`: x and y may be one value: refused, as for a closed bound (`sharedCase`).
  def polymorphicBound = {
    val counts = entries("""
      trait Sel[F[_]] { def on: Boolean; def get[A](fa: F[A]): A }
      trait Pick { def pick[A](x: A, y: A): A }
      trait Void { def any[A]: A }
      trait Ops[F[_], A] {
        type T <: Sel[F]
        val self: F[A]
        val tc: T
        def out: A = ???
        def flag: Boolean = ???
        def own: T = ???
      }
      object U {
        def `given`[F[_], A](self: F[A], tc: Sel[F]): Boolean = ???
        def none[T <: Pick](b: Boolean): T = ???
        def pick[T <: Pick](x: T, b: Boolean): Boolean = ???
        def above[T >: Pick](b: Boolean): T = ???
        def void[T <: Void](x: T): Boolean = ???
        def twice[T <: Pick](x: T, y: T): T = ???
      }
    """)
    (counts("Ops.out") === Count.Finite(1))
      .and(counts("Ops.flag") === Count.Finite(4))
      .and(counts("Ops.own") === Count.Finite(1))
      .and(counts("U.given") === Count.Finite(4))
      .and(counts("U.none") === Count.Finite(0))
      .and(counts("U.pick") === Count.Finite(16))
      .and(counts("U.above") === Count.Finite(4))
      .and(counts("U.void") === Count.Finite(1))
      .and(
        refused(
          counts,
          "U.twice",
          "unsupported subtype evidence interaction: values a bound views as a structural type " +
            "may be the same case"
        )
      )
  }

  // A value of `T <: R` where no T is asked for is its view, so each method counts as over R
  // itself, refusals and their reasons included. `one` builds an A from any list of them, and there
  // is no A but its results: one([]), one([one([])]), … are ω answers for the goal A, and nothing
  // else than Boolean's own 2 for Boolean.
  def sequenceBound = {
    val members = List(
      "def one(xs: List[A]): A",
      "def all(fa: F[A]): List[A]",
      "def test(xs: List[A]): Boolean",
      "def make[X](xs: List[X]): F[X]",
      "def list[X](fa: F[X]): List[X]",
      "def flags(b: Boolean): List[Boolean]"
    )
    val goals = List("Boolean", "A", "F[A]", "List[A]")
    val counts = entries(members.zipWithIndex.map { (member, i) =>
      val methods = goals.zipWithIndex.map((goal, j) =>
        s"""  def over$j[F[_], A](self: F[A], r: R$i[F, A]): $goal = ???
           |  def below$j[F[_], A, T <: R$i[F, A]](self: F[A], r: T): $goal = ???
           |""".stripMargin
      )
      s"trait R$i[F[_], A] { $member }\nobject O$i {\n${methods.mkString}}\n"
    }.mkString)
    val pairs = for {
      i <- members.indices
      j <- goals.indices
    } yield (s"O$i.over$j", s"O$i.below$j")
    (pairs.map((_, below) => counts(below)) === pairs.map((over, _) => counts(over)))
      .and(counts("O0.below0") === Count.Finite(2))
      .and(counts("O0.below1") === Count.Countable)
      .and(counts("O3.below3") === Count.Finite(1))
  }

}
