package cardinality.analysis

import cardinality.Pending
import cardinality.analysis.inhabitation.*
import org.specs2.Specification
import org.specs2.matcher.MatchResult

/** Readings of an environment or a family that used to count values a body cannot reach, or miss
  * ones it can. Every fixture compiles with Scala 3.9.0 (bodies included, where the file gives one
  * here as `???`); each expected number is derived in the comment beside it.
  */
class EnvironmentSoundnessSpec extends Specification with InventoryFixtures {
  import Inhabitation.Count

  def is = s2"""
    Anonymous contextual parameters
      keep two anonymous parameters apart                          $anonymousApart
      keep anonymous parameters of two owners apart                $anonymousOwners
      count unrelated anonymous evidence once each                 $anonymousDistinct
      refuse same-typed evidence a search cannot tell apart        $anonymousAmbiguous
      read an extension's clauses at its method's level            $anonymousExtension
      evidence a nearer or same-level value shadows adds no value  ${Pending.knownLoss(
      anonymousShadowed
    )}
      evidence a later given of the block shadows adds no value    ${Pending.knownLoss(
      anonymousLaterGiven
    )}
      leave a shallower given out of the question                  $anonymousOuterGiven
      evidence beside an implicit, a given import or an unread parent ${Pending.knownLoss(
      anonymousUnseen
    )}
      evidence a named import or an export shadows adds no value   ${Pending.knownLoss(
      anonymousNamedImports
    )}
      an inherited given loses to the class's own evidence         ${Pending.knownLoss(
      anonymousInherited
    )}
      evidence of a type related to another's: the wider one wins  ${Pending.knownLoss(
      anonymousRelated
    )}
      count evidence of distinct final classes that share a shape   $anonymousSameShape
      tell tuples apart by arity; evidence of an empty tuple is absurd ${Pending.knownLoss(
      anonymousTuples
    )}
      count named evidence of one type by name                     $namedEvidence
    Inherited declarations
      substitute through two levels of inheritance                 $twoLevels
      read a diamond's shared parent once                          $diamond
      keep an unrelated instantiation empty                        $unrelatedInstantiation
      read a parent reached with two instantiations                ${Pending.knownLoss(
      conflictingInstantiations
    )}
      give each receiver its own copy of a shared parent           $twoReceivers
      read a parent that is an inherited member class              ${Pending.knownLoss(
      memberClassParent
    )}
      read an inherited declaration a final template implements    $finalImplementation
      read inherited vals and givens a final template implements   $finalValues
      leave an abstract final class's declarations open            $abstractFinal
      keep a capture a final implementation reads past a shadow    ${Pending.knownLoss(
      hiddenCapture
    )}
      keep abstract overloads as separate capabilities             $overloads
      keep an overload across inheritance levels                   $crossLevelOverload
      read a restated declaration as one member                    $restated
      keep same-shaped parameter classes of two scopes apart       $sameShapeOverloads
      keep a lexically enclosing member apart from an inner one    $enclosingMember
      read a type alias the template inherits before an outer one  $inheritedAlias
      keep nearer declarations and private members as they were    $inheritedAliasPrecedence
      count a final class's method past a parent it passes nothing ${Pending.knownLoss(
      unsuppliedParentName
    )}
      refuse a member an unsupplied parent may declare             $unsuppliedParentReach
      key an override through an inherited name as the member $inheritedOverride
    Templates and families
      read a `var` as the value it holds                           $varParameter
      read a self type's member as a value                         ${Pending.knownLoss(selfType)}
      an enum case pinned to one instantiation adds no value       ${Pending.knownLoss(enumPin)}
      read enum cases that bind or bottom-pin the parameters       $enumBinds
      read enum cases that take parameters through `extends`       $enumBindsByExtends
      refuse a sealed family with anonymous instances              $sealedAnonymous
      read a sealed family extended through an alias               $sealedAlias
      refuse a sealed family with an inner or local child          $sealedInner
      refuse a sealed family with a child in any block             $sealedBlockChild
      read a sealed family whose children live in an object        $sealedInObject
      read a family an alias names but nothing extends through it  $sealedAliasUnused
  """

  // Every anonymous `using` parameter has the empty name; keyed by name, the second replaced the
  // first. `anon2`: f(x), f(g(f(x))), … — ω, as for named f and g. `lost`: x, or the value in
  // `Some(a)` of the first evidence — 2; the `B` evidence is unrelated to the goal.
  def anonymousApart = {
    val found = counts("Anon.scala" -> """object T {
      |  def anon2[A, B](x: A)(using A => B, B => A): B = ???
      |  def lost[A, B](x: A)(using Option[A], B): A = ???
      |}""".stripMargin)
    (found("T.anon2") === Count.Countable).and(found("T.lost") === Count.Finite(2))
  }

  // Two owners of one chain — a method and its local def or class, an extension and its method —
  // each with an anonymous parameter at index 0: keyed by index alone, the inner one replaced the
  // outer. `summon[A]` selects the outer evidence (B is unrelated), the only value of A: 1 each.
  // With `A => B` outside and `B => A` inside: f(x), f(g(f(x))), … — ω.
  def anonymousOwners = {
    val found = counts("Owners.scala" -> """object O {
      |  def outer[A](using A): Unit = { def inner[B](using B): A = ???; () }
      |  def two[A, C](x: C)(using A): Unit = { def inner[B](y: B)(using B): A = ???; () }
      |}
      |object Ext { extension [A](using A)(u: Unit) def pick[B](using B): A = ??? }
      |object Loc {
      |  def anon[A, B](using A => B): Unit = {
      |    class In { def f(using B => A)(x: A): B = ??? }
      |    ()
      |  }
      |  def local[A, B](using A => B): Unit = { def g(using B => A)(x: A): B = ???; () }
      |}
      |object X { extension [A, B](using A => B)(x: A) def go(using B => A): B = ??? }
      |""".stripMargin)
    (found("O.outer.inner") === Count.Finite(1))
      .and(found("O.two.inner") === Count.Finite(1))
      .and(found("Ext.<extension@5>.pick") === Count.Finite(1))
      .and(found("Loc.anon.In.f") === Count.Countable)
      .and(found("Loc.local.g") === Count.Countable)
      .and(found("X.<extension@13>.go") === Count.Countable)
  }

  // `summon[A]` and `summon[B]` each select their own parameter: two unrelated binders. One pair.
  def anonymousDistinct =
    count("object T { def both[A, B](using A, B): (A, B) = ??? }", "T.both") === Count.Finite(1)

  // Two candidates of one type at one level make `summon[Option[A]]` an ambiguity error, so the
  // anonymous one is unreachable: the exact count is 1 (`x`), and the reading refuses rather than
  // say 2. The clauses of one method share a level, so a named sibling is just as ambiguous.
  def anonymousAmbiguous = {
    val found = counts("Ambiguous.scala" -> """object T {
      |  def same[A](x: A)(using Option[A], Option[A]): A = ???
      |  def named[A](x: A)(using o: Option[A])(using Option[A]): A = ???
      |}""".stripMargin)
    refused(found("T.same"), "ambiguous anonymous evidence: Option[A]")
      .and(refused(found("T.named"), "ambiguous anonymous evidence: Option[A]"))
  }

  // An extension's clauses are clauses of its method: `pick[A](x: A)(using o: Option[A])(using
  // Option[A])`, so `summon[Option[A]]` is ambiguous between `o` and the anonymous parameter (3.9.0:
  // E172), which no body can reach. The exact count is 2 (x, or o's content); 12 counted it.
  def anonymousExtension =
    refused(
      count(
        "object E { extension [A](x: A)(using o: Option[A]) def pick(using Option[A]): A = ??? }",
        "E.<extension@1>.pick"
      ),
      "ambiguous anonymous evidence: Option[A]"
    )

  // A class's anonymous evidence competes with the method's own (nested deeper, it wins every
  // search) and with a given of its own body (same level: ambiguous, scalac 3.10.1 E172). C.f has
  // x alone (the given is None): 1; D.f has x or the value in the method's own evidence: 2. The
  // front end refuses both today.
  def anonymousShadowed = {
    val found = counts("Shadowed.scala" -> """class C[A](using Option[A]) {
      |  given Option[A] = None
      |  def f(x: A): A = ???
      |}
      |class D[A](using Option[A]) { def f(x: A)(using Option[A]): A = ??? }""".stripMargin)
    (found("C.f") === Count.Finite(1)).and(found("D.f") === Count.Finite(2))
  }

  // A block's given is in scope before its own position: `inner`'s `summon[A]` selects the given
  // written after it (3.9.0, run: `outer[String](using "evidence")("param")` prints `param`), so
  // the outer evidence is unreachable — exact 1 (a2); reading only earlier statements said 2. The
  // front end refuses it today.
  def anonymousLaterGiven =
    count(
      """object O {
        |  def outer[A](using A)(a2: A): A = { def inner(): A = ???; given A = a2; inner() }
        |}""".stripMargin,
      "O.outer.inner"
    ) === Count.Finite(1)

  // A given of the enclosing object sits outside the method: the parameter, nested deeper, wins.
  // x, or the value inside the evidence: 2.
  def anonymousOuterGiven =
    count(
      "object T { given Unit = (); def f[A](x: A)(using Option[A]): A = ??? }",
      "T.f"
    ) === Count.Finite(2)

  // An implicit value of the parameter's type in the class body is a same-level competitor
  // (scalac 3.10.1 E172): G.f has x alone (other is None), 1. `import Helpers.given` brings a given
  // Unit, no candidate for Option[A]: H.f has x or the evidence's value, 2. `lib.Base` is not
  // supplied and may declare any given: E.f is `?` for the unsupplied parent (v1.md §2). E is final
  // in the closed world and passes Base nothing, but owner ruling 2026-12-22 does not count it: a
  // Base given such as `given [T]: Some[T]` is more specific by type where E's own evidence wins by
  // derivation, so the search is ambiguous and the anonymous evidence, which has no other path, is
  // out of reach (x alone, 1) — Base may take a value away, not only add one. The front end
  // refuses G.f and H.f today.
  def anonymousUnseen = {
    val found = counts(
      "Unseen.scala" -> ("""import lib.Base
      |object Helpers { given Unit = () }
      |class G[A](using Option[A]) { implicit val other: Option[A] = None; def f(x: A): A = ??? }
      |class H[A](using Option[A]) { import Helpers.given; def f(x: A): A = ??? }
      |class E[A](using Option[A]) extends Base { def f(x: A): A = ??? }""".stripMargin +
        cardinality.Compiled.withheld("package lib\ntrait Base"))
    )
    (found("G.f") === Count.Finite(1))
      .and(found("H.f") === Count.Finite(2))
      .and(refused(found("E.f"), "a member the classpath does not hold: lib"))
  }

  // `import H.s` and `export H.s` bring the given `s` into the class body (3.9.0: E172 against the
  // class's `x$1` for both), so the anonymous evidence is unreachable — exact 1 (x, since s is
  // None). The front end refuses both today.
  def anonymousNamedImports = {
    val found = counts("Named.scala" -> """class C4[A](using Option[A]) {
      |  object H { given s: Option[A] = None }
      |  import H.s
      |  def f(x: A): A = ???
      |}
      |class C6[A](using Option[A]) {
      |  object H { given s: Option[A] = None }
      |  export H.s
      |  def f(x: A): A = ???
      |}""".stripMargin)
    (found("C4.f") === Count.Finite(1)).and(found("C6.f") === Count.Finite(1))
  }

  // A given inherited from a parent loses to the class's own parameter (3.9.0, run: `flat:
  // evidence`; 3.10.1 selects `Flat.this.x$1`) — no ambiguity: x or the evidence's value, 2. The
  // front end refuses it today.
  def anonymousInherited =
    count(
      """trait GivesOpt[A] { given Option[A] = None }
        |class Flat[A](using Option[A]) extends GivesOpt[A] { def f(x: A): A = ??? }""".stripMargin,
      "Flat.f"
    ) === Count.Finite(2)

  // `A => B <: Nothing => B` (functions are contravariant in the argument), so a search for
  // `Nothing => B` finds both; scalac 3.10.1 selects the wider `Nothing => B` (typer output), and a
  // search for `A => B` finds the first alone. No value of Nothing applies the second, so the one B
  // is the first applied to x: 1, whichever wins. `A => B` and `B => A`, with unrelated binders on
  // either side, are not related, and count ω as in `anonymousApart`. The front end refuses today.
  def anonymousRelated =
    count(
      "object T { def f[A, B](x: A)(using A => B, Nothing => B): B = ??? }",
      "T.f"
    ) === Count.Finite(1)

  // `(A, B)` and `(A, B, B)` differ in arity: each search selects its own, and A has x and the two
  // first components — 3. `(A, Nothing)` has no value, so `related` is a function from an empty
  // domain: 1 (absurd elimination), whichever evidence a search selects. The front end refuses
  // `related` today.
  def anonymousTuples = {
    val found = counts("Tup.scala" -> """object Tup {
      |  def arity[A, B](x: A)(using (A, B), (A, B, B)): A = ???
      |  def related[A, B](x: A)(using (A, B), (A, Nothing)): A = ???
      |}""".stripMargin)
    (found("Tup.arity") === Count.Finite(3))
      .and(found("Tup.related") === Count.Finite(1))
  }

  // `P1[A]` and `P2[A]` are unrelated final classes with one shape: each `summon` selects its own
  // evidence (a 3.9.0 run prints `p2` for `summon[P2[A]].a`), so x, p1.a and p2.a — 3. They were
  // refused as one ambiguous type.
  def anonymousSameShape =
    count(
      """final case class P1[A](a: A)
        |final case class P2[A](a: A)
        |object T { def f[A](x: A)(using P1[A], P2[A]): A = ??? }""".stripMargin,
      "T.f"
    ) === Count.Finite(3)

  // Named parameters are reachable by name whatever implicit search makes of them: x, and the
  // contents of each option — per branch 1, 2, 2, 3 choices, 12 functions.
  def namedEvidence =
    count(
      "object T { def f[A](x: A)(using o: Option[A], p: Option[A]): A = ??? }",
      "T.f"
    ) === Count.Finite(12)

  private val chain = """trait A1[X] { def seed: X }
    |trait B1[X] extends A1[X]
    |trait C1[X] extends A1[X]
    |""".stripMargin

  // `A1.X := B1.X := E1.X`, so `seed: X`: the goal `X` has one value. Through `B1[Option[X]]`,
  // `seed: Option[X]`: None or seed itself (a case split rebuilds it) — 2.
  def twoLevels = {
    val found = counts(
      "Chain.scala" -> (chain +
        "trait E1[X] extends B1[X] { def pick: X = ??? }\n" +
        "trait K1[X] extends B1[Option[X]] { def pick: Option[X] = ??? }")
    )
    (found("E1.pick") === Count.Finite(1)).and(found("K1.pick") === Count.Finite(2))
  }

  // Both paths reach `A1[X]`: one `seed`, one value.
  def diamond =
    counts("Chain.scala" -> (chain + "trait D1[X] extends B1[X] with C1[X] { def pick: X = ??? }"))(
      "D1.pick"
    ) === Count.Finite(1)

  // `seed: Unit` says nothing about `X`: no value of `X` is in scope, 0.
  def unrelatedInstantiation =
    counts("Chain.scala" -> (chain + "trait F2[X] extends B1[Unit] { def pick: X = ??? }"))(
      "F2.pick"
    ) === Count.Finite(0)

  // Covariant `CovA` reached as `CovA[Y]` and `CovA[Option[Y]]`: Scala gives `seed` the type
  // `Y & Option[Y]`, which neither path alone describes. pick's Y is seed itself, or the value in
  // seed when it is a Some: seed when None, seed or that value when Some — 1 · 2 = 2, never read
  // through the first path alone (1). The front end refuses it today.
  def conflictingInstantiations =
    count(
      """trait CovA[+X] { def seed: X }
        |trait CovB[Y] extends CovA[Y]
        |trait CovC[Y] extends CovA[Option[Y]]
        |trait CovD[Y] extends CovB[Y] with CovC[Y] { def pick: Y = ??? }""".stripMargin,
      "CovD.pick"
    ) === Count.Finite(2)

  // `seed` (Inner.this) and `Outer.this.seed` are two receivers' slots: 2, as for the declared
  // members of `enclosingMember`. With `Inner2 extends P[(A, A)]`: Outer2.this.seed and the two
  // components of Inner2's seed — 3; the two instantiations belong to two receivers, so nothing is
  // instantiated twice. The `val` twin binds the same two slots as `Inner`.
  def twoReceivers = {
    val found = counts("Shared.scala" -> """trait P[X] { def seed: X }
      |trait Outer[A] extends P[A] { trait Inner extends P[A] { def go: A = ??? } }
      |trait Outer2[A] extends P[A] { trait Inner2 extends P[(A, A)] { def go: A = ??? } }
      |trait PV[X] { val seed: X }
      |trait OuterV[A] extends PV[A] { trait InnerV extends PV[A] { def go: A = ??? } }
      |""".stripMargin)
    (found("Outer.Inner.go") === Count.Finite(2))
      .and(found("Outer2.Inner2.go") === Count.Finite(3))
      .and(found("OuterV.InnerV.go") === Count.Finite(2))
  }

  // `A1` is a member class `Outer2` inherits from `Outer`; `B extends A1[Y]` reads its `seed: Y` —
  // 1 (it was skipped as a parent outside the source set: 0). Through `OuterG[T]`, `T := U`: 1.
  def memberClassParent = {
    val found = counts("Member.scala" -> """trait Outer { trait A1[X] { def seed: X } }
      |trait Outer2 extends Outer { trait B[Y] extends A1[Y] { def go: Y = ??? } }
      |trait OuterG[T] { trait A1 { def seed: T } }
      |trait OuterG2[U] extends OuterG[U] { trait B extends A1 { def go: U = ??? } }
      |""".stripMargin)
    (found("Outer2.B.go") === Count.Finite(1)).and(found("OuterG2.B.go") === Count.Finite(1))
  }

  // A final class implementing `get` as `a` has one value of A, at any inheritance depth: 1 each
  // (the declaration was a second, free capability: 2). `D2.get` is that implementation: a — 1.
  // The open twin's `get` is overridden by a subclass (O4), which may hold another A: a and get — 2.
  def finalImplementation = {
    val found = counts("Final.scala" -> """trait P[A] { def get: A }
      |trait Q[A] extends P[A]
      |final class C1[A](a: A) extends P[A] { def get: A = a; def other: A = ??? }
      |final class D2[A](a: A) extends Q[A] { def get: A = ???; def other: A = ??? }
      |class O3[A](a: A) extends P[A] { def get: A = a; def other: A = ??? }
      |class O4[A](a: A) extends O3[A](a) { override def get: A = a }
      |""".stripMargin)
    (found("C1.other") === Count.Finite(1))
      .and(found("D2.other") === Count.Finite(1))
      .and(found("D2.get") === Count.Finite(1))
      .and(found("O3.other") === Count.Finite(2))
  }

  // An inherited `val` or `given` a final template implements is that member too: `get = a`, so
  // `other` has one value (each read 2), and `pick.other` only `a`. `OB.flag = true` is no second
  // Boolean: true, false — 2 (read 4). The open twin `OpenV` is overridden (OpenW): a and get — 2.
  def finalValues = {
    val found = counts("FinalVal.scala" -> """trait PV[A] { val get: A }
      |final class FV[A](a: A) extends PV[A] { val get: A = a; def other: A = ??? }
      |final class FP[A](val get: A) extends PV[A] { def other: A = ??? }
      |final case class FC[A](get: A) extends PV[A] { def other: A = ??? }
      |trait PG[A] { given g: A }
      |final class FG[A](a: A) extends PG[A] { given g: A = a; def other: A = ??? }
      |trait PD[A] { def get: A }
      |object GivenInst { given pick[A](using a: A): PD[A] with { def get: A = a; def other: A = ??? } }
      |class OpenV[A](a: A) extends PV[A] { val get: A = a; def other: A = ??? }
      |class OpenW[A](a: A) extends OpenV[A](a) { override val get: A = a }
      |""".stripMargin)
    (found("FV.other") === Count.Finite(1))
      .and(found("FP.other") === Count.Finite(1))
      .and(found("FC.other") === Count.Finite(1))
      .and(
        count(
          "trait PB { val flag: Boolean }\nobject OB extends PB { val flag: Boolean = true; def other: Boolean = ??? }",
          "OB.other"
        ) === Count.Finite(2)
      )
      .and(found("FG.other") === Count.Finite(1))
      .and(found("GivenInst.pick.other") === Count.Finite(1))
      .and(found("OpenV.other") === Count.Finite(2))
  }

  // `abstract final` is legal and implements nothing: `P.f(x: A)` is open (its own `f(x: Int)` is
  // an overload), so m has x, a, f(x), f(a), f(f(x)), … — ω, as before rule 5 (it read 2).
  def abstractFinal =
    count(
      """trait P[A] { def f(x: A): A }
        |abstract final class F[A](a: A) extends P[A] { def f(x: Int): A = a; def m(x: A): A = ??? }
        |""".stripMargin,
      "F.m"
    ) === Count.Countable

  // Inside `m(a1: A)` the parameter hides `mk`'s a1, which no prefix can name; `seed` is that a1.
  // So m has x, a2 and seed — 3 (mk(1, 2).m(3) can give 3, 2 or 1; dropping seed read 2). A local
  // object alike. A body that only computes from the hidden capture is the same: 3 (the front end
  // refuses it today). The
  // class-member twin reaches `G.this.a1` anyway — 3; `H`'s object reads it through `seed` — 2.
  def hiddenCapture = {
    val found = counts("Hidden.scala" -> """trait P[A] { def seed: A }
      |object M2 {
      |  def id[A](a: A): A = a
      |  def mk[A](a1: A, a2: A): P[A] = {
      |    final class F extends P[A] { def seed: A = a1; def m(a1: A): A = ??? }
      |    new F
      |  }
      |  def mo[A](a1: A, a2: A): P[A] = {
      |    object F extends P[A] { def seed: A = a1; def m(a1: A): A = ??? }
      |    F
      |  }
      |  def mi[A](a1: A, a2: A): P[A] = {
      |    final class F extends P[A] { def seed: A = id(a1); def m(a1: A): A = ??? }
      |    new F
      |  }
      |}
      |final class G[A](a1: A) {
      |  final class F(a: A) extends P[A] { def seed: A = a1; def m(a1: A): A = ??? }
      |}
      |final class H[A](a1: A) { object F extends P[A] { def seed: A = a1; def m(a1: A): A = ??? } }
      |""".stripMargin)
    (found("M2.mk.F.m") === Count.Finite(3))
      .and(found("M2.mo.F.m") === Count.Finite(3))
      .and(found("M2.mi.F.m") === Count.Finite(3))
      .and(found("G.F.m") === Count.Finite(3))
      .and(found("H.F.m") === Count.Finite(2))
  }

  // `OvCap`: conv: A => B and conv: B => A — conv(a), conv(conv(conv(a))), … ω (the second
  // overload needs `@targetName`, since the two erase alike). `Ov1`: only conv: A => B reaches B;
  // `conv(u: Unit): Unit` adds nothing — 1. Keyed by name, the last overload replaced the first.
  def overloads = {
    val found = counts("Over.scala" -> """import scala.annotation.targetName
      |trait OvCap[A, B] {
      |  def conv(a: A): B
      |  @targetName("convBack") def conv(b: B): A
      |  def go(a: A): B = ???
      |}
      |trait Ov1[A, B] { def conv(a: A): B; def conv(u: Unit): Unit; def go(a: A): B = ??? }
      |""".stripMargin)
    (found("OvCap.go") === Count.Countable).and(found("Ov1.go") === Count.Finite(1))
  }

  // A parent's conv: A => B and the child's own conv: B => A are both members: ω, as above.
  def crossLevelOverload =
    count(
      """import scala.annotation.targetName
        |trait PC[A, B] { def conv(a: A): B }
        |trait QD[A, B] extends PC[A, B] {
        |  @targetName("convBack") def conv(b: B): A
        |  def go(a: A): B = ???
        |}""".stripMargin,
      "QD.go"
    ) === Count.Countable

  // A child restating its parent's abstract member declares the same slot: `get` once, 1 — not
  // two values of A. With the binder renamed (`P2[X]`), a parameterless member still matches.
  def restated = {
    val found = counts("Restated.scala" -> """trait P[A] { def get: A }
      |trait Q[A] extends P[A] { def get: A; def other: A = ??? }
      |trait P2[X] { def get: X }
      |trait Q2[A] extends P2[A] { def get: A; def other: A = ??? }""".stripMargin)
    (found("Q.other") === Count.Finite(1)).and(found("Q2.other") === Count.Finite(1))
  }

  // `A.P` and `B.P` are two classes of one shape (3.9.0: implementing only one is E231, `a.P does
  // not match b.P`), so f_A and f_B are both capabilities: f_A(P(true)), f_A(P(false)), f_B(…) — 4
  // (merged as a restatement: 2). Two aliases of `Boolean` are one type: one member — 2.
  def sameShapeOverloads = {
    val found = counts(
      "Shapes.scala" -> """object A { final case class P(b: Boolean); trait Base[R] { def f(p: P): R } }
      |object B { final case class P(b: Boolean); trait Mid[R] extends A.Base[R] { def f(p: P): R } }
      |trait Use[R] extends B.Mid[R] { def g(): R = ??? }
      |object A2 { type P = Boolean; trait Base[R] { def f(p: P): R } }
      |object B2 { type P = Boolean; trait Mid[R] extends A2.Base[R] { def f(p: P): R } }
      |trait Use2[R] extends B2.Mid[R] { def g(): R = ??? }
      |""".stripMargin
    )
    (found("Use.g") === Count.Finite(4)).and(found("Use2.g") === Count.Finite(2))
  }

  // `Outer.this.value` and `Inner.this.value` are two receivers' members: 2.
  def enclosingMember =
    count(
      "trait Outer[A] { def value: A; trait Inner { def value: A; def go: A = ??? } }",
      "Outer.Inner.go"
    ) === Count.Finite(2)

  // Inside `C`'s body, `X` is the inherited `Boolean`, not the package's `Unit`: g has 2, h 4.
  // Through two levels, `P = Option[(Z, Z)]`: None or Some((z, z)) — 2. An inherited case class
  // member `Y(b: Boolean)` has 2 values.
  def inheritedAlias = {
    val found = counts("W1.scala" -> """package w
      |type X = Unit
      |trait HasX { type X = Boolean }
      |final class C extends HasX { def g(): X = ???; def h(x: X): X = ??? }
      |trait HasP[A] { type P = Option[A] }
      |trait Mid[B] extends HasP[(B, B)]
      |final class D[Z] extends Mid[Z] { def g(z: Z): P = ??? }
      |trait HasY { final case class Y(b: Boolean) }
      |final class F extends HasY { def g(): Y = ??? }""".stripMargin)
    (found("w.C.g") === Count.Finite(2))
      .and(found("w.C.h") === Count.Finite(4))
      .and(found("w.D.g") === Count.Finite(2))
      .and(found("w.F.g") === Count.Finite(2))
  }

  // A local alias and a method's own binder are nearer than the template's members; a private
  // member is not inherited at all, so the package's `Unit` stays the meaning. Each: 1.
  def inheritedAliasPrecedence = {
    val found = counts("W1.scala" -> """package w
      |type X = Unit
      |trait HasX { type X = Boolean }
      |final class H extends HasX { def k(): Unit = { type X = Unit; def g(): X = ??? } }
      |final class Q extends HasX { def g[X](x: X): X = ??? }
      |trait Priv { private type X = Boolean }
      |final class R extends Priv { def g(): X = ??? }""".stripMargin)
    (found("w.H.k.g") === Count.Finite(1))
      .and(found("w.Q.g") === Count.Finite(1))
      .and(found("w.R.g") === Count.Finite(1))
  }

  // `lib.Base` is not supplied. Owner ruling 2026-12-22 (v1.md §2): C, Impl, I and S are final in
  // the closed world and pass Base no argument, so nothing overrides Base's members and Base's code
  // gets nothing from them: what it computes is a function of the class's own fields, which the
  // count reads already, and adds no input. The compiler bound every name in the signatures (rule
  // T) against the real Base: C.g's and S.g's `X` is the package's Unit, I.g's `Y` the imported
  // `q.Y = Unit`, so each is 1 (D12 alone gives it); C.b's Boolean is the root import's, true or
  // false, 2; Impl.g is Box(true) or Box(false), 2 (the pin before fixes 24 and 25 read it so, with
  // Base left out). `import lib.Serializable` names an unsupplied type, not the marker: S.g is S's
  // method like C.g. The front end refuses all five today: tasty-query cannot linearize a class
  // whose parent the classpath does not hold ("a member the classpath does not hold: lib").
  def unsuppliedParentName = {
    val found = counts(
      "Unread.scala" -> """package w
        |import lib.Base
        |type X = Unit
        |final class C extends Base { def g(): X = ???; def b(): Boolean = ??? }
        |object Holder {
        |  final case class Box(b: Boolean)
        |  final class Impl extends Base { def g(): Box = ??? }
        |}
        |final class I extends Base { import q.Y; def g(): Y = ??? }""".stripMargin,
      "q.scala" -> "package q\ntype Y = Unit",
      "Marker.scala" -> ("""package v
        |import lib.Serializable
        |type X = Unit
        |final class S extends Serializable { def g(): X = ??? }""".stripMargin +
        cardinality.Compiled.withheld("package lib\ntrait Base\ntrait Serializable"))
    )
    (found("w.C.g") === Count.Finite(1))
      .and(found("w.C.b") === Count.Finite(2))
      .and(found("w.I.g") === Count.Finite(1))
      .and(found("w.Holder.Impl.g") === Count.Finite(2))
      .and(found("v.S.g") === Count.Finite(1))
  }

  // Where the argument of owner ruling 2026-12-22 fails, the unsupplied parent keeps its `?`: the
  // parent is passed an argument it may store and show, by a constructor clause (A1), a trait
  // parameter (T1) or a using clause the compiler fills (U1); the class is not final, so its members
  // vary with a subclass Base's code may call (Open, extended by Sub); the compiler bound the
  // signature's `X` to the member the parent declares, which the analysis cannot read (N: `X` is
  // `N.this.X`, not the package's Unit); or the parent may declare `seed` and hide the enclosing
  // method's parameter, which has no qualified path (L: seed, !seed, true, false — 4 — or 2 without
  // seed). Each reads Boolean, so none is a Unit goal. The marker `scala.Serializable` is supplied
  // and declares nothing: M.g is true or false, 2.
  def unsuppliedParentReach = {
    val found = counts(
      "Reach.scala" -> ("""package u
        |import lib.*
        |type X = Unit
        |final class A1 extends Arg(true) { def b(): Boolean = ??? }
        |final class T1 extends Param(true) { def b(): Boolean = ??? }
        |object Givens { given Boolean = true }
        |import Givens.given
        |final class U1 extends Ctx { def b(): Boolean = ??? }
        |class Open extends Base { def b(): Boolean = ??? }
        |final class Sub extends Open
        |final class N extends HasX { def g(): X = ??? }
        |object Local { def run(seed: Boolean): Int = { final class L extends Base { def b(): Boolean = ??? }; 0 } }""".stripMargin +
        cardinality.Compiled.withheld(
          "package lib\ntrait Base\nclass Arg(b: Boolean)\ntrait Param(b: Boolean)\n" +
            "class Ctx(using Boolean)\ntrait HasX { type X = Boolean }"
        ))
    )
    val unsupplied = "a member the classpath does not hold: lib"
    List("u.A1.b", "u.T1.b", "u.U1.b", "u.Open.b", "u.N.g", "u.Local.run.L.b")
      .map(name => refused(found(name), unsupplied))
      .reduce(_ and _)
      .and(
        count("final class M extends Serializable { def g(): Boolean = ??? }", "M.g") ===
          Count.Finite(2)
      )
  }

  // `G.get` implements `HasO.get`: both signatures key `X` as the receiver's member (members M2),
  // the inherited alias Boolean, never the package's `Unit`, so the identity is found: true, false
  // — 2. In the final twin `E` the declaration is implemented by `get` itself: 2.
  def inheritedOverride = {
    val found = counts("Over.scala" -> """package w
      |type X = Unit
      |trait HasO { type X = Boolean; def get(): X }
      |class G extends HasO { def get(): X = ??? }
      |final class E extends HasO { def get(): X = ??? }""".stripMargin)
    (found("w.G.get") === Count.Finite(2)).and(found("w.E.get") === Count.Finite(2))
  }

  // The model excludes mutation, so a `var` holds the value it was given: the parameter `a` is the
  // caller's value beside `b` (2), and the field `a` is `b` (1). No subclass overrides a `var`
  // (E164), so the open class does not leave it a capability. The constructor still chooses its
  // two fields from a and b: 4.
  def varParameter = {
    val found = counts("Var.scala" -> """class VarParam[A](var a: A, b: A) { def get: A = ??? }
      |class VarField[A](b: A) { var a: A = b; def get: A = ??? }""".stripMargin)
    (found("VarParam.get") === Count.Finite(2))
      .and(found("VarField.get") === Count.Finite(1))
      .and(found("VarParam.<init>") === Count.Finite(4))
  }

  // `self.get` is the one value of `A`: 1 (the front end refuses it today). A self
  // alias without a type adds nothing; a constructor's own self type is not yet a `this`.
  def selfType = {
    val found = counts("Self.scala" -> """trait Cap[A] { def get: A }
      |trait SelfT[A] { self: Cap[A] => def again: A = ??? }
      |trait Alias[A] { outer => def same(a: A): A = ??? }
      |class SelfC[A](val a: A) { self: Cap[A] => }""".stripMargin)
    (found("SelfT.again") === Count.Finite(1))
      .and(found("Alias.same") === Count.Finite(1))
      .and(found("SelfC.<init>") === Count.Finite(1))
  }

  // `I2: G2[Unit]` is no value of `G2[A]` for an abstract A, so the enum is not the sum of all its
  // cases at every instantiation. `Lc(a: A)` takes its own A (Scala gives the case the enum's
  // parameter its fields mention) and pins the enum's to Int. A parametric body has no test of A
  // (v1.md §2), so a `G2[A]` from an `a: A` is `S2(a)` alone, and an `L[A]` is `Ln(a)` alone: 1 each,
  // never the 2 of a sum over every case. The front end refuses both today (`a sealed subtype that
  // does not pass its own parameters to its parent`).
  def enumPin = {
    val found = counts("Gadt.scala" -> """enum G2[A] { case I2 extends G2[Unit]; case S2(a: A) }
      |enum L[A] { case Lc(a: A) extends L[Int]; case Ln(a: A) }
      |object Use { def g2[A](a: A): G2[A] = ???; def l[A](a: A): L[A] = ??? }""".stripMargin)
    (found("Use.g2") === Count.Finite(1)).and(found("Use.l") === Count.Finite(1))
  }

  // `Sw[X, Y](x: X, y: Y) extends P[Y, X]` is `P[A, B]` with x: B, y: A: only `Sw(b, a)`, 1.
  // `N extends H[Nothing]` is in every covariant `H[A]`: N or V(a), 2. `Kc(a: A) extends K[A]`
  // binds its implicit A: 1.
  def enumBinds = {
    val found = counts("Gadt.scala" -> """enum P[A, B] { case Sw[X, Y](x: X, y: Y) extends P[Y, X] }
      |enum H[+A] { case N extends H[Nothing]; case V(a: A) }
      |enum K[A] { case Kc(a: A) extends K[A] }
      |object Use {
      |  def sw[A, B](a: A, b: B): P[A, B] = ???
      |  def h[A](a: A): H[A] = ???
      |  def k[A](a: A): K[A] = ???
      |}""".stripMargin)
    (found("Use.sw") === Count.Finite(1))
      .and(found("Use.h") === Count.Finite(2))
      .and(found("Use.k") === Count.Finite(1))
  }

  // `K(n: Boolean) extends G[A]` takes `A` through its `extends` clause (3.9.0 compiles
  // `G.K[A](true)`): K(true), K(false) — 2. `Kh(a: A) extends H[A, B]` takes both: Kh(a) — 1.
  def enumBindsByExtends = {
    val found = counts("Extends.scala" -> """enum G[A] { case K(n: Boolean) extends G[A] }
      |enum H[A, B] { case Kh(a: A) extends H[A, B] }
      |object Use { def g[A](): G[A] = ???; def h[A, B](a: A): H[A, B] = ??? }""".stripMargin)
    (found("Use.g") === Count.Finite(2)).and(found("Use.h") === Count.Finite(1))
  }

  // `Arb` is only ever `new Arb[T] {…}`: read as the sum of its named subtypes it was empty (0
  // and 1); `W` has `W1` and an anonymous instance (read as 1). Both refused.
  def sealedAnonymous = {
    val found = counts("Anon.scala" -> """sealed abstract class Arb[T] { def arbitrary: T }
      |object Arb { def apply[T](g: T): Arb[T] = new Arb[T] { def arbitrary: T = g } }
      |object Use { def mk[T](x: T): Arb[T] = ???; def read[T](a: Arb[T]): Option[T] = ??? }
      |sealed trait W
      |case object W1 extends W
      |object Extra { val extra: W = new W {} }
      |object UseW { def makeW(): W = ??? }""".stripMargin)
    val reason = "sealed family has local or anonymous subclasses in its file"
    refused(found("Use.mk"), s"$reason: Arb")
      .and(refused(found("Use.read"), s"$reason: Arb"))
      .and(refused(found("UseW.makeW"), s"$reason: W"))
  }

  // A parent is the class the compiler resolved, through any alias: `new SA {}` through `type SA =
  // S` is an anonymous value of S no case enumerates (S1 and it: ≥ 2), refused; `R2(b: Boolean)
  // extends RA` is a child of R like any other: R1, R2(true), R2(false), 3.
  def sealedAlias = {
    val found = counts("Alias.scala" -> """sealed trait S
      |case object S1 extends S
      |type SA = S
      |object Inst { val s: S = new SA {} }
      |object UseS { def mk(): S = ??? }
      |sealed trait R
      |case object R1 extends R
      |type RA = R
      |final case class R2(b: Boolean) extends RA
      |object UseR { def mk(): R = ??? }""".stripMargin)
    refused(found("UseS.mk"), "sealed family has local or anonymous subclasses in its file: S")
      .and(found("UseR.mk") === Count.Finite(3))
  }

  // `o1.In(true)` and `o2.In(true)` are values of different classes; a local `Loc()` is a class
  // per declaration site that no use site can name. Neither family is the sum it was read as.
  def sealedInner = {
    val found = counts("Inner.scala" -> """sealed trait S
      |final case class S1(x: Boolean) extends S
      |class Outer { final case class In(x: Boolean) extends S }
      |object UseS { def makeS(): S = ??? }
      |sealed trait L
      |final case class L1(x: Boolean) extends L
      |object Local { def make(): Unit = { final case class Loc() extends L; () } }
      |object UseL { def makeL(): L = ??? }""".stripMargin)
    refused(found("UseS.makeS"), "sealed subtype is an inner or local class: In")
      .and(
        refused(
          found("UseL.makeL"),
          "sealed family has local or anonymous subclasses in its file: L"
        )
      )
  }

  // A child declared in a val, lazy val, given, lambda, if arm or top-level val block is a class per
  // evaluation, as in a method body: f can return A1 or the local object, which a match on `case
  // A1` tells apart — at least 2 (each read 1). Refused like the method-body child.
  def sealedBlockChild = {
    val found = counts("Blocks.scala" -> """sealed trait S1
      |case object A1 extends S1
      |object H1 { lazy val v: S1 = { case object Loc1 extends S1; Loc1 } }
      |object U1 { def f(): S1 = ??? }
      |sealed trait S2
      |case object A2 extends S2
      |object H2 { given S2 = { case object Loc2 extends S2; Loc2 } }
      |object U2 { def f(): S2 = ??? }
      |sealed trait S3
      |case object A3 extends S3
      |object H3 { val g: Unit => S3 = _ => { case object Loc3 extends S3; Loc3 } }
      |object U3 { def f(): S3 = ??? }
      |sealed trait S4
      |case object A4 extends S4
      |object H4 { val v: S4 = { final case class Loc4(b: Boolean) extends S4; Loc4(true) } }
      |object U4 { def f(): S4 = ??? }
      |sealed trait S5
      |case object A5 extends S5
      |val top5: S5 = { case object Loc5 extends S5; Loc5 }
      |object U5 { def f(): S5 = ??? }
      |sealed trait S6
      |case object A6 extends S6
      |object H6 { def mk(b: Boolean): S6 = if (b) { case object Loc6 extends S6; Loc6 } else A6 }
      |object U6 { def f(): S6 = ??? }
      |""".stripMargin)
    val reason = "sealed family has local or anonymous subclasses in its file: S"
    refused(found("U1.f"), s"${reason}1")
      .and(refused(found("U2.f"), s"${reason}2"))
      .and(refused(found("U3.f"), s"${reason}3"))
      .and(refused(found("U4.f"), s"${reason}4"))
      .and(refused(found("U5.f"), s"${reason}5"))
      .and(refused(found("U6.f"), s"${reason}6"))
  }

  // Members of an object are one class each: M1(x: Boolean) gives 2, M2 one more — 3.
  def sealedInObject =
    count(
      """sealed trait M
        |object Cases { final case class M1(x: Boolean) extends M; case object M2 extends M }
        |object UseM { def makeM(): M = ??? }""".stripMargin,
      "UseM.makeM"
    ) === Count.Finite(3)

  // An alias of a family that no child or instance extends through changes nothing: S1, S2 — 2
  // through either name. An anonymous instance of an unrelated trait in the family's file is no
  // value of the family: R1, R2 — 2.
  def sealedAliasUnused = {
    val found = counts("Unused.scala" -> """sealed trait S
      |case object S1 extends S
      |case object S2 extends S
      |type SA = S
      |object Use { def mk(): S = ???; def mk2(): SA = ??? }
      |sealed trait R
      |case object R1 extends R
      |case object R2 extends R
      |trait Other
      |object Inst { val o: Other = new Other {} }
      |object UseR { def mk(): R = ??? }""".stripMargin)
    (found("Use.mk") === Count.Finite(2))
      .and(found("Use.mk2") === Count.Finite(2))
      .and(found("UseR.mk") === Count.Finite(2))
  }

}
