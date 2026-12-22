package cardinality.capacity

import cardinality.Pending
import cardinality.analysis.inhabitation.Inhabitation.Count
import org.specs2.Specification

// Stored-value soundness (docs/research/stored-value-families.md): sealed families are tagged sums
// over their file's subtypes or a named refusal (explicit imports: `ImportClausesSpec`); a
// reference carries the reasons of what it reads; context bounds are stored evidence; a
// finite collection keeps its element's tier; an enclosing template's abstract member and a match
// type stuck on the definition's own parameters wait for the instantiation; a floating-point
// stand-in stays marked; and a row's reasons render by class. Each number is derived beside it
// (fixtures checked with scalac 3.9.0).
class StoredValueSoundnessSpec extends Specification {

  import Rows.*
  import Definition.Kind.*

  def is = s2"""
    Sealed families are tagged sums
      children in the companion, recursion included              $companionFamily
      a parameterised family instantiates through its slots       $parameterisedFamily
      an instantiation is its own least fixed point               $instantiationFixedPoint
      sealed intermediates are summed once                        $intermediates
      an intersection of unrelated families is empty              $unrelatedIntersection
      an intersection is the classes below every part             $intersections
      open templates meet in the tuple of all their members      $openIntersections
      a union of open templates is their plain sum               $openUnions
      a meet its arguments or a refinement leave open is refused  $undecidedIntersections
      a match type in a subtype reduces on the parent's arguments $matchThroughFamily

    A family that is not closed is refused, and says why
      unpinned, pinned or bounded subtype parameters               $notUniform
      a bound reads alike only beside its parent                   $boundScope
      a subtype through an alias                                   $aliasedSubtype
      an anonymous instance, or a subtype reached twice            $aliasesAndOverlap
      a subtype through a renamed import                           $renamedParent
      a parent name an object rebinds names another type          $rebinding
      a subtype varies as the slot it binds, or is refused        $slotVariance
      a bottom pin is the standard library's Nothing              $shadowedBottom
      a data constructor is the standard library's                $shadowedData
      an enum case pinned to one instantiation is refused         $enumCases

    Recursion and match types the model does not count stay unknown
      recursion through a function's domain has no count          $negativeRecursion
      a constructor's slots are its declaration's, never its name $constructorSlots
      a case is passed over only when provably disjoint           $matchDisjointness
      literals and tuple elements are told apart                  $matchLiterals
      a pattern matches by spelling only where both mean alike    $matchScopes
      a cycle through a value's type member is counted            $unseenCycle

    Reasons, evidence, containers, members, match types and marks
      a reference carries the reasons of what it reads            $taint
      context bounds are constructor inputs                       ${Pending.knownLoss(
      contextBounds
    )}
      a named context bound is the bound's evidence               $namedBound
      a finite collection keeps its element's tier                $containers
      an enclosing template's abstract member is a parameter      $abstractMember
      a match type stuck on its own parameters is theirs           ${Pending.knownLoss(stuckMatch)}
      a floating-point stand-in survives sums and products        $lossy
      a count too wide to materialize is no number, exactly      $pastWidth
      every class of reasons renders, unresolved first             ${Pending.knownLoss(
      reasonClasses
    )}
    """

  // |Tree| = μX. 1 + X·X = ω (Leaf and Node sit in the companion, Scala 3's usual shape): `Node`
  // is on Tree's cycle, and both settle at the sup of their unfoldings, finite at every lap, ω.
  // `Light` sums two case objects: 2.
  def companionFamily = {
    val found = rows(
      """|sealed trait Tree
         |object Tree {
         |  case object Leaf extends Tree
         |  final case class Node(l: Tree, r: Tree) extends Tree
         |}
         |final case class Forest(t: Tree)
         |sealed trait Light
         |object Light { case object Red extends Light; case object Green extends Light }
         |final case class UsesLight(l: Light)
         |""".stripMargin
    )
    (found(("Tree", Abstract)) === "ω")
      .and(found(("Tree.Node", Class)) === "ω")
      .and(found(("Forest", Class)) === "ω")
      .and(found(("UsesLight", Class)) === "2")
  }

  // |Opt[Boolean]| = |No| + |Yes[Boolean]| = 1 + 2 (`Nothing` pins the covariant slot bottom-up).
  // `Fl[X, Y] extends Flip[Y, X]`: Flip[Boolean, Unit] binds Y = Boolean, X = Unit: 1·2 = 2.
  // `Sum[Boolean]` through a sealed abstract class's companion: 1 + 2 = 3. The parents' own rows
  // wait for their parameters (in the order the reading meets them).
  def parameterisedFamily = {
    val found = rows(
      """|sealed trait Opt[+A]
         |case object No extends Opt[Nothing]
         |final case class Yes[+A](a: A) extends Opt[A]
         |final case class U(o: Opt[Boolean])
         |sealed trait Flip[A, B]
         |final case class Fl[X, Y](x: X, y: Y) extends Flip[Y, X]
         |final case class UF(f: Flip[Boolean, Unit])
         |sealed abstract class Sum[+B]
         |object Sum {
         |  case object Empty extends Sum[Nothing]
         |  final case class One[+B](b: B) extends Sum[B]
         |}
         |final case class UsesSum(s: Sum[Boolean])
         |""".stripMargin
    )
    (found(("U", Class)) === "3")
      .and(found(("UF", Class)) === "2")
      .and(found(("UsesSum", Class)) === "3")
      .and(found(("Opt", Abstract)) === "instantiation[A]")
      .and(parameters(found(("Flip", Abstract))) === Set("A", "B"))
  }

  // An instantiation solves its own recursion from 0: |L[Nothing]| = μX. 1 + 0·X = 1,
  // |L[Unit]| = μX. 1 + X = ω, |T[Nothing]| = μX. 0 + X·X = 0 (the template's ω would not do).
  // `M[A] & Two[A]` is empty (`unrelatedIntersection`): |M[Boolean]| = |Stop| = 1, and the
  // constructor reads the same meet. `Ev[A]` read again inside `Od[A]` inside `Ev[A]` is the joint
  // least fixed point Ev = Od + 1, Od = Ev: ω (`EZ`, `Even(Odd(EZ))`, …), A unread.
  private val fixedPoints =
    """|sealed trait L[+A]
         |case object Nil0 extends L[Nothing]
         |final case class Cons[+A](h: A, t: L[A]) extends L[A]
         |final case class LN(l: L[Nothing])
         |final case class LU(l: L[Unit])
         |enum T[A] { case Leaf(a: A); case Node(l: T[A], r: T[A]) }
         |final case class TN(t: T[Nothing])
         |sealed trait M[A]
         |final case class Stop[A]() extends M[A]
         |final case class Go[A](next: M[A] & Two[A]) extends M[A]
         |sealed trait Two[A]
         |final case class T1[A]() extends Two[A]
         |final case class T2[A]() extends Two[A]
         |final case class UM(m: M[Boolean])
         |sealed trait Ev[+A]
         |object Ev { final case class Even[A](o: Od[A]) extends Ev[A]; case object EZ extends Ev[Nothing] }
         |sealed trait Od[+A]
         |object Od { final case class Odd[A](e: Ev[A]) extends Od[A] }
         |final case class UE(e: Ev[Boolean])
         |""".stripMargin

  def instantiationFixedPoint = {
    val code = fixedPoints
    val found = rows(code)
    (found(("LN", Class)) === "1")
      .and(found(("LU", Class)) === "ω")
      .and(found(("TN", Class)) === "0")
      .and(found(("UM", Class)) === "1")
      .and(found(("UE", Class)) === "ω")
      .and(constructor("UM.<init>", "A.scala" -> code) === Count.Finite(1))
      .and(constructor("UE.<init>", "A.scala" -> code) === Count.Bounded(EffectiveOmega))
  }

  // No supplied class extends both `M` and `Two`, so `M[A] & Two[A]` is empty in the closed world:
  // `Go` is never built and |M[Boolean]| = |Stop| = 1 (it read μX. 1 + min(X, 2) = 3, `&` taken
  // as `min`). The constructor reads the same empty meet: one argument, one value, 1.
  def unrelatedIntersection = {
    val code =
      """|sealed trait M[A]
         |final case class Stop[A]() extends M[A]
         |final case class Go[A](next: M[A] & Two[A]) extends M[A]
         |sealed trait Two[A]
         |final case class T1[A]() extends Two[A]
         |final case class T2[A]() extends Two[A]
         |final case class UM(m: M[Boolean])
         |""".stripMargin
    (rows(code)(("UM", Class)) === "1")
      .and(constructor("UM.<init>", "A.scala" -> code) === Count.Finite(1))
  }

  // An intersection holds the values of the classes below every part (the closed world). `A & B`:
  // C and D, 2 + 1 = 3. `B & U` (a sealed and an unsealed part): D and F, 1 + 1 = 2; `A & U`: D, 1.
  // `E.type & B`: E extends no B, 0. `Boolean & String`: no class is both, 0. A top is no part:
  // `A & Any` is |A| = 2 + 1 + 1 = 4, `AnyRef & B` is |B| = 2 + 1 + 1 = 4, so `UT` holds 16, and
  // `Any & AnyRef` is `Any`, ω. The method side's constructors read the same meets (it reads each
  // part first, and does not resolve the singleton `E.type` there: `UEB.<init>` is refused).
  def intersections = {
    val code =
      """|sealed trait A
         |sealed trait B
         |trait U
         |final case class C(b: Boolean) extends A, B
         |case object D extends A, B, U
         |case object E extends A
         |final case class F(u: Unit) extends B, U
         |final case class G(b: Boolean, c: Boolean) extends U
         |final case class UAB(x: A & B)
         |final case class UBU(x: B & U)
         |final case class UAU(x: A & U)
         |final case class UEB(x: E.type & B)
         |final case class UPr(x: Boolean & String)
         |final case class UT(x: A & Any, y: AnyRef & B)
         |final case class UTop(x: Any & AnyRef)
         |""".stripMargin
    val found = rows(code)
    def method(name: String) = constructor(s"$name.<init>", "A.scala" -> code)
    (found(("UAB", Class)) === "3")
      .and(found(("UBU", Class)) === "2")
      .and(found(("UAU", Class)) === "1")
      .and(found(("UEB", Class)) === "0")
      .and(found(("UPr", Class)) === "0")
      .and(found(("UT", Class)) === "16")
      .and(found(("UTop", Class)) === "ω")
      .and(
        List("UAB", "UBU", "UAU", "UPr", "UT").map(method) must_== List(3, 2, 1, 0, 16)
          .map(n => Count.Finite(n))
      )
  }

  // Owner ruling 2026-12-21 (register D44): where every part is an open template, a new body may
  // implement them all at once, so a value of the intersection is any tuple of the members of all
  // the parts, a member they share counted once (`OpenRecords`), whether or not a supplied template
  // extends them all. `UVW`: `V` and `W` declare no member, one value (it was refused as an
  // intersection "a class outside the program may implement"). `UAB`: `(a, b)`, 2·2 = 4. `UX`: `X`
  // extends `V2` and `W2`, which declare nothing, 1 (it was refused as an intersection the counted
  // body may implement). `UX3`: `X3` overrides `V3.v`, which so varies (`Overriding.Supplied`),
  // 2. `UB`: `b`, which `V4` and `W4` inherit from `Base`, is one member beside `c`, 2·2 = 4, not
  // 8. `US`: two abstract `s` of one signature are one member, 2. `UAT`: a trait beside an
  // abstract class, `(a, t)`, 4. `UPQ`: each generic part at its own arguments, `p: Boolean` and
  // `q: Unit`, 2. `UAC`: no class extends two unrelated abstract classes, 0. Refused: a member two
  // parts declare apart (`UD`: `Boolean` and `Int`; `UCA`: concrete in one, abstract in the
  // other), a class reached with other arguments (`UGB`), a concrete class something extends
  // beside an open template (`UK`), what refuses a part alone (`UPoly`: a polymorphic member),
  // parts whose subclasses are not all read (`Runnable & CharSequence`, two JDK interfaces), and a
  // class below every part that is extended (`SH`: its own instances beside `SH2`'s) or generic
  // (`Both`).
  def openIntersections = {
    val code =
      """|sealed trait B
         |trait U
         |trait V
         |trait W
         |trait V2
         |trait W2
         |trait X extends V2, W2
         |trait V3 { def v: Boolean = true }
         |trait W3
         |trait X3 extends V3, W3 { override def v: Boolean = false }
         |trait Base { def b: Boolean }
         |trait V4 extends Base { def c: Boolean }
         |trait W4 extends Base
         |trait A { def a: Boolean }
         |trait Bb { def b: Boolean }
         |trait S1 { def s: Boolean }
         |trait S2 { def s: Boolean }
         |trait D1 { def d: Boolean }
         |trait D2 { def d: Int }
         |trait C1 { def c: Boolean = true }
         |trait C2 { def c: Boolean }
         |abstract class AC1
         |abstract class AC2
         |abstract class AC3 { def a: Boolean }
         |trait T3 { def t: Boolean }
         |trait GP[X] { def p: X }
         |trait GQ[X] { def q: X }
         |trait GB[X]
         |trait GV extends GB[Int]
         |trait GW extends GB[Boolean]
         |class K
         |class K2 extends K
         |trait PolyT { def f[T](t: T): T }
         |sealed class SH(val b: Boolean) extends B, U
         |final class SH2 extends SH(true)
         |sealed trait P[X]
         |sealed trait Q[X]
         |final case class Both[X](x: X) extends P[X], Q[X]
         |final case class UVW(x: V & W)
         |final case class UAB(x: A & Bb)
         |final case class UX(x: V2 & W2)
         |final case class UX3(x: V3 & W3)
         |final case class UB(x: V4 & W4)
         |final case class US(x: S1 & S2)
         |final case class UAT(x: AC3 & T3)
         |final case class UPQ(x: GP[Boolean] & GQ[Unit])
         |final case class UAC(x: AC1 & AC2)
         |final case class UD(x: D1 & D2)
         |final case class UCA(x: C1 & C2)
         |final case class UGB(x: GV & GW)
         |final case class UK(x: K & V)
         |final case class UPoly(x: PolyT & V)
         |final case class UO(x: Runnable & CharSequence)
         |final case class UH(x: B & U)
         |final case class UG(x: P[Boolean] & Q[Boolean])
         |""".stripMargin
    val found = rows(code)
    (found(("UVW", Class)) === "1")
      .and(found(("UAB", Class)) === "4")
      .and(found(("UX", Class)) === "1")
      .and(found(("UX3", Class)) === "2")
      .and(found(("UB", Class)) === "4")
      .and(found(("US", Class)) === "2")
      .and(found(("UAT", Class)) === "4")
      .and(found(("UPQ", Class)) === "2")
      .and(found(("UAC", Class)) === "0")
      .and(found(("UD", Class)) must contain("intersection whose parts declare a member apart: d"))
      .and(found(("UCA", Class)) must contain("intersection whose parts declare a member apart: c"))
      .and(
        found(("UGB", Class)) must contain("intersection reaching one class with other arguments")
      )
      .and(
        found(("UK", Class)) must contain(
          "intersection of a class something extends and an open template"
        )
      )
      .and(found(("UPoly", Class)) must contain("open class with a polymorphic member: PolyT.f"))
      .and(
        found(("UO", Class)) must contain(
          "intersection of classes whose subclasses are not all read"
        )
      )
      .and(found(("UH", Class)) must contain("instances are of an extended class"))
      .and(found(("UG", Class)) must contain("instances are of a generic or inner class"))
  }

  // Owner ruling 2026-12-22 (register D44): each value counts under one alternative, and a new
  // class implementing both is not counted. `V` and `W` hold one value each, 1 + 1 = 2; `A` and
  // `Bb` two each, 2 + 2 = 4.
  def openUnions = {
    val found = rows(
      "trait V\ntrait W\ntrait A { def a: Boolean }\ntrait Bb { def b: Boolean }\n" +
        "final case class OVW(x: V | W)\nfinal case class OAB(x: A | Bb)"
    )
    (found(("OVW", Class)) === "2").and(found(("OAB", Class)) === "4")
  }

  // A class below every part's class whose type is not proven below every part as written leaves
  // the meet undecided, never dropped: `L` is a `P[A]` at A = Int (|Use| would be 1, not 0); the
  // final `Box[A]` is itself in `Box[A] & P[Int]` at A = Int (2^32, not 0); `AnyRef { def k: Int }`
  // is no top (only `K2` has `k`: 1, not |Two| = 2).
  def undecidedIntersections = {
    val code =
      """|trait P[A]
         |sealed trait Q
         |case object L extends Q, P[Int]
         |final case class Bx[A](x: P[A] & Q)
         |final case class Use(b: Bx[Int])
         |sealed trait R[A]
         |final case class Box[A](a: Int) extends R[A]
         |final case class Hold[A](x: Box[A] & R[Int])
         |final case class UseH(h: Hold[Int])
         |sealed trait Two
         |case object K1 extends Two
         |case object K2 extends Two { def k: Int = 1 }
         |final case class Rf(x: Two & AnyRef { def k: Int })
         |""".stripMargin
    val found = rows(code)
    (found(("Use", Class)) must contain("not proven below every part"))
      .and(found(("UseH", Class)) must contain("instances are of a generic or inner class"))
      .and(found(("Rf", Class)) must contain("not proven below every part"))
  }

  // |E| = |Z| + |O| with the sealed intermediate O = μX. |S| + 1 = μX. X + 1 = ω: ω + 1.
  // |Pair[Boolean, Unit]| = |Both| + |Sub| = 2·1 + |Left0[Boolean, Unit]| = 2 + 2 = 4.
  def intermediates = {
    val found = rows(
      """|sealed trait E
         |sealed trait O extends E
         |final case class Z() extends E
         |final case class S(p: O) extends O
         |case object One extends O
         |final case class UE(e: E)
         |sealed trait Pair[A, B]
         |object Pair {
         |  final case class Both[A, B](a: A, b: B) extends Pair[A, B]
         |  sealed trait Sub[A, B] extends Pair[A, B]
         |  final case class Left0[A, B](a: A) extends Sub[A, B]
         |}
         |final case class UP(p: Pair[Boolean, Unit])
         |""".stripMargin
    )
    (found(("UE", Class)) === "ω + 1").and(found(("UP", Class)) === "4")
  }

  // `Miss[A](fst: Fst[A])` read for `Af[(Boolean, Boolean), Nothing]` reduces `Fst` on the tuple
  // as the reference wrote it, in the reference's scope: 2 at the top level, 1 inside `Inner`,
  // where `Boolean` is `Unit` (`Hit` holds a `Nothing`). `Pin[X]` holds |X| + |Boolean|·1 values:
  // a function of X, and |Pin[Unit]| = 3. `Fused` (eo's shape) depends on its parameters only.
  // `Fst[Int]` matches no case: `?`, the stuck match type named.
  def matchThroughFamily = {
    val found = rows(
      """|type Fst[T] = T match { case (f, s) => f }
         |type Snd[T] = T match { case (f, s) => s }
         |sealed trait Af[A, +B]
         |object Af {
         |  final case class Miss[A](fst: Fst[A]) extends Af[A, Nothing]
         |  final case class Hit[A, +B](snd: Snd[A], b: B) extends Af[A, B]
         |}
         |object Inner {
         |  type Boolean = Unit
         |  final case class UsesAf(a: Af[(Boolean, Boolean), Nothing])
         |}
         |final case class UsesAf2(a: Af[(Boolean, Boolean), Nothing])
         |final class Fused[S, T, A, B, M0](keep: S => Af[(T, M0), A], restore: (M0, B) => T)
         |final case class Pin[X](a: Af[(X, Boolean), Unit])
         |final case class UsePin(p: Pin[Unit])
         |final case class Stuck(a: Af[Int, Unit])
         |""".stripMargin
    )
    (found(("UsesAf2", Class)) === "2")
      .and(found(("Inner.UsesAf", Class)) === "1")
      .and(found(("Pin", Class)) === "instantiation[X]")
      .and(found(("UsePin", Class)) === "3")
      .and(parameters(found(("Fused", Class))) === Set("S", "T", "A", "B", "M0"))
      .and(found(("Stuck", Class)) === stuck("Int match { case Tuple2[f, s] => f }"))
  }

  private def refused(code: String): String = rows(code)(("Use", Class))

  // The parameters an instantiation-dependent row waits for, in any order.
  private def parameters(verdict: String): Set[String] =
    if (!verdict.startsWith("instantiation[")) Set(verdict)
    else verdict.stripPrefix("instantiation[").stripSuffix("]").split(", ").toSet

  // A row the TASTy front end refuses under the not-read-yet prefix: a family it does not sum names
  // the subtype at fault, for every refusal of stored-value-families.md's list it meets.
  private def uncovered(why: String) = s"unresolved[not read from compiled classes yet: $why]"

  // A match type stuck on a concrete scrutinee stays `a match type` (stored-value-families.md):
  // `?`, which the front end words by naming the stuck type.
  private def stuck(matched: String) =
    s"unresolved[not read from compiled classes yet: a type: ($matched)]"

  // `Fused[S, M0] extends W[S]` leaves M0 to range over every type; `IntW extends W[Int]` (and an
  // invariant `Nothing`) pins a slot, a GADT index: |W[Boolean]| holds no `IntW`; `C[A <: Int]` is
  // a member of `W[t]` only for `t <: Int`, so `W[Boolean]` holds none (the sum would say 2). Each
  // is refused (stored-value-families.md), the reason naming the subtype at fault; `Fused`'s M0,
  // which no slot binds, is the value's own choice, which the front end reads as open.
  def notUniform =
    (refused(
      "sealed abstract class W[S]\nobject W { final class Fused[S, M0](keep: S => M0) extends W[S] }\nfinal case class Use(w: W[Boolean])"
    ) === "open[Fused.M0]")
      .and(
        refused(
          "sealed trait W[A, B]\nfinal case class Twice[A](a: A) extends W[A, A]\nfinal case class Use(w: W[Boolean, Unit])"
        ) === uncovered("a subtype that does not pass its own parameters on: Twice")
      )
      .and(
        refused(
          "sealed trait W[A]\nfinal case class IntW(i: Int) extends W[Int]\nfinal case class Use(w: W[Boolean])"
        ) === uncovered("a subtype that does not pass its own parameters on: IntW")
      )
      .and(
        refused(
          "sealed trait W[A]\ncase object Z extends W[Nothing]\nfinal case class Use(w: W[Boolean])"
        ) === uncovered("a subtype that does not pass its own parameters on: Z")
      )
      .and(
        refused(
          "sealed trait W[A]\nfinal case class C[A <: Int](a: A) extends W[A]\nfinal case class Use(w: W[Boolean])"
        ) === uncovered("a subtype that does not pass its own parameters on: C")
      )
      .and(
        rows(
          "sealed trait W[A <: Int]\nfinal case class C[A <: Int](a: A) extends W[A]\nfinal case class Use(w: W[Int])"
        )(("Use", Class)) === "≤2^32"
      )

  // A bound spelled as its slot's means what the slot's does only where both read alike: `O.C[A <:
  // X]` reads `O.X = Nothing`, so `C[Boolean]` is ill-formed and P[Boolean] holds nothing (scalac:
  // `O.C[Boolean](true)` is E057) — refused, not 2. An F-bound naming the parameter its own slot
  // binds reads alike everywhere: |Q[Boolean, Boolean]| = |D[Boolean, Boolean]| = 2·2 = 4; one
  // naming another slot's parameter does not.
  def boundScope =
    (refused(
      "type X = Any\nsealed trait P[A <: X]\nobject O {\n  type X = Nothing\n  final case class C[A <: X](a: A) extends P[A]\n}\nfinal case class Use(p: P[Boolean])"
    ) === uncovered("a subtype that does not pass its own parameters on: O.C"))
      .and(
        rows(
          "sealed trait Q[A <: B, B]\nfinal case class D[A <: B, B](a: A, b: B) extends Q[A, B]\nfinal case class Use(q: Q[Boolean, Boolean])"
        )(("Use", Class)) === "4"
      )
      .and(
        refused(
          "sealed trait Q[A <: B, B, C]\nfinal case class D[A <: B, B <: C, C](a: A) extends Q[A, C, B]\nfinal case class Use(q: Q[Boolean, Boolean, Boolean])"
        ) === uncovered("a subtype that does not pass its own parameters on: D")
      )

  // `X extends WA` with `type WA = W` is a subtype the parent's name does not spell; the compiled
  // parent is `W`, so |W| = |X| + |Y| = 2 + 1 = 3, on both sides.
  private val alias =
    "sealed trait W\ntype WA = W\nfinal case class X(b: Boolean) extends WA\ncase object Y extends W\nfinal case class Use(w: W)"

  def aliasedSubtype =
    (refused(alias) === "3").and(constructor("Use.<init>", "A.scala" -> alias) === Count.Finite(3))

  // `new WA {}` is an instance the sum does not spell; `Both` reaches `D` through `D1` and `D2`: a
  // summand counted twice. Each is refused; the TASTy front end gives the reason
  // `not read from compiled classes yet`.
  def aliasesAndOverlap = {
    val anonymous =
      "sealed trait W\ntype WA = W\ncase object Y extends W\nobject M { val w: W = new WA {} }\nfinal case class Use(w: W)"
    (refused(anonymous) === uncovered("a family with an anonymous instance: W"))
      .and(
        refused(
          "sealed trait D\nsealed trait D1 extends D\nsealed trait D2 extends D\nfinal case class Both(b: Boolean) extends D1 with D2\nfinal case class Use(d: D)"
        ) === uncovered("a subtype reached twice: Both")
      )
  }

  // `import x.{P => Q}` (or `P as Q`, in another package clause) lets `Z extends Q` extend `P`
  // under a name no alias spells (scalac: `List[P](A, O.Z)` compiles). The compiled parent is `P`:
  // |P| = 1 + 1 = 2, never the 1 that omits Z, on both sides.
  def renamedParent = {
    val renamed = "x/A.scala" ->
      "package x\nsealed trait P\ncase object A extends P\nobject O {\n  import x.{P => Q}\n  case object Z extends Q\n}\nfinal case class Use(p: P)"
    val clauses = "x2/A.scala" ->
      "package x2 {\n  sealed trait P\n  case object A extends P\n  final case class Use(p: P)\n}\npackage y2 {\n  import x2.P as Q\n  case object Z extends Q\n}"
    (rowsOf(renamed)(("x.Use", Class)) === "2")
      .and(rowsOf(clauses)(("x2.Use", Class)) === "2")
      .and(constructor("x.Use.<init>", renamed) === Count.Finite(2))
      .and(constructor("x2.Use.<init>", clauses) === Count.Finite(2))
  }

  // An object's parent or export binds the parent's name inside it (scalac: `val y: P = O.Z`
  // fails, `val x: Base.P = O.Z` compiles): the top-level `P` has the one subtype `A`, so |Use| =
  // 1 (the sum said 2). `Base#P`'s subtype sits in `O`, outside its body: refused, the front end
  // naming the family nested in a class. A withheld parent could bind `P`, but scalac bound Z's `P`
  // to the top-level one (the withheld `zz.Base` declares none; rule T, the compiler's symbols):
  // |P| = |A| + |Z| = 2. A same-file parent without a `P` changes nothing.
  def rebinding = {
    val inherited =
      "sealed trait P\ncase object A extends P\ntrait Base { sealed trait P }\nobject O extends Base { case object Z extends P }\nfinal case class Use(p: P)"
    val found = rows(inherited)
    val exported = rows(
      "sealed trait P\ncase object A extends P\nobject Other { sealed trait P }\nobject O { export Other.P; case object Z extends P }\nfinal case class Use(p: P)"
    )
    (found(("Use", Class)) === "1")
      .and(
        found(("Base#P", Abstract)) === uncovered("a family nested in a class or a body: Base.P")
      )
      .and(constructor("Use.<init>", "A.scala" -> inherited) === Count.Finite(1))
      .and(exported(("Use", Class)) === "1")
      .and(
        refused(
          "sealed trait P\ncase object A extends P\nobject O extends zz.Base { case object Z extends P }\nfinal case class Use(p: P)" +
            cardinality.Compiled.withheld("package zz\ntrait Base")
        ) === "2"
      )
      .and(
        refused(
          "sealed trait P\ntrait Low\nobject P extends Low { case object A extends P; case object B extends P }\nfinal case class Use(p: P)"
        ) === "2"
      )
  }

  // `P[-A]` holds `C[u]` for every `u >: t`: `Use(C[Any]("x"))` is a `Use` whatever `C`'s field
  // says, so |Use| ≥ |String| (the sum said 2) — refused unless `C` is contravariant, when `C[u] <:
  // C[t]` and |Q[Boolean]| = |D[Boolean]| = 2^2 = 4. A covariant slot holds `E[u]` for `u <: t`,
  // whose `u => Boolean` is no field of `E[t]`: refused; `Have[A]` holds its `A` as data (|S[Boolean]|
  // = 1 + 2·|List[Boolean]| = 2ω + 1, the coefficient kept; the old pin ω + 1 dropped it).
  def slotVariance = {
    val code =
      """|sealed trait Q[-A]
         |final case class D[-A](f: A => Boolean) extends Q[A]
         |final case class UseQ(q: Q[Boolean])
         |sealed trait R[+A]
         |final case class E[A](f: A => Boolean) extends R[A]
         |final case class UseR(r: R[Boolean])
         |sealed trait S[+A]
         |final case class Have[A](value: A, more: List[A]) extends S[A]
         |case object Missing extends S[Nothing]
         |final case class UseS(s: S[Boolean])
         |""".stripMargin
    val found = rows(code)
    (refused(
      "sealed trait P[-A]\nfinal case class C[A](a: A) extends P[A]\nfinal case class Use(p: P[Boolean])"
    ) ===
      uncovered("a subtype that does not pass its own parameters on: C"))
      .and(found(("UseQ", Class)) === "4")
      .and(
        found(("UseR", Class)) === uncovered(
          "a subtype that does not pass its own parameters on: E"
        )
      )
      .and(found(("UseS", Class)) === "2ω + 1")
      .and(constructor("UseR.<init>", "A.scala" -> code) must beLike {
        case Count.Unresolved(_) => ok
      })
  }

  // With `type Nothing = Boolean`, `Z extends P[Nothing]` is a `P[Boolean]` only (scalac: `val no:
  // P[Unit] = Z` fails): |Use| = |C[Unit]| = 1, not 2. The pin is read where `Z` is written; a slot
  // pinned by a source's `Nothing` is a GADT index, refused (stored-value-families.md).
  def shadowedBottom =
    refused(
      "type Nothing = Boolean\nsealed trait P[+A]\ncase object Z extends P[Nothing]\nfinal case class C[+A](a: A) extends P[A]\nfinal case class Use(p: P[Unit])"
    ) === uncovered("a subtype that does not pass its own parameters on: Z")

  // `List` is the standard library's data constructor only where no source binds it: with `type
  // List[A] = A => Boolean` in another file of the package, `E[A](xs: List[A])` is the refused
  // `E[A](f: A => Boolean)` (scalac: `val x: R[Boolean] = E[Nothing](_ => true)` compiles), not 4.
  // A covariant `Box` the file declares holds data wherever its name denotes it.
  def shadowedData = {
    val shadowed = rowsOf(
      "p/L.scala" -> "package p\ntype List[A] = A => Boolean",
      "p/R.scala" -> "package p\nsealed trait R[+A]\nfinal case class E[A](xs: List[A]) extends R[A]\nfinal case class UseR(r: R[Boolean])",
    )
    (shadowed(("p.UseR", Class)) ===
      uncovered("a subtype that does not pass its own parameters on: p.E"))
      .and(
        rows(
          "final case class Box[+A](a: A)\nsealed trait R[+A]\nfinal case class E[A](b: Box[A]) extends R[A]\ncase object N extends R[Nothing]\nfinal case class UseR(r: R[Boolean])"
        )(("UseR", Class)) === "3"
      )
  }

  // `case Y extends E[Int]` is an `E[Int]` only (scalac: `val y: P[Boolean] = E.Y` fails): |E
  // [Boolean]| = |X[Boolean]| = 2, which a sum over every case says is 3 — directly, and as a
  // sealed family's subtype: refused (stored-value-families.md), `?`. The front end names the case,
  // and under a sealed family the enum it does not read there, before it reaches Y. A bottom pin is
  // a member of every instantiation: |H[Boolean]| = 1 + 2.
  def enumCases = {
    val gadt =
      "enum E[A] {\n  case X(a: A)\n  case Y extends E[Int]\n}\nfinal case class Use(e: E[Boolean])"
    val reason = uncovered("an enum case that does not pass its own parameters on: E.Y")
    (refused(gadt) === reason)
      .and(
        refused(
          "sealed trait P[A]\nenum E[A] extends P[A] {\n  case X(a: A)\n  case Y extends E[Int]\n}\nfinal case class Use(p: P[Boolean])"
        ) === uncovered("an enum under a sealed family: E")
      )
      .and(
        refused(
          "enum H[+A] { case N extends H[Nothing]; case V(a: A) }\nfinal case class Use(h: H[Boolean])"
        ) ===
          "3"
      )
  }

  // `MC(f: M => Boolean)` from 0 reads 0 (the empty domain), yet `MC(_ => true)` is a closed value,
  // and X ≅ 2^X has no solution: no count, directly, through a generic family (`N[A]`) or through
  // another definition's domain (`Pred[K]`): `?`. The front end names the constructor at fault, and
  // refuses `Pred[K]` as a class read through a type argument, which it does not read yet. A
  // recursion through a function's result is counted.
  def negativeRecursion = {
    val code =
      """|sealed trait M
         |final case class MC(f: M => Boolean) extends M
         |final case class UseM(m: M)
         |sealed trait N[A]
         |final case class NC[A](f: N[A] => Boolean) extends N[A]
         |final case class UseN(n: N[Boolean])
         |final case class Pred[A](f: A => Boolean)
         |sealed trait K
         |final case class KC(p: Pred[K]) extends K
         |case object K0 extends K
         |final case class UseK(k: K)
         |final case class Res(k: Int => Res, b: Boolean)
         |""".stripMargin
    val found = rows(code)
    def negative(name: String) = uncovered(s"recursion through a function's domain: $name")
    (found(("UseM", Class)) === negative("MC"))
      .and(found(("UseN", Class)) === negative("NC"))
      .and(
        found(("UseK", Class)) === uncovered("a class a system reads through a type argument: Pred")
      )
      .and(found(("Res", Class)) === "ε₀") // each lap holds any Res at the inputs off the path
      .and(constructor("UseN.<init>", "A.scala" -> code) must beLike {
        case Count.Unresolved(_) => ok
      })
  }

  // A constructor's slots are what its declaration makes them, wherever its name is written: a
  // source `List[A](f: A => Boolean)` (or alias `Option[A] = A => Boolean`) in another file of the
  // package makes `P(l: List[P])` the negative P ≅ 2^P (scalac: `P(List(_ => true))` and `P(List(_
  // => false))` differ), not the 0 its name's standard reading gave; a supplied positive `Box` in
  // another file keeps T = μX. 1 + X = ω; a constructor no source supplies is `?`, an unsupplied
  // declaration (v1.md §2). Each refusal is `?`; the front end refuses n.P's `List[P]` as a class
  // read through a type argument, which it does not read yet.
  def constructorSlots = {
    val list = rowsOf(
      "n/A.scala" -> "package n\nfinal case class List[A](f: A => Boolean)",
      "n/B.scala" -> "package n\nfinal case class P(l: List[P])\nfinal case class UseP(p: P, b: Boolean)",
    )
    val option = rowsOf(
      "q/O.scala" -> "package q\ntype Option[A] = A => Boolean",
      "q/P.scala" -> "package q\nfinal case class P(o: Option[P])",
    )
    val box = rowsOf(
      "b/Box.scala" -> "package b\nfinal case class Box[A](a: A)",
      "b/T.scala" -> "package b\nsealed trait T\nfinal case class N(kids: Box[T]) extends T\ncase object L extends T\nfinal case class UseT(t: T)",
    )
    val foreign = rows(
      "import zz.Chunk\nsealed trait T\nfinal case class N(kids: Chunk[T]) extends T\ncase object L extends T" +
        cardinality.Compiled.withheld("package zz\nclass Chunk[A]")
    )
    (list(("n.UseP", Class)) === uncovered(
      "a class a system reads through a type argument: n.List"
    ))
      .and(option(("q.P", Class)) === uncovered("recursion through a function's domain: q.P"))
      .and(box(("b.UseT", Class)) === "ω")
      .and(
        foreign(("T", Abstract)) must contain("a member the classpath does not hold: zz")
      )
  }

  // Scala passes over a case only where the scrutinee is provably disjoint from its pattern:
  // `H[Any]` is stuck on `case Int` (scalac: "cannot be shown to be disjoint"), directly and through
  // a family's subtype (the spelling-only reading said 1); `String`, a tuple and a function are
  // disjoint from `Int` and reach `case _` (1), and `H[Int]` is `Boolean` (2).
  private val anyH = "Any match <: (Boolean | Unit) { case Int => Boolean; case Any => Unit }"

  def matchDisjointness = {
    val found = rows(
      """|type H[T] = T match {
         |  case Int => Boolean
         |  case _ => Unit
         |}
         |sealed trait P[A]
         |final case class C[A](h: H[A]) extends P[A]
         |final case class UAny(h: H[Any])
         |final case class UFamily(p: P[Any])
         |final case class UString(h: H[String])
         |final case class UTuple(h: H[(Int, Int)])
         |final case class UFunction(h: H[String => String])
         |final case class UInt(h: H[Int])
         |""".stripMargin
    )
    (found(("UAny", Class)) === stuck(anyH))
      .and(found(("UFamily", Class)) === stuck(anyH))
      .and(
        List("UString", "UTuple", "UFunction").map(n => found((n, Class))) === List("1", "1", "1")
      )
      .and(found(("UInt", Class)) === "2")
  }

  // `x: q.X` reads class `C`'s member through the value `q`, which the solver reads over an earlier
  // solve of the body and never iterates from 0: with `X = D => Boolean`, D ≅ 2^D has no count
  // (scalac: `D(c)(_ => true)` and `D(c)(_ => false)` are values; the old reading said ω); with
  // `X = D` there is no value at all, μX. X = 0, and with `X = Option[D]` there are ω, μX. 1 + X —
  // the counts the TASTy front end gives, never the earlier solve's ω placeholder.
  def unseenCycle = {
    val negative = rows(
      "final class C { type X = D => Boolean }\nfinal case class D(q: C)(x: q.X)\nfinal case class UseD(d: D)"
    )
    (negative(("UseD", Class)) === uncovered("recursion through a function's domain: D"))
      .and(
        rows("final class C { type X = D }\nfinal case class D(q: C)(x: q.X)")(
          ("D", Class)
        ) === "0"
      )
      .and(
        rows("final class C { type X = Option[D] }\nfinal case class D(q: C)(x: q.X)")(
          ("D", Class)
        ) === "ω"
      )
  }

  // A literal pattern matches the same literal and is disjoint from another (`K[2]` = Unit, 1;
  // `K[1]` = Boolean, 2) but not from its own class (`K[Int]` is stuck); a tuple pattern is
  // disjoint from a tuple when one element pair is (`(Int, Boolean)` vs `(Int, String)`: 1); a
  // literal is disjoint from another final class (`"a"` vs `Int`: 1).
  def matchLiterals = {
    val found = rows(
      """|type K[T] = T match {
         |  case 1 => Boolean
         |  case _ => Unit
         |}
         |type E[T] = T match {
         |  case (Int, Boolean) => Boolean
         |  case _ => Unit
         |}
         |type S[T] = T match {
         |  case Int => Boolean
         |  case _ => Unit
         |}
         |final case class K2(k: K[2])
         |final case class K1(k: K[1])
         |final case class KI(k: K[Int])
         |final case class ET(e: E[(Int, String)])
         |final case class SL(s: S["a"])
         |""".stripMargin
    )
    (List("K2", "K1", "ET", "SL").map(n => found((n, Class))) === List("1", "2", "1", "1"))
      .and(
        found(("KI", Class)) ===
          stuck("Int match <: (Boolean | Unit) { case 1 => Boolean; case Any => Unit }")
      )
  }

  // A pattern spelled as the argument matches only where every name of it means one declaration
  // as the pattern and the argument read it: `F[Int]` written where `type Int = String` is `F`'s
  // `case _` (String is disjoint from scala.Int; scalac warns that `true` is discarded as Unit), and
  // so is `H.F[Int]` against `H`'s own `Int`: 1, never the 2 a spelling match said. The compiler
  // reduces both to `Unit`.
  def matchScopes =
    (rows(
      "type F[X] = X match {\n  case Int => Boolean\n  case _ => Unit\n}\nobject O { type Int = String; final case class C(f: F[Int]) }"
    )(("O.C", Class)) === "1")
      .and(
        rows(
          "object H {\n  type Int = String\n  type F[X] = X match {\n    case Int => Boolean\n    case _ => Unit\n  }\n}\nfinal case class C(f: H.F[Int])"
        )(("C", Class)) === "1"
      )

  // Every reader of a definition resting on an unknown name rests on it too — through a generic
  // instantiation, a field, an `Either`, two hops, and a product with an empty factor (0·? is not
  // claimed as 0); a `Throwable` is an open class, left to its implementations. A reference that
  // supplies a definition's parameters owes none of them: |Gen[Boolean]| = 2; `Gen[B]` waits for B.
  // The unknown name is the withheld `Schema`, an unsupplied declaration, `?` (v1.md §2). An open
  // trait with no members holds one value (closed world), so `UsesOpen` is 1.
  def taint = {
    val files = List(
      cardinality.Compiled.withheldFile("package a\nclass Schema"),
      "a/A.scala" -> "package a\nfinal case class Foo[A](s: Schema, a: A)\nenum Failure { case Boom(cause: Throwable); case Code(n: Int) }\nfinal case class Gen[A](a: A)\ntrait Open\nfinal case class HasOpen(o: Open)",
      "b/B.scala" -> "package b\nimport a.*\nfinal case class Bar(f: Foo[Boolean])\nfinal case class Q(s: Schema)\nfinal case class Local(q: Q)\ntype Res = Either[Failure, Boolean]\ntype Res2 = Either[Q, Boolean]\nfinal case class G1(g: Gen[Boolean])\nfinal case class G2[B](g: Gen[B])\nfinal case class UsesOpen(h: HasOpen)\nfinal case class Zero(n: Nothing, q: Q)\nfinal case class Nested(l: Local)",
    )
    val found = rowsOf(files*)
    val schema = uncovered("a member the classpath does not hold: Schema")
    (found(("b.Bar", Class)) === schema)
      .and(found(("b.Local", Class)) === schema)
      .and(found(("b.Nested", Class)) === schema)
      .and(found(("b.Res", Alias)) === "open[Throwable]")
      .and(found(("b.Res2", Alias)) === schema)
      .and(found(("b.Zero", Class)) === schema)
      .and(found(("b.G1", Class)) === "2")
      .and(found(("b.G2", Class)) === "instantiation[B]")
      .and(found(("b.UsesOpen", Class)) === "1")
      .and(constructor("b.Local.<init>", files*) must beLike { case Count.Unresolved(_) => ok })
  }

  // `C[T: TC]` stores a `TC[T]`. |Sorted[Boolean]| = |Boolean|·|Ord[Boolean]| = 2·|Boolean =>
  // Boolean| = 2·4 = 8; |Two[Unit]| = 1·|Ord[Unit]|² = 2·2 = 4 (one field per bound). An unknown
  // type class is a reason: `TT` holds a `Traverse[T]` (before: 1), the withheld one, `?` whatever
  // `B` is. The constructor is a method (v1.md §2, rule B): `Two`'s evidence fields are not public,
  // so the site reads `a` alone and |Two[Unit]| there is 1 (the old pin, 4, counted the unread
  // fields). Today the front end refuses the record.
  def contextBounds = {
    val code =
      """|final class TT[T[_]: Traverse, A, B]
         |final case class TB[F[_]: Functor, B](b: B)
         |sealed trait Ord[A]
         |object Ord { final case class ByBool[A](f: A => Boolean) extends Ord[A] }
         |final case class Sorted[A: Ord](a: A)
         |final case class UsesSorted(s: Sorted[Boolean])
         |final case class Two[A: Ord: Ord](a: A)
         |final case class UsesTwo(t: Two[Unit])
         |""".stripMargin + cardinality.Compiled.withheld(
        "trait Traverse[F[_]]\ntrait Functor[F[_]]"
      )
    val found = rows(code)
    (found(("TT", Class)) === uncovered("a member the classpath does not hold: Traverse"))
      .and(found(("TB", Class)) === uncovered("a member the classpath does not hold: Functor"))
      .and(found(("UsesSorted", Class)) === "8")
      .and(found(("UsesTwo", Class)) === "4")
      .and(
        constructor("UsesTwo.<init>", "A.scala" -> code) === Count.Finite(1)
      )
  }

  // `T: Ord as o` names the evidence `o`; the field is still an `Ord[T]`: |U3| = 1·|Ord[Unit]| = 2.
  def namedBound =
    rows(
      "sealed trait Ord[A]\nfinal case class ByBool[A](f: A => Boolean) extends Ord[A]\nfinal case class C3[T: Ord as o](t: T)\nfinal case class U3(c: C3[Unit])"
    )(("U3", Class)) === "2"

  // A sequence is `μX. 1 + E·X`: over an infinite element each lap multiplies by ω, ε₀
  // (`List[String => String]`, `Array[Any]` with `Any` ω, v1.md §2, and `Vector[Vector[Any]]`;
  // the last two read ω before the ωⁿ tier); over a finite one ω (`List[Boolean]`). A set is
  // `2^E`: `Set[Boolean]` = 4, `Set[String]` = 2^ω = ω, over an ε₀ element ε₀. A map is
  // `(1 + V)^K`: ε₀ keys give ε₀; `Map[Boolean, String => String]` is (1 + ε₀)², 1 + 2ε₀ + ε₀² =
  // 3ε₀ + 1 (ε₀·ε₀ stays in its tier; it read ε₀); `Map[Boolean, Nothing]` = 1¹, the empty map.
  def containers = {
    val code =
      """|type L = List[String => String]
         |type A = Array[Any]
         |type S = Set[String => String]
         |type LB = List[Boolean]
         |type LN = List[Nothing]
         |type SB = Set[Boolean]
         |type SS = Set[String]
         |type MK = Map[String => String, Boolean]
         |type MV = Map[Boolean, String => String]
         |type MV0 = Map[Boolean, Nothing]
         |type VV = Vector[Vector[Any]]
         |final case class Rep(xs: (String => String)*)
         |""".stripMargin
    val found = rows(code)
    def sizes(names: String*) = names.map(n => found((n, Alias)))
    (sizes("L", "A", "S", "MK", "MV", "VV") === List("ε₀", "ε₀", "ε₀", "ε₀", "3ε₀ + 1", "ε₀"))
      .and(sizes("LB", "LN", "SB", "SS", "MV0") === List("ω", "1", "4", "ω", "1"))
      .and(found(("Rep", Class)) === "ε₀")
      .and(constructor("Rep.<init>", "A.scala" -> code) === Count.Bounded(EffectiveEpsilon0))
  }

  // Inside `Opt[T]`, `M` is `this.M`, which each instance chooses: `X = (T, M)` is a function of
  // that choice and of T.
  def abstractMember =
    rows("sealed abstract class Opt[T] { type M; type X = (T, M) }")(("Opt#X", Alias)) ===
      "instantiation[T, member M]"

  // `Fst[T]` and `Miss[A](fst: Fst[A])` are stuck on their own parameters: each instantiation
  // reduces them (`Fst[(Boolean, Int)]` = 2). `Deep[T] = Fst[Fst[T]]` too; applied to a concrete
  // tuple scalac reduces it, `Fst[Fst[((Boolean, Unit), Unit)]]` = `Fst[(Boolean, Unit)]` =
  // Boolean, so |UD| = 2 (rule T); today the front end refuses `Deep` and `UD`. A stuck match type
  // is one more instantiation reason.
  def stuckMatch = {
    val found = rows(
      """|type Fst[T] = T match { case (f, s) => f }
         |final class Miss[A](val fst: Fst[A])
         |type Reduced = Fst[(Boolean, Int)]
         |type Deep[T] = Fst[Fst[T]]
         |final case class UD(d: Deep[((Boolean, Unit), Unit)])
         |""".stripMargin
    )
    (found(("Fst", Alias)) === "instantiation[T, unreduced match type Fst[T]]")
      .and(found(("Miss", Class)) === "instantiation[A]")
      .and(found(("Reduced", Alias)) === "2")
      .and(found(("Deep", Alias)) === "instantiation[T]")
      .and(found(("UD", Class)) === "2")
  }

  // |Double| stands in as at most 2^64 (lossy): 2^64 + 2^64 rounds to 2^65, 2^64·2^32 to 2^96,
  // both bounds, both still marked.
  def lossy = {
    val found = rows(
      "enum Shape { case C(r: Double); case S(s: Double) }\nfinal case class P(a: Double, b: Int)"
    )
    (found(("Shape", Enum)) === "≤2^65 (lossy)").and(found(("P", Class)) === "≤2^96 (lossy)")
  }

  // Three counts the algebra cannot materialize (`Size.bounds`, owner ruling 2026-12-21). Exactly
  // (estimates off) each row is `?` naming the bound it would be (EstimatesSpec.pastWidth shows it).
  // `Int => Int` holds 2^(32·2^32) = 2^(2^37) values, a capacity of 2^37 bits.
  //   - `Narrow = (Int => Int) => Boolean`: 2^(2^(2^37)), finite; the exponent's 2^37 bits are past
  //     what `FinitePart.pow` raises, so it reads ω, an upper bound. It was an unmarked ω.
  //   - `Coefficient = Either[String, Int => Int] => Int`: Int^(ω + 2^(2^37)) = Int^ω · Int^(2^(2^37)),
  //     a finite coefficient times ω, read as ωⁿ (the tier above), an upper bound.
  //   - `Power = (Int => Int) => Option[String]`: (ω + 1)^N for N = 2^(2^37), which over the tiers
  //     is (2^N − N − 1)·ωⁿ + N·ω + 1: a coefficient past the width at ωⁿ, read as ε₀, an upper
  //     bound (one unit of ωⁿ would be below the count).
  //   - `Endless = (Int => Int) => Option[String => String]`: `String => String` is ε₀, so this is
  //     (ε₀ + 1)^N = (2^N − 1)·ε₀ + 1, a coefficient past the width at ε₀, above which no tier is:
  //     no upper bound, `?` with estimates on too.
  def pastWidth = {
    val found = rows(
      "type Narrow = (Int => Int) => Boolean\n" +
        "type Coefficient = Either[String, Int => Int] => Int\n" +
        "type Power = (Int => Int) => Option[String]\n" +
        "type Endless = (Int => Int) => Option[String => String]"
    )
    (found(("Narrow", Alias)) === s"unresolved[${Size.PastWidth}]")
      .and(found(("Coefficient", Alias)) === s"unresolved[${Size.PastCoefficient}]")
      .and(found(("Power", Alias)) === s"unresolved[${Size.PastCoefficient}]")
      .and(found(("Endless", Alias)) === s"unresolved[${Size.NoBound}]")
  }

  // An unknown name is not hidden behind an open abstraction, nor an open one behind a parameter:
  // every class renders, unresolved first. The open class is `Throwable` (open, register D26 (3)):
  // a source trait with no members holds one value (closed world), so it opens nothing. Today the
  // front end drops the open reason beside an unresolved one.
  def reasonClasses = {
    val found = cardinality.Compiled
      .definitions(
        "final case class Mixed(o: Throwable, s: Schema)\nfinal case class Gen[A](o: Throwable, a: A)" +
          cardinality.Compiled.withheld("class Schema")
      )
      .map(d => d.name -> d)
      .toMap
    (Definition.reasons(found("Mixed")) ===
      "unresolved: not read from compiled classes yet: a member the classpath does not hold: " +
      "Schema; open to implementations (Throwable)")
      .and(
        Definition.reasons(found("Gen")) ===
          "open to implementations (Throwable); depends on its instantiation (A)"
      )
      .and(Definition.gap(found("Mixed")) === Some(Definition.Gap.Unresolved))
      .and(Definition.gap(found("Gen")) === Some(Definition.Gap.Open))
  }

}
