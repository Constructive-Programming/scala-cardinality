package cardinality.capacity

import org.specs2.Specification

/** Unions and intersections of open templates as stored values (v1.md §2, closed world; register
  * D44). Each number is derived beside it.
  */
class OpenTemplatesSpec extends Specification {

  import Rows.*
  import Definition.Kind.*

  def is = s2"""
    Open templates
      meet in the tuple of all their members                     $intersections
      hold a member a parent declares again once                 $again
      are refused in a meet that is not read, which says why     $refused
      add up in a union                                          $unions
      add nothing beside a type they are below                   $below
  """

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
  // `q: Unit`, 2. `UPR`: `p` as each part written sees it is `Boolean`, one member beside `r`, 4.
  // `UGH`: `g`, which both inherit from `GB[Boolean]`, is one member, `Boolean => Boolean`, 4; beside
  // `h`, 8. `UAC`: no class extends two unrelated abstract classes, 0.
  // `UCA`: nothing overrides `C1.c`, so it is `true` in every `C1`, and implements `C2.c`: 1. `UO`:
  // two overloads are two members, 2^2 · 2^4 = 64.
  def intersections = {
    val found = rows(
      """|trait V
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
         |abstract class AC1
         |abstract class AC2
         |abstract class AC3 { def a: Boolean }
         |trait T3 { def t: Boolean }
         |trait GP[X] { def p: X }
         |trait GQ[X] { def q: X }
         |trait GR[Y] { def p: Y; def r: Boolean }
         |trait GB[X] { def g(x: X): Boolean }
         |trait GG[X] extends GB[X]
         |trait GH[Y] extends GB[Y] { def h: Boolean }
         |final case class UVW(x: V & W)
         |final case class UAB(x: A & Bb)
         |final case class UX(x: V2 & W2)
         |final case class UX3(x: V3 & W3)
         |final case class UB(x: V4 & W4)
         |final case class US(x: S1 & S2)
         |final case class UAT(x: AC3 & T3)
         |final case class UPQ(x: GP[Boolean] & GQ[Unit])
         |final case class UPR(x: GP[Boolean] & GR[Boolean])
         |final case class UGH(x: GG[Boolean] & GH[Boolean])
         |final case class UAC(x: AC1 & AC2)
         |trait C1 { def c: Boolean = true }
         |trait C2 { def c: Boolean }
         |trait O1 { def f(x: Boolean): Boolean }
         |trait O2 { def f(x: Boolean, y: Boolean): Boolean }
         |final case class UCA(x: C1 & C2)
         |final case class UO(x: O1 & O2)
         |""".stripMargin
    )
    (found(("UVW", Class)) === "1")
      .and(found(("UAB", Class)) === "4")
      .and(found(("UX", Class)) === "1")
      .and(found(("UX3", Class)) === "2")
      .and(found(("UB", Class)) === "4")
      .and(found(("US", Class)) === "2")
      .and(found(("UAT", Class)) === "4")
      .and(found(("UPQ", Class)) === "2")
      .and(found(("UPR", Class)) === "4")
      .and(found(("UGH", Class)) === "8")
      .and(found(("UAC", Class)) === "0")
      .and(found(("UCA", Class)) === "1")
      .and(found(("UO", Class)) === "64")
  }

  // A member a parent declares again or implements is one member of what extends that parent, the
  // nearest one: `UB` and `UC` hold `m: Boolean`, 2 (`UC` read 4, each declaration of `m` a member).
  // `E` inherits `D`'s `true` and `G` the `true` `F` narrows `m` to, 1 each; `N` takes `M`'s code for
  // `A`'s abstract `m`, 1; `H` makes `D`'s code abstract again, 2. `Q` inherits the alias `P` gives
  // `T`, so its `t` is a Boolean, 2 (it was refused as an abstract type member).
  def again = {
    val found = rows(
      """|trait A { def m: Boolean }
         |trait B extends A { def m: Boolean }
         |trait C extends B
         |trait D extends A { def m: Boolean = true }
         |trait E extends D
         |trait F extends A { def m: true }
         |trait G extends F
         |trait M { def m: Boolean = true }
         |trait N extends A with M
         |trait H extends D { def m: Boolean }
         |trait I extends H
         |trait O { type T; def t: T }
         |trait P extends O { type T = Boolean }
         |trait Q extends P
         |final case class UB(x: B)
         |final case class UC(x: C)
         |final case class UE(x: E)
         |final case class UG(x: G)
         |final case class UN(x: N)
         |final case class UI(x: I)
         |final case class UQ(x: Q)
         |""".stripMargin
    )
    List("UB", "UC", "UE", "UG", "UN", "UI", "UQ").map(n => found((n, Class))) ===
      List("2", "2", "1", "1", "1", "2", "2")
  }

  // Refused: a member two parts declare apart (`UD`: `Boolean` and `Int`; `UCO`: code of two parts,
  // which a value of both would have to override; `UE`: two overloads of one erasure), a class reached with other arguments (`UGB`), a concrete class
  // something extends beside an open template (`UK`), what refuses a part alone (`UPoly`: a
  // polymorphic member), parts whose subclasses are not all read (`Runnable & CharSequence`, two
  // JDK interfaces), and a class below every part that is extended (`SH`: its own instances
  // beside `SH2`'s) or generic (`Both`).
  def refused = {
    val found = rows(
      """|trait V
         |sealed trait B
         |trait U
         |trait D1 { def d: Boolean }
         |trait D2 { def d: Int }
         |trait C1 { def c: Boolean = true }
         |trait C2 { def c: Boolean = false }
         |trait E1 { def e(x: Option[Boolean]): Boolean }
         |trait E2 { def e(x: Option[Unit]): Boolean }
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
         |final case class UD(x: D1 & D2)
         |final case class UCO(x: C1 & C2)
         |final case class UE(x: E1 & E2)
         |final case class UGB(x: GV & GW)
         |final case class UK(x: K & V)
         |final case class UPoly(x: PolyT & V)
         |final case class UO(x: Runnable & CharSequence)
         |final case class UH(x: B & U)
         |final case class UG(x: P[Boolean] & Q[Boolean])
         |""".stripMargin
    )
    (found(("UD", Class)) must contain("intersection whose parts declare a member apart: d"))
      .and(found(("UCO", Class)) must contain("intersection whose parts declare a member apart: c"))
      .and(found(("UE", Class)) must contain("intersection whose parts declare a member apart: e"))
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
  def unions = {
    val found = rows(
      "trait V\ntrait W\ntrait A { def a: Boolean }\ntrait Bb { def b: Boolean }\n" +
        "final case class OVW(x: V | W)\nfinal case class OAB(x: A | Bb)"
    )
    (found(("OVW", Class)) === "2").and(found(("OAB", Class)) === "4")
  }

  // An alternative below another adds no value, in either order: `S` holds `A` and `B`, 2, and
  // `S | A.type` is `S`. `V <: P`, so `P | V` is `P`, which declares nothing: 1. `Any` is ω with or
  // without a Boolean beside it. A declared `Null` is a value of its own: `S | Null` is 3. The constructor's row takes the same two values of its parameter.
  def below = {
    val code = "sealed trait S\ncase object A extends S\ncase object B extends S\ntrait P\n" +
      "trait V extends P { def v: Boolean }\nfinal case class U1(x: S | A.type)\n" +
      "final case class U2(x: A.type | S)\nfinal case class U3(x: P | V)\n" +
      "final case class U4(x: Boolean | Any)\nfinal case class U5(x: S | Null | A.type)"
    val found = rows(code)
    (List("U1", "U2", "U3", "U4", "U5")
      .map(n => found((n, Class))) === List("2", "2", "1", "ω", "3"))
      .and(
        constructor(
          "U1.<init>",
          "U.scala" -> code
        ) === cardinality.analysis.inhabitation.Inhabitation.Count.Finite(2)
      )
  }

}
