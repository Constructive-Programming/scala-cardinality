package cardinality.analysis.resolution

import cardinality.Pending
import cardinality.analysis.inhabitation.*
import cardinality.reporting.Report
import org.specs2.Specification

class SingletonIntersectionMethodSpec extends Specification {
  import Inhabitation.{Count, Shape}

  def is = s2"""
    Singleton and intersection method shapes
      count an accessible empty module and constructor             $module
      preserve a supplied stable path and its widened provenance   $stable
      normalize stable alias identity                              ${Pending.knownLoss(alias)}
      keep different singleton identities distinct                  $identities
      eliminate idempotent intersections without multiplying        $idempotent
      refine a proven singleton with Singleton                      $marker
      refuse a `Singleton` bound by an unsupplied import            ${Pending.rejectedFixture(
      markerRebound
    )}
      refine a stable path by its own type binder                    $binder
      keep distinct module intersections empty                      $disjoint
      reject uncertain stable-value overlap                         $overlap
      tuple open traits' members; reject structural intersections  $unsupported
      preserve module member environment diagnostics                $members
      reject inaccessible paths and alias leaks                     ${Pending.rejectedFixture(
      access
    )}
      reject forward references; a missing path is terminal         ${Pending.knownLoss(negative)}
      reject a var's singleton                                      ${Pending.rejectedFixture(
      negativeVar
    )}
  """

  private def entry(code: String, name: String = "pick"): Report.Entry =
    cardinality.Compiled
      .analyze(
        cardinality.Compiled.inputs("Singletons.scala" -> code)
      )
      .find(_.name == name)
      .get

  private def unknown(code: String, name: String = "pick") =
    entry(code, name).count must beLike { case Count.Unresolved(_) => ok }

  def module =
    (entry("object Token\ndef pick(): Token.type = Token").count === Count.Finite(1))
      .and(
        entry("object Token\ncase class Box(x: Token.type)", "Box.<init>").count === Count.Finite(1)
      )

  def stable =
    (entry("def pick[A](x: A): x.type = x").count === Count.Finite(1))
      .and(entry("def pick[A](x: A)(same: x.type): A = same").count === Count.Finite(1))

  def alias =
    entry(
      "class Env[A](val x: A) { val alias: A = x; def pick(): x.type & alias.type = ??? }",
      "Env.pick"
    ).count === Count.Finite(1)

  def identities = {
    val a = Shape.Singleton("a", None)
    val b = Shape.Singleton("b", None)
    (a !== b)
      .and(a !== Shape.Product(Nil))
      .and(entry("object A\nobject B\ndef pick(x: A.type): B.type = B").count === Count.Finite(1))
  }

  def idempotent =
    (entry("def pick[A](x: A, y: A): A & A = x").count === Count.Finite(2))
      .and(entry("def pick(x: Boolean & Boolean): Boolean = x").count === Count.Finite(4))

  def marker =
    (entry("object Token\ndef pick(): Token.type & Singleton = Token").count === Count.Finite(1))
      .and(entry("def pick[A](x: A): scala.Singleton & x.type = x").count === Count.Finite(1))

  // `custom` is not supplied, and no class of that name types the body: the fixture is read as
  // written.
  def markerRebound =
    unknown("object Token\nimport custom.Singleton\ndef pick(): Token.type & Singleton = Token")

  def disjoint =
    entry("object A\nobject B\ndef pick(): A.type & B.type = ???").count === Count.Finite(0)

  def binder =
    (entry("def pick[A](x: A): x.type & A = x").count === Count.Finite(1))
      .and(entry("def pick[A](x: A): A & x.type = x").count === Count.Finite(1))
      // `val x`: a method's type may not name a private member.
      .and(unknown("class Env[A](val x: A) { def pick[A](): x.type & A = ??? }", "Env.pick"))

  def overlap =
    unknown("def pick[A](x: A, y: A): x.type & y.type = ???")

  // Owner ruling 2026-12-21 (register D44): `A & B`, two open traits nothing supplied extends
  // both of, is not empty. A new body may implement both at once, so a value is any tuple of the
  // members of both: `(a, b)`. `pick` builds an `A`, a tuple `(a)`, from that input, as many ways as
  // `def f(a: Int, b: Int): Int` has bodies, (2^32)^(2^64). With Boolean members it is 2^(2·2) = 16,
  // and `mk` builds the tuple `(a, b)` (4 values) from a Boolean, 4^2 = 16. It was `?`, refused as
  // an intersection "a class outside the program may implement".
  def unsupported =
    (entry("trait A { def a: Int }\ntrait B { def b: Int }\ndef pick(x: A & B): A = x").count ===
      entry("def f(a: Int, b: Int): Int = a", "f").count)
      .and(
        entry(
          "trait A { def a: Boolean }\ntrait B { def b: Boolean }\ndef pick(x: A & B): A = x"
        ).count === Count.Finite(16)
      )
      .and(
        entry(
          "trait A { def a: Boolean }\ntrait B { def b: Boolean }\ndef mk(c: Boolean): A & B = ???",
          "mk"
        ).count === Count.Finite(16)
      )
      .and(unknown("def pick[A](x: A): (A, A) & A = ???"))
      .and(unknown("def pick(): String & Singleton = ???"))

  def members =
    unknown("object Token { def produce[A](): A = ??? }; def pick(x: Token.type): Boolean = true")
      .and(unknown("trait Base\nobject Token extends Base\ndef pick(): Token.type = Token"))

  def access =
    unknown("object Outer { private object Hidden }; def pick(): Outer.Hidden.type = ???")
      .and(
        unknown(
          "object Outer { private object Hidden; type Leak = Hidden.type }; " +
            "def pick(): Outer.Leak = ???"
        )
      )

  // A forward `val` reference and a use of a block's own object are captures this reading refuses.
  // A name bound nowhere is different: the sources
  // typecheck, so any written `missing.type` is a stable path of some term, and its one value is
  // the goal's one implementation (D-terminal, P6) — `?` here claimed information was absent that
  // the written `.type` itself supplies.
  def negative =
    unknown(
      "def outer[A](x: A): A = { def pick(): later.type = ???; val later = x; x }",
      "outer.pick"
    )
      .and(
        unknown(
          "def outer(): Unit = { def pick(): Later.type = ???; object Later; () }",
          "outer.pick"
        )
      )
      .and(
        entry(
          "def pick(): missing.type = ???" + cardinality.Compiled.withheld("object missing")
        ).count === Count.Finite(1)
      )

  // A var's singleton is no type to Scala (E083), a typing fact: the fixture is read as written.
  def negativeVar = unknown("var x: Boolean = true\ndef pick(): x.type = x")

}
