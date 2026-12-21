package cardinality.analysis.capability

import cardinality.Pending
import cardinality.analysis.inhabitation.*
import org.specs2.Specification
import org.specs2.execute.Result

// Re-entry through what the receiver's members run (capabilities C6) where the measured
// declaration is a local definition, a constructor runs it, or implicit search may select it; and
// the view sandwich (C6, register D31). Fixtures are valid Scala 3.9.0 (scalac, on session
// fixtures not retained). Each fixture is read with its methods open, by the overriders
// `Overriders.opened` writes.
class ReentrySpec extends Specification {
  import Inhabitation.Count

  def is = s2"""
    A local definition re-entered by its enclosing member
      evaluated at a result, a statement or a nested block: dropped   ${Pending.knownLoss(
      localDefinite
    )}
      in a branch, a lambda applied in place or an η-expansion: `?`    ${Pending.knownLoss(
      localPossible
    )}
      inside a match arm, a try, an interpolation or a loop: `?`       ${Pending.knownLoss(
      localLoose
    )}
      a name bound again, or the definition's own recursion, is no mention $localShadowed
    Constructing a class runs its constructors
      a secondary constructor's body, for a local or a member target   ${Pending.knownLoss(
      secondary
    )}
      strict initializers and template statements                      ${Pending.knownLoss(primary)}
      a subclass's construction runs its parents'                      ${Pending.knownLoss(
      subclass
    )}
      a receiver's subclass with code of its own may run any member    ${Pending.knownLoss(
      subclassOwnCode
    )}
      a creator application or `copy` builds as `new` does            ${Pending.knownLoss(creators)}
    Implicit search may select the measured given
      an abstract given a sibling may summon is a possible view        ${Pending.knownLoss(
      abstractGiven
    )}
      a body returning its parameter of the result type searches none  $settledBody
      a literal searches only where its type is not the result type    ${Pending.knownLoss(
      literalSearch
    )}
    The view sandwich
      a refused binding, readings that disagree, or ≥ 2 stay `?`       ${Pending.knownLoss(
      sandwichRefuses
    )}
    A value built before the receiver is not the receiver
      an enclosing parameter or a plain constructor parameter         ${Pending.knownLoss(
      builtBefore
    )}
  """

  private def one(code: String): Map[String, Count] =
    cardinality.Compiled
      .analyze(
        cardinality.Overriders.opened(
          List(cardinality.Compiled.Input("Reentry.scala", code))
        )
      )
      .map(entry => entry.name -> entry.count)
      .toMap

  private def view(count: Count, member: String): Result =
    count must beLike {
      case Count.Unresolved(reasons) =>
        reasons must contain(s"overridable member may re-enter the measured declaration: $member")
    }

  // m runs h whenever it runs (its result, a statement, a nested block), and other runs m: both
  // re-enter h, so neither is an input. h reads y and the capture b: 2^(2·2) = 16 (it read 2^32
  // with m and other free, 2^16 with m alone). C3's f is a local lambda, concrete code: 16 too.
  def localDefinite = {
    val found = one("""
      class C { def m(b: Boolean): Boolean = { def h(y: Boolean): Boolean = y; h(b) }; def other: Boolean = m(true) }
      trait T { def m(b: Boolean): Boolean = { def h(y: Boolean): Boolean = y; h(b) } }
      class S { def m(b: Boolean): Boolean = { def h(y: Boolean): Boolean = y; val r = h(b); r } }
      class B { def m(b: Boolean): Boolean = { val r = { def h(y: Boolean): Boolean = y; h(b) }; r } }
      class C3 { def m(b: Boolean): Boolean = { val f = (y: Boolean) => y; def h(z: Boolean): Boolean = f(z); h(b) } }
    """)
    List("C.m.h", "T.m.h", "S.m.h", "B.m.<block#1>.h", "C3.m.h")
      .map(found(_) === Count.Finite(16))
      .reduce(_ and _)
  }

  // Re-entry depends on what m is given (a branch), or the position is not on C6's definite list (a
  // lambda applied in place, a local def calling h, an η-expansion): a possible view, never 16.
  def localPossible = {
    val found = one("""
      class C2 { def m(b: Boolean): Boolean = { def h(y: Boolean): Boolean = y; if b then h(b) else false } }
      class L { def m(b: Boolean): Boolean = ((y: Boolean) => { def w(z: Boolean): Boolean = z; w(y) })(b) }
      class Two { def m(b: Boolean): Boolean = { def h(y: Boolean): Boolean = y; def k(z: Boolean): Boolean = h(z); k(b) } }
      class Eta { def m(b: Boolean): Boolean = { def h(y: Boolean): Boolean = y; val f = h; f(b) } }
    """)
    view(found("C2.m.h"), "C2.m")
      .and(view(found("L.m.<lambda#1>.w"), "L.m"))
      .and(view(found("Two.m.h"), "Two.m"))
      .and(view(found("Eta.m.h"), "Eta.m"))
  }

  // Each m runs h on every run (both arms, a try, an interpolation, a partial function applied to
  // b) or may (a loop), but the mention sits where this walk reads loosely: a possible view, never
  // the 2^16 of m left free — the upper reading binds m (2^16), the lower drops it (16): `?`. A
  // named argument of a by-value parameter is evaluated like a positional one: N's m is dropped, 16.
  def localLoose = {
    val found = one("""
      class C1 { def m(b: Boolean): Boolean = { def h(y: Boolean): Boolean = y; b match { case true => h(b); case false => h(!b) } } }
      class C2 { def m(b: Boolean): Boolean = { def h(y: Boolean): Boolean = y; try h(b) finally () } }
      class C3 { def m(b: Boolean): Boolean = { def h(y: Boolean): Boolean = y; s"${h(b)}" == "true" } }
      class C4 { def m(b: Boolean): Boolean = { def h(y: Boolean): Boolean = y; val f: PartialFunction[Boolean, Boolean] = { case x => h(x) }; f(b) } }
      class W1 { def m(b: Boolean): Boolean = { def h(y: Boolean): Boolean = y; var r = b; while r do r = h(r); r } }
      class N { final def id(x: Boolean): Boolean = x; def m(b: Boolean): Boolean = { def h(y: Boolean): Boolean = y; id(x = h(b)) } }
    """)
    List("C1", "C2", "C3", "C4", "W1")
      .map(c => view(found(s"$c.m.h"), s"$c.m"))
      .reduce(_ and _)
      .and(found("N.m.h") === Count.Finite(16))
  }

  // A lambda's parameter h is another binding, and h's own recursion is the choice being counted:
  // m never runs h, so it is a free Boolean => Boolean beside y and b — 2^(2^4) = 2^16.
  def localShadowed = {
    val found = one("""
      class Sh { def m(b: Boolean): Boolean = { def h(y: Boolean): Boolean = y; val g = (h: Boolean) => h; g(b) } }
      class Rec { def m(b: Boolean): Boolean = { def h(y: Boolean): Boolean = if y then h(!y) else y; b } }
    """)
    (found("Sh.m.h") === Count.Finite(65536)).and(found("Rec.m.h") === Count.Finite(65536))
  }

  // `new D(())` runs the secondary constructor, which runs helper (and E's h): other may re-enter
  // them — `?`, not 2^8 (y, n, other). DN's never calls helper: y, n, other — 2^8. A final class has
  // no open member: helper reads y and n — 16.
  def secondary = {
    val found = one("""
      class D(val n: Boolean) { def other: Boolean = new D(()).n; def this(u: Unit) = { this(true); def helper(y: Boolean): Boolean = y; val _ = helper(true) } }
      class DN(val n: Boolean) { def other: Boolean = new DN(()).n; def this(u: Unit) = { this(true); def helper(y: Boolean): Boolean = y; val _ = true } }
      class E(val n: Boolean) { def h(y: Boolean): Boolean = y; def other: Boolean = new E(()).n; def this(u: Unit) = { this(true); val _ = h(true) } }
      final class F(val n: Boolean) { def this(u: Unit) = { this(true); def helper(y: Boolean): Boolean = y; val _ = helper(true) } }
    """)
    view(found("D.<init#1>.helper"), "D.other")
      .and(found("DN.<init#1>.helper") === Count.Finite(256))
      .and(view(found("E.h"), "E.other"))
      .and(found("F.<init#1>.helper") === Count.Finite(16))
  }

  // Constructing Init runs x's initializer, and Stmt's template statement: both run h, so other
  // may re-enter it (it read 2^8: y, n, other).
  def primary = {
    val found = one("""
      class Init(val n: Boolean) { val x: Boolean = h(true); def h(y: Boolean): Boolean = y; def other: Boolean = new Init(true).n }
      class Stmt(val n: Boolean) { h(true); def h(y: Boolean): Boolean = y; def other: Boolean = new Stmt(true).n }
    """)
    view(found("Init.h"), "Init.other").and(view(found("Stmt.h"), "Stmt.other"))
  }

  // `new Sub` runs C's primary constructor, so init runs h: m may re-enter it — `?` (it read 16, m
  // a free Boolean). `new Exception("e")` builds a class the stdlib model reads, which extends no
  // class of the sources: Lib's m is no view, and h reads b and m — 16.
  def subclass = {
    val found = one("""
      class C { val init: Boolean = h(true); def h(b: Boolean): Boolean = b; def m: Boolean = { new Sub; true } }
      class Sub extends C
      class Lib { val init: Boolean = h(true); def h(b: Boolean): Boolean = b; def m: Boolean = { new Exception("e"); true } }
    """)
    view(found("C.h"), "C.m").and(found("Lib.h") === Count.Finite(16))
  }

  // `new Sub()` builds a subclass of C whose strict x runs h on it, C's h (3.9.0 run: other's
  // implementation re-entering h overflows the stack): other may re-enter h — `?`, not 16 (y and
  // other free); the true count is 4. Sub2 runs no code of its own: other builds nothing that runs
  // a member of C, so h reads y and other — 16.
  def subclassOwnCode = {
    val found = one("""
      class C { def h(y: Boolean): Boolean = y; def other: Boolean = new Sub().x }
      class Sub extends C { val x: Boolean = h(true) }
      class C2 { def h(y: Boolean): Boolean = y; def other: Boolean = new Sub2().x }
      class Sub2 extends C2 { def x: Boolean = true }
    """)
    view(found("C.h"), "C.other").and(found("C2.h") === Count.Finite(16))
  }

  // `E(true)` (the companion's apply), `EA.apply(true)`, `copy(b = true)`, a plain class's
  // constructor proxy `P(true)` and `q.copy(…)` on another value build the class as `new` does,
  // running n = h(b): other may re-enter h (E read 2^8; 3.9.0 run: E's twin returning other
  // overflows). K builds an unrelated case class: h reads y, b and other — n, a definite view, is
  // left out: 2^8.
  def creators = {
    val found = one("""
      case class E(b: Boolean) { val n: Boolean = h(b); def h(y: Boolean): Boolean = y; def other: Boolean = E(true).n }
      case class EA(b: Boolean) { val n: Boolean = h(b); def h(y: Boolean): Boolean = y; def other: Boolean = EA.apply(true).n }
      case class G(b: Boolean) { val n: Boolean = h(b); def h(y: Boolean): Boolean = y; def other: Boolean = copy(b = true).n }
      class P(val b: Boolean) { val n: Boolean = h(b); def h(y: Boolean): Boolean = y; def other: Boolean = P(true).n }
      case class Q(b: Boolean) { val n: Boolean = h(b); def h(y: Boolean): Boolean = y; def other(q: Q): Boolean = q.copy(b = true).n }
      case class K(b: Boolean) { val n: Boolean = h(b); def h(y: Boolean): Boolean = y; def other: Boolean = Other(true).b }
      case class Other(b: Boolean)
    """)
    List("E", "EA", "G", "P", "Q")
      .map(c => view(found(s"$c.h"), s"$c.other"))
      .reduce(_ and _)
      .and(found("K.h") === Count.Finite(256))
  }

  // `def other: Boolean = 5` is `conv(5)` (3.9.0 run: an implementation of conv returning other
  // overflows): other may re-enter conv — `?`, not 2^(2^33) (the true count is 2^(2^32)). A literal
  // of the result type (U), or at `Any` (V), inserts nothing: U's conv reads i and a free other —
  // 2^(2^33). V's `def other: Any` is an argument conv is given whose Any is its output, a top conv
  // cannot observe, one value (v1.md §2, arguments before the method; owner ruling 2026-12-21): conv
  // is a Boolean of i alone, 2^(2^32) (it was ω). An Int literal at Long may search: `?`.
  def literalSearch = {
    val found = one("""
      trait T { implicit def conv(i: Int): Boolean; def other: Boolean = 5 }
      trait U { implicit def conv(i: Int): Boolean; def other: Boolean = true }
      trait V { implicit def conv(i: Int): Boolean; def other: Any = 5 }
      trait W { implicit def conv(i: Int): Boolean; def other: Long = 5 }
    """)
    view(found("T.conv"), "T.other")
      .and(found("U.conv").render === "2^(2^33)")
      .and(found("V.conv").render === "2^(2^32)")
      .and(view(found("W.conv"), "W.other"))
  }

  // `summon[Boolean]` and an implicitly filled `using` clause may select g itself: other (T3) and
  // use (T4) may re-enter it — `?` (they read 4 and 2^8). Naming g is a definite view (T8: g is a
  // value, 2); with no sibling g is any Boolean, 2.
  def abstractGiven = {
    val found = one("""
      trait T3 { given g: Boolean; def other: Boolean = summon[Boolean] }
      trait T4 { given g: Boolean; def other(using b: Boolean): Boolean = b; def use: Boolean = other }
      abstract class A7 { given g: Boolean; def other: Boolean = implicitly[Boolean] }
      trait T8 { given g: Boolean; def other: Boolean = g }
      trait T0 { given g: Boolean }
    """)
    view(found("T3.g"), "T3.other")
      .and(view(found("T4.g"), "T4.use"))
      .and(view(found("A7.g"), "A7.other"))
      .and(found("T8.g") === Count.Finite(2))
      .and(found("T0.g") === Count.Finite(2))
  }

  // `other(using b: Boolean): Boolean = b` returns a value of its declared result type: nothing is
  // converted or searched, so other is free. g reads it — the functions of a Boolean => Boolean,
  // 16 — and use, passing g explicitly, is a definite view.
  def settledBody =
    one("""
      trait Xe { given g: Boolean; def other(using b: Boolean): Boolean = b; def use: Boolean = other(using g) }
    """)("Xe.g") === Count.Finite(16)

  // D.to: 0 without m, 2 with it (m(true), m(false)) — they disagree. E.to: 4 without m, and with
  // it bound m: Boolean => Int reaches Int — they disagree too. E3's m returns Unit: 4 either way;
  // agreeing bounds fix the count (4), but the rule decides only 0 and 1, a deliberately narrow
  // choice, so it stays `?`. Opt.to's upper reading binds andThen, whose record has an abstract
  // type member: refused, so the row is (its true count is 0, but the reading with andThen final
  // that says so is unsound: an open class's concrete members are capabilities, X5).
  def sandwichRefuses = {
    val found = one("""
      trait D[T] { def to(u: Unit): T; def m(b: Boolean): T = if b then to(()) else to(()) }
      trait E { def to(b: Boolean): Boolean; def m(b: Boolean): Int = if b then { val x = to(true); 0 } else 1 }
      trait E3 { def to(b: Boolean): Boolean; def m(b: Boolean): Unit = if b then { val x = to(true); () } else () }
      trait RC[T] { type Out; def compose(o: Opt[T], t: T): Out }
      abstract class Opt[T](secret: T) { def to(u: Unit): T; def andThen(using rc: RC[T]): rc.Out = rc.compose(this, secret) }
    """)
    view(found("D.to"), "D.m")
      .and(view(found("E.to"), "E.m"))
      .and(view(found("E3.to"), "E3.m"))
      .and(view(found("Opt.to"), "Opt.andThen"))
  }

  // dimap's anonymous Opt and Wrap read o built before their receiver: o is another value, never
  // the receiver, so o.to is a capability S => B, and B's only producer is o.to(f(r)) (o.to(s)):
  // 1. A by-name o (later) is evaluated where it is read and may be the receiver; a constructor
  // `val` (Field) is a member a subclass overrides with the receiver (FieldO); a member's own
  // parameter (Pick's other) may be the receiver: each keeps the reason.
  def builtBefore = {
    val found = one("""
      trait Opt[S, B] { def to(s: S): B }
      object Ops {
        def dimap[S, R, B](o: Opt[S, B], f: R => S): Opt[R, B] = new Opt[R, B] { def to(r: R): B = o.to(f(r)) }
        def later[S, R, B](o: => Opt[S, B], f: R => S): Opt[R, B] = new Opt[R, B] { def to(r: R): B = o.to(f(r)) }
      }
      class Wrap[S, B](o: Opt[S, B]) extends Opt[S, B] { def to(s: S): B = o.to(s) }
      class Field[S, B](val o: Opt[S, B]) extends Opt[S, B] { def to(s: S): B = o.to(s) }
      class FieldO[S, B](x: Opt[S, B]) extends Field[S, B](x) { override val o: Opt[S, B] = this }
      trait Pick[B] { def pick(b: B, other: Pick[B]): B }
      class P[B] extends Pick[B] { def pick(b: B, other: Pick[B]): B = other.pick(b, other) }
    """)
    def self(count: Count, member: String): Result =
      count must beLike {
        case Count.Unresolved(reasons) =>
          reasons must contain(
            s"capability record member may be the measured declaration on its receiver: $member"
          )
      }
    (found("Ops.dimap.<new#1>.to") === Count.Finite(1))
      .and(found("Wrap.to") === Count.Finite(1))
      .and(self(found("Ops.later.<new#1>.to"), "Opt.to"))
      .and(self(found("Field.to"), "Opt.to"))
      .and(self(found("P.pick"), "Pick.pick"))
  }

}
