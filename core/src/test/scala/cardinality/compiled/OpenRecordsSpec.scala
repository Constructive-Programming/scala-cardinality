package cardinality.compiled

import cardinality.Compiled
import cardinality.capacity.Definition
import org.specs2.Specification

/** The stored side reads an open class or trait as the method side reads a capability record (v1.md
  * §2, closed world): any tuple of the members a subclass supplies, each a method's result raised
  * to its parameters (`OpenRecords`). Every expected count is derived in its comment.
  */
class OpenRecordsSpec extends Specification {

  def is = s2"""
  An open class holds any tuple of the members a subclass supplies
    abstract and overridden members, own and inherited     $members
    over type parameters, a formula                        $formulas
    a refinement fixes an abstract type member             $refinements
    a public constructor field is a member                    $state
    what the reading does not take is a reason             $reasons
  """

  private val text =
    """package records
      |
      |trait Empty
      |trait Flag { def on: Boolean }
      |trait Two { def a: Boolean; val b: Boolean; def c(x: Boolean): Boolean }
      |trait Base { def x: Boolean; def y: Boolean = !x }
      |trait Sub extends Base
      |trait Over { def x: Boolean = true }
      |final class OverImpl extends Over { override def x: Boolean = false }
      |trait Mutable { var n: Boolean }
      |trait Curried { def f(a: Boolean)(b: Boolean): Boolean }
      |final case class HoldsEmpty(e: Empty)
      |final case class HoldsFlag(f: Flag, b: Boolean)
      |final case class HoldsTwo(t: Two)
      |final case class HoldsSub(s: Sub)
      |final case class HoldsOver(o: Over)
      |final case class HoldsMutable(m: Mutable)
      |final case class HoldsCurried(c: Curried)
      |trait CanModifyP[S, T, A, B] {
      |  def modify(f: A => B): S => T
      |  def replace(b: B): S => T = modify(_ => b)
      |}
      |type CanModify[S, A] = CanModifyP[S, S, A, A]
      |final case class Ground(c: CanModify[Boolean, Boolean])
      |trait Poly { def id[X](x: X): X }
      |trait Typed { type T; def t: T }
      |trait Hidden { protected def h: Boolean }
      |abstract class Stateful(val n: Boolean) { def m: Boolean }
      |abstract class Plain(n: Boolean) { def m: Boolean = n }
      |final case class HoldsPoly(p: Poly)
      |final case class HoldsTyped(t: Typed)
      |final case class HoldsHidden(h: Hidden)
      |final case class HoldsStateful(s: Stateful)
      |final case class HoldsPlain(p: Plain)
      |trait Carrier { type X; def to(b: Boolean): X; def from(x: X): Boolean }
      |final case class Fixed(c: Carrier { type X = Boolean })
      |final class FixedGen[Xo](c: Carrier { type X = Xo })
      |type CarrierAux[X0] = Carrier { type X = X0 }
      |trait Sub2 extends Carrier
      |final case class FixedSub(s: Sub2 { type X = Unit })
      |""".stripMargin

  private lazy val rows = Compiled.report("Records.scala" -> text).definitions

  private def found(name: String): Definition = rows.filter(_.name == s"records.$name").head

  private def rendered(name: String): String = {
    val row = found(name)
    if (row.unbound.isEmpty) row.size.fold("-")(_.render) else Definition.reasons(row)
  }

  // - `Empty` has no member: one value. `Flag` is its `on`, 2, beside a Boolean: 4.
  // - `Two` is `a` (2), `b` (2) and `c` (2^2 = 4): 16.
  // - `Sub` inherits the abstract `x` (2); `y` is concrete and nothing overrides it: 2.
  // - `Over`'s `x` is concrete, but `OverImpl` overrides it, so it varies: 2.
  // - `Mutable`'s `var n` is read as a `val` (its setter observes nothing): 2.
  // - `Curried`'s `f` takes two Booleans to a Boolean: 2^(2 × 2) = 16.
  // - `CanModify[Boolean, Boolean]` is `modify`, (Boolean => Boolean) => (Boolean => Boolean):
  //   (2^2)^(2^2) = 4^4 = 256, printed as the stored side prints it, `≤2^8`; `replace` is concrete
  //   and nothing overrides it.
  private def members =
    List("HoldsEmpty", "HoldsFlag", "HoldsTwo", "HoldsSub", "HoldsOver", "HoldsMutable")
      .++(List("HoldsCurried", "Ground"))
      .map(name => name -> rendered(name)) === List(
      "HoldsEmpty" -> "1",
      "HoldsFlag" -> "4",
      "HoldsTwo" -> "16",
      "HoldsSub" -> "2",
      "HoldsOver" -> "2",
      "HoldsMutable" -> "2",
      "HoldsCurried" -> "16",
      "Ground" -> "≤2^8"
    )

  // `CanModify[S, A]` is `modify: (A => A) => S => S`, (|S|^|S|)^(|A|^|A|).
  private def formulas = found("CanModify").formula must beSome("(|S|^|S|)^(|A|^|A|)")

  // `Carrier { type X = Boolean }` is `to: Boolean => Boolean` and `from: Boolean => Boolean`,
  // 2^2 × 2^2 = 16. Over `Xo`: `to` is |Xo|^2 and `from` 2^|Xo|, printed `from` first; `CarrierAux[X0]` is the same in
  // `X0`. `Sub2` inherits `X`, set to `Unit`: `to` is 1^2, `from` 2^1, 2.
  private def refinements =
    (List("Fixed", "FixedSub").map(rendered) === List("16", "2"))
      .and(found("FixedGen").formula must beSome("2^|Xo|·|Xo|^2"))
      .and(found("CarrierAux").formula must beSome("2^|X0|·|X0|^2"))

  // Each is a trait the model counts and this reading does not take yet, so each reason carries
  // the front end's not-read-yet prefix (CMB-4); the rows stay `?`, no count changes.
  private def reasons = List("HoldsPoly", "HoldsTyped", "HoldsHidden", "HoldsPlain")
    .map(rendered) === List(
    s"unresolved: $later: open class with a polymorphic member: Poly.id",
    s"unresolved: $later: open class with an abstract type member: Typed.T",
    s"unresolved: $later: open class with a member hidden at a use site: Hidden.h",
    s"unresolved: $later: open class with constructor parameters: records.Plain"
  )

  // `Stateful` shows the field `n` and the member `m`, which a subclass supplies: 2 × 2.
  private def state = rendered("HoldsStateful") === "4"

  private val later = TastyFrontEnd.Uncovered

}
