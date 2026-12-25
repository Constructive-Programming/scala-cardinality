package cardinality

import cardinality.EstimatesSpec.{counts, estimate}
import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.Inhabitation.Count
import cardinality.analysis.inhabitation.Natural
import cardinality.capacity.{Definition, Size}
import org.specs2.Specification

/** The estimates of the values a class or a sealed family holds, on the stored side and where a
  * method reads one, as `EstimatesSpec` pins those of methods.
  */
class StoredEstimatesSpec extends Specification with cardinality.Tables {

  def is = s2"""
  The values of a class or a family the exact reading refuses are a marked estimate
    a parameter without `val` of a case is read as public         $hiddenParameter
    a record its factories build over a type parameter is its fields $factoryRecord
    a family with an anonymous subclass is its named cases        $namedCases
    a family no named class extends is its members                $unnamedFamily
    a receiver of such a family is its members                    $unnamedReceiver
    a constructor stores such a family's members                  $anonymousFamily
    an anonymous class below a concrete subtype is left out       $grownSubtype
    and so on the stored side                                     $unnamedStored
    one value where its members are not read                      $unnamedUnread
    a stored builder with no known bound builds its fields          $unboundBuilder
    a class with no builder holds its observed fields, stored      $unbuilt
    a parameter passed to a parent is read as observed             $toParent
    a generic recursive position is read one level deep           $recursivePosition
    a class in the domain of a function it takes is one value      $negative
    a count too wide to materialize is a marked upper bound        $pastWidth
    a number the symbolic form cannot hold is rounded down         $rounded
  """

  // `Un`'s constructor is private: its values are what `Un.apply` and `into` build, over the
  // field `embed: B => T`, which names type parameters, so no closed space bounds them. Read as its
  // field, as a public constructor would build it: the goal `Un[T, D]` is a `D => T`, and
  // `d => f(o.embed(d))` is the one such function, 1, an upper bound (exactly 1: `Un(…)` and
  // `o.into(f)` build that value).
  def factoryRecord =
    counts("""package e
      |final class Un[T, B] private (val embed: B => T) { def into[U](g: T => U): Un[U, B] = new Un(b => g(embed(b))) }
      |object Un { def apply[T, B](f: B => T): Un[T, B] = new Un(f) }
      |object U { def re[T, B, D](o: Un[B, D], f: B => T): Un[T, D] = ??? }
      |""".stripMargin)("e.U.re") === estimate(
      Count.Finite(1),
      "an upper bound, a record its factories build read as its fields: e.Un"
    )

  // `H(b)` keeps `b` from the site, and `twice` reads it there: read as a field, `S` is `H`'s 2
  // values or `K`, 3, and a Boolean of it Boolean^3 = 8, an upper bound (a member may read `b`
  // without telling every value apart). Exact here: `twice` shows `b`, so 8. With no member reading
  // `b`, `H` is one value and `f` exactly 2^2 = 4 (owner ruling 2026-12-21, PureCodeSpec).
  def hiddenParameter =
    counts("""package e
      |sealed trait S
      |final class H(b: Boolean) extends S { def twice: (Boolean, Boolean) = (b, b) }
      |case object K extends S
      |object U { def f(s: S): Boolean = ??? }
      |""".stripMargin)("e.U.f") === estimate(
      Count.Finite(8),
      "an upper bound, the fields of a case read as public: e.H"
    )

  // `F`'s file builds an anonymous `F`: the named `G` alone, 2 values, and a Boolean of it
  // Boolean^2 = 4, a lower bound.
  def namedCases =
    counts("""package e
      |sealed trait F
      |final case class G(b: Boolean) extends F
      |object Mk { val any: F = new F {} }
      |object U { def f(x: F): Boolean = ??? }
      |""".stripMargin)("e.U.f") === estimate(
      Count.Finite(4),
      "a lower bound, the named cases of a sealed family: F"
    )

  // `Foc`'s instances are anonymous: a value is its `read`, `Int => A`. `n` is any of 2^32 Ints;
  // the only `A`s are `focus.read(i)`, so the stored `read` picks one of 2^32 Ints to read at for
  // each of 2^32: 2^32 × (2^32)^(2^32) = 2^(32 + 2^37).
  def anonymousFamily =
    counts("""package e
      |sealed abstract class Foc[A] { def read(i: Int): A }
      |object Foc { def typed[A](f: Int => A): Foc[A] = new Foc[A] { def read(i: Int): A = f(i) } }
      |final class P[A](val n: Int, focus: Foc[A]) { def get(i: Int): A = focus.read(i) }
      |""".stripMargin)("e.P.<init>").render === "~2^137438953504"

  // Two values each, the Boolean member or parameter.
  def unnamedStored =
    List("Flag", "Held", "Top").map(n => stored(unnamed.stripMargin)(s"e.$n")) ===
      List("Flag", "Held", "Mid").map(name =>
        "~2" -> List(
          s"a guess, the members of a sealed family whose instances are all anonymous or local: $name"
        )
      )

  // A type parameter of a member's own is not read on the stored side, nor what `n` shows: some
  // anonymous class builds a value of each, so each is one value or more.
  def unnamedUnread = {
    val rows = stored("""package e
      |sealed trait Poly { def id[A](a: A): A }
      |object Poly { val any: Poly = new Poly { def id[A](a: A): A = a } }
      |sealed abstract class Plain(n: Boolean) { def m: Boolean = n }
      |object Plain { val any: Plain = new Plain(true) {} }
      |final case class Both(p: Poly, q: Plain, b: Boolean)
      |""".stripMargin)
    def one(name: String) =
      s"a lower bound, one value of a sealed family no named class extends: $name"
    List("Poly", "Plain", "Both").map(n => rows(s"e.$n")) ===
      List(
        "~1" -> List(one("Poly")),
        "~1" -> List(one("Plain")),
        "~2" -> List(one("Poly"), one("Plain"))
      )
  }

  // `Buf`'s constructor is private; `make` builds it from an Int and `next` from a `Buf` it is
  // called on, a builder with no known bound. Every builder builds at most the fields' space,
  // `(Int, Boolean)`, 2^32 × 2 = 2^33, an upper bound (exactly, `make` reaches every `n` and
  // `next` flips `b`: 2^33 too). Exactly, the stored row refuses.
  def unboundBuilder = stored(
    """package e
      |final class Buf private (val n: Int, val b: Boolean) {
      |  def next: Buf = new Buf(n, !b)
      |}
      |object Buf { def make(n: Int): Buf = new Buf(n, false) }
      |""".stripMargin
  )("e.Buf") === ("~≤2^33" -> List(
    "an upper bound, a builder with no known bound read as building its fields: e.Buf"
  ))

  // The size and the estimate reasons of each definitions row.
  private def stored(code: String): Map[String, (String, List[String])] =
    Estimates
      .estimating(Compiled.report("E.scala" -> code))
      .definitionRows
      // A companion object shares its class's name.
      .filter(_.definition.kind != Definition.Kind.Object)
      .map(row => row.definition.name -> (row.size -> row.definition.estimated))
      .toMap

  // Nothing builds `Lone`, whose site may tell values apart by `a` alone: at most 2 values. A
  // class holding one is at most 2 too.
  def unbuilt = {
    val found = stored("""package e
      |final class Lone private (val a: Boolean, b: Boolean)
      |final class Holder(val l: Lone)
      |""".stripMargin)
    val why = List("an upper bound, the observed fields' space with no builder at the site: e.Lone")
    table(found)(("~2" -> why) -> "e.Lone e.Holder")
  }

  // `Kid` shows `n` through its parent's `name`, and `c`: 4 values, which `make` builds. `Mute`'s
  // parent shows nothing: it has the 2 values of `c`, and 4 bounds them from above. A `Boolean`
  // of a `Kid` is one of 2^4. `Sole` has no builder: at most `n` and `c`, 4 values, so 2^4 too.
  def toParent = {
    val code = """package e
      |sealed abstract class Named(val name: Boolean)
      |final class Kid private (n: Boolean, val c: Boolean) extends Named(n)
      |object Kid { def make(n: Boolean, c: Boolean): Kid = new Kid(n, c) }
      |final class Sole private (n: Boolean, val c: Boolean, d: Boolean) extends Named(n)
      |sealed abstract class Quiet(quiet: Boolean)
      |final class Mute private (n: Boolean, val c: Boolean) extends Quiet(n)
      |object Mute { def make(n: Boolean, c: Boolean): Mute = new Mute(n, c) }
      |object T {
      |  def kid(k: Kid): Boolean = ???
      |  def sole(s: Sole): Boolean = ???
      |}
      |""".stripMargin
    val passed = "an upper bound, a parameter passed to a parent read as observed: "
    val sizes = stored(code)
    val found = counts(code)
    table(sizes)(
      ("~4" -> List(passed + "e.Kid")) -> "e.Kid",
      ("~4" -> List(passed + "e.Mute")) -> "e.Mute"
    ).and(
      counted(found)(
        estimate(Count.Finite(16), passed + "e.Kid") -> "e.T.kid",
        estimate(
          Count.Finite(16),
          "an upper bound, the observed fields' space with no builder at the site: e.Sole"
        ) -> "e.T.sole"
      )
    )
  }

  // The size algebra has no size for a recursion over a type parameter, so a constructor's position
  // of one is read as a method's input is: `Tree[A]` one level deep is A + 1 (`Leaf(a)`, or a
  // `Node` of two values read as one), a mixed sum: an optional A times an optional `Node`.
  // `One`: from the one `t`, an A or none is 2 at an A and 1 at none, 2; times 2 is 4. `Node`: each
  // position is 3 at two supplied As, 2 at one (twice) and 1 at none, 12, times 2: 24^2 = 576.
  // `Wide`: the four objects are optional apart, 2^4, beside the optional A, 2, and Boolean, 3: 96,
  // above the 7 values at an A (the objects read as 1 each gave 6).
  def recursivePosition = {
    val found = counts("""package e
      |sealed trait Tree[A]
      |final case class Leaf[A](a: A) extends Tree[A]
      |final case class Node[A](l: Tree[A], r: Tree[A]) extends Tree[A]
      |final class One[A](t: Tree[A])
      |sealed trait Sort[A]
      |case class Has[A](a: A) extends Sort[A]
      |case class Flag[A](b: Boolean) extends Sort[A]
      |case class N[A]() extends Sort[A]
      |case class E[A]() extends Sort[A]
      |case class S[A]() extends Sort[A]
      |case class W[A]() extends Sort[A]
      |final class Wide[A](s: Sort[A])
      |""".stripMargin)
    val level = "a recursive occurrence read as one value: e.Tree"
    def split(name: String) =
      s"an upper bound, a sum read as the product of its alternatives: $name"
    counted(found)(
      estimate(Count.Finite(4), level, split("t")) -> "e.One.<init>",
      estimate(Count.Finite(576), level, split("l"), split("r")) -> "e.Node.<init>",
      estimate(Count.Finite(96), split("s")) -> "e.Wide.<init>"
    )
  }

  // A recursion through a function's domain has no least fixed point. The class whose equation
  // takes the function reads the class in its domain as one value, a guess:
  // - `M`: Boolean^1 = 2. `R`: 2 * (1 + 1) = 4, its own occurrence one value in `next` too.
  // - `P`: Boolean^1 * 2 = 4, and `Q`, which holds a `P`, 4.
  def negative = {
    val found = stored("""package e
      |final class M(val f: M => Boolean)
      |final class R(val f: R => Boolean, val next: Option[R])
      |final class P(val q: Q => Boolean, val b: Boolean)
      |final class Q(val p: P)
      |""".stripMargin)
    def why(name: String) =
      List(s"a class in the domain of a function it takes read as one value: $name")
    table(found)(
      ("~2" -> why("e.M")) -> "e.M",
      ("~4" -> why("e.R")) -> "e.R",
      ("~4" -> why("e.P")) -> "e.P e.Q"
    )
  }

  // `Option[String]` holds ω + 1 values, so `two` is (ω + 1)^N at N = 2^32: Σ C(N, k)·ω^k, which is
  // (2^N − N − 1)·ωⁿ + N·ω + 1. The first coefficient is odd and 2^32 bits wide, which no form
  // holds: each product on the way is rounded down to a power of two, at most the exact one.
  // `half`, at N = 2^16, fits and stays exact. `Big` holds 2^(2^37)·ε₀ values: the size algebra has
  // no such coefficient, and one unit of ε₀ is a lower bound.
  def rounded = {
    val found = counts("""package e
      |final class Big(f: Int => Int, s: List[String])
      |object T {
      |  def two(a: Int): Option[String] = ???
      |  def half(a: Short): Option[String] = ???
      |}
      |""".stripMargin)
    (found("e.T.two").render === "~(2^537018368)·ωⁿ + 4294967296ω + 1")
      .and(found("e.T.two") must beLike {
        case Count.Estimate(_, reasons) =>
          reasons === List("a lower bound, a number the symbolic form cannot hold rounded down")
      })
      .and(found("e.T.half") must beLike {
        case Count.Infinite(card) =>
          card.coordinates.take(2) === Vector(Natural.One, Natural(BigInt(1) << 16))
      })
      .and(found("e.Big.<init>") must beLike {
        case Count.Estimate(count, reasons) =>
          (count.render === "ε₀").and(
            reasons === List(
              "a lower bound, a coefficient too wide for the size algebra read as one"
            )
          )
      })
  }

  // A count the size algebra cannot materialize reads as the tier above it, an upper bound
  // (`Size.bounds`, owner ruling 2026-12-21). `Int => Int` holds 2^(2^37) values, so
  // `(Int => Int) => Boolean` holds 2^(2^(2^37)), finite: `~ω`, an upper bound (it printed an
  // unmarked ω). `Either[String, Int => Int] => Int` is Int^ω · Int^(2^(2^37)), c·ω with a finite
  // c past the width: `~ωⁿ`, an upper bound. `(Int => Int) => Option[String => String]` is
  // (ε₀ + 1)^(2^(2^37)), a coefficient past the width at ε₀, above which no tier is: no upper
  // bound, so `?` here too. Exactly, all three rows refuse (StoredValueSoundnessSpec.pastWidth).
  def pastWidth = {
    val rows = Estimates.estimating(
      Compiled.report(
        "E.scala" -> (
          "package e\ntype Narrow = (Int => Int) => Boolean\n" +
            "type Wide = Either[String, Int => Int] => Int\n" +
            "type Endless = (Int => Int) => Option[String => String]"
        )
      )
    )
    def row(name: String) = rows.definitionRows.find(_.definition.name == name).get
    (row("e.Narrow").size === "~ω")
      .and(row("e.Narrow").definition.estimated === List(Size.PastWidth))
      .and(row("e.Wide").size === "~ωⁿ")
      .and(row("e.Wide").definition.estimated === List(Size.PastCoefficient))
      .and(row("e.Endless").size === "?")
      .and(row("e.Endless").definition.unbound.map(_.render) === List(Size.NoBound))
  }

  // No class but anonymous ones extends `Flag`, `Held` and `Mid`, so each is any tuple of its
  // members, as a template that is not sealed is: 2 values, and 2^2 Booleans of one. `Mid` is the
  // only case of `Top`. The exact count is the same where the anonymous instances take every value.
  def unnamedFamily = {
    val rows = counts(s"""$unnamed
      |object U {
      |  def flag(x: Flag): Boolean = ???
      |  def held(x: Held): Boolean = ???
      |  def top(x: Top): Boolean = ???
      |  def make(b: Boolean): Flag = ???
      |}
      |""".stripMargin)
    def members(name: String) =
      s"a guess, the members of a sealed family whose instances are all anonymous or local: $name"
    List("flag", "held", "top", "make")
      .map(n => rows(s"e.U.$n")) === List("Flag", "Held", "Mid", "Flag")
      .map(name => estimate(Count.Finite(4), members(name)))
  }

  private val unnamed = """package e
      |sealed trait Flag { def f: Boolean; def pick(b: Boolean): Boolean = ??? }
      |object Flag { def of(b: Boolean): Flag = new Flag { def f: Boolean = b } }
      |sealed abstract class Held(val n: Boolean)
      |object Held { def of(b: Boolean): Held = new Held(b) {} }
      |sealed trait Top { def f: Boolean }
      |trait Mid extends Top
      |object Mid { def of(b: Boolean): Mid = new Mid { def f: Boolean = b } }"""

  // `pick` reads `f` and `b`: 2^4 = 16.
  def unnamedReceiver =
    counts(unnamed.stripMargin)("e.Flag.pick") === estimate(
      Count.Finite(16),
      "a guess, the receiver's members read, not which case of its sealed family it is: Flag"
    )

  // `Variant`'s own 2 values, without the one the anonymous class adds: 2^2, and 2 stored.
  def grownSubtype = {
    val code = """package e
      |sealed trait Shape
      |class Variant(val b: Boolean) extends Shape
      |object Variant { val one = new Variant(true) { def c: Int = 1 } }
      |object U { def side(s: Shape): Boolean = ??? }
      |""".stripMargin
    def named(level: String) = s"a lower bound, the named cases of a sealed family: $level"
    (counts(code)("e.U.side") === estimate(Count.Finite(4), named("Variant")))
      .and(stored(code)("e.Shape") === ("~2" -> List(named("Variant"))))
  }

}
