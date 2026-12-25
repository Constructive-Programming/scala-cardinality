package cardinality.capacity

/** A tier of a count, lowest first, as a report prints it: finite, `ω`, every finite power of ω
  * above one (`ωⁿ`), and `ε₀`.
  */
enum Tier(val name: String) {
  case Finite extends Tier("")
  case Omega extends Tier("ω")
  case Power extends Tier("ωⁿ")
  case Epsilon extends Tier("ε₀")

  /** This tier's coordinate, of a count's in the tiers' order. */
  def of[C](coordinates: IndexedSeq[C]): C = coordinates(ordinal)
}

object Tier {
  given Ordering[Tier] = Ordering.by(_.ordinal)

  val rising: IndexedSeq[Tier] = values.toIndexedSeq
  val falling: List[Tier] = values.toList.reverse

  /** The infinite tiers, highest first. */
  val infinite: List[Tier] = falling.init
}

/** The tier rules both counting algebras share (docs/plans/omega-polynomials.md): a count is
  * `a·ε₀ + b·P + c·ω + n`, where `P` (printed `ωⁿ`) stands for every finite power of ω above one.
  * Each algebra keeps its own coefficients — `Size` a rounded `FinitePart`, `Card` an exact
  * `Natural` — and hands their operations in as a `Coefficients`; the tiers multiply here, once.
  *
  * Coordinates are in the order of the tiers (`Tier.of`), finite first.
  */
private[cardinality] object Tiers {
  import Tier.*

  /** What a carrier's coefficients do: the semiring the bilinear product runs over. */
  trait Coefficients[C] {
    def isZero(a: C): Boolean = a == zero
    def isOne(a: C): Boolean = a == one
    def add(a: C, b: C): C
    def mul(a: C, b: C): C
    def zero: C
    def one: C
  }

  /** A count over the tiers, in either algebra: a coefficient at each, and the most factors of ω in
    * any term the `ωⁿ` one stands for.
    */
  trait Tiered[C] {
    def epsilon: C
    def power: C
    def omega: C
    def finite: C
    def powerDegree: Int

    /** The coordinates, finite first. */
    def coordinates: IndexedSeq[C] = IndexedSeq(finite, omega, power, epsilon)

    /** A contribution at the ω, `ωⁿ` or ε₀ tier. */
    def hasInfinite(using c: Coefficients[C]): Boolean =
      !(c.isZero(omega) && c.isZero(power) && c.isZero(epsilon))

    /** No values at all. */
    def isZero(using c: Coefficients[C]): Boolean = c.isZero(finite) && !hasInfinite

    /** Exactly one value. */
    def isOne(using c: Coefficients[C]): Boolean = c.isOne(finite) && !hasInfinite

    /** The highest tier with a coefficient, if any infinite one has. */
    def top(using c: Coefficients[C]): Tier =
      Tier.falling.find(i => !c.isZero(i.of(coordinates))).getOrElse(Finite)

    /** The nonzero terms, highest tier first and `finite` last, joined; empty at zero. */
    def terms(finite: String)(term: (C, String) => String): String =
      Tier.infinite
        .map(i => term(i.of(coordinates), i.name))
        .:+(finite)
        .filter(_.nonEmpty)
        .mkString(" + ")

    /** The most factors of ω in any term: 0 for a finite count, 1 at the ω tier, `powerDegree` at
      * `ωⁿ`, unbounded at ε₀.
      */
    def degree(using c: Coefficients[C]): Int =
      if (!c.isZero(epsilon)) Unbounded
      else if (!c.isZero(power)) powerDegree
      else if (!c.isZero(omega)) 1
      else 0

  }

  /** An algebra of such counts: how they are built and combined. */
  trait Algebra[V <: Tiered[C], C](using val coefficients: Coefficients[C]) {

    /** A count from its tier polynomial. */
    def of(p: Poly[C]): V
    def plus(a: V, b: V): V
    def times(a: V, b: V): V
    def pow(base: V, exponent: V): V

    /** `value`, built from `from`, keeping what the algebra marks on `from` beside its coordinates
      * (a size's upper-bound mark, `Size.bounds`).
      */
    def keep(@scala.annotation.unused from: V, value: V): V = value

    /** A count from its coordinates, finite first, its `ωⁿ` term of degree `powerDegree`. */
    def of(coordinates: IndexedSeq[C], powerDegree: Int = MinPower): V =
      of(Poly(coordinates, powerDegree))

    /** One unit of a tier; at `ωⁿ`, of the given degree. */
    def unit(tier: Tier, powerDegree: Int = MinPower): V = of(Tiers.unit(tier), powerDegree)

    lazy val zero: V = of(Tier.rising.map(_ => coefficients.zero))
    lazy val one: V = unit(Finite)
  }

  /** A count over the tiers as its coordinates, finite first. */
  final case class Poly[C](override val coordinates: IndexedSeq[C], powerDegree: Int)
      extends Tiered[C] {
    def finite: C = Finite.of(coordinates)
    def omega: C = Omega.of(coordinates)
    def power: C = Power.of(coordinates)
    def epsilon: C = Epsilon.of(coordinates)
    def held: Int = powerDegree.max(MinPower)
  }

  /** Componentwise addition, the larger `ωⁿ` degree. */
  def added[C](a: Tiered[C], b: Tiered[C])(using c: Coefficients[C]): Poly[C] =
    Poly(
      a.coordinates.zip(b.coordinates).map(c.add),
      held(a).max(held(b))
    )

  /** The bilinear product, its `ωⁿ` degree the most factors of ω two meeting terms hold. */
  def multiplied[C](left: Tiered[C], right: Tiered[C])(using c: Coefficients[C]): Poly[C] = {
    def degrees(p: Tiered[C]) =
      IndexedSeq(0, 1, p.powerDegree, Unbounded).zip(p.coordinates).collect {
        case (deg, k) if !c.isZero(k) => deg
      }
    val sums = for {
      x <- degrees(left)
      y <- degrees(right)
      d = saturated(BigInt(x) + y)
      if d >= MinPower && d < Unbounded
    } yield d
    Poly(times(left.coordinates, right.coordinates), sums.maxOption.getOrElse(MinPower))
  }

  /** `a ^ k` for an exact `k ≥ 2`, each degree k times as large. */
  def raised[C](a: Tiered[C], k: BigInt)(using Coefficients[C]): Poly[C] =
    Poly(power(a.coordinates, k), saturated(BigInt(a.degree) * k))

  /** One tier's term with an exact coefficient: nothing at zero, the tier alone at one. */
  def term(n: BigInt, tier: String): String =
    if (n == 0) "" else if (n == 1) tier else s"$n$tier"

  /** The tier of a product of two tiers: one is the identity, `ε₀` absorbs every infinite tier, and
    * any other two infinite tiers make a finite power above one, `P`.
    */
  def product(a: Tier, b: Tier): Tier =
    if (a == Finite) b
    else if (b == Finite) a
    else if (a == Epsilon || b == Epsilon) Epsilon
    else Power

  /** The bilinear product: every pair of coefficients multiplies, and adds into its tier. */
  def times[C](a: IndexedSeq[C], b: IndexedSeq[C])(using c: Coefficients[C]): IndexedSeq[C] = {
    val out = Array.fill[Any](Tier.rising.size)(c.zero)
    for {
      i <- Tier.rising if !c.isZero(i.of(a))
      j <- Tier.rising if !c.isZero(j.of(b))
    } {
      val k = product(i, j).ordinal
      out(k) = c.add(out(k).asInstanceOf[C], c.mul(i.of(a), j.of(b)))
    }
    out.toIndexedSeq.map(_.asInstanceOf[C])
  }

  /** `a ^ k` for an exact `k ≥ 2`, by repeated squaring: a huge exponent costs its bit length. */
  def power[C](a: IndexedSeq[C], k: BigInt)(using c: Coefficients[C]): IndexedSeq[C] = {
    var result = unit(Finite)
    var base = a
    var rest = k
    while (rest > 0) {
      if (rest.testBit(0)) result = times(result, base)
      rest = rest >> 1
      if (rest > 0) base = times(base, base)
    }
    result
  }

  /** One unit of a tier. */
  def unit[C](tier: Tier)(using c: Coefficients[C]): IndexedSeq[C] =
    Tier.rising.map(i => if (i == tier) c.one else c.zero)

  /** The tiers a power `a ^ k` holds for every exact `k ≥ 2`: those of `a²`. */
  def presentInPowers[C](a: IndexedSeq[C])(using c: Coefficients[C]): Set[Tier] = {
    val square = times(a, a)
    Tier.rising.filterNot(i => c.isZero(i.of(square))).toSet
  }

  /** The tier a growing coordinate at `tier` reaches in the limit: `ω·tier` (finite to ω, ω to `P`;
    * `P` and `ε₀` keep theirs).
    */
  def above(tier: Tier): Tier = product(Omega, tier)

  /** The tier of a finite base `b ≥ 2` over an infinite exponent `e`. With `e = cω + n`,
    * `b^e = ω^c · b^n`: the ω tier for `c = 1`, `P` above; an exponent reaching `P` or `ε₀` gives
    * `ε₀`. So `b^(x + y) = b^x · b^y` holds over the tiers, as sum elimination multiplies the
    * functions out of each summand: `Boolean^(String | Vector[Int]) = ω · ω = P`. The caller
    * multiplies the unit by `b^n`.
    */
  def overInfinite[C](exponent: IndexedSeq[C])(using c: Coefficients[C]): Tier =
    if (!c.isZero(Power.of(exponent)) || !c.isZero(Epsilon.of(exponent))) Epsilon
    else if (c.isOne(Omega.of(exponent))) Omega
    else Power

  /** The least `ωⁿ` degree, `ω²`. */
  val MinPower = 2

  /** The degree of the ε₀ tier, and the saturation of every other. */
  val Unbounded: Int = Int.MaxValue

  def saturated(degree: BigInt): Int = degree.min(BigInt(Unbounded)).toInt

  // The `ωⁿ` degree a summand brings: none below the tier.
  private def held[C](p: Tiered[C])(using c: Coefficients[C]): Int =
    if (c.isZero(p.power)) MinPower else p.powerDegree

}
