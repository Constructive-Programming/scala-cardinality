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
    def isZero(a: C): Boolean
    def isOne(a: C): Boolean
    def add(a: C, b: C): C
    def mul(a: C, b: C): C
    def zero: C
    def one: C
  }

  /** A count over the tiers: its coordinates, finite first, and its `ωⁿ` term's degree. */
  final case class Poly[C](coordinates: IndexedSeq[C], powerDegree: Int) {
    def finite: C = Finite.of(coordinates)
    def omega: C = Omega.of(coordinates)
    def power: C = Power.of(coordinates)
    def epsilon: C = Epsilon.of(coordinates)
    def held: Int = powerDegree.max(MinPower)
  }

  /** Componentwise addition, the larger `ωⁿ` degree. */
  def added[C](a: Poly[C], b: Poly[C])(using c: Coefficients[C]): Poly[C] =
    Poly(
      a.coordinates.zip(b.coordinates).map(c.add),
      held(a).max(held(b))
    )

  /** The bilinear product, its `ωⁿ` degree the most factors of ω two meeting terms hold. */
  def multiplied[C](left: Poly[C], right: Poly[C])(using c: Coefficients[C]): Poly[C] = {
    def degrees(p: Poly[C]) =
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
  def raised[C](a: Poly[C], k: BigInt)(using Coefficients[C]): Poly[C] =
    Poly(power(a.coordinates, k), saturated(BigInt(degree(a.coordinates, a.powerDegree)) * k))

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

  /** The highest tier with a coefficient, if any infinite one has. */
  def top[C](a: IndexedSeq[C])(using c: Coefficients[C]): Tier =
    Tier.falling.find(i => !c.isZero(i.of(a))).getOrElse(Finite)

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

  /** The most factors of ω in any term: 0 for a finite count, 1 at the ω tier, `powerDegree` at
    * `ωⁿ`, unbounded at ε₀.
    */
  def degree[C](a: IndexedSeq[C], powerDegree: Int)(using c: Coefficients[C]): Int =
    if (!c.isZero(Epsilon.of(a))) Unbounded
    else if (!c.isZero(Power.of(a))) powerDegree
    else if (!c.isZero(Omega.of(a))) 1
    else 0

  // The `ωⁿ` degree a summand brings: none below the tier.
  private def held[C](p: Poly[C])(using c: Coefficients[C]): Int =
    if (c.isZero(p.power)) MinPower else p.powerDegree

}
