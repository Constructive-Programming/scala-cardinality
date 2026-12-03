package cardinality.capacity

/** The tier rules both counting algebras share (docs/plans/omega-polynomials.md): a count is
  * `a·ε₀ + b·P + c·ω + n`, where `P` (printed `ωⁿ`) stands for every finite power of ω above one.
  * Each algebra keeps its own coefficients — `Size` a rounded `FinitePart`, `Card` an exact
  * `Natural` — and hands their operations in as a `Coefficients`; the tiers multiply here, once.
  *
  * Coordinates are indexed by tier, finite first: `Finite`, `Omega`, `Power`, `Epsilon`.
  */
private[cardinality] object Tiers {

  val Finite = 0
  val Omega = 1
  val Power = 2
  val Epsilon = 3
  val Count = 4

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
    def finite: C = coordinates(Finite)
    def omega: C = coordinates(Omega)
    def power: C = coordinates(Power)
    def epsilon: C = coordinates(Epsilon)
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
  def product(a: Int, b: Int): Int =
    if (a == Finite) b
    else if (b == Finite) a
    else if (a == Epsilon || b == Epsilon) Epsilon
    else Power

  /** The bilinear product: every pair of coefficients multiplies, and adds into its tier. */
  def times[C](a: IndexedSeq[C], b: IndexedSeq[C])(using c: Coefficients[C]): IndexedSeq[C] = {
    val out = Array.fill[Any](Count)(c.zero)
    for {
      i <- 0 until Count if !c.isZero(a(i))
      j <- 0 until Count if !c.isZero(b(j))
    } {
      val k = product(i, j)
      out(k) = c.add(out(k).asInstanceOf[C], c.mul(a(i), b(j)))
    }
    out.toIndexedSeq.map(_.asInstanceOf[C])
  }

  /** `a ^ k` for an exact `k ≥ 2`, by repeated squaring: a huge exponent costs its bit length. */
  def power[C](a: IndexedSeq[C], k: BigInt)(using c: Coefficients[C]): IndexedSeq[C] = {
    var result = unit[C]
    var base = a
    var rest = k
    while (rest > 0) {
      if (rest.testBit(0)) result = times(result, base)
      rest = rest >> 1
      if (rest > 0) base = times(base, base)
    }
    result
  }

  def unit[C](using c: Coefficients[C]): IndexedSeq[C] =
    IndexedSeq(c.one, c.zero, c.zero, c.zero)

  /** The tiers a power `a ^ k` holds for every exact `k ≥ 2`: those of `a²`. */
  def presentInPowers[C](a: IndexedSeq[C])(using c: Coefficients[C]): Set[Int] = {
    val square = times(a, a)
    (0 until Count).filterNot(i => c.isZero(square(i))).toSet
  }

  /** The highest tier with a coefficient, if any infinite one has. */
  def top[C](a: IndexedSeq[C])(using c: Coefficients[C]): Int =
    (Epsilon to Finite by -1).find(i => !c.isZero(a(i))).getOrElse(Finite)

  /** The tier a growing coordinate at `tier` reaches in the limit: `ω·tier` (finite to ω, ω to `P`;
    * `P` and `ε₀` keep theirs).
    */
  def above(tier: Int): Int = product(Omega, tier)

  /** The tier of a finite base `b ≥ 2` over an infinite exponent `e`. With `e = cω + n`,
    * `b^e = ω^c · b^n`: the ω tier for `c = 1`, `P` above; an exponent reaching `P` or `ε₀` gives
    * `ε₀`. So `b^(x + y) = b^x · b^y` holds over the tiers, as sum elimination multiplies the
    * functions out of each summand: `Boolean^(String | Vector[Int]) = ω · ω = P`. The caller
    * multiplies the unit by `b^n`.
    */
  def overInfinite[C](exponent: IndexedSeq[C])(using c: Coefficients[C]): Int =
    if (!c.isZero(exponent(Power)) || !c.isZero(exponent(Epsilon))) Epsilon
    else if (c.isOne(exponent(Omega))) Omega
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
    if (!c.isZero(a(Epsilon))) Unbounded
    else if (!c.isZero(a(Power))) powerDegree
    else if (!c.isZero(a(Omega))) 1
    else 0

  // The `ωⁿ` degree a summand brings: none below the tier.
  private def held[C](p: Poly[C])(using c: Coefficients[C]): Int =
    if (c.isZero(p.power)) MinPower else p.powerDegree

  /** The tier marker as a report prints it. */
  val Names: IndexedSeq[String] = IndexedSeq("", "ω", "ωⁿ", "ε₀")

}
