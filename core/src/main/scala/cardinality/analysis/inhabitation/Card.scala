package cardinality.analysis.inhabitation

import cardinality.capacity.{FinitePart, Kleene, Size, Tiers}

/** A count the solver carries: `a·ε₀ + b·ωⁿ + c·ω + n` with exact `Natural` coefficients
  * (docs/plans/omega-polynomials.md). The tiers multiply as `Tiers` says, bilinearly, and a finite
  * power multiplies out by repeated squaring; a coefficient past `Natural`'s representation budget
  * throws `Natural.Exceeded`, which the solver reports as `?`. Unlike `Size`, nothing rounds.
  * `powerDegree` is the `ωⁿ` term's degree, outside equality, as `Size`'s.
  */
final case class Card(epsilon: Natural, power: Natural, omega: Natural, finite: Natural)(
    val powerDegree: Int = Tiers.MinPower
) {

  import Card.given

  def isZero: Boolean = this == Card.zero

  def isOne: Boolean = this == Card.one

  /** No contribution at an infinite tier. */
  def isFinite: Boolean = omega == Natural.Zero && power == Natural.Zero && epsilon == Natural.Zero

  /** The coordinates and the `ωⁿ` degree, as `Tiers` reads them. */
  def poly: Tiers.Poly[Natural] = Tiers.Poly(coordinates, powerDegree)

  /** The coordinates, finite first (`Tiers` indexes them). */
  def coordinates: IndexedSeq[Natural] = IndexedSeq(finite, omega, power, epsilon)

  /** The size a word-sized literal card stands for; an infinite or symbolic value has none. */
  def literalSize: Option[Size] = this match {
    case Card.Exact(Natural.Lit(value)) => Some(Size.finite(FinitePart.exact(value)))
    case _                              => None
  }

  /** The most factors of ω in any term (`Tiers.degree`). */
  def degree: Int = Tiers.degree(coordinates, powerDegree)

  def +(other: Card): Card = Card.of(Tiers.added(poly, other.poly))

  def *(other: Card): Card =
    if (isZero || other.isZero) Card.zero
    else if (isOne) other
    else if (other.isOne) this
    else Card.of(Tiers.multiplied(poly, other.poly))

  /** `this ^ exponent`: a finite base over an infinite exponent is `Tiers.overInfinite`'s tier
    * times the base to the exponent's finite part, an infinite base over one is ε₀, and an infinite
    * base over a finite exponent multiplies out. A symbolic exponent is wider than any literal, so
    * its powers are past the budget.
    */
  def ^(exponent: Card): Card =
    if (exponent.isZero) Card.one
    else if (fixedUnder(exponent)) this
    else if (!exponent.isFinite) overInfinite(exponent)
    else if (isFinite) Card.Exact(finite ^ exponent.finite)
    else
      exponent.finite match {
        case Natural.Lit(k) => Card.of(Tiers.raised(poly, k))
        case _              => throw new Natural.Exceeded(Natural.Breach.Literal)
      }

  // 0 and 1 are their own powers, and so is every count to the first.
  private def fixedUnder(exponent: Card): Boolean = isZero || isOne || exponent.isOne

  // This count over an infinite exponent: ε₀ from an infinite base, else the exponent's tier.
  private def overInfinite(exponent: Card): Card =
    if (!isFinite) Card.Epsilon
    else
      Tiers.overInfinite(exponent.coordinates) match {
        case Tiers.Epsilon => Card.Epsilon
        case tier          =>
          Card.Exact(finite ^ exponent.finite) * Card.unit(tier, Card.atMost(exponent.omega))
      }

  /** This count in the capacity algebra: a literal coefficient exactly up to 127, a symbolic one as
    * a capacity of its width; a power tower too tall to bound throws `Natural.Exceeded`.
    */
  def size: Size = Size.of(coordinates.map(Card.part), powerDegree)

  /** This count in the capacity algebra where every coefficient is a literal (`size`); an estimate
    * multiplies it so, at any tier. A symbolic coefficient has none.
    */
  def literalTiers: Option[Size] =
    Option.when(coordinates.forall(_.isInstanceOf[Natural.Lit]))(size)

  /** At most this count, each coefficient short (`Natural.leading`). */
  def leading: Card = Card.of(coordinates.map(Natural.leading), powerDegree)

  /** At most this count, in the capacity algebra: each symbolic coefficient read as one. */
  def floor: Size = Size.of(
    coordinates.map {
      case Natural.Lit(v) => FinitePart.exact(v)
      case _              => FinitePart.exact(1)
    },
    powerDegree
  )

  /** The tier this count reaches at most: `Tiers.top` of its coordinates. */
  def top: Int = Tiers.top(coordinates)

}

object Card {

  given Tiers.Coefficients[Natural] with {
    def zero: Natural = Natural.Zero
    def one: Natural = Natural.One
    def add(a: Natural, b: Natural): Natural = a + b
    def mul(a: Natural, b: Natural): Natural = a * b
    def isZero(a: Natural): Boolean = a == Natural.Zero
    def isOne(a: Natural): Boolean = a == Natural.One
  }

  given Kleene.Carrier[Card, Natural] with {
    def degree(v: Card): Int = v.degree
    def powerDegree(v: Card): Int = v.powerDegree
    def coordinates(v: Card): IndexedSeq[Natural] = v.coordinates

    def of(coordinates: IndexedSeq[Natural], powerDegree: Int): Card =
      Card.of(coordinates, powerDegree)

    def epsilon: Card = Card.Epsilon
    def plus(a: Card, b: Card): Card = a + b
    def coefficients: Tiers.Coefficients[Natural] = Card.given_Coefficients_Natural
  }

  /** A count from its coordinates, finite first, its `ωⁿ` term of degree `powerDegree`. */
  def of(coordinates: IndexedSeq[Natural], powerDegree: Int = Tiers.MinPower): Card =
    of(Tiers.Poly(coordinates, powerDegree))

  /** A count from its tier polynomial. */
  def of(p: Tiers.Poly[Natural]): Card = Card(p.epsilon, p.power, p.omega, p.finite)(p.held)

  private def part(n: Natural): FinitePart = n match {
    case Natural.Lit(v) => FinitePart.exact(v)
    case other          => FinitePart.Capacity(bits(other))
  }

  // An upper bound on a symbolic natural's width.
  private def bits(n: Natural): BigInt = n match {
    case Natural.Lit(v)                 => v.bitLength
    case Natural.Pow(b, Natural.Lit(e)) => bits(b) * e
    case Natural.Prod(factors)          => factors.map(bits).sum
    case Natural.Sum(terms)             => terms.map(bits).max + BigInt(terms.size).bitLength
    case _                              => throw new Natural.Exceeded(Natural.Breach.Height)
  }

  /** A size whose every coefficient is exact, as a count. */
  def ofSize(size: Size): Option[Card] =
    Option.when(size.coordinates.forall(_.isInstanceOf[FinitePart.Exact]))(
      of(
        size.coordinates.map { case FinitePart.Exact(v) => Natural(v); case _ => Natural.Zero },
        size.powerDegree
      )
    )

  // The largest count a coefficient stands for, as a degree.
  private def atMost(n: Natural): Int = n match {
    case Natural.Lit(v) => Tiers.saturated(v)
    case _              => Tiers.Unbounded
  }

  /** An exact finite count; matches a card with no infinite contribution. */
  object Exact {
    def apply(value: Natural): Card = Card(Natural.Zero, Natural.Zero, Natural.Zero, value)()
    def unapply(card: Card): Option[Natural] = Option.when(card.isFinite)(card.finite)
  }

  /** One unit of a tier; at `ωⁿ`, of the given degree. */
  def unit(tier: Int, powerDegree: Int = Tiers.MinPower): Card =
    of((0 until Tiers.Count).map(i => if (i == tier) Natural.One else Natural.Zero), powerDegree)

  val zero: Card = Exact(Natural.Zero)
  val one: Card = Exact(Natural.One)

  /** One unit of the ω tier: countably many. */
  val Omega: Card = unit(Tiers.Omega)

  /** One unit of the `ωⁿ` tier: a finite power of ω above one. */
  val Power: Card = unit(Tiers.Power)

  /** One unit of the ε₀ tier. */
  val Epsilon: Card = unit(Tiers.Epsilon)

  def exact(value: BigInt): Card = Exact(Natural(value))

}
