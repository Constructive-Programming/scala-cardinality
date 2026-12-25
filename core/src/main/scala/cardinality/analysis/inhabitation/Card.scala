package cardinality.analysis.inhabitation

import cardinality.capacity.{Coefficients, FinitePart, Size, Tier, Tiered, Tiers}
import cardinality.types.Traversals

/** A count the solver carries: a count over the tiers (`Tiered`) with an exact `Natural` at each; a
  * coefficient past `Natural`'s representation budget throws `Natural.Exceeded`, which the solver
  * reports as `?`. Unlike `Size`, nothing rounds.
  */
type Card = Tiered[Natural]

object Card {

  /** A count in the capacity algebra: a literal coefficient exactly up to 127, a symbolic one as a
    * capacity of its width; a power tower too tall to bound throws `Natural.Exceeded`.
    */
  def size(card: Card): Size = sized(card)(n => FinitePart.Capacity(bits(n)))

  /** At most this count, in the capacity algebra: each symbolic coefficient read as one. */
  def floor(card: Card): Size = sized(card)(_ => FinitePart.One)

  private def sized(card: Card)(symbolic: Natural => FinitePart): Size =
    Tiers.of(
      card.coordinates.map {
        case Natural.Lit(v) => FinitePart.exact(v)
        case other          => symbolic(other)
      },
      card.powerDegree
    )

  /** Whether every coefficient is a literal. */
  def literal(card: Card): Boolean = card.coordinates.forall(_.isInstanceOf[Natural.Lit])

  /** At most this count, each coefficient short (`Natural.leading`). */
  def leading(card: Card): Card =
    Tiers.of(card.coordinates.map(Natural.leading), card.powerDegree)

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
    Traversals
      .defined(size.coordinates.map(k => summon[Coefficients[FinitePart]].literal(k)))
      .map(exact => Tiers.of(exact.toIndexedSeq.map(Natural(_)), size.powerDegree))

  /** An exact finite count; matches a card with no infinite contribution. */
  object Exact {
    def apply(value: Natural): Card = Tiers.finite(value)
    def unapply(card: Card): Option[Natural] = Option.unless(card.hasInfinite)(card.finite)
  }

  val zero: Card = Tiers.zero
  val one: Card = Tiers.one

  /** One unit of the ω tier: countably many. */
  val Omega: Card = Tiers.unit(Tier.Omega)

  /** One unit of the `ωⁿ` tier: a finite power of ω above one. */
  val Power: Card = Tiers.unit(Tier.Power)

  /** One unit of the ε₀ tier. */
  val Epsilon: Card = Tiers.unit(Tier.Epsilon)

  def exact(value: BigInt): Card = Exact(Natural(value))

}
