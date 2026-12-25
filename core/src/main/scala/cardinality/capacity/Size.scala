package cardinality.capacity

import scala.PartialFunction.condOpt

import cats.kernel.Order

/** How many values a type can hold: a count over the tiers (`Tiered`) with a `FinitePart` at each,
  * as the finite part is — exact up to 127, a rounded bit capacity above — so `(Int, String)` is
  * `≤2^32·ω`. Comparison is lexicographic by tier.
  *
  * `EffectiveEpsilon0` is an analysis tier, not the ordinal ε₀ (see its value below).
  *
  * `bounds` marks a size that is only an upper bound of the count it stands for, in this order: a
  * count the algebra could not materialize took a tier above it (`Size.PastWidth`,
  * `Size.PastCoefficient`; owner rulings 2026-12-21). A coefficient past the width at ε₀ has no
  * tier above it, so that size has no upper bound at all (`Size.NoBound`). An unmarked size is
  * exact up to its capacities, and its infinite tier is proof of an infinite count. A row whose
  * size is marked is an estimate, or `?` where estimates are off; one with no bound is `?` either
  * way.
  *
  * The mark's algebra. Every result an operation builds from a marked size is marked, and keeps the
  * bound true where the operation is monotone: a sum, a product, a power in its base, a power in
  * its exponent over a base of at least 2, a maximum and a minimum (both monotone in each
  * argument), a widening and a fixed point's limit. A marked size is zero exactly when its count is
  * (each mark starts on a nonzero count, and every operation keeps zero), so a power over a base of
  * 0 or 1 is exact. A size with no bound makes everything it enters have none. There is no
  * difference; a comparison of a marked size proves nothing about its count, and a use that would
  * need the mark to mean a lower bound refuses (`Count.estimated`: a marked infinite tier is no
  * proof of an infinite count).
  */
type Size = Tiered[FinitePart]

object Size {

  /** Why a size is an upper bound (`Size.bounds`): a finite power whose exponent is too wide to
    * raise (`FinitePart.pow`), which the algebra reads as ω.
    */
  val PastWidth: String =
    "an upper bound, a finite power past the representable width read as ω"

  /** Why a size is an upper bound (`Size.bounds`): a coefficient too wide to materialize, which the
    * algebra reads as one unit of a tier above its own (`c·ω` as `ωⁿ`, `c·ωⁿ` as `ε₀`).
    */
  val PastCoefficient: String =
    "an upper bound, a coefficient past the representable width read as one unit of a tier " +
      "above the count's"

  /** Why a size has no upper bound (`Size.bounds`): a coefficient too wide to materialize at ε₀,
    * which has no tier above it. A row holding it is `?`, estimates on or off.
    */
  val NoBound: String =
    "no upper bound: a coefficient past the representable width at the ε₀ tier"

  /** Lexicographic order: the ε₀ coefficient, then ωⁿ, then ω, then the finite component. */
  val order: Order[Size] = Order.by[Size, Seq[FinitePart]](_.coordinates.reverse)

  /** The number of bits a finite cardinality needs: the smallest `b` with `cardinality <= 2^b`.
    * Illegal cardinalities (0) report 0, which keeps the finite coordinate total.
    */
  def bits(cardinality: BigInt): Int = (cardinality - 1).bitLength

}

/** The finite component of a `Size`: the last coordinate of `a·ε₀ + b·ωⁿ + c·ω + n`. Counts up to
  * 127 are exact (`Exact`); above that only a width is kept (`Capacity`), and `Lossy` stands in for
  * floating point. The capacity-like algebra lives here once: two exact counts combine exactly,
  * every other combination rounds up (a sum by `max(bits) + 1`), not associatively — the finite
  * coordinate is an estimate.
  */
sealed trait FinitePart { self =>

  import FinitePart.{exact, Exact, One, Zero}

  def rank: Int

  /** The capacity in bits; an exact count reports its own binary width. */
  def bits: BigInt

  /** Sum of two finite counts, rounded up the same way the whole calculator rounds counts. */
  def add(other: FinitePart): FinitePart = (self, other) match {
    case (Exact(a), Exact(b)) => exact(a + b)
    case (Zero, _)            => other
    case (_, Zero)            => self
    case _                    => width(bits.max(other.bits) + 1, other)
  }

  /** Product of two finite counts. */
  def mul(other: FinitePart): FinitePart = (self, other) match {
    case (Zero, _) | (_, Zero) => Zero
    case (Exact(a), Exact(b))  => exact(a * b)
    case (One, _)              => other
    case (_, One)              => self
    case _                     => width(bits + other.bits, other)
  }

  /** `this ^ other` for finite operands, or None when the exponent is too large to materialize: the
    * true result is still finite, and `Size.pow` reads it as ω marked as an upper bound
    * (`Size.PastWidth`).
    */
  def pow(other: FinitePart): Option[FinitePart] = (self, other) match {
    case (Exact(a), Exact(b))        => Some(exact(a.pow(b.toInt)))
    case (_, Zero)                   => Some(FinitePart.One)
    case (_, One)                    => Some(self)
    case (Zero, _)                   => Some(FinitePart.Zero)
    case (One, _)                    => Some(FinitePart.One)
    case (_, FinitePart.Exact(that)) => Some(width(bits * that, other))
    case _ if other.bits.isValidInt  => Some(width(bits * (BigInt(1) << other.bits.toInt), other))
    case _                           => None
  }

  // A rounded result of an operation with `other`: a floating-point operand's unmodelled precision
  // reaches the result, so a sum or product over a `Double` stays marked as its stand-in.
  private def width(bits: BigInt, other: FinitePart): FinitePart =
    if (self.isInstanceOf[FinitePart.Lossy] || other.isInstanceOf[FinitePart.Lossy])
      FinitePart.Lossy(bits)
    else FinitePart.Capacity(bits)

  /** No values at all: the exact count zero, and nothing else. */
  def isZero: Boolean = self == Zero

  /** Exactly one value: the exact count one, and nothing else. */
  def isOne: Boolean = self == One

}

object FinitePart {

  given Coefficients[FinitePart] with {
    def zero: FinitePart = Zero
    def one: FinitePart = One
    def add(a: FinitePart, b: FinitePart): FinitePart = a.add(b)
    def mul(a: FinitePart, b: FinitePart): FinitePart = a.mul(b)
    def pow(base: FinitePart, exponent: FinitePart): Option[FinitePart] = base.pow(exponent)
    def literal(a: FinitePart): Option[BigInt] = condOpt(a) { case Exact(n) => n }

    override def atMost(a: FinitePart): Int = a match {
      case Exact(n) => Tiers.saturated(n)
      case other    => if (other.bits < 31) 1 << other.bits.toInt else Tiers.Unbounded
    }

    /** `base ^ k` for an exponent known only as a capacity (more than 127, at most `2^bits`): each
      * tier `base²` holds, bounded by the total of base's coefficients raised to the exponent. A
      * bound too large to materialize takes a tier above it (`Tiers.pastCoefficient`), as an
      * unmaterializable finite becomes ω, both marked as upper bounds (`bounds`).
      */
    def bounded(base: Size, exponent: FinitePart): Size = {
      val square = Tiers.times(base.coordinates, base.coordinates)
      val degree = Tiers.saturated(BigInt(base.degree) * atMost(exponent))
      base.coordinates.reduce(_.add(_)).pow(exponent) match {
        case Some(bound) =>
          Tiers.of(square.map(k => if (k.isZero) Zero else bound), degree)
        case None => Tiers.pastCoefficient(Tiers.of(square).top, degree)
      }
    }

    def render(a: FinitePart): String = a match {
      case Exact(repr)    => repr.toString
      case Capacity(bits) => s"≤2^$bits"
      case Lossy(bits)    => s"≤2^$bits (lossy)"
    }

    def term(a: FinitePart, tier: String): String = FinitePart.term(a, tier)(_ => render(a))
  }

  extension (size: Size) {

    /** Strict comparison through `Size.order`: a size is never larger than itself. */
    def larger(other: Size): Boolean = Size.order.compare(size, other) > 0

    /** The smaller size, marked where either is: a marked one may stand for less than it reads. */
    def min(other: Size): Size = Size.order.min(size, other).marked(size, other)
  }

  // One tier's term: nothing at zero, the tier alone at one, an exact coefficient as digits, a
  // bound as the bound it is (`≤2^32·ω`, `≤2^64·ω (lossy)`).
  private[capacity] def term[C](value: C, tier: String)(bound: C => String): String =
    value match {
      case Exact(n) => Tiers.term(n, tier)
      case Lossy(b) => s"≤2^${b}·$tier (lossy)"
      case other    => s"${bound(other)}·$tier"
    }

  // The finite part after an infinite term: an exact count as digits, none at zero, a capacity as
  // the marker that names it.
  private[capacity] def digits(value: Any): String = value match {
    case Exact(n) => if (n == 0) "" else n.toString
    case other    => other.toString
  }

  /** Finite-part order: by bound (the count for two exact, else the width, each part holding at
    * most `2^bits` values), then rank (exact, capacity, lossy) at an equal width. A `Float` is
    * below a `Long`: `≤2^32 (lossy)` bounds fewer values than `≤2^64`.
    */
  implicit val order: Order[FinitePart] = Order.from { (a, b) =>
    (a, b) match {
      case (Exact(x), Exact(y)) => x.compare(y)
      case _                    =>
        val byWidth = a.bits.compare(b.bits)
        if (byWidth != 0) byWidth else a.rank.compare(b.rank)
    }
  }

  /** The exact count zero: stable, so a bare `case Zero` matches by equality. */
  val Zero: FinitePart = exact(0)

  /** The exact count one: stable, so a bare `case One` matches by equality. */
  val One: FinitePart = exact(1)

  /** An exact count (0 to 127), the only case whose operations work on the count itself. */
  final case class Exact(repr: BigInt) extends FinitePart {

    def rank: Int = 0

    def bits: BigInt = Size.bits(repr)

    override def toString: String = s"TinySize($repr)"

  }

  /** A count of at most `2^bits`: the width is tracked, not the count. One read from a single count
    * (`Int`) is also above `2^(bits-1)`, but a sum or product rounds its width up
    * (`Option[Option[Byte]]`, 258 values, reads width 10), so only the upper bound survives the
    * algebra — and `Int` and `2^31 + 1` values both read width 32. A report prints it as that
    * bound, `≤2^bits`, never as the power itself.
    */
  final case class Capacity(bits: BigInt) extends FinitePart {

    def rank: Int = 1

    override def toString: String = s"FiniteSize($bits)"

  }

  /** A floating-point stand-in, above a capacity of its width; like a capacity's, its width is a
    * bound.
    */
  final case class Lossy(bits: BigInt) extends FinitePart {

    def rank: Int = 2

    override def toString: String = s"LossyInfiniteSize($bits)"

  }

  /** An exact count when it fits a byte, a rounded capacity above that. */
  def exact(cardinality: BigInt): FinitePart =
    if (cardinality.isValidByte) Exact(cardinality) else Capacity(Size.bits(cardinality))

}

/** A size that is exactly `repr` values, for counts up to 127. */
object TinySize {

  def apply(repr: Byte): Size = Tiers.finite(FinitePart.Exact(BigInt(repr)))

}

/** A size of `2^bits` at most: a capacity, which a report prints as `≤2^bits`. */
object FiniteSize {

  def apply(bits: BigInt): Size = Tiers.finite(FinitePart.Capacity(bits))

}

/** A size of unmodelled precision and at most `2^bits` values: the floating-point stand-in. */
object LossyInfiniteSize {

  def apply(bits: BigInt): Size = Tiers.finite(FinitePart.Lossy(bits))

}

val NothingSize: Size = TinySize(0)
val UnitSize: Size = TinySize(1)
val BooleanSize: Size = TinySize(2)
val ByteSize: Size = FiniteSize(8)
val ShortSize: Size = FiniteSize(16)
val CharSize: Size = FiniteSize(16)
val IntSize: Size = FiniteSize(32)
val LongSize: Size = FiniteSize(64)
val FloatSize: Size = LossyInfiniteSize(32)
val DoubleSize: Size = LossyInfiniteSize(64)

/** Countable infinity: one unit of the ω tier. */
val EffectiveOmega: Size = Tiers.unit(Tier.Omega)

/** The ωⁿ tier: one unit of every finite power of ω above one, `ω²` and `ω³` alike. */
val EffectivePower: Size = Tiers.unit(Tier.Power)

/** The ε₀ tier: everything the finite-program reading places from `ω^ω` up to the least fixed point
  * of `α ↦ ω^α`. A tier marker, not the ordinal itself.
  */
val EffectiveEpsilon0: Size = Tiers.unit(Tier.Epsilon)
