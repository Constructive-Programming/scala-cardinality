package cardinality.capacity

import cats.kernel.Order
import dev.constructive.eo.optics.Prism

/** How many values a type can hold: a natural-sum polynomial `a·ε₀ + b·ωⁿ + c·ω + n` over four
  * tiers (docs/plans/omega-polynomials.md). `ωⁿ` stands for every finite power of ω above one: `ω²`
  * and `ω³` are one tier. Each coefficient is a `FinitePart`, as the finite part is — exact up to
  * 127, a rounded bit capacity above — so `(Int, String)` is `≤2^32·ω`. Addition is componentwise
  * (Hessenberg natural sum): `ω + ω = 2ω`, and `ε₀ + 3` keeps both summands; comparison is
  * lexicographic by tier.
  *
  * Multiplication is bilinear over the tier table `Tiers.product`: `2ω · 3ω = 6ωⁿ`,
  * `(ωⁿ + ω) · ω = 2ωⁿ`; zero annihilates and one preserves. A finite power of an infinite size
  * multiplies out by repeated squaring, so `(String, String)` is `ωⁿ`, above `Either[String,
  * String]`'s `2ω`.
  *
  * `EffectiveEpsilon0` is an analysis tier, not the ordinal ε₀ (see its value below).
  *
  * `powerDegree` is the most factors of ω in any term the `ωⁿ` coefficient stands for (`ω³` is 3),
  * at least 2. It takes no part in equality: the fixed point reads it to tell a cycle that keeps
  * multiplying by ω (`List[String]`, ε₀) from one that only adds (`μX. 1 + ω + X`, `ωⁿ`).
  *
  * `bounds` marks a size that is only an upper bound of the count it stands for, in this order: a
  * count the algebra could not materialize took a tier above it (`Size.PastWidth`,
  * `Size.PastCoefficient`; owner rulings 2026-12-21). A coefficient past the width at ε₀ has no
  * tier above it, so that size has no upper bound at all (`Size.NoBound`). An unmarked size is
  * exact up to its capacities, and its infinite tier is proof of an infinite count. A row whose
  * size is marked is an estimate, or `?` where estimates are off; one with no bound is `?` either
  * way. Like `powerDegree`, the mark takes no part in equality.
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
final case class Size(
    epsilon: FinitePart,
    power: FinitePart,
    omega: FinitePart,
    finite: FinitePart
)(
    val powerDegree: Int = Tiers.MinPower,
    val bounds: List[String] = Nil
) {
  self =>

  import Size.given

  /** Strict comparison through `Size.order`: a size is never larger than itself. */
  def larger(other: Size): Boolean = Size.order.compare(self, other) > 0

  /** Whether the size is only an upper bound of its count, or none (`bounds`). */
  def upperBound: Boolean = bounds.nonEmpty

  /** Whether the size bounds nothing: a coefficient past the width at ε₀ (`Size.NoBound`). */
  def unbounded: Boolean = bounds.contains(Size.NoBound)

  /** This size with the marks of `sources` added (`bounds`). */
  def marked(sources: Size*): Size = marked(sources.flatMap(_.bounds).toList)

  /** This size marked as an upper bound for `why`s (`bounds`). */
  def marked(why: List[String]): Size = {
    val all = (bounds ++ why).distinct
    if (all == bounds) this else Size(epsilon, power, omega, finite)(powerDegree, all)
  }

  /** Componentwise addition: every coefficient survives the sum. */
  def add(other: Size): Size = Size.of(Tiers.added(poly, other.poly)).marked(this, other)

  /** Product of value spaces, bilinear over the tiers: 0 annihilates, 1 preserves. */
  def mul(other: Size): Size =
    (if (isZero || other.isZero) NothingSize
     else if (isOne) other
     else if (other.isOne) this
     else Size.of(Tiers.multiplied(poly, other.poly))).marked(this, other)

  /** `self ^ other`, the size of a function space when `self` is the codomain (counting-data §3). A
    * finite base over an infinite exponent takes the exponent's tier (`Tiers.overInfinite`), an
    * infinite base over an infinite exponent is `ε₀`, and an infinite base over a finite exponent
    * multiplies out: exactly for an exact exponent, as a bound on each tier `a²` holds for a
    * capacity (`Size.bounded`).
    */
  def pow(other: Size): Size =
    (if (other.isZero) UnitSize
     else if (other.isOne) this
     else if (isOne) UnitSize
     else if (isZero) NothingSize
     else if (hasInfinite) infiniteBase(other)
     else if (other.hasInfinite) overInfinite(other)
     // A finite power too wide to raise: ω bounds it from above, and says so.
     else
       finite
         .pow(other.finite)
         .fold(EffectiveOmega.marked(List(Size.PastWidth)))(Size.finite)).marked(this, other)

  // An infinite base: ε₀ over an infinite exponent, multiplied out over a finite one.
  private def infiniteBase(exponent: Size): Size =
    if (exponent.hasInfinite) EffectiveEpsilon0
    else
      exponent.finite match {
        case FinitePart.Exact(k) => Size.of(Tiers.raised(poly, k))
        case bound               => Size.bounded(this, bound)
      }

  // A finite base over an infinite exponent: the exponent's tier times `b^n`.
  private def overInfinite(exponent: Size): Size =
    Tiers.overInfinite(exponent.coordinates) match {
      case Tiers.Epsilon => EffectiveEpsilon0
      // `b^n` past what a capacity holds still grows the coefficient: a tier above bounds it.
      case tier =>
        val unit = Size.unit(tier, Size.atMost(exponent.omega))
        finite
          .pow(exponent.finite)
          .fold(Size.pastCoefficient(tier, Tiers.saturated(BigInt(unit.degree) + 1)))(
            unit * Size.finite(_)
          )
    }

  def +(other: Size): Size = add(other)

  def *(other: Size): Size = mul(other)

  /** The smaller size, marked where either is: a marked one may stand for less than it reads. */
  def min(other: Size): Size = Size.order.min(self, other).marked(self, other)

  /** How many values this size holds, in a report's language: exact counts as digits, capacities as
    * the bounds they are (`≤2^33`, never the digits a bound might stand for), tiers as `ω`, `ωⁿ`
    * and `ε₀`. `toString` instead names the algebra's constructors (`TinySize(2)`) for failing
    * tests.
    */
  def render: String = Size.render(self)

  /** No values at all. */
  def isZero: Boolean = coordinates.forall(_.isZero)

  /** Exactly one value. */
  def isOne: Boolean = finite.isOne && !hasInfinite

  /** The highest tier with a coefficient (`Tiers.top`). */
  def top: Int = Tiers.top(coordinates)

  /** The coordinates and the `ωⁿ` degree, as `Tiers` reads them. */
  def poly: Tiers.Poly[FinitePart] = Tiers.Poly(coordinates, powerDegree)

  /** The coordinates, finite first (`Tiers` indexes them). */
  def coordinates: IndexedSeq[FinitePart] = IndexedSeq(finite, omega, power, epsilon)

  /** The most factors of ω in any term: 0 for a finite size, 1 at the ω tier, `powerDegree` at
    * `ωⁿ`, unbounded at ε₀.
    */
  def degree: Int = Tiers.degree(coordinates, powerDegree)

  /** A contribution at the ω, `ωⁿ` or ε₀ tier. */
  def hasInfinite: Boolean = !(omega.isZero && power.isZero && epsilon.isZero)

  /** Analysis widening: the tier a growing estimate has grown into, as a single unit. The solver
    * applies it to recognized productive cycles so iteration terminates; drops coefficients (`2ω`
    * widens to `ω`), never demotes, and leaves finite zero at zero. Analysis loss, not arithmetic:
    * ordinary addition never coarsens a sum this way.
    */
  def widen: Size =
    (if (hasInfinite) Size.unit(Tiers.top(coordinates), degree)
     else if (finite.isZero) NothingSize
     else EffectiveOmega).marked(this)

  /** `TinySize(7)`, `2ε₀ + ω + 3` — zero terms and unit coefficients drop out, exact finite counts
    * print as digits.
    */
  override def toString: String =
    if (!hasInfinite) finite.toString
    else
      (Tiers.Epsilon to Tiers.Omega by -1)
        .map(i => Size.term(coordinates(i), Tiers.Names(i), _.toString))
        .:+(if (finite.isZero) "" else finite.term)
        .filter(_.nonEmpty)
        .mkString(" + ")

}

private[cardinality] object SizeOptics {

  val exactValue = Prism.optional[FinitePart, BigInt](
    {
      case FinitePart.Exact(repr) => Some(repr)
      case _                      => None
    },
    FinitePart.Exact(_)
  )

}

object Size {

  given Tiers.Coefficients[FinitePart] with {
    def zero: FinitePart = FinitePart.Zero
    def one: FinitePart = FinitePart.One
    def add(a: FinitePart, b: FinitePart): FinitePart = a.add(b)
    def mul(a: FinitePart, b: FinitePart): FinitePart = a.mul(b)
    def isZero(a: FinitePart): Boolean = a.isZero
    def isOne(a: FinitePart): Boolean = a.isOne
  }

  given Kleene.Carrier[Size, FinitePart] with {
    def degree(v: Size): Int = v.degree
    def powerDegree(v: Size): Int = v.powerDegree
    def coordinates(v: Size): IndexedSeq[FinitePart] = v.coordinates

    def of(coordinates: IndexedSeq[FinitePart], powerDegree: Int): Size =
      Size.of(coordinates, powerDegree)

    def epsilon: Size = EffectiveEpsilon0
    def plus(a: Size, b: Size): Size = a + b
    override def keep(from: Size, value: Size): Size = value.marked(from)
    def coefficients: Tiers.Coefficients[FinitePart] = Size.given_Coefficients_FinitePart
  }

  /** A size from its coordinates, finite first, its `ωⁿ` term of degree `powerDegree`. */
  def of(coordinates: IndexedSeq[FinitePart], powerDegree: Int = Tiers.MinPower): Size =
    of(Tiers.Poly(coordinates, powerDegree))

  /** A size from its tier polynomial. */
  def of(p: Tiers.Poly[FinitePart]): Size = Size(p.epsilon, p.power, p.omega, p.finite)(p.held)

  /** A finite size. */
  def finite(part: FinitePart): Size =
    Size(FinitePart.Zero, FinitePart.Zero, FinitePart.Zero, part)()

  // The largest count a coefficient may stand for, as a degree.
  private[capacity] def atMost(part: FinitePart): Int = part match {
    case FinitePart.Exact(n) => Tiers.saturated(n)
    case other               => if (other.bits < 31) 1 << other.bits.toInt else Tiers.Unbounded
  }

  /** One unit of a tier; at `ωⁿ`, of the given degree. */
  def unit(tier: Int, powerDegree: Int = Tiers.MinPower): Size =
    of(
      (0 until Tiers.Count).map(i => if (i == tier) FinitePart.One else FinitePart.Zero),
      powerDegree
    )

  /** `base ^ k` for an infinite base and an exponent known only as a capacity (more than 127, at
    * most `2^bits`): each tier `base²` holds, bounded by the total of base's coefficients raised to
    * the exponent. A bound too large to materialize takes a tier above it (`pastCoefficient`), as
    * an unmaterializable finite becomes ω, both marked as upper bounds (`bounds`).
    */
  private[capacity] def bounded(base: Size, exponent: FinitePart): Size = {
    val present = Tiers.presentInPowers(base.coordinates)
    val degree = Tiers.saturated(BigInt(base.degree) * atMost(exponent))
    base.coordinates.reduce(_.add(_)).pow(exponent) match {
      case Some(bound) =>
        of((0 until Tiers.Count).map(i => if (present(i)) bound else FinitePart.Zero), degree)
      case None => pastCoefficient(present.max, degree)
    }
  }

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

  // A coefficient past the width at `tier`, as a bound: one unit of the tier above where one is
  // above every multiple of it (`ω·t` for the finite and ω tiers; ε₀ for ωⁿ, as `ω·ωⁿ` is ωⁿ
  // again), and no bound at ε₀.
  private def pastCoefficient(tier: Int, degree: Int): Size =
    if (tier == Tiers.Epsilon) EffectiveEpsilon0.marked(List(NoBound))
    else if (tier == Tiers.Power) EffectiveEpsilon0.marked(List(PastCoefficient))
    else unit(Tiers.above(tier), degree).marked(List(PastCoefficient))

  /** Lexicographic order: the ε₀ coefficient, then ωⁿ, then ω, then the finite component. */
  implicit val order: Order[Size] = Order.from { (a, b) =>
    (Tiers.Epsilon to Tiers.Finite by -1).iterator
      .map(i => FinitePart.order.compare(a.coordinates(i), b.coordinates(i)))
      .find(_ != 0)
      .getOrElse(0)
  }

  /** The number of bits a finite cardinality needs: the smallest `b` with `cardinality <= 2^b`.
    * Illegal cardinalities (0) report 0, which keeps the finite coordinate total.
    */
  def bits(cardinality: BigInt): Int = (cardinality - 1).bitLength

  /** The report's rendering of a size: exact digits, capacities as upper bounds (`≤2^b`), lossy
    * stand-ins as bounds marked `(lossy)`, tiers as `ε₀`, `ωⁿ` and `ω`; zero terms drop out.
    */
  def render(size: Size): String = {
    val terms = (Tiers.Epsilon to Tiers.Omega by -1)
      .map(i => term(size.coordinates(i), Tiers.Names(i), FinitePart.render))
      .:+(FinitePart.render(size.finite))
      .filter(_.nonEmpty)
    if (terms.isEmpty) "0" else terms.mkString(" + ")
  }

  // One tier's term: nothing at zero, the tier alone at one, an exact coefficient as digits, a
  // bound as the bound it is (`≤2^32·ω`, `≤2^64·ω (lossy)`).
  private[capacity] def term(value: FinitePart, tier: String, bound: FinitePart => String) =
    value match {
      case FinitePart.Exact(n) => Tiers.term(n, tier)
      case FinitePart.Lossy(b) => s"≤2^${b}·$tier (lossy)"
      case other               => s"${bound(other)}·$tier"
    }

}

/** The finite component of a `Size`: the last coordinate of `a·ε₀ + b·ωⁿ + c·ω + n`. Counts up to
  * 127 are exact (`Exact`); above that only a width is kept (`Capacity`), and `Lossy` stands in for
  * floating point. The capacity-like algebra lives here once: two exact counts combine exactly,
  * every other combination rounds up (a sum by `max(bits) + 1`), not associatively — the finite
  * coordinate is an estimate.
  */
sealed trait FinitePart { self =>

  import FinitePart.{One, Zero}

  def rank: Int

  /** The capacity in bits; an exact count reports its own binary width. */
  def bits: BigInt

  /** Sum of two finite counts, rounded up the same way the whole calculator rounds counts. */
  def add(other: FinitePart): FinitePart = (self, other) match {
    case (Zero, _) => other
    case (_, Zero) => self
    case _         => width(bits.max(other.bits) + 1, other)
  }

  /** Product of two finite counts. */
  def mul(other: FinitePart): FinitePart = (self, other) match {
    case (Zero, _) => FinitePart.Zero
    case (_, Zero) => FinitePart.Zero
    case (One, _)  => other
    case (_, One)  => self
    case _         => width(bits + other.bits, other)
  }

  /** `this ^ other` for finite operands, or None when the exponent is too large to materialize: the
    * true result is still finite, and `Size.pow` reads it as ω marked as an upper bound
    * (`Size.PastWidth`).
    */
  def pow(other: FinitePart): Option[FinitePart] = (self, other) match {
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

  /** How the component prints after an infinite term: exact counts as digits, capacities as the
    * marker that names them.
    */
  def term: String = self match {
    case FinitePart.Exact(repr) => repr.toString
    case other                  => other.toString
  }

}

object FinitePart {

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

    override def add(other: FinitePart): FinitePart =
      SizeOptics.exactValue
        .getOption(other)
        .fold(super.add(other))(that => FinitePart.exact(repr + that))

    override def mul(other: FinitePart): FinitePart =
      SizeOptics.exactValue
        .getOption(other)
        .fold(super.mul(other))(that => FinitePart.exact(repr * that))

    override def pow(other: FinitePart): Option[FinitePart] =
      SizeOptics.exactValue
        .getOption(other)
        .fold(super.pow(other))(that => Some(FinitePart.exact(repr.pow(that.toInt))))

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

  /** The finite coordinate in report language: exact digits, any width as its bound, a lossy one
    * marked. The zero part renders as nothing; an all-tier size prints without `+ 0`.
    */
  def render(part: FinitePart): String = part match {
    case Exact(repr)    => if (repr == 0) "" else repr.toString
    case Capacity(bits) => s"≤2^$bits"
    case Lossy(bits)    => s"≤2^$bits (lossy)"
  }

}

/** A size that is exactly `repr` values, for counts up to 127. */
object TinySize {

  def apply(repr: Byte): Size = Size.finite(FinitePart.Exact(BigInt(repr)))

}

/** A size of `2^bits` at most: a capacity, which a report prints as `≤2^bits`. */
object FiniteSize {

  def apply(bits: BigInt): Size = Size.finite(FinitePart.Capacity(bits))

}

/** A size of unmodelled precision and at most `2^bits` values: the floating-point stand-in. */
object LossyInfiniteSize {

  def apply(bits: BigInt): Size = Size.finite(FinitePart.Lossy(bits))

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
val EffectiveOmega: Size = Size.unit(Tiers.Omega)

/** The ωⁿ tier: one unit of every finite power of ω above one, `ω²` and `ω³` alike. */
val EffectivePower: Size = Size.unit(Tiers.Power)

/** The ε₀ tier: everything the finite-program reading places from `ω^ω` up to the least fixed point
  * of `α ↦ ω^α`. A tier marker, not the ordinal itself.
  */
val EffectiveEpsilon0: Size = Size.unit(Tiers.Epsilon)
