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

/** What a count's coefficients do (`Tiered`): the semiring its tiers multiply over, a rounded
  * `FinitePart` or an exact `Natural`, and how each reads and prints where it is no literal.
  */
private[cardinality] trait Coefficients[C] {
  def zero: C
  def one: C
  def isZero(a: C): Boolean = a == zero
  def isOne(a: C): Boolean = a == one
  def add(a: C, b: C): C
  def mul(a: C, b: C): C

  /** One less than a coefficient of at least one; a bound stays one. */
  def less(a: C): C

  /** `base ^ exponent`; none where it is too wide to raise, which a count reads as a tier above. */
  def pow(base: C, exponent: C): Option[C]

  /** The number an exact coefficient is. */
  def literal(a: C): Option[BigInt]

  /** The largest count a coefficient may stand for, as a degree. */
  def atMost(a: C): Int = literal(a).fold(Tiers.Unbounded)(Tiers.saturated)

  /** `base ^ exponent` for an infinite base and a finite exponent that is no literal. */
  def bounded(base: Tiered[C], exponent: C): Tiered[C]

  /** A coefficient as a report prints it, and one that is no literal before its tier. */
  def render(a: C): String
  def term(a: C, tier: String): String
}

/** A count over the tiers (docs/plans/omega-polynomials.md): a natural-sum polynomial `a·ε₀ + b·ωⁿ
  * + c·ω + n`, where `ωⁿ` stands for every finite power of ω above one. The two counting algebras
  * are this one over their own coefficients: `Size` over a rounded `FinitePart`, `Card` over an
  * exact `Natural`.
  *
  * Addition is componentwise (Hessenberg natural sum): `ω + ω = 2ω`, and `ε₀ + 3` keeps both
  * summands. Multiplication is bilinear over the tier table `Tiers.product`: `2ω · 3ω = 6ωⁿ`,
  * `(ωⁿ + ω) · ω = 2ωⁿ`; zero annihilates and one preserves. A finite power of an infinite count
  * multiplies out by repeated squaring, so `(String, String)` is `ωⁿ`, above `Either[String,
  * String]`'s `2ω`.
  *
  * `powerDegree` is the most factors of ω in any term the `ωⁿ` coefficient stands for (`ω³` is 3),
  * at least 2. It takes no part in equality: the fixed point reads it to tell a cycle that keeps
  * multiplying by ω (`List[String]`, ε₀) from one that only adds (`μX. 1 + ω + X`, `ωⁿ`).
  *
  * `bounds` marks a count that is only an upper bound of the one it stands for (`Size`); like
  * `powerDegree`, it takes no part in equality. A `Card` rounds nothing and is never marked.
  */
final case class Tiered[C](epsilon: C, power: C, omega: C, finite: C)(
    val powerDegree: Int = Tiers.MinPower,
    val bounds: List[String] = Nil
) {
  import Tier.*

  /** The coordinates, in the order of the tiers, finite first. */
  def coordinates: IndexedSeq[C] = IndexedSeq(finite, omega, power, epsilon)

  /** A contribution at the ω, `ωⁿ` or ε₀ tier. */
  def hasInfinite(using c: Coefficients[C]): Boolean =
    !(c.isZero(omega) && c.isZero(power) && c.isZero(epsilon))

  /** No values at all. */
  def isZero(using c: Coefficients[C]): Boolean = c.isZero(finite) && !hasInfinite

  /** Exactly one value. */
  def isOne(using c: Coefficients[C]): Boolean = c.isOne(finite) && !hasInfinite

  /** One less than a count of at least one: an infinite one with no finite part stays itself. */
  def less(using c: Coefficients[C]): Tiered[C] =
    if (c.isZero(finite)) this else copy(finite = c.less(finite))(powerDegree, bounds)

  /** The highest tier with a coefficient, if any infinite one has. */
  def top(using c: Coefficients[C]): Tier =
    Tier.infinite.find(i => !c.isZero(i.of(coordinates))).getOrElse(Finite)

  /** The most factors of ω in any term: 0 for a finite count, 1 at the ω tier, `powerDegree` at
    * `ωⁿ`, unbounded at ε₀.
    */
  def degree(using Coefficients[C]): Int = top match {
    case Finite  => 0
    case Omega   => 1
    case Power   => powerDegree
    case Epsilon => Tiers.Unbounded
  }

  /** Whether the count is only an upper bound (`bounds`). */
  def upperBound: Boolean = bounds.nonEmpty

  /** This count with the marks of `sources` added (`bounds`). */
  def marked(sources: Tiered[C]*): Tiered[C] = marked(sources.flatMap(_.bounds).toList)

  /** This count marked as an upper bound for `why`s (`bounds`). */
  def marked(why: List[String]): Tiered[C] = {
    val all = (bounds ++ why).distinct
    if (all == bounds) this else Tiered(epsilon, power, omega, finite)(powerDegree, all)
  }

  /** Componentwise addition, the larger `ωⁿ` degree: every coefficient survives the sum. */
  def +(other: Tiered[C])(using c: Coefficients[C]): Tiered[C] = {
    val degrees = List(this, other).filterNot(p => c.isZero(p.power)).map(_.powerDegree)
    Tiers
      .of(
        coordinates.zip(other.coordinates).map(c.add),
        degrees.maxOption.getOrElse(Tiers.MinPower)
      )
      .marked(this, other)
  }

  // The factors of ω in each term.
  private def degrees(using c: Coefficients[C]): IndexedSeq[Int] =
    IndexedSeq(0, 1, powerDegree, Tiers.Unbounded).zip(coordinates).collect {
      case (deg, k) if !c.isZero(k) => deg
    }

  /** Product of value spaces, bilinear over the tiers: 0 annihilates, 1 preserves. Its `ωⁿ` degree
    * is the most factors of ω two meeting terms hold.
    */
  def *(other: Tiered[C])(using c: Coefficients[C]): Tiered[C] = {
    def multiplied = {
      val sums = for {
        x <- degrees
        y <- other.degrees
        d = Tiers.saturated(BigInt(x) + y)
        if d >= Tiers.MinPower && d < Tiers.Unbounded
      } yield d
      Tiers.of(
        Tiers.times(coordinates, other.coordinates),
        sums.maxOption.getOrElse(Tiers.MinPower)
      )
    }
    (if (isZero || other.isZero) Tiers.zero
     else if (isOne) other
     else if (other.isOne) this
     else multiplied).marked(this, other)
  }

  /** The functions out of a sum, `b^(x + y)`, from `b^x` and `b^y`: their product, one `ε₀` where
    * both are choices and reach it, as a power is.
    */
  def beside(other: Tiered[C])(using Coefficients[C]): Tiered[C] = {
    val all = this * other
    all.top match {
      case Epsilon if !List(this, other).exists(_.isOne) => all.oneEpsilon
      case _                                             => all
    }
  }

  /** `this ^ exponent`, the size of a function space when `this` is the codomain (counting-data
    * §3): `repeated`, and one `ε₀` where a choice for each of two or more arguments reaches it.
    */
  def pow(exponent: Tiered[C])(using Coefficients[C]): Tiered[C] =
    if (top == Epsilon && !List(Tiers.zero, Tiers.one).contains(exponent))
      oneEpsilon.marked(exponent)
    else repeated(exponent)

  private def oneEpsilon(using Coefficients[C]): Tiered[C] = Tiers.unit(Epsilon).marked(this)

  /** `this` multiplied by itself `exponent` times. A finite base over an infinite exponent takes
    * the exponent's tier (`overInfinite`), an infinite base over one is `ε₀`, and an infinite base
    * over a finite exponent multiplies out, where the exponent is a literal.
    */
  def repeated(exponent: Tiered[C])(using c: Coefficients[C]): Tiered[C] =
    (if (exponent.isZero) Tiers.one
     // 0 and 1 are their own powers, and so is every count to the first.
     else if (exponent.isOne || List(Tiers.zero, Tiers.one).contains(this)) this
     else if (exponent.hasInfinite) overInfinite(exponent)
     else if (hasInfinite)
       c.literal(exponent.finite).fold(c.bounded(this, exponent.finite))(raised)
     // A finite power too wide to raise: ω bounds it from above, and says so.
     else
       c.pow(finite, exponent.finite)
         .fold(Tiers.unit(Omega).marked(List(Size.PastWidth)))(Tiers.finite)).marked(this, exponent)

  // `this ^ k` for an exact `k ≥ 2`, each degree k times as large.
  private def raised(k: BigInt)(using Coefficients[C]): Tiered[C] =
    Tiers.of(Tiers.power(coordinates, k), Tiers.saturated(BigInt(degree) * k))

  // Over an infinite exponent `e`: ε₀ from an infinite base. From a finite `b ≥ 2`, with `e = cω +
  // n`, `b^e = ω^c · b^n`: the ω tier for `c = 1`, `ωⁿ` above; an exponent reaching `ωⁿ` or `ε₀`
  // gives `ε₀`. So `b^(x + y) = b^x · b^y` holds over the tiers, as sum elimination multiplies the
  // functions out of each summand (`beside`): `Boolean^(String | Vector[Int]) = ω · ω = ωⁿ`.
  private def overInfinite(exponent: Tiered[C])(using c: Coefficients[C]): Tiered[C] =
    if (hasInfinite || exponent.top != Omega) Tiers.unit(Epsilon)
    else {
      val tier = if (c.isOne(exponent.omega)) Omega else Power
      val unit = Tiers.unit(tier, c.atMost(exponent.omega))
      // `b^n` past what a capacity holds still grows the coefficient: a tier above bounds it.
      c.pow(finite, exponent.finite)
        .fold(Tiers.pastCoefficient(tier, Tiers.saturated(BigInt(unit.degree) + 1)))(
          unit * Tiers.finite(_)
        )
    }

  /** Analysis widening: the tier a growing estimate has grown into, as a single unit. The solver
    * applies it to recognized productive cycles so iteration terminates; drops coefficients (`2ω`
    * widens to `ω`), never demotes, and leaves finite zero at zero. Analysis loss, not arithmetic:
    * ordinary addition never coarsens a sum this way.
    */
  def widen(using c: Coefficients[C]): Tiered[C] =
    (if (hasInfinite) Tiers.unit(top, degree)
     else if (c.isZero(finite)) Tiers.zero
     else Tiers.unit(Omega)).marked(this)

  /** How many values this count holds, in a report's language: zero terms drop out, a unit
    * coefficient too, exact counts print as digits, capacities as the bounds they are (`≤2^33`,
    * never the digits a bound might stand for), tiers as `ω`, `ωⁿ` and `ε₀`. `toString` instead
    * names a size's constructors (`TinySize(2)`) for failing tests.
    */
  def render(using c: Coefficients[C]): String = {
    val above = infinite((k, tier) => c.literal(k).fold(c.term(k, tier))(Tiers.term(_, tier)))
    val shown = above ++ Option.unless(c.isZero(finite) && above.nonEmpty)(c.render(finite))
    shown.mkString(" + ")
  }

  /** `TinySize(7)`, `2ε₀ + ω + 3`: zero terms and unit coefficients drop out, exact finite counts
    * print as digits.
    */
  override def toString: String = infinite(FinitePart.term(_, _)(_.toString)) match {
    case Nil   => finite.toString
    case above => (above :+ FinitePart.digits(finite)).filter(_.nonEmpty).mkString(" + ")
  }

  // The infinite tiers' terms, highest first, but the empty ones.
  private def infinite(term: (C, String) => String): List[String] =
    Tier.infinite.map(i => term(i.of(coordinates), i.name)).filter(_.nonEmpty)

}

/** The tier rules both counting algebras share, over coordinates in the order of the tiers
  * (`Tier.of`), finite first.
  */
private[cardinality] object Tiers {
  import Tier.*

  /** A count from its coordinates, finite first, its `ωⁿ` term of degree `powerDegree`. */
  def of[C](coordinates: IndexedSeq[C], powerDegree: Int = MinPower): Tiered[C] =
    Tiered(
      Epsilon.of(coordinates),
      Power.of(coordinates),
      Omega.of(coordinates),
      Finite.of(coordinates)
    )(powerDegree.max(MinPower))

  /** One unit of a tier; at `ωⁿ`, of the given degree. */
  def unit[C](tier: Tier, powerDegree: Int = MinPower)(using c: Coefficients[C]): Tiered[C] =
    of(Tier.rising.map(i => if (i == tier) c.one else c.zero), powerDegree)

  def finite[C](value: C)(using c: Coefficients[C]): Tiered[C] =
    Tiered(c.zero, c.zero, c.zero, value)()

  def zero[C](using c: Coefficients[C]): Tiered[C] = finite(c.zero)
  def one[C](using c: Coefficients[C]): Tiered[C] = finite(c.one)

  /** One tier's term with an exact coefficient: nothing at zero, the tier alone at one. */
  def term(n: BigInt, tier: String): String =
    if (n == 0) ""
    else if (n == 1) tier
    else {
      val shown = digits(n)
      if (shown.forall(_.isDigit)) s"$shown$tier" else s"($shown)·$tier"
    }

  /** An exact count in decimal digits. One past `MaxDigits` shows its first and last ones and how
    * many there are: the count is exact, its spelling short.
    */
  def digits(n: BigInt): String = {
    val all = n.toString
    if (all.length <= MaxDigits) all
    else s"${all.take(12)}…${all.takeRight(12)} (${all.length} digits)"
  }

  private val MaxDigits = 100

  /** The tier of a product of two tiers: one is the identity, `ε₀` absorbs every infinite tier, and
    * any other two infinite tiers make a finite power above one, `ωⁿ`.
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
    var result = one[C].coordinates
    var base = a
    var rest = k
    while (rest > 0) {
      if (rest.testBit(0)) result = times(result, base)
      rest = rest >> 1
      if (rest > 0) base = times(base, base)
    }
    result
  }

  /** The tier a growing coordinate at `tier` reaches in the limit: `ω·tier` (finite to ω, ω to
    * `ωⁿ`; `ωⁿ` and `ε₀` keep theirs).
    */
  def above(tier: Tier): Tier = product(Omega, tier)

  /** A coefficient past the width at a tier below ε₀, as a bound: one unit of the tier above every
    * multiple of it (`ω·t` for the finite and ω tiers; ε₀ for `ωⁿ`, as `ω·ωⁿ` is `ωⁿ` again).
    */
  def pastCoefficient[C: Coefficients](tier: Tier, degree: Int): Tiered[C] =
    unit(if (tier == Power) Epsilon else above(tier), degree).marked(List(Size.PastCoefficient))

  /** The least `ωⁿ` degree, `ω²`. */
  val MinPower = 2

  /** The degree of the ε₀ tier, and the saturation of every other. */
  val Unbounded: Int = Int.MaxValue

  def saturated(degree: BigInt): Int = degree.min(BigInt(Unbounded)).toInt

}
