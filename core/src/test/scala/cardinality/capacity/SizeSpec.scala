package cardinality.capacity

import org.specs2.Specification

// The size algebra: `a·ε₀ + b·ωⁿ + c·ω + n`, added componentwise, compared lexicographically by
// tier, and multiplied bilinearly over the tier table (`ω · ω = ωⁿ`). `TinySize(n)` is the exact
// count `n`, `FiniteSize(bits)` a count of at most `2^bits`, `Size(a, b, c, n)(powerDegree)` a
// polynomial of whole tiers, and `EffectiveOmega` / `EffectivePower` / `EffectiveEpsilon0` one
// tier each — so `EffectiveOmega + EffectiveOmega` is `2ω`.
class SizeSpec extends Specification {

  def is = s2"""
    TinySize equality compares cardinality     ${(TinySize(4) !== TinySize(2)).and(
      TinySize(4) === TinySize(4)
    )}
    equal sizes hash equally                   ${ShortSize.hashCode === FiniteSize(16).hashCode}
    Byte has 256 inhabitants                   ${ByteSize === FiniteSize(8)}
    bits rounds up                             ${Size.bits(3) === 2}
    tiny arithmetic spills into bits           ${TinySize(100) + TinySize(100) === FiniteSize(8)}
    tiny powers do not saturate                ${BooleanSize.pow(TinySize(100)) === FiniteSize(100)}
    equal finite sums terminate                ${IntSize + IntSize === FiniteSize(33)}
    sums add one bit to the larger width       ${FloatSize + LongSize === LossyInfiniteSize(65)}
    Nothing absorbs products                   ${(NothingSize * IntSize === NothingSize).and(
      EffectiveOmega * NothingSize === NothingSize
    )}
    omega times epsilon-zero stays high        ${EffectiveOmega * EffectiveEpsilon0 === EffectiveEpsilon0}
    omega is larger than finite                ${EffectiveOmega
      .larger(IntSize)
      .and(!IntSize.larger(EffectiveOmega))}
    epsilon-zero is larger than omega          ${EffectiveEpsilon0
      .larger(EffectiveOmega)
      .and(!EffectiveOmega.larger(EffectiveEpsilon0))}
    larger is antisymmetric for lossy sizes    ${LongSize
      .larger(FloatSize)
      .and(!FloatSize.larger(LongSize))}
    lossy breaks a tie at equal width          ${FloatSize
      .larger(IntSize)
      .and(!IntSize.larger(FloatSize))}
    tiny larger is irreflexive                 ${!TinySize(4).larger(TinySize(4))}
    finite larger orders by bits               ${IntSize
      .larger(ByteSize)
      .and(!ByteSize.larger(IntSize))
      .and(!IntSize.larger(IntSize))}
    finite is larger than tiny                 ${ByteSize.larger(BooleanSize)}
    lossy larger is strict and irreflexive     ${DoubleSize
      .larger(FloatSize)
      .and(!FloatSize.larger(DoubleSize))
      .and(!FloatSize.larger(FloatSize))}
    lossy is not larger than omega             ${!FloatSize.larger(EffectiveOmega)}
    lossy equality compares bits               ${(FloatSize === FloatSize)
      .and(FloatSize !== DoubleSize)}
    lossy never equals an exact width          ${(IntSize !== FloatSize)
      .and(ByteSize !== DoubleSize)}
    a tier is not larger than itself           ${!EffectiveEpsilon0.larger(EffectiveEpsilon0)}
    tiny prints its cardinality                ${TinySize(7).toString === "TinySize(7)"}
    finite prints its bit width                ${ByteSize.toString === "FiniteSize(8)"}
    tiny to a finite power terminates          ${BooleanSize.pow(IntSize) === FiniteSize(
      BigInt(1) << 32
    )}
    finite to an infinite power terminates     ${IntSize.pow(EffectiveOmega) === EffectiveOmega}
    omega to epsilon-zero terminates           ${EffectiveOmega.pow(
      EffectiveEpsilon0
    ) === EffectiveEpsilon0}
    a finite power too wide is a marked omega  $pastWidth
    a coefficient too wide marks the tier above $pastCoefficient
    so does a bounded power's, at epsilon-zero $pastBound
    a power reaching epsilon-zero is one of it $epsilonPower
    a marked size marks what it reaches        $markedCarried
    tiny times finite rounds up                ${TinySize(3) * IntSize === FiniteSize(34)}

  Natural sums keep every contribution
    omega plus omega keeps its coefficient     ${(EffectiveOmega + EffectiveOmega) === tiers(
      0,
      2,
      FinitePart.Zero
    )}
    sums of tiers commute                      ${(EffectiveEpsilon0 + EffectiveOmega + TinySize(
      3
    )) ===
      (TinySize(3) + EffectiveOmega + EffectiveEpsilon0)}
    zero is an identity for sums               ${(EffectiveOmega + NothingSize) === EffectiveOmega}
    a capacity sum absorbs zero                ${(FiniteSize(32) + NothingSize) === FiniteSize(32)}
    a lossy sum absorbs zero                   ${(FloatSize + NothingSize) === FloatSize}
    comparison reads epsilon-zero first        ${tiers(2, 0, FinitePart.Zero)
      .larger(tiers(1, 5, FinitePart.Zero))
      .and(tiers(1, 5, FinitePart.Zero).larger(tiers(1, 2, FinitePart.Zero) + TinySize(100)))}
    the finite part breaks a tie last          ${(tiers(0, 2, FinitePart.Zero) + TinySize(3))
      .larger(
        tiers(0, 2, FinitePart.Zero) + TinySize(2)
      )}
    ties are equal, not larger                 ${!tiers(1, 1, FinitePart.Zero).larger(
      tiers(1, 1, FinitePart.Zero)
    )}
    min picks the smaller side                 ${(EffectiveEpsilon0.min(
      EffectiveOmega
    )) === EffectiveOmega}
    a unit coefficient is implicit             ${(EffectiveEpsilon0 + EffectiveOmega).toString === "ε₀ + ω"}
    a coefficient prints before its tier       ${(EffectiveOmega + EffectiveOmega).toString === "2ω"}
    every term of a polynomial prints          ${(tiers(2, 1, FinitePart.Zero) + TinySize(
      3
    )).toString === "2ε₀ + ω + 3"}
    an exact finite part prints as digits      ${(EffectiveOmega + TinySize(
      3
    )).toString === "ω + 3"}
    a coefficient past 100 digits prints short ${Tiers.term(
      BigInt(10).pow(100) + 1,
      "ω"
    ) === "(100000000000…000000000001 (101 digits))·ω"}
    a capacity prints as its marker            ${(EffectiveOmega + IntSize).toString === "ω + FiniteSize(32)"}
    a finite size keeps its own rendering      ${(TinySize(2) + TinySize(
      3
    )).toString === "TinySize(5)"}

  Products keep coefficients and multiply tiers
    a finite factor scales the tier            ${(TinySize(2) * EffectiveOmega).render === "2ω"}
    omega times omega is a power               ${(EffectiveOmega * EffectiveOmega) === EffectivePower}
    a finite base over 2ω is a power           ${TinySize(2).pow(
      EffectiveOmega * BooleanSize
    ) === EffectivePower}
    a finite base over ω + 1 scales omega      ${TinySize(2)
      .pow(EffectiveOmega + UnitSize)
      .render === "2ω"}
    a coarse product never demotes epsilon     ${(EffectiveEpsilon0 * EffectiveOmega) === EffectiveEpsilon0}
    zero annihilates any polynomial            ${(EffectiveEpsilon0 * NothingSize) === NothingSize}
    one preserves a whole polynomial           ${(tiers(
      2,
      1,
      FinitePart.Zero
    ) * UnitSize) === tiers(
      2,
      1,
      FinitePart.Zero
    )}
    an infinite base keeps its tier            ${EffectiveEpsilon0.pow(
      TinySize(
        3
      )
    ) === EffectiveEpsilon0}
    a finite base over an infinite domain      ${BooleanSize.pow(EffectiveOmega) === EffectiveOmega}
    an infinite base over an infinite exponent ${EffectiveOmega.pow(
      EffectiveOmega
    ) === EffectiveEpsilon0}
    a power of one preserves the polynomial    ${tiers(2, 0, FinitePart.Zero)
      .pow(UnitSize) === tiers(2, 0, FinitePart.Zero)}
    zero to the zeroeth is one                 ${NothingSize.pow(NothingSize) === UnitSize}
    zero over an infinite exponent stays empty ${NothingSize.pow(EffectiveOmega) === NothingSize}
    one over an infinite exponent stays one    ${UnitSize.pow(EffectiveOmega) === UnitSize}

  Widening is how the solver loses precision
    a bounded divergence widens to omega       ${TinySize(7).widen === EffectiveOmega}
    an empty estimate stays empty              ${NothingSize.widen === NothingSize}
    omega widens to a single omega             ${(EffectiveOmega + EffectiveOmega + TinySize(
      2
    )).widen === EffectiveOmega}
    a polynomial keeps its highest tier        ${(tiers(3, 4, FinitePart.Zero) + TinySize(
      9
    )).widen === EffectiveEpsilon0}

  Rendering for a report
    counts render as counts                    ${(NothingSize.render === "0")
      .and(
        UnitSize.render === "1"
      )
      .and(BooleanSize.render === "2")}
    a capacity renders as the bound it is      ${(FiniteSize(9).render === "≤2^9")
      .and(
        IntSize.render === "≤2^32"
      )
      .and((EffectiveOmega + FiniteSize(33)).render === "ω + ≤2^33")}
    a lossy size says so                       ${FloatSize.render === "≤2^32 (lossy)"}
    the tiers render as ε₀ and ω               ${(EffectiveOmega.render === "ω").and(
      EffectiveEpsilon0.render === "ε₀"
    )}
    a polynomial renders every term            ${(tiers(2, 1, FinitePart.Zero) + TinySize(
      3
    )).render === "2ε₀ + ω + 3"}
  """

  // Exponents of 2^31 bits: at most 2^(2^(2^31)) values, a width `FinitePart.pow` cannot raise
  // (`1 << bits` past an Int). Each result below is finite or at a lower tier than it reads, so it
  // carries the upper-bound mark (owner ruling 2026-12-21; it was an unmarked ω or tier).
  private val wide = FiniteSize(BigInt(Int.MaxValue) + 1)

  // Int^N, N ≤ 2^(2^31): a finite count of at most 2^(32·2^(2^31)) values, read as ω and marked.
  def pastWidth = {
    val read = IntSize.pow(wide)
    (read === EffectiveOmega).and(read.bounds === List(Size.PastWidth))
  }

  // Int^(ω + N) = Int^ω · Int^N: ω times a finite coefficient past the width, c·ω, read as one unit
  // of the tier above, ωⁿ, and marked. (`Size.overInfinite`.)
  def pastCoefficient = {
    val read = IntSize.pow(EffectiveOmega + wide)
    (read.top === Tier.Power).and(read.bounds === List(Size.PastCoefficient))
  }

  // (ω + 1)^N for a capacity N past the width: by the binomial expansion over the tiers,
  // (2^N − N − 1)·ωⁿ + N·ω + 1, a coefficient past the width at ωⁿ. One unit of ωⁿ, which it read
  // before the ruling of 2026-12-21, is below that count in the order; ε₀ is above every c·ωⁿ, so
  // it reads ε₀, marked as an upper bound. (`Size.bounded`.)
  def pastBound = {
    val read = (EffectiveOmega + UnitSize).pow(wide)
    (read === EffectiveEpsilon0).and(read.bounds === List(Size.PastCoefficient))
  }

  // A function space at ε₀ is one ε₀ whatever finite factor its cases bring (owner ruling
  // 2026-12-28), so `b^(x + y) = b^x · b^y` (`beside`): 2^(1 + ε₀), (2ε₀)^2, and (ε₀ + 1)^N for the
  // same N, exact. A pair of 2ε₀ values is a product, no choice: 4ε₀.
  def epsilonPower = {
    val two = EffectiveEpsilon0 + EffectiveEpsilon0
    val powers = List(
      BooleanSize.pow(UnitSize + EffectiveEpsilon0) -> BooleanSize
        .beside(BooleanSize.pow(EffectiveEpsilon0)),
      two.pow(BooleanSize) -> two.beside(two),
      (EffectiveEpsilon0 + UnitSize).pow(wide) -> EffectiveEpsilon0
    )
    (powers.flatMap((power, cases) => List(power, cases)) === List.fill(6)(EffectiveEpsilon0))
      .and(powers.flatMap(_._1.bounds) === Nil)
      .and((two * two).render === "4ε₀")
      .and(UnitSize.beside(two) === two)
  }

  // A sum, product, power, minimum or widening reaching a marked size is marked; the mark takes no
  // part in equality, as `powerDegree` does not.
  def markedCarried = {
    val marked = IntSize.pow(wide)
    List(
      marked + IntSize,
      IntSize * marked,
      BooleanSize.pow(marked),
      marked.pow(TinySize(2)),
      marked.min(IntSize),
      marked.widen
    ).map(_.bounds) === List.fill(6)(List(Size.PastWidth))
  }

}
