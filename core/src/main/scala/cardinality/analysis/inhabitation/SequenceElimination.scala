package cardinality.analysis.inhabitation

import cardinality.analysis.Estimates

import Inhabitation.{Binding, Count, Shape}

/** Counting with supplied sequences of opaque elements, one environment per length.
  *
  * A sequence is `Σₙ Eⁿ` and a function out of a sum is a product of functions, so an
  * implementation is a family `(f_n̄)` indexed by the sequences' lengths, `f_n̄` an inhabitant of
  * `Γ(n̄)` — each sequence replaced by that many fresh elements — selected by a total length test
  * (`lengthCompare`, total on an infinite `Seq` too) and bound by positional patterns. With `c(n̄)`
  * the count in `Γ(n̄)`:
  *
  *   - `c(0̄) = 0`: the empty sequences are an input with no answer, so none is total — `0`;
  *   - `c(0̄) ≥ 1` and `c(k̄) ≥ 2` for some `k̄ ≠ 0̄`: weakening carries the length-0 answer to
  *     every length, and two answers at `k̄` stay apart at `k̄ + eᵢ` for a sequence `i` with
  *     `kᵢ ≥ 1` (the valuation that told them apart repeats an element `i` already has), so every
  *     longer length along `i` has its own choice — infinitely many families, which finite programs
  *     bound by ℵ₀ (register D2): `ω`;
  *   - `c(0̄) ≥ 1` and `c(k̄)` infinite for some `k̄ ≠ 0̄`: the same weakening keeps every longer
  *     length along `i` infinite, so the family is a product of infinitely many infinite factors,
  *     an infinite base over an infinite exponent: `ε₀` (docs/plans/omega-polynomials.md);
  *   - a variant `?`, or one only the capacity algebra reads at an infinite tier (a finite count
  *     too wide to raise reads so too), leaves the tier open between those two: `?`;
  *   - otherwise `?`. Two answers at length 0 alone decide nothing: an element type with no
  *     instance (`A => Nothing` beside an `a: A`) makes every longer environment absurd. Each
  *     length has an answer and the lengths choose apart, so `c(0̄)` is a lower bound (`Floor`).
  *
  * `Γ(n̄)` holds the elements alone, so sequences of one element type are told apart by nothing but
  * how many elements they hold between them: `xs: List[A]` and `ys: List[A]` at lengths 1 and 2 are
  * three values of `A`, as at lengths 2 and 1. Each length of each sequence from 0 to 2 is counted,
  * one environment for each total of each element type, of which there are at most three, by the
  * whole solver, so an element that is itself a sequence is eliminated the same way.
  */
private[cardinality] object SequenceElimination {

  private val MaxElements = 3

  val Floor =
    "a lower bound, the count at length 0, every longer length's answers left undecided"

  private val MaxLength = 2

  private val OpenTier =
    "sequence elimination: a longer length's count is read only by the capacity algebra, at an " +
      "infinite tier marked as an upper bound that may stand for a finite count (ω or ε₀)"

  def count(
      rest: List[Binding],
      sequences: List[RepeatedArguments.Sequence],
      target: Shape,
      solve: (List[Binding], Shape) => Count
  ): Count = {
    val kinds = sequences.map(_.shape.element).distinct
    if (kinds.sizeIs > MaxElements)
      Count.Unresolved(
        List(
          s"sequence elimination budget exceeded: sequences of ${kinds.size} element types " +
            s"(at most $MaxElements)"
        )
      )
    else {
      val alike = kinds.map(kind => sequences.filter(_.shape.element == kind))
      def variant(totals: List[Int]): Count =
        solve(rest ++ alike.map(_.head).zip(totals).flatMap(elements), target)
      val vectors = totalVectors(alike.map(_.size * MaxLength))
      variant(vectors.head) match {
        case zero if zero.isZero          => zero
        case unresolved: Count.Unresolved => unresolved
        case empty                        =>
          val longer = vectors.tail.map(variant)
          longer
            .collectFirst { case unresolved: Count.Unresolved => unresolved }
            // An infinite count, or a bounded space at an unmarked infinite tier, at some length.
            .orElse(longer.collectFirst {
              case _: Count.Infinite                                  => Count.Epsilon
              case Count.Bounded(s) if s.hasInfinite && !s.upperBound => Count.Epsilon
            })
            // A bounded space marked as an upper bound may be a finite count too wide to raise.
            .orElse(longer.collectFirst {
              case Count.Bounded(s) if s.hasInfinite => Count.Unresolved(List(OpenTier))
            })
            .orElse(Option.when(longer.exists(_.atLeast(2)))(Count.Countable))
            // Estimate: every longer length has an answer (the empty one, weakened) and lengths
            // choose apart, so the count is at least the empty sequences' (`Floor`).
            .getOrElse(
              Estimates
                .fallback(Floor)(empty)
                .getOrElse(Count.Unresolved(List(undecided(empty.atLeast(2)))))
            )
      }
    }
  }

  private def undecided(emptyChoice: Boolean): String =
    if (emptyChoice)
      "sequence elimination: two answers only for empty sequences up to length 2 " +
        "(a longer environment may be absurd)"
    else "sequence elimination: goal unique up to length 2 but not structurally singleton"

  // The fresh elements standing for the sequences of one element type, named after the first.
  private def elements(sequence: RepeatedArguments.Sequence, total: Int): List[Binding] =
    (1 to total).toList.map(i => Binding(s"${sequence.id}#$i", sequence.shape.element))

  // Every vector of totals up to the greatest of each element type, the empty one first.
  private def totalVectors(greatest: List[Int]): List[List[Int]] =
    greatest.foldLeft(List(List.empty[Int]))((vectors, most) =>
      for {
        vector <- vectors
        total <- (0 to most).toList
      } yield vector :+ total
    )

}
