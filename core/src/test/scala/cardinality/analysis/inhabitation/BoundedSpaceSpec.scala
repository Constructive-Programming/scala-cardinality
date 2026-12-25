package cardinality.analysis.inhabitation

import cardinality.capacity.{ByteSize, FiniteSize, IntSize, Size, Tier}
import org.specs2.Specification

/** What a count known only by a bound of its space says of its size and its tier. */
class BoundedSpaceSpec extends Specification {
  import Inhabitation.*
  import Shape.*
  import Count.*

  def is = s2"""
    A bounded space
      has a floor, and a tier where it is unmarked                 $floor
  """

  // Every count to 127 is an exact coefficient and the algebra keeps zero and one exact, so a
  // bounded space holds more than 127 values (128 for a Byte's ≤2^8 at the least); it is finite
  // without an infinite tier, and infinite with an unmarked one. `x: A, s: A => A` give ω As, an
  // Option[A] per Int, (ω + 1)^(2^32): past `Natural`, settled by the capacity algebra at ωⁿ,
  // unmarked. A space marked as an upper bound (`Size.bounds`: Int^N for an N of 2^31 bits, a
  // finite count read as ω) proves nothing of its tier: exactly, it is `?` with its reason.
  def floor = {
    val a = Atom("A")
    val int = Ground("Int", Card.exact(BigInt(2).pow(32)))
    val byte = Bounded(ByteSize)
    val settled = count(
      List(Binding("x", a), Binding("s", Function(List(a), a))),
      Function(List(int), Sum(List(Product(Nil), a)))
    )
    val wide = IntSize.pow(
      FiniteSize(BigInt(Int.MaxValue) + 1)
    )
    (byte.atLeast(128) must beTrue)
      .and(byte.atLeast(129) must beFalse)
      .and(byte.tier must beSome(Tier.Finite))
      .and(settled must beLike {
        case Bounded(space) =>
          (space.hasInfinite must beTrue).and(space.upperBound must beFalse)
      })
      .and(settled.atLeast(2) must beTrue)
      .and(settled.tier must not(beSome(Tier.Finite)))
      .and(Count.estimated(wide) === Unresolved(List(Size.PastWidth)))
  }

}
