package cardinality.analysis.inhabitation

import scala.util.Random

import cardinality.capacity.Tiered
import org.specs2.mutable.Specification

class NaturalSpec extends Specification {
  import Natural.*
  import NaturalSyntax.*

  private def n(value: BigInt): Natural = Natural(value)
  // specs2 defines a `^` on every type, inherited here: this overload keeps `Natural`'s.
  extension (a: Natural) private def ^(b: Natural): Natural = NaturalSpec.power(a, b)
  private val two37 = BigInt(2).pow(37)

  "Natural" should {
    "keep every value that fits a literal as a literal" in {
      (pow(4, 16) === Lit(BigInt(2).pow(32)))
        .and(pow(2, 65535) === Lit(BigInt(2).pow(65535)))
        .and(pow(2, 65536) === Pow(Lit(2), Lit(65536)))
        .and(n(BigInt(2).pow(65535)) * n(2) === Pow(Lit(2), Lit(65536)))
        .and(pow(2, 65536).toBigInt must beNone)
        .and(n(12).toBigInt must beSome(BigInt(12)))
    }

    "reduce literal bases to their roots and merge equal bases" in {
      (pow(4, 40000) === pow(2, 80000))
        .and(pow(9, 40000) === pow(3, 80000))
        .and(pow(12, 30000) === (pow(2, 60000) * pow(3, 30000)))
        .and((pow(2, pow(2, 37)) ^ n(256)) === pow(2, pow(2, 45)))
        .and((n(BigInt(2).pow(32)) * pow(2, pow(2, 37))) === pow(2, n(two37 + 32)))
        .and((pow(2, pow(2, 37)) * pow(2, pow(2, 37))) === pow(2, pow(2, 38)))
        .and((n(3) * pow(3, 50000)) === pow(3, 50001))
    }

    "merge like terms of a sum" in {
      val big = pow(2, pow(2, 37))
      ((big + big) === pow(2, n(two37 + 1)))
        .and((n(3) * big + big) === pow(2, n(two37 + 2)))
        .and((big + n(2)) === Sum(List(big, Lit(2))))
        .and((n(2) + big + n(5)) === Sum(List(big, Lit(7))))
    }

    "answer zero and one exactly" in {
      val big = pow(2, pow(2, 37))
      ((big * Zero) === Zero)
        .and((Zero * big) === Zero)
        .and((big * One) === big)
        .and((One ^ big) === One)
        .and((big ^ Zero) === One)
        .and((Zero ^ big) === Zero)
        .and((big ^ One) === big)
        .and((big != Zero) must beTrue)
        .and((big != One) must beTrue)
        .and((big + Zero) === big)
    }

    "render deterministically" in {
      (pow(2, pow(2, 37)).render === "2^(2^37)")
        .and(pow(BigInt(2).pow(32) + 1, pow(2, 32)).render === "4294967297^(2^32)")
        .and(pow(2, n(two37 + 32)).render === "2^137438953504")
        .and(pow(2, pow(2, n(two37 + 37))).render === "2^(2^137438953509)")
        .and(pow(2, 65536).render === "2^(2^16)")
        .and(n(255).render === "255")
        .and(n(256).render === "2^8")
        .and(n(BigInt(2).pow(32)).render === "2^32")
        .and(n((BigInt(2).pow(32) + 1).pow(3)).render === "79228162569604569827557507073")
        .and(n((BigInt(2).pow(32) + 1).pow(4)).render === "4294967297^4")
        .and(n(BigInt(3) * BigInt(2).pow(200)).render === "3·2^200")
        .and(n((BigInt(2).pow(32) + 1).pow(64) * 4).render === "4294967297^64·4")
        // Rendering keeps the normal form's root policy: an odd part wider than 4,096 bits is its
        // own root, so it prints in digits, the middle ones left out past 100.
        .and {
          val odd = (BigInt(2).pow(32) + 1).pow(256)
          n(odd * 4).render ===
            s"${odd.toString.take(12)}…${odd % BigInt(10).pow(12)} (2467 digits)·4"
        }
        .and(n(BigInt(10).pow(99) + 1).render === s"1${"0" * 98}1")
        .and(n(BigInt(10).pow(100) + 1).render === "100000000000…000000000001 (101 digits)")
        .and(n(BigInt(2).pow(101) + 1).render === (BigInt(2).pow(101) + 1).toString)
        .and(Inhabitation.Count.Finite(BigInt(2).pow(2048)).render === "2^2048")
        .and((pow(2, pow(2, 37)) + n(2)).render === "2^(2^37) + 2")
        .and((n(3) * pow(2, pow(2, 37))).render === "3·2^(2^37)")
        .and(
          ((pow(2, pow(2, 37)) + n(1)) ^ n(BigInt(2).pow(32))).render ===
            "(2^(2^37) + 1)^(2^32)"
        )
        .and(pow(2, 65536).nodes === 3)
        .and(pow(2, pow(2, 37)).height === 1)
    }

    "bound the representation, not the magnitude" in {
      def budget(limit: String)(value: => Natural) =
        value must throwA[Exceeded].like { case e => e.getMessage must contain(limit) }
      val terms = (0 until 300).map(k => pow(2, n(two37 + k)))
      budget("nodes")(terms.reduce(_ + _))
        .and(budget("power tower")((1 to 9).foldLeft(n(65536))((t, _) => pow(2, t))))
        .and((1 to 8).foldLeft(n(65536))((t, _) => pow(2, t)).height === 8)
        .and(
          // An odd product wider than a literal has no power of two to carry it.
          budget("literal")(n(BigInt(3).pow(41000)) * n(BigInt(3).pow(1000)))
        )
        .and(pow(3, 42000) === Pow(Lit(3), Lit(42000)))
    }

    "agree with exact integers where they fit" in {
      val random = new Random(20261031)
      val checks = (1 to 400).map { _ =>
        val (a, b) = (BigInt(random.nextInt(1 << 20)), BigInt(random.nextInt(1 << 20)))
        val e = BigInt(random.nextInt(40))
        (n(a) + n(b) === Lit(a + b))
          .and(n(a) * n(b) === Lit(a * b))
          .and((n(a) ^ n(e)) === Lit(a.pow(e.toInt)))
      }
      checks.reduce(_ and _)
    }

    "be commutative and associative on symbolic values" in {
      val random = new Random(7)
      val pool = List(
        n(2),
        n(3),
        n(BigInt(2).pow(32)),
        n(BigInt(2).pow(32) + 1),
        pow(2, pow(2, 37)),
        pow(BigInt(2).pow(32) + 1, pow(2, 32)),
        pow(3, 50000),
        pow(2, pow(2, 37)) + n(1)
      )
      def pick() = pool(random.nextInt(pool.size))
      val checks = (1 to 200).map { _ =>
        val (a, b, c) = (pick(), pick(), pick())
        ((a + b) === (b + a))
          .and((a * b) === (b * a))
          .and(((a + b) + c) === (a + (b + c)))
          .and(((a * b) * c) === (a * (b * c)))
          .and(((a ^ n(3)) ^ n(5)) === (a ^ n(15)))
      }
      checks.reduce(_ and _)
    }
  }

  "Card" should {
    "keep coefficients and multiply tiers" in {
      import Card.*
      val many = Card.exact(5)
      val two = Card.exact(2)
      ((Omega * zero) === zero)
        .and((zero * Omega) === zero)
        .and((Omega * many) === Tiered(Natural.Zero, Natural.Zero, Natural(5), Natural.Zero)())
        .and((many + Omega) === Tiered(Natural.Zero, Natural.Zero, Natural.One, Natural(5))())
        .and(((Omega * two) * (Omega * Card.exact(3))) === Power * Card.exact(6))
        .and((Omega + one).pow(two) === Power + Omega * two + one)
        .and(zero.pow(Omega) === zero)
        .and(one.pow(Omega) === one)
        .and(Omega.pow(zero) === one)
        .and(Omega.pow(many) === Power)
        .and(Omega.pow(Omega) === Epsilon)
        .and(many.pow(two) === Card.exact(25))
    }

    "raise a finite base over an infinite exponent by its omega coefficient" in {
      import Card.*
      val many = Card.exact(5)
      val two = Card.exact(2)
      // b^(cω + n) = ω^c · b^n: b^ω = ω, b^(ω + 2) = b²·ω, b^(2ω) = ω², and b^(ω²) the ε₀ tier.
      (many.pow(Omega) === Omega)
        .and(many.pow(Omega + two) === Omega * Card.exact(25))
        .and(many.pow(Omega * two) === Power)
        .and(two.pow(Omega * two) === two.pow(Omega) * two.pow(Omega))
        .and(many.pow(Power) === Epsilon)
    }
  }

}

object NaturalSpec {
  private def power(a: Natural, b: Natural): Natural = a ^ b
}
