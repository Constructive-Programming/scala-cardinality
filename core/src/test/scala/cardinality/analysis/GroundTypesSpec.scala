package cardinality.analysis

import cardinality.Pending
import cardinality.analysis.inhabitation.*
import org.specs2.Specification
import org.specs2.execute.Result

class GroundTypesSpec extends Specification with InventoryFixtures {
  import Inhabitation.Count
  import Natural.apply as N
  import NaturalSyntax.pow

  def is = s2"""
    Transparent fixed-width ground types
      an Int endomorphism is every function Int → Int              $intEndo
      an Int input splits a choice uniformly                       $intChoice
      ground goals are their literals                              $literals
      a byte endomorphism materializes exactly                     $byteEndo
      a char predicate is 2^(2^16)                                 $charPredicate
      sum payloads compose with the split                          $payloads
      producers take literal arguments                             $producers
      unit, absent and absurd goals                                $degenerate
      productive cycles over atoms stay ω                          $atomCycle
      parameter order does not change the form                     $orderInvariant
      receiver fields and declared slots are supplied values       $receiver
      wider words multiply exponents                               $wider
      floating point counts its equals classes                     $floats
    Countable ground (String)
      String goals are ω                                           $stringGoal
      a String input saturates 0 / 1 / ω                           $stringSplit
      qualified spellings name the same types                      $qualified
    Closed values
      closed callables split by their value space                  $closedBooleans
      a declared ground member is a supplied value                 $nullaryDeclared
      an infinite closed space saturates                           $closedInfinite
      an empty closed value makes the context absurd               $emptyClosed
      closed repeated arguments are transparent sequences          $closedRepeated
      a function type's repeated parameter is a sequence (no Scala) ${Pending.rejectedFixture(
      repeatedFunctionType
    )}
    Constructors read closed positions by exact value space
      a sum position is exact, not a rounded bound                 $optionPosition
      a colliding closed position is a value space, not functions  $collision
      a finite function position stays finite                      $finiteFunctionPosition
      an infinite closed position keeps the estimate's tier         $infinitePosition
      a mixed position is read field by field                       $mixed
      a supplied list is one of every length's values               $suppliedList
    Boundary
      a ground-result callable on an atom is split by its literals $groundCallable
      a closed Int callable is never ω                             $closedCallable
      an export binds a ground name; a given import binds none     $exported
      a source alias still shadows the builtin                     $sourceShadow
      a literal type is one constant of its ground type            $literalType
      higher-order use of a ground domain stays unresolved         $higherOrder
      repeated atoms are eliminated by length                      $repeatedAtoms
  """

  private def count(code: String): Count = count(code, "f")
  private val two32 = BigInt(2).pow(32)
  private val two37 = BigInt(2).pow(37)

  def intEndo = {
    val c = count("def f(x: Int): Int = x")
    (c === Count.Symbolic(pow(2, pow(2, 37)))).and(c.render === "2^(2^37)")
  }

  def intChoice =
    count("def f[A](n: Int, a: A, b: A): A = a") === Count.Symbolic(pow(2, pow(2, 32)))

  def literals =
    bySource(count)(
      two32 -> "def f: Int = 0",
      BigInt(2).pow(64) -> "def f: Long = 0",
      65536 -> "def f: Char = 'a'",
      65536 -> "def f: Short = 0",
      256 -> "def f: Byte = 0",
      BigInt(2).pow(64) -> "def f: (Int, Int) = (0, 0)"
    ).and(count("def f: Int = 0").render === "2^32")

  def byteEndo = {
    val c = count("def f(b: Byte): Byte = b")
    (c === Count.Finite(BigInt(2).pow(2048))).and(c.render === "2^2048")
  }

  def charPredicate = {
    val c = count("def f(c: Char): Boolean = true")
    (c === Count.Symbolic(pow(2, 65536))).and(c.render === "2^(2^16)")
  }

  def payloads =
    bySource(count)(
      Count.Symbolic(pow(2, N(two37 + 32))) -> "def f(o: Option[Int]): Int = 0",
      Count.Symbolic(pow(two32 + 1, pow(2, 32))) -> "def f(x: Int): Option[Int] = None",
      Count.Symbolic(pow(2, N(two32 + 2))) -> "def f(e: Either[Int, Boolean]): Boolean = true"
    )

  def producers =
    bySource(count)(
      two32 -> "def f[A](g: Int => A): A = g(0)",
      Count.Symbolic(pow(2, pow(2, 37))) -> "def f[A](g: Int => A, x: Int): A = g(x)",
      BigInt(2).pow(33) -> "def f[A](g: Int => A, h: Int => A): A = g(0)",
      Count.Symbolic(pow(two32 + 1, pow(2, 32))) -> "def f[A](x: Int, g: Int => A, a: A): A = a"
    )

  def degenerate =
    bySource(count)(
      1 -> "def f[A](n: Int, a: A): A = a",
      0 -> "def f[A](n: Int): A = ???",
      1 -> "def f(n: Int): Unit = ()",
      1 -> "def f(n: Int, z: Nothing): Int = n"
    )

  // `step` iterated on `a` is μX. 1 + X, ω, chosen anew for every Int the body cases on:
  // ω^(2^32), the ωⁿ tier. With the Int an argument of `step`, each lap has 2^32 choices,
  // μX. 1 + 2^32·X: its iterates finite, ω.
  def atomCycle =
    bySource(count)(
      Count.Power -> "def f[A](x: Int, step: A => A, a: A): A = a",
      Count.Countable -> "def f[A](step: (A, Int) => A, a: A): A = a"
    )

  def orderInvariant = {
    val a = count("def f(x: Int, b: Byte): Int = x")
    val b = count("def f(b: Byte, x: Int): Int = x")
    (a === Count.Symbolic(pow(2, pow(2, 45)))).and(a === b).and(a.render === b.render)
  }

  def receiver =
    bySources(count)(
      Count.Symbolic(
        pow(2, pow(2, 69))
      ) -> "Span.width" -> "case class Span(start: Int, end: Int) { def width: Int = end - start }",
      Count.Symbolic(
        pow(2, pow(2, 37))
      ) -> "Env.pick" -> "abstract class Env { val n: Int; def pick(): Int = n }"
    )

  def wider =
    bySource(count)(
      Count.Symbolic(pow(2, pow(2, 36))) -> "def f(x: Short, y: Short): Short = x",
      Count.Symbolic(pow(2, pow(2, 64))) -> "def f(x: Long): Boolean = true"
    )

  def floats = {
    // binary32 has 2^24 − 2 NaN patterns, binary64 2^53 − 2; `equals` makes each set one value.
    val float = two32 - BigInt(2).pow(24) + 3
    bySource(count)(
      BigInt("4278190083") -> "def f: Float = 0f",
      BigInt("18437736874454810627") -> "def f: Double = 0.0",
      Count.Symbolic(pow(2, N(float))) -> "def f(x: Float): Boolean = true"
    ).and(float === BigInt("4278190083"))
  }

  // A String is one of countably many literals, ω. A String of a String is (ω)^ω = ε₀; of a Byte,
  // ω^256, the ωⁿ tier.
  def stringGoal =
    bySource(count)(
      Count.Countable -> "def f: String = \"\"",
      Count.Epsilon -> "def f(s: String): String = s",
      Count.Power -> "def f(b: Byte): String = \"\""
    )

  def stringSplit =
    bySource(count)(
      1 -> "def f[A](s: String, a: A): A = a",
      0 -> "def f[A](s: String): A = ???",
      1 -> "def f(s: String): Unit = ()",
      1 -> "def f(s: String, z: Nothing): String = s",
      Count.Countable -> "def f[A](s: String, a: A, b: A): A = a",
      Count.Countable -> "def f(s: String): Boolean = true",
      Count.Epsilon -> "def f[A](s: String, g: String => A): A = g(s)"
    )

  // `Predef.String` is relative to the root import of `scala.Predef`: a top-level package `Predef`
  // outside the sources would outrank it (Scala 3.9.0 fixture), but none is assumed (the
  // never-shadowed assumption), so it is the builtin like the fully qualified spellings: a alone.
  def qualified =
    bySource(count)(
      count("def f(x: Int): Int = x") -> "def f(x: scala.Int): Int = x",
      Count.Countable -> "def f[A](x: java.lang.String, a: A, b: A): A = a",
      1 -> "def f[A](x: Predef.String, a: A): A = a",
      1 -> "def f[A](x: scala.Predef.String, a: A): A = a"
    )

  def closedBooleans =
    bySource(count)(
      16 -> "def f(g: Boolean => Boolean): Boolean = g(true)",
      256 -> "def f(g: Boolean => Boolean, x: Boolean): Boolean = x",
      256 -> "def f(g: Boolean => Boolean): Boolean => Boolean = g",
      16 -> "def f[A](g: Boolean => Boolean, a: A, b: A): A = a",
      2 -> "def f[A](g: Unit => Unit, a: A, b: A): A = a"
    )

  def nullaryDeclared =
    // No producer of B: 0, as for the reviewed CanGet.get, not an elimination reason.
    bySources(count)(
      0 -> "V.head" -> "trait V[B] { def head: B; def length: Int }",
      Count.Symbolic(
        pow(2, pow(2, 37))
      ) -> "V.pick" -> "trait V { def n: Int; def pick: Int }"
    )

  def closedInfinite =
    bySource(count)(
      Count.Countable -> "def f(p: String => Boolean): Boolean = p(\"\")",
      1 -> "def f[A](p: String => Boolean, a: A): A = a"
    )

  def emptyClosed =
    bySource(count)(
      1 -> "def f(g: Int => Nothing): Int = 0",
      1 -> "def f[A](g: Int => Nothing): A = ???"
    )

  def closedRepeated =
    bySource(count)(
      Count.Countable -> "def f(xs: Int*): Int = 0",
      1 -> "def f[A](xs: Int*)(a: A): A = a",
      Count.Countable -> "def f(xs: Boolean*): Boolean = true"
    )

  // Scala's function types take no repeated parameter (scalac stops at the `*`, and reads on as
  // `Int => A`): the fixture is read as written. Read so, g is a function of a list of Ints: one
  // result for each list, ω.
  def repeatedFunctionType = count("def f[A](g: (Int*) => A): A = g()") === Count.Countable

  def optionPosition = {
    // 2^64 + 2^32, which the estimate rounds to the bound 2^65.
    val c = count("case class P3(x: Int, y: Option[Int])", "P3.<init>")
    (c === Count.Finite(BigInt("18446744078004518912"))).and(c.render === "18446744078004518912")
  }

  def collision = {
    def pkg(name: String) =
      s"package $name\nfinal case class Inner(b: Byte)\nfinal case class Outer(x: Long, i: Inner)\n" +
        "final case class C(n: String)\nfinal case class O(id: Long, c: C)"
    val rows = cardinality.Compiled.analyze(inputs("a.scala" -> pkg("ka"), "b.scala" -> pkg("kb")))
    // |Long|·|Inner| = 2^64 · 2^8, not 2^64 · (2^8)^(2^8). |Long|·|C| is 2^64·ω; the row reads the
    // infinite position through the estimate, which gives `Long` its capacity, the bound ≤2^64
    // (v1.md §2): it prints ≤2^64·ω.
    (rows.filter(_.name.endsWith(".Outer.<init>")).map(_.count).distinct === List(
      Count.Finite(BigInt(2).pow(72))
    )).and(
      rows.filter(_.name.endsWith(".O.<init>")).map(_.count.render).distinct === List("≤2^64·ω")
    )
  }

  def finiteFunctionPosition =
    // |Int|^|Int => Int| = (2^32)^(2^(2^37)) = 2^(2^(2^37 + 5)); the estimate says ω.
    count("case class F(f: (Int => Int) => Int)", "F.<init>") ===
      Count.Symbolic(pow(2, pow(2, N(two37 + 5))))

  // `String => String` is ε₀. `Name`'s |String|·|Int| is 2^32·ω; through the estimate `Int` is its
  // capacity, the bound ≤2^32 (v1.md §2): the row prints ≤2^32·ω.
  def infinitePosition =
    (count("case class Reducer(run: String => String)", "Reducer.<init>").render === "ε₀")
      .and(count("case class Name(n: String, k: Int)", "Name.<init>").render === "≤2^32·ω")

  // Split field by field (ruling 2026-12-08). `M`: `p._1` is the one `A` supplied, `p._2` 2^32
  // Ints, 2^32. `C`: `p._1` and `y` each one of the two `A`s, `p._2` 2 Booleans, 2 × 2 × 2 = 8, as
  // `(a: A, b: Boolean, y: A)` would be. `D`: `f`, `!f` and the two constants, 4. A sum mixing them
  // has no exact reading (`E`; `EstimatesSpec.mixedSum`). A sequence's element is split as a
  // tuple: a list of any length of them, its own elements supplying the `A`s, ω (`L`, of Booleans;
  // `I`, of Ints), as `Rest[A](xs: Ph[A]*)` is; one whose element has an empty field holds only
  // the empty list, 1 (`N`), and one with an infinite field more at each length, ε₀ (`T`). A polymorphic member is a function too: `S`'s record holds
  // `size[A]: F[A] => Long`, and the one built from the supplied `s` is a Long of `s.size(fa)`,
  // (2^64)^(2^64) = 2^(2^70).
  def mixed =
    bySources(count)(
      BigInt(2).pow(32) -> "M.<init>" -> "case class M[A](p: (A, Int))",
      8 -> "C.<init>" -> "case class C[A](p: (A, Boolean), y: A)",
      4 -> "D.<init>" -> "case class D[A](f: A => Boolean)",
      "constructor position mixes type parameters with transparent ground values: e" ->
        "E.<init>" -> "case class E[A](e: Either[A, Boolean])",
      1 -> "N.<init>" -> "case class N[A](l: List[(A, Nothing)])",
      Count.Symbolic(
        pow(2, pow(2, N(70)))
      ) -> "S.<init>" ->
        "trait Sz[F[_]] { def size[A](fa: F[A]): Long }\ncase class S[F[_]](s: Sz[F])"
    ).and(count("case class I[A](l: List[(A, Int)])", "I.<init>").render === "ω")
      .and(count("case class L[A](l: List[(A, Boolean)])", "L.<init>").render === "ω")
      .and(count("case class T[A](l: List[(A, String)])", "T.<init>").render === "ε₀")
      .and(count("case class S[A](l: List[Either[A, String]])", "S.<init>").render === "ε₀")

  // A supplied list is one of `Σₙ |X|ⁿ`: ω of Booleans, `2^ω = ω`; of Strings `1 + ω + ω² + …`, whose
  // degree has no bound, ε₀, as `def g: List[String]` is, and `2^ε₀ = ε₀`.
  def suppliedList =
    bySource(count)(
      Count.Countable -> "def f(xs: List[Boolean]): Boolean = true",
      Count.Epsilon -> "def f(xs: List[String]): Boolean = true",
      Count.Epsilon -> "def f(xs: List[List[Boolean]]): Boolean = true",
      1 -> "def f(xs: List[Nothing], u: Unit): Unit = u"
    )

  // `g(a)` is eliminated once by its literals (capabilities C10): an Int-valued function of one Int,
  // (2^32)^(2^32) = 2^(2^37). With `h: Int => A` the arguments of `g` are `a` and `h(n)` for every
  // literal `n`, 2^32 + 1 of them: an Int of 2^32 + 1 Ints, (2^32)^((2^32)^(2^32 + 1)), which is
  // 2^(2^5 · 2^(2^37 + 2^5)) = 2^(2^(2^37 + 37)). A String result splits into countably
  // many literals, and a String of one String is (ω)^ω = ε₀.
  def groundCallable =
    bySource(count)(
      Count.Symbolic(pow(2, pow(2, 37))) -> "def f[A](g: A => Int, a: A): Int = g(a)",
      Count.Symbolic(
        pow(2, pow(2, N(two37 + 37)))
      ) -> "def f[A](g: A => Int, h: Int => A, a: A): Int = g(a)",
      Count.Epsilon -> "def f[A](a: A, h: A => String): String = h(a)"
    )

  def closedCallable =
    // Finite — the functionals of (g, x) — never the ω a producer cycle would claim.
    count("def f(g: Int => Int, x: Int): Int = g(x)") ===
      Count.Symbolic(pow(2, pow(2, N(two37 + 37))))

  // `export foo.Int` defines `Int` as an alias of a declaration the sources do not supply, `?` (an
  // unsupplied declaration, v1.md §2), worded by the package the classpath does not hold; a given
  // selector brings the given instance `""` (a fixed value, no input) and no type name.
  def exported =
    refused(
      count(
        "export foo.Int\ndef f(x: Int): Int = x" + cardinality.Compiled.withheld(
          "package foo\nclass Int"
        )
      ),
      "a member the classpath does not hold: foo"
    )
      .and(
        // A given selector binds no type name: f is the plain String => String, ω^ω = ε₀
        // (docs/plans/omega-polynomials.md).
        count(
          "object foo { given String = \"\" }\nimport foo.given String\ndef f(x: String): String = x"
        ) === Count.Epsilon
      )

  def sourceShadow =
    bySource(count)(
      1 -> "type Int = Unit\ndef f(x: Int): Int = x",
      4 -> "object H { type Int = Boolean }\nimport H.Int\ndef f(x: Int): Int = x"
    )

  // `x: 3` is the constant 3, which a body writes anyway: every Int on a one-point domain (2^32).
  def literalType = count("def f(x: 3): Int = x") === Count.Finite(two32)

  def higherOrder =
    refused(
      count("def f[A](h: (Int => A) => A): A = ???"),
      "Higher-order application is unsupported"
    )

  // `fs` empty: only x (1); one f: x, f(x), f(f(x)), … — ω; and so for every length n ≥ 1,
  // c(n) = ω. The method is a choice for every length: Π_n c(n) = ω^ω = ε₀. `xs: A*` into an
  // Int: every length has 2^32 Int constants, so c(0) ≥ 2 and c(1) ≥ 2: (2^32)^ω = ω.
  def repeatedAtoms =
    bySource(count)(
      Count.Epsilon -> "def f[A](x: A)(fs: (A => A)*): A = x",
      Count.Countable -> "def f[A](xs: A*): Int = 0"
    )

}
