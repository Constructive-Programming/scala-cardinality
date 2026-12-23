package cardinality.analysis.resolution

import cardinality.Pending
import cardinality.analysis.inhabitation.*
import cardinality.reporting.Report
import org.specs2.Specification

class SingletonIntersectionMethodSpec extends Specification {
  import Inhabitation.{Count, Shape}

  def is = s2"""
    Singleton and intersection method shapes
      count an accessible empty module and constructor             $module
      preserve a supplied stable path and its widened provenance   $stable
      normalize stable alias identity                              ${Pending.knownLoss(alias)}
      keep different singleton identities distinct                  $identities
      eliminate idempotent intersections without multiplying        $idempotent
      refine a proven singleton with Singleton                      $marker
      refuse a `Singleton` bound by an unsupplied import            ${Pending.rejectedFixture(
      markerRebound
    )}
      refine a stable path by its own type binder                    $binder
      keep distinct module intersections empty                      $disjoint
      reject uncertain stable-value overlap                         $overlap
      tuple open traits' members; reject structural intersections  $unsupported
      count a member two open traits share once                    $shared
      refuse a shared member of two signatures                     $sharedApart
      count a shared member a part implements and a class overrides $sharedConcrete
      count a shared member once as the narrower part has it        $sharedNarrower
      count a shared member with type parameters of its own once    $sharedPolymorphic
      preserve module member environment diagnostics                $members
      reject inaccessible paths and alias leaks                     ${Pending.rejectedFixture(
      access
    )}
      reject forward references; a missing path is terminal         ${Pending.knownLoss(negative)}
      reject a var's singleton                                      ${Pending.rejectedFixture(
      negativeVar
    )}
  """

  private def entry(code: String, name: String = "pick"): Report.Entry =
    cardinality.Compiled
      .analyze(
        cardinality.Compiled.inputs("Singletons.scala" -> code)
      )
      .find(_.name == name)
      .get

  private def unknown(code: String, name: String = "pick") =
    entry(code, name).count must beLike { case Count.Unresolved(_) => ok }

  def module =
    (entry("object Token\ndef pick(): Token.type = Token").count === Count.Finite(1))
      .and(
        entry("object Token\ncase class Box(x: Token.type)", "Box.<init>").count === Count.Finite(1)
      )

  def stable =
    (entry("def pick[A](x: A): x.type = x").count === Count.Finite(1))
      .and(entry("def pick[A](x: A)(same: x.type): A = same").count === Count.Finite(1))

  def alias =
    entry(
      "class Env[A](val x: A) { val alias: A = x; def pick(): x.type & alias.type = ??? }",
      "Env.pick"
    ).count === Count.Finite(1)

  def identities = {
    val a = Shape.Singleton("a", None)
    val b = Shape.Singleton("b", None)
    (a !== b)
      .and(a !== Shape.Product(Nil))
      .and(entry("object A\nobject B\ndef pick(x: A.type): B.type = B").count === Count.Finite(1))
  }

  def idempotent =
    (entry("def pick[A](x: A, y: A): A & A = x").count === Count.Finite(2))
      .and(entry("def pick(x: Boolean & Boolean): Boolean = x").count === Count.Finite(4))

  def marker =
    (entry("object Token\ndef pick(): Token.type & Singleton = Token").count === Count.Finite(1))
      .and(entry("def pick[A](x: A): scala.Singleton & x.type = x").count === Count.Finite(1))

  // `custom` is not supplied, and no class of that name types the body: the fixture is read as
  // written.
  def markerRebound =
    unknown("object Token\nimport custom.Singleton\ndef pick(): Token.type & Singleton = Token")

  def disjoint =
    entry("object A\nobject B\ndef pick(): A.type & B.type = ???").count === Count.Finite(0)

  def binder =
    (entry("def pick[A](x: A): x.type & A = x").count === Count.Finite(1))
      .and(entry("def pick[A](x: A): A & x.type = x").count === Count.Finite(1))
      // `val x`: a method's type may not name a private member.
      .and(unknown("class Env[A](val x: A) { def pick[A](): x.type & A = ??? }", "Env.pick"))

  def overlap =
    unknown("def pick[A](x: A, y: A): x.type & y.type = ???")

  // Owner ruling 2026-12-21 (register D44): `A & B`, two open traits nothing supplied extends
  // both of, is not empty. A new body may implement both at once, so a value is any tuple of the
  // members of both: `(a, b)`. `pick` builds an `A`, a tuple `(a)`, from that input, as many ways as
  // `def f(a: Int, b: Int): Int` has bodies, (2^32)^(2^64). With Boolean members it is 2^(2·2) = 16,
  // and `mk` builds the tuple `(a, b)` (4 values) from a Boolean, 4^2 = 16. It was `?`, refused as
  // an intersection "a class outside the program may implement".
  def unsupported =
    (entry("trait A { def a: Int }\ntrait B { def b: Int }\ndef pick(x: A & B): A = x").count ===
      entry("def f(a: Int, b: Int): Int = a", "f").count)
      .and(
        entry(
          "trait A { def a: Boolean }\ntrait B { def b: Boolean }\ndef pick(x: A & B): A = x"
        ).count === Count.Finite(16)
      )
      .and(
        entry(
          "trait A { def a: Boolean }\ntrait B { def b: Boolean }\ndef mk(c: Boolean): A & B = ???",
          "mk"
        ).count === Count.Finite(16)
      )
      .and(unknown("def pick[A](x: A): (A, A) & A = ???"))
      .and(unknown("def pick(): String & Singleton = ???"))

  // Register D44: a member several parts share is one member a new body implements once. `declared`:
  // `s` alone, 2 values, 2^2 = 4. `three`: `(s, t)`, 2^4 = 16. `inherited`: `(b, c, d)`, 8, 2^8; as a
  // result 8^2 = 64. `generic`: `eqv: Boolean^4` 16 and `hash: Boolean^2` 4, 2^64; over `A`, from
  // `a` alone, `eqv(a, a)` and `hash(a)`, 2^4 = 16. `written`: `P` and `Q` name their parameters
  // apart, and both give `p: Boolean` beside `q`, 4, 2^4 = 16; over `A` the one `A` is `p`, 1.
  // `nested`: `o: S2` keeps its own `s`, so `(s, o)` is 4 and 2^4 = 16. `method`: `m: Boolean => Boolean`
  // 4 beside `c`, 8, 2^8 = 256. `unit`: `u: Unit` is one value, `(c, d)` 4, 16.
  def shared = {
    val traits =
      """|trait S1 { def s: Boolean }
         |trait S2 { def s: Boolean }
         |trait S3 { def s: Boolean; def t: Boolean }
         |trait Base { def b: Boolean }
         |trait V extends Base { def c: Boolean }
         |trait W extends Base { def d: Boolean }
         |trait Eqv[A] { def eqv(x: A, y: A): Boolean }
         |trait Copy[A] extends Eqv[A]
         |trait Hash[A] extends Eqv[A] { def hash(x: A): Boolean }
         |trait P[X] { def p: X }
         |trait Q[Y] { def p: Y; def q: Boolean }
         |trait N { def s: Boolean; def o: S2 }
         |trait M1 { def m(x: Boolean): Boolean }
         |trait M2 { def m(y: Boolean): Boolean; def c: Boolean }
         |trait U1 { def u: Unit; def c: Boolean }
         |trait U2 { def u: Unit; def d: Boolean }
         |""".stripMargin
    def count(signature: String) = entry(s"${traits}def pick$signature = ???").count
    (count("(x: S1 & S2): Boolean") === Count.Finite(4))
      .and(count("(x: S1 & S2 & S3): Boolean") === Count.Finite(16))
      .and(count("(x: V & W): Boolean") === Count.Finite(256))
      .and(count("(x: Boolean): V & W") === Count.Finite(64))
      .and(count("(x: Copy[Boolean] & Hash[Boolean]): Boolean") === Count.Finite(BigInt(2).pow(64)))
      .and(count("[A](x: Copy[A] & Hash[A], a: A): Boolean") === Count.Finite(16))
      .and(count("(x: P[Boolean] & Q[Boolean]): Boolean") === Count.Finite(16))
      .and(count("[A](x: P[A] & Q[A]): A") === Count.Finite(1))
      .and(count("(x: S2 & N): Boolean") === Count.Finite(16))
      .and(count("(x: M1 & M2): Boolean") === Count.Finite(256))
      .and(count("(x: U1 & U2): Boolean") === Count.Finite(16))
  }

  // `s` is `true` in one part and `false` in the other, neither of which stands for the other.
  def sharedApart =
    unknown(
      "trait R { def s: Boolean }\ntrait R1 extends R { def s: true }\n" +
        "trait R3 extends R { def s: false }\ndef pick(x: R1 & R3): Boolean = ???"
    )

  // `narrow`: `R1` narrows `s` to `true`, so `x` is its `z`, 2, and `pick` 2^2 = 4, whichever part is
  // written first. `code`: `Q` inherits `k`, which `X` overrides, and nothing overrides the `k` of
  // `S`, so in a value of both `k` is `S`'s code; `z`, which both inherit, is one Boolean: 4.
  def sharedNarrower = {
    val narrow =
      "trait R { def s: Boolean }\ntrait R1 extends R { def s: true }\n" +
        "trait R3 extends R { def z: Boolean }\n"
    val code =
      """|trait P { def k: Boolean = true; def z: Boolean }
         |trait Q extends P
         |class X extends Q { override def k: Boolean = false; def z: Boolean = true }
         |trait S extends P { override def k: Boolean = false }
         |""".stripMargin
    List(
      s"${narrow}def pick(x: R1 & R3): Boolean = ???",
      s"${narrow}def pick(x: R3 & R1): Boolean = ???",
      s"${code}def pick(x: Q & S): Boolean = ???",
      s"${code}def pick(x: S & Q): Boolean = ???"
    ).map(entry(_).count) === List.fill(4)(Count.Finite(4))
  }

  // `U1` and `U2` declare one `pick`, whatever its type parameter is called: 2 values. Beside
  // `bit` a value of both is one of 4, and a Boolean of it one of 2^4 = 16. A `Functor[Option]`'s `map`
  // is one of 2 (it maps `Some(a)` to `None` or to `Some(f(a))`), its `pure` of 2, its `empty` one,
  // so `both` is 2 · 2 · 1 = 4.
  def sharedPolymorphic = {
    val traits =
      """|trait U1 { def pick[A](x: A, y: A): A }
         |trait U2 { def pick[B](a: B, b: B): B; def bit: Boolean }
         |trait Functor[F[_]] { def map[A, B](fa: F[A])(f: A => B): F[B] }
         |trait Pure[F[_]] extends Functor[F] { def pure[A](a: A): F[A] }
         |trait Empty[G[_]] extends Functor[G] { def empty[A]: G[A] }
         |""".stripMargin
    List(
      "(x: U1 & U2): Boolean",
      ": U1 & U2",
      ": Pure[Option] & Empty[Option]"
    ).map(signature => entry(s"${traits}def give$signature = ???", "give").count) ===
      List(16, 4, 4).map(Count.Finite(_))
  }

  // As cats-kernel's `Order & Hash`: `Ord` implements `eqv`, which `Ints` overrides, so it varies
  // in `Ord` too and is the one member `Hash` leaves abstract. `x` is `(eqv, cmp, hash)`: over one
  // `a: A` each is a Boolean, 8, 2^8 = 256. `both`, `b` concrete in either part and overridden by
  // `X`, is one Boolean, 2^2 = 4.
  def sharedConcrete = {
    val order =
      """|trait Eqv[A] { def eqv(x: A, y: A): Boolean }
         |trait Ord[A] extends Eqv[A] {
         |  def cmp(x: A, y: A): Boolean
         |  def eqv(x: A, y: A): Boolean = cmp(x, y)
         |}
         |trait Hash[A] extends Eqv[A] { def hash(x: A): Boolean }
         |class Ints extends Ord[Int] {
         |  def cmp(x: Int, y: Int): Boolean = x <= y
         |  override def eqv(x: Int, y: Int): Boolean = x == y
         |}
         |def pick[A](x: Ord[A] & Hash[A], a: A): Boolean = ???""".stripMargin
    val both =
      """|trait B { def b: Boolean = true }
         |trait V extends B
         |trait W extends B
         |class X extends V, W { override def b: Boolean = false }
         |def pick(x: V & W): Boolean = ???""".stripMargin
    (entry(order).count === Count.Finite(256))
      .and(entry(both).count === Count.Finite(4))
  }

  // An object with members or a parent is not read as an input; as the result, only Token has the
  // type `Token.type`, whatever Token holds: 1.
  def members =
    unknown("object Token { def produce[A](): A = ??? }; def pick(x: Token.type): Boolean = true")
      .and(
        entry("trait Base\nobject Token extends Base\ndef pick(): Token.type = Token").count ===
          Count.Finite(1)
      )

  def access =
    unknown("object Outer { private object Hidden }; def pick(): Outer.Hidden.type = ???")
      .and(
        unknown(
          "object Outer { private object Hidden; type Leak = Hidden.type }; " +
            "def pick(): Outer.Leak = ???"
        )
      )

  // A forward `val` reference and a use of a block's own object are captures this reading refuses.
  // A name bound nowhere is different: the sources
  // typecheck, so any written `missing.type` is a stable path of some term, and its one value is
  // the goal's one implementation (D-terminal, P6) — `?` here claimed information was absent that
  // the written `.type` itself supplies.
  def negative =
    unknown(
      "def outer[A](x: A): A = { def pick(): later.type = ???; val later = x; x }",
      "outer.pick"
    )
      .and(
        unknown(
          "def outer(): Unit = { def pick(): Later.type = ???; object Later; () }",
          "outer.pick"
        )
      )
      .and(
        entry(
          "def pick(): missing.type = ???" + cardinality.Compiled.withheld("object missing")
        ).count === Count.Finite(1)
      )

  // A var's singleton is no type to Scala (E083), a typing fact: the fixture is read as written.
  def negativeVar = unknown("var x: Boolean = true\ndef pick(): x.type = x")

}
