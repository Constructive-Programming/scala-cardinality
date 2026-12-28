package cardinality

import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.Card
import cardinality.analysis.inhabitation.Inhabitation.Count
import cardinality.analysis.inhabitation.NaturalSyntax.pow
import cardinality.capacity.{FinitePart, Tiers}
import org.specs2.Specification

/** The estimates that replace a refusal (docs/plans/estimates.md): one fixture per fallback, read
  * with estimates on (the other specs pin the exact model, `-Dcardinality.estimates=off`). Each
  * expected count is derived in its example's comment, with the exact count it stands for where one
  * is known.
  */
class EstimatesSpec extends Specification with cardinality.Tables {
  import EstimatesSpec.*

  def is = s2"""
  A refusal with a fallback reading is a marked estimate
    a type member through a parameter is one opaque value         $typeMember
    a recursive occurrence is one value                           $recursive
    a record member that may be the measured one is left out      $selfView
    a member that may call the measured one is a capability       $reentry
    a constructor position takes the same fallback                $constructorReentry
    a count such a member does not change is exact                $confirmedReentry
    a constructor's mixed sum is the product of its alternatives  $mixedSum
    a constructor parameter that is no public field is read as one $shownFields
    a value class the method builds is its field                  $wrappers
    a field a forwarding member shows is exact below subclasses   $forwarded
    a transparent inline result is its declared type              $transparent
    a construction the solver does not vouch for is left out      $unvouched
    lawless applications that nest without end are left out       $nested
    a result package's witness is one its inputs name             $resultPackage
    a result package holding a sequence it builds                 $packageSequence
    a dependency class the model does not hold is one opaque value $dependencyClass
    a polymorphic capability whose caller picks it is left out    $polymorphicLeftOut
    a built function over a sequence ignores it                   $builtOverSequence
    a sequence a capability returns is left unread                $returnedSequence
    and so where the capability has a type member of its own      $packagedSequence
    or where the method builds the package                        $builtPackage
    a goal nesting a type past every supplied one is not built    $growing
    a goal past the state budget is not built                     $stateCut
    calls without end past half the state budget are left out     $familyCut
    a goal past the depth budget is not built                     $depthCut
    a cut below a context with a model hides no absurdity         $modelledCut
    a context with no model found keeps the cap                   $unmodelledCut
    sequences no length settles count at the lengths read         $sequenceFloor
    a map over an open key is its lookup, a bounded constructor free $guessed
    a record's constructor member is the receiver's                $sharedOut
    a wildcard of kind F[_] is one shared rigid constructor        $kindWildcard
    a summoned given is a contextual input                        $summoned
    a macro is a parametric body; code is its value               $staged
    a case clause read past what it does not settle               $clauses
    a capture a nearer scope hides and other code may hold is left out $hiddenCapture
    an estimate of no implementation accepts one                  $zero
    with estimates off, every refusal stands                      $off
  """

  // `Is` holds an `a` its member alone reads: read as a public field, an upper bound.
  // - Built and never supplied, a bound of one is the count: `new Is(a)` (`one`, `Alias`), and a bound
  //   of none is too, with no `a` to build it from (`none`).
  // - `two`: at most x and y, 2. `pair`: nothing or one, at most 2.
  // - Supplied, its `a` is not the body's to read, so a bound of one says no more: `out` has no
  //   implementation, `same` has one, and in `inner`, `Is(is => ???)`, the function built is given one.
  // - `both` builds two classes that hide a parameter: `Two` from an `Is`, at most one.
  def shownFields = {
    val rows = counts("""package e
      |final class Is[A](private val a: A) { def is(f: A => Boolean): Boolean = f(a) }
      |final class Two[A](private val i: Is[A]) { def is(f: A => Boolean): Boolean = i.is(f) }
      |object H {
      |  type Alias[A] = Is[A]
      |  def one[A](a: A): Is[A] = new Is(a)
      |  def alias[A](a: A): Alias[A] = new Is(a)
      |  def none[A]: Is[A] = ???
      |  def two[A](x: A, y: A): Is[A] = new Is(x)
      |  def pair[A](a: A): Option[Is[A]] = None
      |  def out[A](x: Is[A]): A = ???
      |  def same[A](x: Is[A]): Is[A] = x
      |  def inner[A]: Is[Is[A] => A] = ???
      |  def both[A](a: A): Two[A] = new Two(new Is(a))
      |}
      |""".stripMargin)
    def shown(name: String) =
      s"an upper bound, the parameters that are no public field read as public: e.$name"
    table(rows)(
      Count.Finite(1) -> "e.H.one e.H.alias",
      Count.Finite(0) -> "e.H.none",
      estimate(Count.Finite(2), shown("Is")) -> "e.H.two e.H.pair",
      estimate(Count.Finite(1), shown("Is")) -> "e.H.out e.H.same e.H.inner",
      Count.Estimate(Count.Finite(1), List(shown("Two"), shown("Is"))) -> "e.H.both"
    )
  }

  // A value class is its field (register D54): `Bit` a Boolean, 2; `Seen` the option of an `a`, 2;
  // `Half` an Int, 2^32, though its member tells two values apart.
  // - Supplied, its field is not the body's to read: `out` keeps the estimate, and so does a class
  //   that is no value class (`Plain`).
  // - `Mute`'s list, which nothing reads, keeps it too: its values are all alike.
  def wrappers = {
    val rows = counts("""package e
      |final class Bit(private val b: Boolean) extends AnyVal { def n: Int = if (b) 1 else 0 }
      |final class Seen[A](private val o: Option[A]) extends AnyVal { def is: Boolean = o.isEmpty }
      |final class Half(private val n: Int) extends AnyVal { def even: Boolean = n % 2 == 0 }
      |final class Mute[A](private val as: List[A]) extends AnyVal
      |final class Plain(private val b: Boolean) { def n: Int = if (b) 1 else 0 }
      |object H {
      |  def bit: Bit = new Bit(true)
      |  def seen[A](a: A): Seen[A] = new Seen(Some(a))
      |  def half: Half = new Half(1)
      |  def mute[A](a: A): Mute[A] = new Mute(List(a))
      |  def plain: Plain = new Plain(true)
      |  def out(b: Bit): Boolean = true
      |}
      |""".stripMargin)
    def shown(name: String) =
      s"an upper bound, the parameters that are no public field read as public: e.$name"
    table(rows)(
      Count.Finite(2) -> "e.H.bit e.H.seen",
      Count.Finite(BigInt(2).pow(32)) -> "e.H.half",
      estimate(Count.Finite(2), shown("Plain")) -> "e.H.plain",
      estimate(Count.Finite(4), shown("Bit")) -> "e.H.out"
    ).and(rows("e.H.mute") must beLike {
      case Count.Estimate(_, List(why)) =>
        why === shown("Mute")
    })
  }

  // `get` is `Lens`'s private function whole, and `Sub`, which extends it, leaves it alone: a lens
  // is a Boolean => Boolean, 4, given (`out`: 2^4) or built. `Sub2` overrides the `get` of `Over`,
  // which then shows nothing of the parameter.
  def forwarded = {
    val rows = counts("""package e
      |class Lens(read: Boolean => Boolean) { def get(s: Boolean): Boolean = read(s) }
      |final class Sub(r: Boolean => Boolean) extends Lens(r)
      |class Over(read: Boolean => Boolean) { def get(s: Boolean): Boolean = read(s) }
      |final class Sub2(r: Boolean => Boolean) extends Over(r) { override def get(s: Boolean): Boolean = s }
      |object H {
      |  def made: Lens = new Lens(b => b)
      |  def out(l: Lens): Boolean = l.get(true)
      |  def over: Over = new Over(b => b)
      |}
      |""".stripMargin)
    table(rows)(Count.Finite(4) -> "e.H.made", Count.Finite(16) -> "e.H.out")
      .and(rows("e.H.over") must not(beLike { case Count.Finite(_) => ok }))
  }

  // `ifA` takes and gives an F, so without laws its applications nest without end. Shown is what is
  // certain without them, at most the exact count, which is infinite in each but `sure`.
  // - `one`: some F[A] is built, pure(a): 1. `pick`: x and y: 2.
  // - `parts`: two free Booleans beside one F[A]: 2 * 1 * 2 = 4.
  // - `sure`: x, step(x), step(step(x)), … are ω with no polymorphic application: exact.
  def nested = {
    val found = counts("""package e
      |trait App[F[_]] { def pure[A](a: A): F[A]; def ifA[A](c: F[Boolean])(t: F[A], e: F[A]): F[A] }
      |trait Step[F[_]] { def step(x: F[Boolean]): F[Boolean] }
      |object N {
      |  def one[F[_], A](a: A, p: App[F]): F[A] = p.pure(a)
      |  def pick[F[_], A](x: F[A], y: F[A], p: App[F]): F[A] = x
      |  def parts[F[_], A](a: A, p: App[F]): (Boolean, F[A], Boolean) = (true, p.pure(a), true)
      |  def sure[F[_]](x: F[Boolean], p: Step[F]): F[Boolean] = x
      |}
      |""".stripMargin)
    def least(n: Int, member: String) = estimate(
      Count.Finite(n),
      "a lower bound, polymorphic applications that nest without end left out: polymorphic " +
        s"capability binder: A (free-theorem quotient not modelled for e.App.$member)"
    )
    counted(found)(
      least(1, "pure") -> "e.N.one",
      least(2, "ifA") -> "e.N.pick",
      least(4, "pure") -> "e.N.parts",
      Count.Countable -> "e.N.sure"
    )
  }

  // `m.X` is no type the reading resolves: one opaque value, which `m.mk` supplies. ~1 (exact 1).
  def typeMember =
    counts("package e\ntrait Mk { type X; def mk: X }\ndef k(m: Mk): m.X = m.mk")("e.k") ===
      estimate(Count.Finite(1), "a type member read as one opaque value: m.X")

  // The inner `R` reads as one value, so an `R` is observed one level deep: its `k`, 2^32 values.
  // `f(r: R): Int` is Int^(2^32) = 2^(32·2^32) = 2^(2^37); exactly, `r.self.k`, `r.self.self.k`, …
  // are more inputs, so this is low. Mutually recursive `A`: its `k` and its `b`'s `j` (the inner
  // `A` one value), 2^64 inputs, Int^(2^64) = 2^(2^69).
  def recursive = counted(counts("""package e
      |trait R { def self: R; def k: Int }
      |trait A { def b: B; def k: Int }
      |trait B { def a: A; def j: Int }
      |object U { def f(r: R): Int = ???; def g(a: A): Int = ??? }
      |""".stripMargin))(
    estimate(
      Count.Symbolic(pow(2, BigInt(2).pow(37))),
      "a recursive occurrence read as one value: e.R"
    ) -> "e.U.f",
    estimate(
      Count.Symbolic(pow(2, BigInt(2).pow(69))),
      "a recursive occurrence read as one value: e.A"
    ) -> "e.U.g"
  )

  // `Node.size(n)` may be the definition again on `n`: the record `n` is read without it, its
  // `size` beside the receiver's, 2·2 inputs, Boolean^4 = 16. Exactly, `n.size(n)`, `n.size(this)`,
  // … are inputs too: a lower bound.
  def selfView =
    counts("package e\ntrait Node { def size: Boolean; def size(n: Node): Boolean }")(
      "e.Node.size"
    ) === estimate(
      Count.Finite(16),
      "a lower bound, the record member that may be the measured one left out: e.Node.size"
    )

  // `Loop2` overrides `more`, which calls `get`: kept as a capability, `get` reads `b` and `more`,
  // 2·2 inputs, Boolean^4 = 16, an upper bound.
  def reentry =
    counts("""package e
      |class Loop(b: Boolean) { def get: Boolean = more; def more: Boolean = if b then get else b }
      |class Loop2 extends Loop(true) { override def more: Boolean = false }
      |""".stripMargin)("e.Loop.get") === estimate(
      Count.Finite(16),
      "an upper bound, with the members that may call it as free capabilities: among the members of an enclosing class: more"
    )

  // `Impl.unit` builds a `Holder`, so `Fx.unit` may call the constructor: kept as a capability
  // beside `get`, `f` observes two `A`s, and the constructor keeps each of them as either one,
  // 2 × 2 = 4, an upper bound (exactly, `unit` computes from `get`: one `A`, 1).
  def constructorReentry =
    counts("""package e
      |trait Fx[A] { def get: A; def unit: A = get }
      |object Impl extends Fx[Boolean] { def get = true; override def unit: Boolean = { Holder(this); false } }
      |final case class Holder[A](f: Fx[A])
      |""".stripMargin)("e.Holder.<init>") === estimate(
      Count.Finite(4),
      "an upper bound, with the members that may call it as free capabilities: unit"
    )

  // A member that may call the measured one, beside a String that decides the count alone.
  // - `get` reads `s` and `more`, two Strings: ω^(ω·ω), and without `more` ω^ω, both ε₀.
  // - `Use.text` reads `f`, a String and a Boolean: ω^(ω·2), and without `unit` ω^ω, both ε₀.
  def confirmedReentry =
    table(counts("""package e
      |class Loop(s: String) { def get: String = more; def more: String = if s.isEmpty then get else s }
      |class Loop2 extends Loop("") { override def more: String = "" }
      |trait Fx { def get: String; def unit: Boolean = get.isEmpty }
      |object Impl extends Fx { def get = ""; override def unit: Boolean = Use.text(this).isEmpty }
      |object Use { def text(f: Fx): String = f.get }
      |""".stripMargin))(Count.Infinite(Card.Epsilon) -> "e.Loop.get e.Use.text")

  // `e: Either[A, Boolean]` read as `(Option[A], Option[Boolean])`: the first a choice of `None`
  // or the one `A` in it, 2, the second 3 values, 6, an upper bound (exactly, 1 + 2 = 3). Beside
  // an exact infinite position, `s: String`'s ω, the estimate multiplies it in the size algebra:
  // 6ω, an upper bound (exactly, 3ω).
  def mixedSum = counted(
    counts(
      "package e\nfinal case class E[A](e: Either[A, Boolean])\nfinal case class S[A](e: Either[A, Boolean], s: String)"
    )
  )(
    estimate(
      Count.Finite(6),
      "an upper bound, a sum read as the product of its alternatives: e"
    ) -> "e.E.<init>",
    estimate(
      Count.Bounded(Tiers.of(Vector(0, 6, 0, 0).map(FinitePart.exact(_)))),
      "an upper bound, a sum read as the product of its alternatives: e"
    ) -> "e.S.<init>"
  )

  // A call site sees the expansion's type, within the declared `Option[Boolean]`: from `b`, one of
  // 3^2 = 9 functions, an upper bound.
  def transparent =
    counts(
      "package e\nobject U { transparent inline def t(b: Boolean): Option[Boolean] = Some(b) }"
    )("e.U.t") === estimate(
      Count.Finite(9),
      "an upper bound, a transparent inline method read at its declared result: scala.Option[scala.Boolean]"
    )

  // `p(s)` gives nothing, answered by None or Some(s), or an `s1`, which `p` takes again without
  // end: without those calls None, Some(s) or Some(s1), so 2 · 3 = 6.
  def unvouched =
    counts("""package e
      |object U { def again[S](p: S => Option[S], s: S): Option[S] = p(s) }
      |""".stripMargin)("e.U.again") === estimate(
      Count.Finite(6),
      "a lower bound, the constructions the solver does not vouch for left out: sum elimination over an unbounded argument space: p"
    )

  // `o` repackaged: its own witness `X` and `to`, one package (exact 1, `= o`). Another witness the
  // inputs name (`S`, `A`) has no `F[S, A]` to build: none.
  def resultPackage =
    counts("""package e
      |trait Plain[S, A, F[_, _]] { type X; def to(s: S): F[X, A] }
      |object U { def pack[S, A, F[_, _]](o: Plain[S, A, F]): Plain[S, A, F] = o }
      |""".stripMargin)("e.U.pack") === estimate(
      Count.Finite(1),
      "a guess, a result package's witness chosen among the types its inputs name"
    )

  // The witness `A`, the one type the inputs name: `xs` is a `List[A]` built from `a`, one per
  // length, ω.
  def packageSequence =
    counts("""package e
      |trait Bag { type X; def xs: List[X] }
      |object U { def make[A](a: A): Bag = ??? }
      |""".stripMargin)("e.U.make") === estimate(
      Count.Countable,
      "a guess, a result package's witness chosen among the types its inputs name"
    )

  // `Numeric[A]` read as one opaque value: nothing observes it, so a Boolean of it is one of the
  // two constants. Exactly, `o.zero` and `o.compare` observe it: a guess. A proof or a bound beside such
  // a type relates it as one value: `x` read as an `Numeric[A]` is all `up` and `low` return, 1.
  def dependencyClass = {
    val rows = counts("""package e
      |object U {
      |  def dep[A](o: Numeric[A]): Boolean = true
      |  def up[A, B](x: B, ev: B <:< Numeric[A]): Numeric[A] = ev(x)
      |  def low[A, B <: Numeric[A]](x: B): Numeric[A] = x
      |}
      |""".stripMargin)
    def guess(n: Int) = estimate(
      Count.Finite(n),
      "a standard-library class the standard model does not hold read as one opaque value: scala.math.Numeric"
    )
    table(rows)(guess(2) -> "e.U.dep", guess(1) -> "e.U.up e.U.low")
  }

  // Without `t`, `r` is its `b`, 2 values, and a Boolean of it 4. Exactly, `r.t[Option](None)`
  // observes more of it: a guess.
  def polymorphicLeftOut =
    counts("""package e
      |trait Rg { def t[G[_]](g: G[Int]): G[Boolean]; def b: Boolean }
      |object U { def poly(r: Rg): Boolean = r.b }
      |""".stripMargin)("e.U.poly") === estimate(
      Count.Finite(4),
      "a polymorphic capability read as absent from its record: t, " +
        "polymorphic capability binder: G (the result instantiates the binder)"
    )

  // `run` takes any of the ω predicates on a list (one Boolean for each length), an argument space
  // not enumerated: without a call, a Boolean of nothing, 2. `r.run(_.isEmpty)` observes more: a
  // lower bound.
  def builtOverSequence =
    counts("""package e
      |trait Rk[A] { def run(k: List[A] => Boolean): Boolean }
      |object U { def built[A](r: Rk[A]): Boolean = r.run(_ => true) }
      |""".stripMargin)("e.U.built") === estimate(
      Count.Finite(2),
      uncased
    )

  private val uncased =
    "a lower bound, the constructions the solver does not vouch for left out: " +
      "Elimination of an opaque sum-producing callable is unsupported"

  // `r` is its `b` and the length of its `all`, 2·ω values, so a Boolean of it is `2^(2ω)`: ωⁿ,
  // exactly.
  def returnedSequence =
    counts("""package e
      |trait Rl[A] { def all: List[A]; def b: Boolean }
      |object U { def returned[A](r: Rl[A]): Boolean = r.b }
      |""".stripMargin)("e.U.returned") === Count.Power

  // `returnedSequence` and `builtOverSequence` with a type member, so each record is an existential
  // package (eo's `Traversal`), read at one witness: `r.x` answers nothing about a Boolean. ωⁿ
  // and 2, as there.
  def packagedSequence = {
    val rows = counts("""package e
      |trait Rl[A] { type X; def x: X; def all: List[A]; def b: Boolean }
      |trait Rk[A] { type X; def x: X; def run(k: List[A] => Boolean): Boolean }
      |final class Hl[A](r: Rl[A]) { def returned: Boolean = r.b }
      |final class Hk[A](r: Rk[A]) { def built: Boolean = r.run(_ => true) }
      |""".stripMargin)
    counted(rows)(
      Count.Power -> "e.Hl.returned",
      estimate(Count.Finite(2), uncased) -> "e.Hk.built"
    )
  }

  // A package the method builds, `∃X. (X, List[X] => Boolean)` from `a: A`: the witness `A` and
  // `a`, with a Boolean for each length of the list, 2^ω = ω.
  def builtPackage = {
    import cardinality.analysis.inhabitation.Inhabitation.{Binding, Shape, count}
    val x = Shape.Atom("X")
    val boolean = Shape.Sum(List(Shape.Product(Nil), Shape.Product(Nil)))
    val reads = Shape.Function(List(Shape.Repeated(x)), boolean)
    Estimates.estimating(
      Estimates.collecting(
        count(
          List(Binding("a", Shape.Atom("A"))),
          Shape.Existential(List("X"), Shape.Product(List(x, reads)))
        )
      )
    ) === (Count.Countable -> List(
      "a guess, a result package's witness chosen among the types its inputs name"
    ))
  }

  // `flatten` builds `F[A]` from `F[F[A]]`, that from `F[F[F[A]]]`, without end: the exact solver
  // spends its depth. Cut where `F` nests deeper than in any supplied type (2) plus one, `F[F[A]]`
  // is `ffa` alone and `F[A]` is `flatten(ffa)`: 1, which is exact here (no deeper goal is ever
  // built), labelled a lower bound.
  def growing =
    counts("""package e
      |trait M[F[_]] { def flatten[A](ffa: F[F[A]]): F[A] }
      |object U { def f[F[_], A](m: M[F], ffa: F[F[A]]): F[A] = m.flatten(ffa) }
      |""".stripMargin)("e.U.f") === estimate(
      Count.Finite(1),
      "a lower bound, the constructions through goals nesting a type deeper than every type supplied left out"
    )

  // With x, y: A, the pair `(A, A)` is any of the 2 · 2 = 4 pairs. Its goal, then its absurdity
  // goal, spend a budget of 2 states, so the goal `A` is built by nothing: no pair, 0, a lower
  // bound of 4. With a budget of 1 the cut goal is the absurdity goal, but `{x, y: A}` has a model
  // (A true), so no proof of `Nothing` can hide below the cut: no cap, 0 with the state cut alone
  // (was also marked capped at 1). With `n: A => Nothing` beside them the context is absurd,
  // exactly 1, and has no model (A true makes `n` false, A false makes `x` false): past a budget of
  // 2 the reading is 0 and capped, below it; at 3, exact. With estimates off, a cut is refused.
  def stateCut = {
    import cardinality.analysis.inhabitation.Inhabitation.{Binding, Shape, count}
    val a = Shape.Atom("A")
    val pair = Shape.Product(List(a, a))
    val (cut, hidden) = (
      "a lower bound, the constructions through goals past the state budget left out",
      "a lower bound, at most one implementation where a cut goal may hide an absurd context"
    )
    def solve(bindings: List[Binding], states: Int) =
      Estimates.estimating(Estimates.collecting(count(bindings, pair, maxStates = states)))
    def read(states: Int) = solve(List(Binding("x", a), Binding("y", a)), states)
    def absurd(states: Int) = solve(
      List(Binding("x", a), Binding("y", a), Binding("n", Shape.Function(List(a), Shape.Sum(Nil)))),
      states
    )
    (read(2) === (Count.Finite(0) -> List(cut)))
      .and(read(3) === (Count.Finite(4) -> Nil))
      .and(read(1) === (Count.Finite(0) -> List(cut)))
      .and(absurd(2) === (Count.Finite(0) -> List(cut, hidden)))
      .and(absurd(3) === (Count.Finite(1) -> Nil))
      .and(count(List(Binding("x", a), Binding("y", a)), pair, maxStates = 1) must beLike {
        case Count.Unresolved(_) => ok
      })
  }

  // With x, y: A, the pair `(A, A)` is any of the 2 · 2 = 4 pairs. A depth budget of 1 reads the
  // pair goal and cuts each goal `A` it asks for, though no type nests: no pair, 0, a lower bound of
  // 4, named by the depth budget and not by nesting. The budget cuts the pair's absurdity goal
  // `Nothing` too, but `{x, y: A}` has a model (A true): no proof of `Nothing` exists to hide, so the
  // reading is not capped (it was, which left 0 too). Without a budget the reading
  // is exact, 4. With estimates off, the budget refuses. With `n: A => Nothing` beside them the context is absurd
  // (`n(x)`), exactly 1. A depth budget of 2 cuts the goal `Nothing` the absurdity proof asks for
  // while each `A` of the pair is still read: unproved, 2 · 2 = 4, above 1. A depth cut is a cut as
  // a state cut is: an absurdity proof reaches it, so the reading is capped at 1, `~1` (was `~4`), a
  // lower bound, exact here. At a budget of 4 the proof is read: exact, 1.
  def depthCut = {
    import cardinality.analysis.inhabitation.Inhabitation.{Binding, Shape, count}
    val a = Shape.Atom("A")
    val pair = Shape.Product(List(a, a))
    val bindings = List(Binding("x", a), Binding("y", a))
    val (budget, hidden) = (
      "a lower bound, the constructions through goals past the solver depth budget left out",
      "a lower bound, at most one implementation where a cut goal may hide an absurd context"
    )
    def solve(bindings: List[Binding], depth: Int) =
      Estimates.estimating(Estimates.collecting(count(bindings, pair, maxDepth = depth)))
    def absurd(depth: Int) =
      solve(bindings :+ Binding("n", Shape.Function(List(a), Shape.Sum(Nil))), depth)
    val unbudgeted = Estimates.estimating(Estimates.collecting(count(bindings, pair)))
    (solve(bindings, 1) === (Count.Finite(0) -> List(budget)))
      .and(unbudgeted === (Count.Finite(4) -> Nil))
      .and(absurd(2) === (Count.Finite(1) -> List(budget, hidden)))
      .and(absurd(4) === (Count.Finite(1) -> Nil))
      .and(
        count(bindings, pair, maxDepth = 1) === Count.Unresolved(
          List("solver depth budget exhausted")
        )
      )
  }

  // A cut caps the count at 1 only where an absurdity proof could hide below it. In `foldMap` of a
  // `Foldable` over a `Monoid`, `M` is `M.empty`, `M.combine` of two, or `fold[M](fm)` with `fm` an
  // `F[M]`, which only `flatten` of an `F[F[M]]` builds, from an `F[F[F[M]]]` and so on: past every
  // type supplied, a nesting cut (the absurdity goal's `fold[Nothing]` meets it too). `M.empty` and
  // its combinations (`combine(empty, empty)`, ...) are already infinitely many distinct terms over
  // an opaque monoid: at least ω, `~ω`. It was `~1`, the cap of a hidden absurdity, which no model of
  // this context allows: every atom and application true, `fold` holds at any `A` (a false `A`
  // makes `Monoid[A]` false), so no proof of `Nothing` exists below the cut.
  def modelledCut = {
    import cardinality.analysis.inhabitation.Card
    val (nesting, hidden) = (
      "a lower bound, the constructions through goals nesting a type deeper than every type supplied left out",
      "a lower bound, at most one implementation where a cut goal may hide an absurd context"
    )
    val rows = counts("""package e
      |trait Monoid[M] { def empty: M; def combine(x: M, y: M): M }
      |trait Foldable[F[_]] {
      |  def fold[A](fa: F[A])(implicit A: Monoid[A]): A
      |  def flatten[A](ffa: F[F[A]]): F[A]
      |  def foldMap[A, M](fa: F[A])(f: A => M)(implicit M: Monoid[M]): M = M.empty
      |}
      |""".stripMargin)
    rows("e.Foldable.foldMap") must beLike {
      case Count.Estimate(Count.Infinite(card), reasons) =>
        (card === Card.Omega)
          .and(reasons.contains(nesting) must beTrue)
          .and(
            !reasons.contains(hidden) must beTrue
          )
    }
  }

  // The cap stays wherever no model is found. Each context holds `x, y: A`, its pair `(A, A)` read
  // at a depth budget of 2, which cuts the absurdity goal and leaves the 4 pairs (`depthCut`):
  // - `extract: ∀X. F[X] => X` with `fa: F[Nothing]`: `extract(fa)` is a `Nothing`, the context is
  //   absurd, and `extract` is not read at the key `Nothing`, whose values a key does not say. Reading every application true, `extract` at a false X is false; reading an
  //   application by its arguments, the key `Nothing` is nominal, its truth not its arguments':
  //   no model, capped at 1.
  // - `n: A => Nothing`: absurd, `n(x)`; A true makes `n` false, A false makes `x` false: capped.
  // - `p: ∀X. X`: `p[Nothing]` is absurd; X false makes `p` false: capped.
  // Beside `fa: F[A]` instead, `extract` holds reading an application by its arguments (`F[X]` is
  // X): a model, so no cap, and 4, a lower bound (`extract(fa)` is a third A, past the budget).
  def unmodelledCut = {
    import cardinality.analysis.inhabitation.Inhabitation.{Binder, Binding, Head, Shape, count}
    val a = Shape.Atom("A")
    val pair = Shape.Product(List(a, a))
    val x = Shape.Atom(Binder("extract", "X").id)
    def f(arg: Shape) = Shape.rigid("F", List(arg))
    val extract =
      Binding("extract", Shape.Poly(List(Binder("extract", "X")), Shape.Function(List(f(x)), x)))
    val nothing = Shape.Applied(Head.Nominal("scala.Nothing"), Nil)
    val p = Binder("p", "X")
    val (budget, hidden) = (
      "a lower bound, the constructions through goals past the solver depth budget left out",
      "a lower bound, at most one implementation where a cut goal may hide an absurd context"
    )
    def solve(extra: Binding*) = Estimates.estimating(
      Estimates.collecting(
        count(List(Binding("x", a), Binding("y", a)) ++ extra, pair, maxDepth = 2)
      )
    )
    val unread =
      "a lower bound, instantiations not searched for left out: polymorphic capability " +
        "binder: X (a declared type's values are not read from its key for extract)"
    val capped = Count.Finite(1) -> List(budget, hidden)
    (solve(extract, Binding("fa", f(nothing))) === (Count
      .Finite(1) -> List(budget, hidden, unread)))
      .and(solve(Binding("n", Shape.Function(List(a), Shape.Sum(Nil)))) === capped)
      .and(solve(Binding("p", Shape.Poly(List(p), Shape.Atom(p.id)))) === capped)
      .and(solve(extract, Binding("fa", f(a))) === (Count.Finite(4) -> List(budget)))
  }

  // `p(s)`, `p(step(s))`, …: ω^ω answers, ε₀. Past half the budget `None` alone, 1.
  def familyCut = {
    import cardinality.analysis.inhabitation.Inhabitation.{Binding, Shape, count}
    import Shape.*
    val (s, a) = (Atom("S"), Atom("A"))
    val option = Sum(List(Product(Nil), a))
    val bindings = List(s, Function(List(s), s), Function(List(s), option)).zipWithIndex
      .map((shape, i) => Binding(s"x$i", shape))
    def read(states: Int) =
      Estimates.estimating(Estimates.collecting(count(bindings, option, maxStates = states)))
    (read(10) === (Count.Finite(1) -> List(
      "a lower bound, the terms that call a value infinitely often past half the state budget left out"
    ))).and(read(20) === (Count.Epsilon -> Nil))
  }

  // The elements give four types, more than are told apart: the lengths 0 and 1 are read, each with
  // one answer for `f`, `e`, and with two for `g`, 2^ω. Lower bounds (exactly 1 and ω).
  def sequenceFloor = {
    val rows = counts("""package e
      |object U {
      |  type Four[A, B, C, D] = Either[Either[A, B], Either[C, D]]
      |  def f[A, B, C, D, E](xs: List[Four[A, B, C, D]], e: E): E = e
      |  def g[A, B, C, D](xs: List[Four[A, B, C, D]]): Boolean = xs.isEmpty
      |}
      |""".stripMargin)
    val floor =
      "a lower bound, sequence elimination: a longer sequence than those counted may have more answers"
    counted(rows)(
      estimate(Count.Finite(1), floor) -> "e.U.f",
      estimate(Count.Countable, floor) -> "e.U.g"
    )
  }

  // `Map[K, V]` over an open `K` reads as its lookup `K => 1 + V`: `look` is `None` or `m(k)`, 2
  // (a guess: a map compares keys by an equality no parametric program has, and its support and
  // iteration are not read). `CC[X] <: Iterable[X]` reads as an unbounded constructor: `s` or `t`,
  // 2 (a guess: the bound's capabilities are unused, and the bound may rule out instantiations).
  // `F[+_]` reads as invariant: `x` is no `F[B]`, so `y` alone, 1 (exactly 2: `x` upcast too).
  def guessed = counted(counts("""package e
      |object G {
      |  def look[K, V](m: Map[K, V], k: K): Option[V] = m.get(k)
      |  def pick[CC[X] <: Iterable[X], A](s: CC[A], t: CC[A]): CC[A] = s
      |  def up[F[+_], A, B >: A](x: F[A], y: F[B]): F[B] = x
      |}
      |""".stripMargin))(
    estimate(
      Count.Finite(2),
      "a guess, a map or set over an open key read as its lookup: scala.collection.immutable.Map"
    ) -> "e.G.look",
    estimate(
      Count.Finite(2),
      "a guess, a bounded higher-kinded parameter read without its bound: CC"
    ) -> "e.G.pick",
    estimate(
      Count.Finite(1),
      "a guess, a variant higher-kinded parameter read as invariant: F"
    ) -> "e.G.up"
  )

  // `Box.via` takes a `Rc` record, whose `Out` is the receiver's own in `Rc.run`: it refused.
  // Read as one rigid constructor the values and the receiver share, `b.via(using this)` builds
  // `this.Out[A]`: 1 (a guess, each record value has its own `Out`). The reading reaches it as a
  // guess too: `rc.Out[A]` is one opaque value, so it finds no body, and an estimate of none
  // accepts one.
  def sharedOut =
    counts("""package e
      |trait Rc { type Out[_]; def run[A](b: Box[A]): Out[A] }
      |trait Box[A] { def via(using rc: Rc): rc.Out[A] }
      |""".stripMargin)("e.Rc.run") === estimate(
      Count.Finite(1),
      "a type member read as one opaque value: rc.Out",
      "a lower bound, the record member that may be the measured one left out: e.Rc.run",
      "a type constructor member read as one rigid constructor: Out",
      "a guess, one implementation accepted: what the reading left out is provided elsewhere and unknown"
    )

  // `Path[A, ?]` over `P[_]` refused (a wildcard type argument). Its wildcard read as one rigid
  // constructor every value shares, `p` holds `a: A` and `held: P[A]`: `get` is `p.a` or `x`, 2
  // (a guess: each value may pick its own `P`).
  def kindWildcard =
    counts("""package e
      |trait Path[A, P[_]] { def a: A; def held: P[A] }
      |def get[A](p: Path[A, ?], x: A): A = x
      |""".stripMargin)("e.get") === estimate(
      Count.Finite(2),
      "a type constructor member read as one rigid constructor: P"
    )

  // `pick` summons a `Show[A]`, read as an input `s`: a Boolean of the one observation
  // `s.show(a)`, 2^2 = 4 (a body may summon other givens too: a lower bound). `both` calls `pick`,
  // whose summon is not its own input: `true` or `false`, 2. `local` captures the summoned value in
  // a closure: 4, as `pick`.
  def summoned = {
    val rows = counts("""package e
      |import scala.compiletime.summonInline
      |trait Show[A] { def show(a: A): Boolean }
      |object U {
      |  inline def pick[A](a: A): Boolean = summonInline[Show[A]].show(a)
      |  inline def both[A](a: A, b: A): Boolean = pick(a)
      |  inline def local[A](a: A): () => Boolean = { val s = summonInline[Show[A]]; () => s.show(a) }
      |}
      |""".stripMargin)
    val reason =
      "a lower bound, each summonInline read as a contextual input of its type, other summons left out"
    List("e.U.pick", "e.U.both", "e.U.local").map(rows) ===
      List(4, 2, 4).map(n => estimate(Count.Finite(n), reason))
  }

  // `two`'s body is one splice: read as a body of its signature, `a` or `b`, 2 (a macro may also
  // read its arguments' syntax and types: a lower bound). `twoImpl` reads `Expr[A]` as `A` and its
  // `Type[A]` and `Quotes` as nothing: `a` or `b`, 2; `lit`'s `Expr[Boolean]` is a Boolean, 2 (a
  // quote may build any code of its type: a lower bound).
  def staged = {
    val rows = counts("""package e
      |import scala.quoted.*
      |object M {
      |  inline def two[A](inline a: A, inline b: A): A = ${ twoImpl('a, 'b) }
      |  def twoImpl[A: Type](a: Expr[A], b: Expr[A])(using Quotes): Expr[A] = a
      |  def lit(using Quotes): Expr[Boolean] = Expr(true)
      |}
      |""".stripMargin)
    val code =
      "a lower bound, code read as the value it computes and its types and quotes as carrying nothing"
    (rows("e.M.two") === estimate(
      Count.Finite(2),
      "a lower bound, a macro's expansion read as a parametric body of its signature"
    )).and(
      List("e.M.twoImpl", "e.M.lit").map(rows) === List.fill(2)(estimate(Count.Finite(2), code))
    )
  }

  // `guard`'s clause is reached by the `Some`s whose field passes `if v`, read as every `Some`:
  // `inner` over one Boolean, 2^2 = 4, above the exact 2^1. `computed` matches `Option(x)`, no
  // parameter: `x` and the binder `v` are read side by side, 2^(2 × 2) = 16, above the exact 2^2
  // (`v` is `x`). `cov`'s `CBool` on a covariant `CTag[A]` bounds `A` below by `Boolean`: read up,
  // `A` is its own values and `Boolean`'s, so `inner` picks one of 3 where `a` is its own, of 2
  // where it is a Boolean, 3 × 2 × 2 = 12, above the exact 3 (`a`, `true` or `false`); read down,
  // the bound left out, 1, below it: the row shows its upper bound. `both` adds a guard on `b`,
  // read as passing every value: up, (3 × 2 × 2)^2 = 144 over `b`'s two values, above the exact 3.
  def clauses = {
    val rows = counts("""package e
      |sealed trait CTag[+A]
      |case object CBool extends CTag[Boolean]
      |object U {
      |  def guard(y: Option[Boolean]): Boolean = y match { case Some(v) if v => def inner: Boolean = v; inner; case _ => true }
      |  def computed(x: Boolean): Boolean = Option(x) match { case Some(v) => def inner: Boolean = v; inner; case None => x }
      |  def cov[A](t: CTag[A], a: A): A = t match { case CBool => def inner: A = a; inner; case _ => a }
      |  def both[A](t: CTag[A], a: A, b: Boolean): A = t match { case CBool if b => def inner: A = a; inner; case _ => a }
      |}
      |""".stripMargin)
    val selected =
      "an upper bound, a case clause around read as reached by every value its pattern matches"
    val bounded =
      "an upper bound, the type bounds a case clause around adds read as the bounding types' values"
    (List("guard", "computed", "cov").map(n => rows(s"e.U.$n.<case#1>.inner")) === List(
      estimate(Count.Finite(4), selected),
      estimate(
        Count.Finite(16),
        "an upper bound, the binders of a case clause around read beside the values they are taken from"
      ),
      estimate(Count.Finite(12), bounded)
    )).and(
      rows("e.U.both.<case#1>.inner") === Count.Estimate(
        Count.Finite(144),
        List(bounded, selected)
      )
    )
  }

  // `half` hides `fa`, whose length `len` holds: read without either, `half` has its two Booleans and
  // `b`, 2^(2^3).
  def hiddenCapture =
    counts("""package e
      |object U {
      |  def outer(fa: List[Boolean], b: Boolean): Int = {
      |    val len = fa.length
      |    def half(size: Boolean, fa: Boolean): Boolean = ???
      |    half(b, b); len
      |  }
      |}
      |""".stripMargin)("e.U.outer.half") === estimate(
      Count.Finite(256),
      "a lower bound, a capture a nearer scope binds again left out: fa"
    )

  // `Arb`'s only named case has no value: an `Arb` result has none, a lower bound of 0. The
  // anonymous case is provided elsewhere and unknown here: one implementation is accepted, ~1. As an
  // input, a function from no case is 1.
  def zero = counted(counts("""package e
      |sealed trait Arb
      |final case class No(n: Nothing) extends Arb
      |object Mk { val any: Arb = new Arb {} }
      |object U { def f(x: Arb): Boolean = ???; def g(b: Boolean): Arb = ??? }
      |""".stripMargin))(
    estimate(
      Count.Finite(1),
      "a lower bound, the named cases of a sealed family: Arb",
      "a guess, one implementation accepted: what the reading left out is provided elsewhere and unknown"
    ) -> "e.U.g",
    estimate(
      Count.Finite(1),
      "a lower bound, the named cases of a sealed family: Arb"
    ) -> "e.U.f"
  )

  def off =
    Compiled
      .analyze(List(Compiled.Input("E.scala", "package e\ntrait N { def size(n: N): Int }")))
      .map(_.count) must beLike { case List(Count.Unresolved(_)) => ok }

}

object EstimatesSpec {

  /** Each method's count, read with estimates on. */
  def counts(code: String): Map[String, Count] =
    Estimates.estimating(
      Compiled.counts(List(Compiled.Input("E.scala", code)))
    )

  def estimate(count: Count, reasons: String*) = Count.Estimate(count, reasons.toList)

}
