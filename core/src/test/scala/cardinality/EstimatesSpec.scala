package cardinality

import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.Inhabitation.Count
import cardinality.analysis.inhabitation.Natural
import cardinality.analysis.inhabitation.NaturalSyntax.pow
import cardinality.capacity.{Definition, FinitePart, Size}
import org.specs2.Specification

/** The estimates that replace a refusal (docs/plans/estimates.md): one fixture per fallback, read
  * with estimates on (the other specs pin the exact model, `-Dcardinality.estimates=off`). Each
  * expected count is derived in its example's comment, with the exact count it stands for where one
  * is known.
  */
class EstimatesSpec extends Specification {

  def is = s2"""
  A refusal with a fallback reading is a marked estimate
    a type member through a parameter is one opaque value         $typeMember
    a recursive occurrence is one value                           $recursive
    a record member that may be the measured one is left out      $selfView
    a member that may call the measured one is a capability       $reentry
    a constructor position takes the same fallback                $constructorReentry
    a constructor's mixed sum is the product of its alternatives  $mixedSum
    a parameter without `val` of a case is read as public         $hiddenParameter
    a record its factories build over a type parameter is its fields $factoryRecord
    a family with an anonymous subclass is its named cases        $namedCases
    a family no named class extends is its members                $unnamedFamily
    a receiver of such a family is its members                    $unnamedReceiver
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
    a goal past the depth budget is not built                     $depthCut
    a cut below a context with a model hides no absurdity         $modelledCut
    a context with no model found keeps the cap                   $unmodelledCut
    sequences decided at length 0 alone count as there            $sequenceFloor
    a map over an open key is its lookup, a bounded constructor free $guessed
    a record's constructor member is the receiver's                $sharedOut
    a wildcard of kind F[_] is one shared rigid constructor        $kindWildcard
    a constructor stores such a family's members                  $anonymousFamily
    a concrete subtype something extends is its members           $grownSubtype
    a class beside a type parameter in a union is told apart      $openUnion
    and so does the stored side                                   $unnamedStored
    one value where its members are not read                      $unnamedUnread
    a stored builder with no known bound builds its fields          $unboundBuilder
    a class with no builder holds its observed fields, stored      $unbuilt
    a parameter passed to a parent is read as observed             $toParent
    a generic recursive position is read one level deep           $recursivePosition
    a class in the domain of a function it takes is one value      $negative
    a count too wide to materialize is a marked upper bound        $pastWidth
    a number the symbolic form cannot hold is rounded down         $rounded
    a summoned given is a contextual input                        $summoned
    a macro is a parametric body; code is its value               $staged
    a case clause read past what it does not settle               $clauses
    a capture a nearer scope hides and other code may hold is left out $hiddenCapture
    an estimate of no implementation accepts one                  $zero
    with estimates off, every refusal stands                      $off
  """

  private def counts(code: String): Map[String, Count] =
    Estimates.estimating(
      Compiled
        .analyze(List(Compiled.Input("E.scala", code)))
        .map(entry => entry.name -> entry.count)
        .toMap
    )

  private def estimate(count: Count, reasons: String*) = Count.Estimate(count, reasons.toList)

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
    (found("e.N.one") === least(1, "pure"))
      .and(found("e.N.pick") === least(2, "ifA"))
      .and(found("e.N.parts") === least(4, "pure"))
      .and(found("e.N.sure") === Count.Countable)
  }

  // `m.X` is no type the reading resolves: one opaque value, which `m.mk` supplies. ~1 (exact 1).
  def typeMember =
    counts("package e\ntrait Mk { type X; def mk: X }\ndef k(m: Mk): m.X = m.mk")("e.k") ===
      estimate(Count.Finite(1), "a type member read as one opaque value: m.X")

  // The inner `R` reads as one value, so an `R` is observed one level deep: its `k`, 2^32 values.
  // `f(r: R): Int` is Int^(2^32) = 2^(32·2^32) = 2^(2^37); exactly, `r.self.k`, `r.self.self.k`, …
  // are more inputs, so this is low. Mutually recursive `A`: its `k` and its `b`'s `j` (the inner
  // `A` one value), 2^64 inputs, Int^(2^64) = 2^(2^69).
  def recursive = {
    val rows = counts("""package e
      |trait R { def self: R; def k: Int }
      |trait A { def b: B; def k: Int }
      |trait B { def a: A; def j: Int }
      |object U { def f(r: R): Int = ???; def g(a: A): Int = ??? }
      |""".stripMargin)
    (rows("e.U.f") === estimate(
      Count.Symbolic(pow(2, BigInt(2).pow(37))),
      "a recursive occurrence read as one value: e.R"
    )).and(
      rows("e.U.g") === estimate(
        Count.Symbolic(pow(2, BigInt(2).pow(69))),
        "a recursive occurrence read as one value: e.A"
      )
    )
  }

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

  // `e: Either[A, Boolean]` read as `(Option[A], Option[Boolean])`: the first a choice of `None`
  // or the one `A` in it, 2, the second 3 values, 6, an upper bound (exactly, 1 + 2 = 3). Beside
  // an exact infinite position, `s: String`'s ω, the estimate multiplies it in the size algebra:
  // 6ω, an upper bound (exactly, 3ω).
  def mixedSum = {
    val rows = counts(
      "package e\nfinal case class E[A](e: Either[A, Boolean])\nfinal case class S[A](e: Either[A, Boolean], s: String)"
    )
    (rows("e.E.<init>") ===
      estimate(Count.Finite(6), "an upper bound, a sum read as the product of its alternatives: e"))
      .and(
        rows("e.S.<init>") === estimate(
          Count.Bounded(Size.of(Vector(0, 6, 0, 0).map(FinitePart.exact(_)))),
          "an upper bound, a sum read as the product of its alternatives: e"
        )
      )
  }

  // `Un`'s constructor is private: its values are what `Un.apply` and `into` build, over the
  // field `embed: B => T`, which names type parameters, so no closed space bounds them. Read as its
  // field, as a public constructor would build it: the goal `Un[T, D]` is a `D => T`, and
  // `d => f(o.embed(d))` is the one such function, 1, an upper bound (exactly 1: `Un(…)` and
  // `o.into(f)` build that value).
  def factoryRecord =
    counts("""package e
      |final class Un[T, B] private (val embed: B => T) { def into[U](g: T => U): Un[U, B] = new Un(b => g(embed(b))) }
      |object Un { def apply[T, B](f: B => T): Un[T, B] = new Un(f) }
      |object U { def re[T, B, D](o: Un[B, D], f: B => T): Un[T, D] = ??? }
      |""".stripMargin)("e.U.re") === estimate(
      Count.Finite(1),
      "an upper bound, a record its factories build read as its fields: e.Un"
    )

  // `H(b)` keeps `b` from the site, and `twice` reads it there: read as a field, `S` is `H`'s 2
  // values or `K`, 3, and a Boolean of it Boolean^3 = 8, an upper bound (a member may read `b`
  // without telling every value apart). Exact here: `twice` shows `b`, so 8. With no member reading
  // `b`, `H` is one value and `f` exactly 2^2 = 4 (owner ruling 2026-12-21, PureCodeSpec).
  def hiddenParameter =
    counts("""package e
      |sealed trait S
      |final class H(b: Boolean) extends S { def twice: (Boolean, Boolean) = (b, b) }
      |case object K extends S
      |object U { def f(s: S): Boolean = ??? }
      |""".stripMargin)("e.U.f") === estimate(
      Count.Finite(8),
      "an upper bound, the fields of a case read as public: e.H"
    )

  // `F`'s file builds an anonymous `F`: the named `G` alone, 2 values, and a Boolean of it
  // Boolean^2 = 4, a lower bound.
  def namedCases =
    counts("""package e
      |sealed trait F
      |final case class G(b: Boolean) extends F
      |object Mk { val any: F = new F {} }
      |object U { def f(x: F): Boolean = ??? }
      |""".stripMargin)("e.U.f") === estimate(
      Count.Finite(4),
      "a lower bound, the named cases of a sealed family: F"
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

  // `test(s)`, `test(step(s))`, … is an unbounded family the solver does not eliminate: without
  // it, `None` alone, ~1; exactly, each of them may be returned, ω.
  def unvouched =
    counts("""package e
      |object U { def first[S, A](s: S, step: S => S, test: S => Option[A]): Option[A] = test(s) }
      |""".stripMargin)("e.U.first") === estimate(
      Count.Finite(1),
      "a lower bound, the constructions the solver does not vouch for left out: sum elimination over an unbounded argument space: test"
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

  // `Ordering[A]` read as one opaque value: nothing observes it, so a Boolean of it is one of the
  // two constants. Exactly, `o.isReverseOf(o)` observes it: a guess. A proof or a bound beside such
  // a type relates it as one value: `x` read as an `Ordering[A]` is all `up` and `low` return, 1.
  def dependencyClass = {
    val rows = counts("""package e
      |object U {
      |  def dep[A](o: Ordering[A]): Boolean = true
      |  def up[A, B](x: B, ev: B <:< Ordering[A]): Ordering[A] = ev(x)
      |  def low[A, B <: Ordering[A]](x: B): Ordering[A] = x
      |}
      |""".stripMargin)
    def guess(n: Int) = estimate(
      Count.Finite(n),
      "a standard-library class the standard model does not hold read as one opaque value: scala.math.Ordering"
    )
    (rows("e.U.dep") === guess(2))
      .and(rows("e.U.up") === guess(1))
      .and(rows("e.U.low") === guess(1))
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

  // `run` is applied to the two constant functions only: `r` is 2·2 = 4 values, a Boolean of it
  // 16. A function that reads the list (`_.isEmpty`) is another argument: a lower bound.
  def builtOverSequence =
    counts("""package e
      |trait Rk[A] { def run(k: List[A] => Boolean): Boolean }
      |object U { def built[A](r: Rk[A]): Boolean = r.run(_ => true) }
      |""".stripMargin)("e.U.built") === estimate(
      Count.Finite(16),
      "a lower bound, the terms that read a sequence left out: a sequence parameter of a built function"
    )

  // `all` unread: `r` is its `b`, 2 values, a Boolean of it 4. `r.all.isEmpty` observes more: a
  // lower bound.
  def returnedSequence =
    counts("""package e
      |trait Rl[A] { def all: List[A]; def b: Boolean }
      |object U { def returned[A](r: Rl[A]): Boolean = r.b }
      |""".stripMargin)("e.U.returned") === estimate(
      Count.Finite(4),
      "a lower bound, the terms that read a sequence left out: a sequence a supplied callable returns"
    )

  // `returnedSequence` and `builtOverSequence` with a type member, so each record is an existential
  // package (eo's `Traversal`), read at one witness: `r.x` answers nothing about a Boolean. 4 and
  // 16, lower bounds as there.
  def packagedSequence = {
    val rows = counts("""package e
      |trait Rl[A] { type X; def x: X; def all: List[A]; def b: Boolean }
      |trait Rk[A] { type X; def x: X; def run(k: List[A] => Boolean): Boolean }
      |final class Hl[A](r: Rl[A]) { def returned: Boolean = r.b }
      |final class Hk[A](r: Rk[A]) { def built: Boolean = r.run(_ => true) }
      |""".stripMargin)
    val unread = "a lower bound, the terms that read a sequence left out: a sequence"
    (rows("e.Hl.returned") === estimate(Count.Finite(4), s"$unread a supplied callable returns"))
      .and(
        rows("e.Hk.built") === estimate(Count.Finite(16), s"$unread parameter of a built function")
      )
  }

  // A package the method builds, `∃X. (X, List[X] => Boolean)` from `a: A`: the witness `A` and
  // `a`, with one of the two constant functions, 2. One that reads the list is a third.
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
    ) === (Count.Finite(2) -> List(
      "a lower bound, the terms that read a sequence left out: a sequence parameter of a built function",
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

  // Up to length 2, `f(xs: List[A], b: B): B` has one answer, `b`, at every length, but a longer
  // one is not decided: the count at length 0, 1, a lower bound (exactly 1). `g`'s elements make
  // every nonempty length absurd: a or b at length 0, 2, a lower bound (exactly 2).
  def sequenceFloor = {
    val rows = counts("""package e
      |object U {
      |  def f[A, B](xs: List[A], b: B): B = b
      |  def g[A](a: A, b: A, xs: List[A => Nothing]): A = a
      |}
      |""".stripMargin)
    val floor = "a lower bound, the count at length 0, every longer length's answers left undecided"
    (rows("e.U.f") === estimate(Count.Finite(1), floor))
      .and(rows("e.U.g") === estimate(Count.Finite(2), floor))
  }

  // `Map[K, V]` over an open `K` reads as its lookup `K => 1 + V`: `look` is `None` or `m(k)`, 2
  // (a guess: a map compares keys by an equality no parametric program has, and its support and
  // iteration are not read). `CC[X] <: Iterable[X]` reads as an unbounded constructor: `s` or `t`,
  // 2 (a guess: the bound's capabilities are unused, and the bound may rule out instantiations).
  // `F[+_]` reads as invariant: `x` is no `F[B]`, so `y` alone, 1 (exactly 2: `x` upcast too).
  def guessed = {
    val rows = counts("""package e
      |object G {
      |  def look[K, V](m: Map[K, V], k: K): Option[V] = m.get(k)
      |  def pick[CC[X] <: Iterable[X], A](s: CC[A], t: CC[A]): CC[A] = s
      |  def up[F[+_], A, B >: A](x: F[A], y: F[B]): F[B] = x
      |}
      |""".stripMargin)
    (rows("e.G.look") === estimate(
      Count.Finite(2),
      "a guess, a map or set over an open key read as its lookup: scala.collection.immutable.Map"
    )).and(
      rows("e.G.pick") === estimate(
        Count.Finite(2),
        "a guess, a bounded higher-kinded parameter read without its bound: CC"
      )
    ).and(
      rows("e.G.up") === estimate(
        Count.Finite(1),
        "a guess, a variant higher-kinded parameter read as invariant: F"
      )
    )
  }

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

  // `Foc`'s instances are anonymous: a value is its `read`, `Int => A`. `n` is any of 2^32 Ints;
  // the only `A`s are `focus.read(i)`, so the stored `read` picks one of 2^32 Ints to read at for
  // each of 2^32: 2^32 × (2^32)^(2^32) = 2^(32 + 2^37).
  def anonymousFamily =
    counts("""package e
      |sealed abstract class Foc[A] { def read(i: Int): A }
      |object Foc { def typed[A](f: Int => A): Foc[A] = new Foc[A] { def read(i: Int): A = f(i) } }
      |final class P[A](val n: Int, focus: Foc[A]) { def get(i: Int): A = focus.read(i) }
      |""".stripMargin)("e.P.<init>").render === "~2^137438953504"

  // Two values each, the Boolean member or parameter.
  def unnamedStored =
    List("Flag", "Held", "Top").map(n => stored(unnamed.stripMargin)(s"e.$n")) ===
      List("Flag", "Held", "Mid").map(name =>
        "~2" -> List(
          s"a guess, the members of a sealed family whose instances are all anonymous or local: $name"
        )
      )

  // A type parameter of a member's own is not read on the stored side, nor what `n` shows: some
  // anonymous class builds a value of each, so each is one value or more.
  def unnamedUnread = {
    val rows = stored("""package e
      |sealed trait Poly { def id[A](a: A): A }
      |object Poly { val any: Poly = new Poly { def id[A](a: A): A = a } }
      |sealed abstract class Plain(n: Boolean) { def m: Boolean = n }
      |object Plain { val any: Plain = new Plain(true) {} }
      |final case class Both(p: Poly, q: Plain, b: Boolean)
      |""".stripMargin)
    def one(name: String) =
      s"a lower bound, one value of a sealed family no named class extends: $name"
    List("Poly", "Plain", "Both").map(n => rows(s"e.$n")) ===
      List(
        "~1" -> List(one("Poly")),
        "~1" -> List(one("Plain")),
        "~2" -> List(one("Poly"), one("Plain"))
      )
  }

  // `Buf`'s constructor is private; `make` builds it from an Int and `next` from a `Buf` it is
  // called on, a builder with no known bound. Every builder builds at most the fields' space,
  // `(Int, Boolean)`, 2^32 × 2 = 2^33, an upper bound (exactly, `make` reaches every `n` and
  // `next` flips `b`: 2^33 too). Exactly, the stored row refuses.
  def unboundBuilder = stored(
    """package e
      |final class Buf private (val n: Int, val b: Boolean) {
      |  def next: Buf = new Buf(n, !b)
      |}
      |object Buf { def make(n: Int): Buf = new Buf(n, false) }
      |""".stripMargin
  )("e.Buf") === ("~≤2^33" -> List(
    "an upper bound, a builder with no known bound read as building its fields: e.Buf"
  ))

  // The size and the estimate reasons of each definitions row.
  private def stored(code: String): Map[String, (String, List[String])] =
    Estimates
      .estimating(Compiled.report("E.scala" -> code))
      .definitionRows
      // A companion object shares its class's name.
      .filter(_.definition.kind != Definition.Kind.Object)
      .map(row => row.definition.name -> (row.size -> row.definition.estimated))
      .toMap

  // Nothing builds `Lone`, whose site may tell values apart by `a` alone: at most 2 values. A
  // class holding one is at most 2 too.
  def unbuilt = {
    val found = stored("""package e
      |final class Lone private (val a: Boolean, b: Boolean)
      |final class Holder(val l: Lone)
      |""".stripMargin)
    val why = List("an upper bound, the observed fields' space with no builder at the site: e.Lone")
    (found("e.Lone") === ("~2" -> why)).and(found("e.Holder") === ("~2" -> why))
  }

  // `Kid` shows `n` through its parent's `name`, and `c`: 4 values, which `make` builds. `Mute`'s
  // parent shows nothing: it has the 2 values of `c`, and 4 bounds them from above. A `Boolean`
  // of a `Kid` is one of 2^4. `Sole` has no builder: at most `n` and `c`, 4 values, so 2^4 too.
  def toParent = {
    val code = """package e
      |sealed abstract class Named(val name: Boolean)
      |final class Kid private (n: Boolean, val c: Boolean) extends Named(n)
      |object Kid { def make(n: Boolean, c: Boolean): Kid = new Kid(n, c) }
      |final class Sole private (n: Boolean, val c: Boolean, d: Boolean) extends Named(n)
      |sealed abstract class Quiet(quiet: Boolean)
      |final class Mute private (n: Boolean, val c: Boolean) extends Quiet(n)
      |object Mute { def make(n: Boolean, c: Boolean): Mute = new Mute(n, c) }
      |object T {
      |  def kid(k: Kid): Boolean = ???
      |  def sole(s: Sole): Boolean = ???
      |}
      |""".stripMargin
    val passed = "an upper bound, a parameter passed to a parent read as observed: "
    val sizes = stored(code)
    val found = counts(code)
    (sizes("e.Kid") === ("~4" -> List(passed + "e.Kid")))
      .and(sizes("e.Mute") === ("~4" -> List(passed + "e.Mute")))
      .and(found("e.T.kid") === estimate(Count.Finite(16), passed + "e.Kid"))
      .and(
        found("e.T.sole") === estimate(
          Count.Finite(16),
          "an upper bound, the observed fields' space with no builder at the site: e.Sole"
        )
      )
  }

  // The size algebra has no size for a recursion over a type parameter, so a constructor's position
  // of one is read as a method's input is: `Tree[A]` one level deep is A + 1 (`Leaf(a)`, or a
  // `Node` of two values read as one), a mixed sum: an optional A times an optional `Node`.
  // `One`: from the one `t`, an A or none is 2 at an A and 1 at none, 2; times 2 is 4. `Node`: each
  // position is 3 at two supplied As, 2 at one (twice) and 1 at none, 12, times 2: 24^2 = 576.
  // `Wide`: the four objects are optional apart, 2^4, beside the optional A, 2, and Boolean, 3: 96,
  // above the 7 values at an A (the objects read as 1 each gave 6).
  def recursivePosition = {
    val found = counts("""package e
      |sealed trait Tree[A]
      |final case class Leaf[A](a: A) extends Tree[A]
      |final case class Node[A](l: Tree[A], r: Tree[A]) extends Tree[A]
      |final class One[A](t: Tree[A])
      |sealed trait Sort[A]
      |case class Has[A](a: A) extends Sort[A]
      |case class Flag[A](b: Boolean) extends Sort[A]
      |case class N[A]() extends Sort[A]
      |case class E[A]() extends Sort[A]
      |case class S[A]() extends Sort[A]
      |case class W[A]() extends Sort[A]
      |final class Wide[A](s: Sort[A])
      |""".stripMargin)
    val level = "a recursive occurrence read as one value: e.Tree"
    def split(name: String) =
      s"an upper bound, a sum read as the product of its alternatives: $name"
    (found("e.One.<init>") === estimate(Count.Finite(4), level, split("t")))
      .and(found("e.Node.<init>") === estimate(Count.Finite(576), level, split("l"), split("r")))
      .and(found("e.Wide.<init>") === estimate(Count.Finite(96), split("s")))
  }

  // A recursion through a function's domain has no least fixed point. The class whose equation
  // takes the function reads the class in its domain as one value, a guess:
  // - `M`: Boolean^1 = 2. `R`: 2 * (1 + 1) = 4, its own occurrence one value in `next` too.
  // - `P`: Boolean^1 * 2 = 4, and `Q`, which holds a `P`, 4.
  def negative = {
    val found = stored("""package e
      |final class M(val f: M => Boolean)
      |final class R(val f: R => Boolean, val next: Option[R])
      |final class P(val q: Q => Boolean, val b: Boolean)
      |final class Q(val p: P)
      |""".stripMargin)
    def why(name: String) =
      List(s"a class in the domain of a function it takes read as one value: $name")
    (found("e.M") === ("~2" -> why("e.M")))
      .and(found("e.R") === ("~4" -> why("e.R")))
      .and(found("e.P") === ("~4" -> why("e.P")))
      .and(found("e.Q") === ("~4" -> why("e.P")))
  }

  // `Option[String]` holds ω + 1 values, so `two` is (ω + 1)^N at N = 2^32: Σ C(N, k)·ω^k, which is
  // (2^N − N − 1)·ωⁿ + N·ω + 1. The first coefficient is odd and 2^32 bits wide, which no form
  // holds: each product on the way is rounded down to a power of two, at most the exact one.
  // `half`, at N = 2^16, fits and stays exact. `Big` holds 2^(2^37)·ε₀ values: the size algebra has
  // no such coefficient, and one unit of ε₀ is a lower bound.
  def rounded = {
    val found = counts("""package e
      |final class Big(f: Int => Int, s: List[String])
      |object T {
      |  def two(a: Int): Option[String] = ???
      |  def half(a: Short): Option[String] = ???
      |}
      |""".stripMargin)
    (found("e.T.two").render === "~(2^537018368)·ωⁿ + 4294967296ω + 1")
      .and(found("e.T.two") must beLike {
        case Count.Estimate(_, reasons) =>
          reasons === List("a lower bound, a number the symbolic form cannot hold rounded down")
      })
      .and(found("e.T.half") must beLike {
        case Count.Infinite(card) =>
          card.coordinates.take(2) === Vector(Natural.One, Natural(BigInt(1) << 16))
      })
      .and(found("e.Big.<init>") must beLike {
        case Count.Estimate(count, reasons) =>
          (count.render === "ε₀").and(
            reasons === List(
              "a lower bound, a coefficient too wide for the size algebra read as one"
            )
          )
      })
  }

  // A count the size algebra cannot materialize reads as the tier above it, an upper bound
  // (`Size.bounds`, owner ruling 2026-12-21). `Int => Int` holds 2^(2^37) values, so
  // `(Int => Int) => Boolean` holds 2^(2^(2^37)), finite: `~ω`, an upper bound (it printed an
  // unmarked ω). `Either[String, Int => Int] => Int` is Int^ω · Int^(2^(2^37)), c·ω with a finite
  // c past the width: `~ωⁿ`, an upper bound. `(Int => Int) => Option[String => String]` is
  // (ε₀ + 1)^(2^(2^37)), a coefficient past the width at ε₀, above which no tier is: no upper
  // bound, so `?` here too. Exactly, all three rows refuse (StoredValueSoundnessSpec.pastWidth).
  def pastWidth = {
    val rows = Estimates.estimating(
      Compiled.report(
        "E.scala" -> (
          "package e\ntype Narrow = (Int => Int) => Boolean\n" +
            "type Wide = Either[String, Int => Int] => Int\n" +
            "type Endless = (Int => Int) => Option[String => String]"
        )
      )
    )
    def row(name: String) = rows.definitionRows.find(_.definition.name == name).get
    (row("e.Narrow").size === "~ω")
      .and(row("e.Narrow").definition.estimated === List(Size.PastWidth))
      .and(row("e.Wide").size === "~ωⁿ")
      .and(row("e.Wide").definition.estimated === List(Size.PastCoefficient))
      .and(row("e.Endless").size === "?")
      .and(row("e.Endless").definition.unbound.map(_.render) === List(Size.NoBound))
  }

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

  // No class but anonymous ones extends `Flag`, `Held` and `Mid`, so each is any tuple of its
  // members, as a template that is not sealed is: 2 values, and 2^2 Booleans of one. `Mid` is the
  // only case of `Top`. The exact count is the same where the anonymous instances take every value.
  def unnamedFamily = {
    val rows = counts(s"""$unnamed
      |object U {
      |  def flag(x: Flag): Boolean = ???
      |  def held(x: Held): Boolean = ???
      |  def top(x: Top): Boolean = ???
      |  def make(b: Boolean): Flag = ???
      |}
      |""".stripMargin)
    def members(name: String) =
      s"a guess, the members of a sealed family whose instances are all anonymous or local: $name"
    List("flag", "held", "top", "make")
      .map(n => rows(s"e.U.$n")) === List("Flag", "Held", "Mid", "Flag")
      .map(name => estimate(Count.Finite(4), members(name)))
  }

  private val unnamed = """package e
      |sealed trait Flag { def f: Boolean; def pick(b: Boolean): Boolean = ??? }
      |object Flag { def of(b: Boolean): Flag = new Flag { def f: Boolean = b } }
      |sealed abstract class Held(val n: Boolean)
      |object Held { def of(b: Boolean): Held = new Held(b) {} }
      |sealed trait Top { def f: Boolean }
      |trait Mid extends Top
      |object Mid { def of(b: Boolean): Mid = new Mid { def f: Boolean = b } }"""

  // `pick` reads `f` and `b`: 2^4 = 16.
  def unnamedReceiver =
    counts(unnamed.stripMargin)("e.Flag.pick") === estimate(
      Count.Finite(16),
      "a guess, the receiver's members read, not which case of its sealed family it is: Flag"
    )

  // `Variant` as any tuple of its members is `b` and the `c` that `Grown` overrides, 2^2; with `Flat`
  // `Shape` holds 5 values: 2^5. Its own 2 values and `Grown`'s would make 4, so it is a guess. The
  // stored side counts `Variant`'s own 2 and `Flat`, below that 4.
  def grownSubtype = {
    val code = """package e
      |sealed trait Shape
      |class Variant(val b: Boolean) extends Shape { def c: Boolean = b }
      |class Grown extends Variant(true) { override def c: Boolean = false }
      |case object Flat extends Shape
      |object U { def side(s: Shape): Boolean = ??? }
      |""".stripMargin
    val members = "a guess, the members of a sealed subtype something extends: e.Variant"
    val own = "a lower bound, the own values of a sealed subtype something extends: e.Variant"
    (counts(code)("e.U.side") === estimate(Count.Finite(32), members))
      .and(stored(code)("e.Shape") === ("~3" -> List(own)))
  }

  // `Bad | T`: `of` keeps `t` or makes a `Bad` of one Boolean, 3; `is` answers each `Bad` and any `T`,
  // 2^3. A guess: where `T` holds a `Bad` too, no test tells its value from a refusal.
  def openUnion = {
    val rows = counts("""package e
      |final class Bad(val b: Boolean)
      |object U {
      |  def of[T](t: T): Bad | T = ???
      |  def is[T](r: Bad | T): Boolean = ???
      |}
      |""".stripMargin)
    List("of", "is").map(n => rows(s"e.U.$n")) === List(3, 8).map(n =>
      estimate(Count.Finite(n), "a guess, a union's alternatives read as told apart: e.Bad | T")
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
  def zero = {
    val rows = counts("""package e
      |sealed trait Arb
      |final case class No(n: Nothing) extends Arb
      |object Mk { val any: Arb = new Arb {} }
      |object U { def f(x: Arb): Boolean = ???; def g(b: Boolean): Arb = ??? }
      |""".stripMargin)
    (rows("e.U.g") === estimate(
      Count.Finite(1),
      "a lower bound, the named cases of a sealed family: Arb",
      "a guess, one implementation accepted: what the reading left out is provided elsewhere and unknown"
    )).and(
      rows("e.U.f") === estimate(
        Count.Finite(1),
        "a lower bound, the named cases of a sealed family: Arb"
      )
    )
  }

  def off =
    Estimates.exactly(
      Compiled
        .analyze(List(Compiled.Input("E.scala", "package e\ntrait N { def size(n: N): Int }")))
        .map(_.count)
    ) must beLike { case List(Count.Unresolved(_)) => ok }

}
