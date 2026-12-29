# Estimates instead of `?`

Status: slices 1–7 landed on `kryptt/estimates`; slice 8 (a formula in the type parameters)
landed on `kryptt/unknown-buckets` for the rows the size algebra builds.

## Why

A `?` row gives a refactor no feedback: narrowing a type moves nothing on it. The eo 1.1.1 runs
leave 399 of 668 core method rows and 63 of 132 jsoniter rows at `?`, and the self run more. Most
refusals are not "no number exists" but "the analysis is not sure its reading is exact". A marked
estimate there is more useful to the reduction skill and to people refactoring than nothing.

## Rulings (2026-12-03)

- **Marker.** An estimate prints as `~` before its size (`~ωⁿ`, `~2^32`) and keeps the reason
  after the row, worded as how the estimate was obtained (`estimated: …`).
- **Totals.** Estimates merge into the tier totals, the summary line and `report-diff` like exact
  rows; only the row marker tells them apart. An estimate's tier is the tier of its size.
- **Kinds.** Lower bounds (count the visible part), upper bounds (the declared type) and
  model-guided guesses (an abstract type member read as one opaque value) are all allowed. The
  reason names which.
- **Generic definitions.** A stored-value row that depends on its instantiation prints a formula
  in its type parameters (`Holder[A]`: `≤2^32·|A|`) instead of `?`.

This replaces AGENTS.md's "a wrong number is worse than a `?`" with an order of preference:
exact, then a marked estimate, then `?`, then a wrong number. An unmarked number must still be
exact within the model, and `?` stays for what no reading bounds at all. A `~` number is a
measured guess, never a claim; its reason says what would make it exact.

## Mechanism

A refusal site that has a fallback reading asks `Estimates.fallback(reason)(value)`: inside a
row (`Readings.row` runs `Estimates.collecting`) it logs the reason and goes on with the value;
outside one it gets nothing and refuses as before. A row that logged anything becomes
`Count.Estimate(count, reasons)`, rendered `~` + the count, with one `estimated:` line per reason.
A site with no fallback still refuses, and a row whose reading still ends in `?` stays `?`.

- A reason begins with what kind of estimate it is: `a lower bound, …`, `an upper bound, …`, or a
  guess worded as what was read in place of what (`… read as one value`).
- An estimate of 0 says "no implementation", the most misleading guess there is. Where every
  reason is an upper bound, 0 is the count, printed unmarked. Otherwise what the reading left out
  is provided elsewhere and unknown, and may supply an implementation: the row is `~1`, one
  implementation accepted (ruling 2026-12-03), as a developer reasoning about such code does, with
  the reason `a guess, one implementation accepted: …` after the others.
- One is the count too where the only reason is that the result's class has parameters that are no
  public field, read as public ones (`Readings.building`): at most one value is told apart, and the
  site may call the constructor, which builds one. It holds for a class the method builds and is not
  given: `def out[A](x: Is[A]): A` over `class Is[A](private val a: A)`, whose member takes an
  `A => Boolean`, has no implementation, and its bound is one (`EstimatesSpec.shownFields`).
  The bound is the count at any size where that class is a value class whose field something reads:
  it is its field (register D54; `EstimatesSpec.wrappers`).
- A site with a reading each way asks `Estimates.ranged(upper, up, lower, down)`: an upper bound
  and a lower bound of the same refusal. A row is read up first, every such site taking its upper
  reading. Where the reasons logged are all upper bounds, that reading is the row's upper bound;
  where a two-way site applied and it is no lower bound, the row is read again `downward`, every
  such site taking its lower reading, and where those reasons are all lower bounds that is the
  row's lower bound. The row shows its upper bound, else its lower bound, else the first reading
  (a guess); the range stays internal. A lower bound certainly above the upper one (`Count.above`:
  literals, an infinite count above a finite one, infinite counts tier by tier at one `ωⁿ` degree)
  is a contradiction, a bug in one of the readings: the row is `?`, `estimates contradict: a lower
  bound … above an upper bound …` (`EstimateRangeSpec`). Upper and lower fallbacks in one row are
  so a range, not a refusal.
- Where a row's upper and lower bounds are one count, that is the count, unmarked (register D31). A
  capacity (`≤2^64`) is a bound itself, and two that are equal say no more. A member that may call the
  measured one asks `Estimates.directed`: kept, an upper bound, or left out, a lower one that only
  confirms the upper one. Alone it is read only beside an upper bound above 0, and is not shown:
  beside a guess it would replace a closer number.
- A lower bound of `ε₀` keeps its mark, though no tier is above it: a row read by an estimate says so
  (owner ruling 2026-12-29).
- Reading a type with a value as one value never raises a count, wherever the type stands: the
  one-valued type is a retract of it. So a recursive occurrence, or a class past the limit below,
  read as one value is a lower bound where the class surely has a value (`Inhabited`: a proof by
  finite construction, whatever the type arguments), else a guess: `Z(z: Z)` has none, and
  `Z => Boolean` is 1, not 2 (`ExpansionsSpec.empty`).
- A class's reading takes 1000 others at most and reads each further class as one value
  (`Expansions`, owner ruling 2026-12-22). With a recursive occurrence read as one value, mutually
  recursive classes have a different reading for nearly each set of them being read, exponentially
  many: tasty-query's symbols, types and trees are such a cluster. A class whose reading no
  recursion cuts counts as one, so classes without recursion never reach the limit.
- `Estimates.exact` suspends fallbacks where a caller has its own reading of a refusal (a
  constructor's recursive position takes the stored estimate).
- The core specs pin the exact model: their JVM runs with `-Dcardinality.estimates=off`.
  `EstimatesSpec` (methods) and `StoredEstimatesSpec` (what a class or a family holds) turn
  estimates on (`Estimates.estimating`) and pin one fixture per fallback with its derivation;
  `ReportSpec.estimatedRow` pins the rendering.

## Fallbacks (as landed)

| Refusal | Fallback | Kind |
| --- | --- | --- |
| a type member through a parameter or around the definition (`m.X`, `o.X`) | one opaque atom per path, the parameter's package opened at its path | guess |
| a refinement the reading does not take | its parent | guess |
| a wildcard | one opaque atom | guess |
| an enclosing receiver's member that may call the measured one (D31) | the count with those members kept as capabilities | upper bound |
| a capability record's member that may call the measured one | the member kept as a capability | upper bound |
| a capability record's member that may be the measured one on its receiver | the record read without it | lower bound |
| a recursive occurrence (`trait R { def self: R }`, `enum Fn[A] { case E(a: A); case C(n: Boolean => Fn[A]) }`; data made of sums, products and sequences is exact: registers D51 and D52) | the inner occurrence read as one value: the type observed one level deep | lower bound where the class surely has a value (`Inhabited`), else guess |
| a constructor's position of a recursive type over a type parameter, which the size algebra has no size for | the same, as a method's input is read | likewise |
| a class past 1000 others in one class's reading (`Expansions`) | one value | likewise |
| a capability record with a member hidden at the use site that other code shows (one nothing shows is one value, exact: register D48) | the member read as observable | guess |
| a capability record with a parameter that is no public field | the parameter read as a public field, from which every member computes | upper bound |
| a capability record with no builder the site may call | the observed fields' space (rule B's ceiling), else one value | upper bound / guess |
| a record its factories build whose observed fields name a type parameter (no closed space) | the record read as its fields, as a public constructor builds them (rule B's ceiling) | upper bound |
| a constructor's estimated positions beside an exact infinite space | their sizes multiplied into it in the size algebra, where its coefficients are literals | as its positions |
| a record's type constructor member beside held values, or one the receiver holds too | one rigid constructor every value (and the receiver) shares | guess |
| an anonymous contextual parameter of the measured method | an ordinary input | guess |
| a sealed case with a restricted constructor, a parameter without `val` or a restricted field | its fields read as public | upper bound |
| a sealed subtype that does not pass its own parameters to its parent | each parameter as the type parameter in the parent's first slot that names it, else as the argument in its place where as many line up, else an opaque atom; one passed to several unbounded invariant slots is read exactly where the solver reads the proof (register D49), and so is a slot pinned to a type (D50) | guess |
| a sealed family with named and local or anonymous subclasses (both sides) | its named cases | lower bound |
| a sealed family, or an open template under one, that no named class extends (both sides) | any tuple of its members, as a template that is not sealed | guess |
| a union whose alternatives no runtime class tells apart (`Rejection[E] \| T`, method side) | the sum of its alternatives | guess |
| a union of sealed families that share a case at other type arguments, or of standard-library types that may share values (`Option[A] \| Option[B]`, stored side) | the sum of its alternatives | upper bound |
| a match type no reduction reads (`Fst[F[A]]`), its scrutinee a type with a key | one opaque value of its cases over its scrutinee | guess |
| an intersection of an abstract type and a class (`C[G] & Functor[G]`, method side) | a value of each part, side by side | guess |
| a class nested in a class or a body whose members may read what is around it (method side) | the class by itself, as one in an object | guess |
| such a family whose members are not read | one value (some class without a name builds one) | lower bound |
| a receiver that is such a family, or one whose cases are not read | the members it supplies, not which case it is | guess |
| a wildcard of kind `F[_]` (`Path[A, ?]` over `P[_]`), its parameter invariant and unbounded | one rigid constructor every value shares | guess |
| a `transparent inline` result | the declared result type | upper bound |
| a count too wide to materialize (a finite power past the representable width, a tier coefficient past it below ε₀) | a tier above it: ω, or one unit of the tier above (ε₀ above `ωⁿ`), the size marked (`StoredEstimatesSpec.pastWidth`); at ε₀ no bound, `?` | upper bound |
| a number the solver's symbolic form cannot hold (a literal past 65,536 bits, more than 256 nodes) | each such literal rounded down to a power of two, one term kept of each sum; asked only where the count has no exact reading | lower bound |
| a constructor's exact factor with a symbolic coefficient, beside an infinite position the estimate read | the coefficient read as one | lower bound |
| a constructor position's sum mixing type parameters with stored values | the product of its alternatives, each optional, split field by field | upper bound |
| solver rules that carry a reason (higher-order application, a callable that gives itself new arguments without end, an argument a lower bound or a polymorphic member builds, polymorphic binders, …) | the rules without a reason | lower bound |
| a result package (`∃X. B(X)`: a record with an abstract `type X`, a wildcard) | its body summed over the witnesses the inputs and the result name (`Packages`) | guess |
| a standard-library class the standard model does not hold (`scala.math.Numeric`) | one opaque value of its name over its arguments (`a standard-library class the standard model does not hold read as one opaque value: …`) | guess |
| a capability whose result or parameter instantiates its own binder (`traverseFilter[G[_]]`), a traversal PB8 does not read or a goal's own | the member left out of its record (`a polymorphic capability read as absent from its record: …`) | guess |
| a member that takes a mapped value at a type it does not keep, met after the context's mapping members were read (PB6: the goal's own `Bin[F]`, with `or[A](x: F[A], y: F[A]): F[A]`, beside a `map`) | the member left out (`a guess, a member that takes a mapped value at a type it does not keep, beside one already mapped read as absent`) | guess |
| a member of a monad or an applicative its laws do not define (PB7: `attempt`, `handleErrorWith`), where each gives values of the constructor or joins a context already read | the member left out (`a guess, a member the laws of its monad or applicative do not define read as absent: …`) | guess |
| a value or a law of a constructor beside its traversal, met after the context was read by the traversal (PB8: a goal's own `Monad[F]` beside a `Traverse[F]`) | the value left out (`a guess, a value or a law beside a traversal of its constructor, not read with it`) | guess |
| an opaque sequence a built function takes, a capability returns or a supplied sum holds | read as one value, unread | lower bound |
| polymorphic applications free theorems may merge (PB2) | each counted apart | upper bound |
| the same where they nest without end (`pure` beside `ifA[A](c: F[Boolean])(t: F[A], e: F[A]): F[A]`) | what is certain without them: the terms with no such application, at least one, a record's members multiplied (owner ruling 2026-12-23: an infinite count from lawless nesting tells a reader nothing) | lower bound |
| polymorphic instantiations at compound types not searched for | the goal-fixed instantiations | lower bound |
| an inline method's `summonInline[T]` | an input of type `T` (the given the call site resolves) where `T` reads, other summons left out | lower bound |
| an inline method whose body is one splice (a macro) | a body of its signature, read as a `def` | lower bound |
| `scala.quoted.Expr[T]`, `Type[T]`, `Quotes` (compile-time reflection) | `T`; nothing (one value) | lower bound |
| the solver's state budget (4096) spent, where no cut goal is one an absurdity proof reaches | no construction through the goals recorded past it | lower bound |
| a goal cut (the state budget or nesting) that an absurdity proof reaches, from a context with no two-valued model found | the same, then at most one implementation (an absurd context has exactly one) | lower bound |
| sequences whose elements give more types than are told apart (3), or a type of a polymorphic member's own | the count at the lengths read (each longer length has an answer, the lengths choose apart) | lower bound |
| a sequence met with half the solver's state budget spent | the empty one alone, the terms that read its elements left out | lower bound |
| a callable with infinitely many arguments, met with half the solver's state budget spent | its calls left out; then at most one implementation where they may make the context absurd, as for a cut goal | lower bound |
| a restricted constructor's builder with no known bound (a method on the class's own values) | the observed fields' space, which every builder builds at most (stored side) | upper bound |
| a class whose restricted constructor no builder at the site calls (stored side) | the fields that may tell two of its values apart: those the site observes, and those passed to a parent | upper bound |
| a class its factories build that passes a parameter to a parent (whose members may show it) | the parameter read as observed (both sides) | upper bound |
| a recursion through a function's domain (`class M(f: M => Boolean)`, stored side) | the class in the domain read as one value, in the equation of the class that takes the function | guess |
| a `Map` or `Set` over an open key or value | one it builds: one optional value for each key it can make, `(1 + v)^k`. One it is given: up, the list of its entries, `List[(K, V)]` or `List[A]`; down, the one entry it may hold, `Option[(K, V)]` or `Option[A]`. cats' `NonEmptyMap` and `NonEmptySet` (register D59) the same with an entry at least: `(1 + v)^k - 1`; an entry and a list; the one entry | upper bound (exact where the reading down confirms it) |
| a higher-kinded parameter with a bound (`CC[X] <: SeqOps[X, CC, CC[X]]`) | an unbounded constructor (the bound's capabilities unused, its instantiations not narrowed) | guess |
| a higher-kinded parameter with a variance (`F[+_]`) | an invariant constructor (no upcast between two of its applications) | guess |
| a goal nesting a type constructor deeper than every supplied type does, plus one (`flatten: F[F[A]] => F[A]` asking for `F[F[F[A]]]`) | no construction through it | lower bound |
| a guard of a case clause around a definition, or of a clause before it, or a pattern not read (an extractor of the program's) | the values its pattern matches, every value where it is not read | upper bound |
| a case clause around a definition that matches a value other than a parameter, or binds names where its pattern is not read | every value of the environment, its binders read beside them | upper bound |
| a capture a nearer scope binds again, which other code around the definition may hold | left out | lower bound |
| a type bound a case clause's pattern adds (`CBool` on a covariant `CTag[A]`: `A >: Boolean`) | up: a parameter bounded below by `T` read as its own values and `T`'s, one bounded above by `T` read as `T`; down: the bound left out | range (upper shown) |

Still `?`: match types no reading reduces on the stored side or over a type without a key,
a sequence under a proof, inline methods with
compile-time operations other than `summonInline` and a whole-body splice, and every row whose fallbacks still meet one of these. Slice 8 (below) prints a stored-value row
that depends on its instantiation as a formula in its type parameters where the size algebra
builds one; the rest of those rows stay `?`.

## Measured (eo 1.1.1, method rows)

| Corpus | `?` before | round 2 | round 3 |
| --- | --- | --- | --- |
| core (668) | 399 | 261 | 113 |
| jsoniter (132) | 63 | 22 | 13 |

After the third round, the remaining buckets are taken one by one (exact readings first):

- A sum receiver's abstract type member (eo's `Optional`, `type M`, 14 rows): each case sets it, and
  its fields already hold what it stands for, so the sum is read as before; only a signature that
  names the member stays refused (`M` differs per case). A case's type parameter its parent clause
  does not mention (`Fused[S, T, A, B, M0] extends Optional[S, T, A, B]`) is the witness each value
  hides, `∃M0. fields`, where the estimate read every parameter as an unrelated atom. Core `?`:
  113 to 102 (14 rows to `~`, 3 `~` rows over the state budget now that the cases are read).
- A sequence under an existential (eo's `Traversal`, 12 rows): an existential input holding a
  sequence is opened at fresh rigid witnesses, as the solver opens any input, and its sequences
  eliminated; a package the method builds holds sequences it builds, so what refuses is the
  package's witness choice (`resultBoundary`, the `Packages` guess with estimates), not the
  sequence. A sequence under a proof stays refused. Core `?`: 102 to 90.
  The unread fallback of the table above reaches into both packages (`EstimatesSpec`'s
  `packagedSequence` and `builtPackage`). It once stopped at an existential, and the solver's
  preparation then retried the same reading without end: eo 2.1.1's
  `ConditionalTraversal.from.failures`, whose `Traversal` input holds `foldMap`.
- A capability record of the receiver's own template (eo's `Optic.andThen(o: Optic…)`, 11 rows):
  the record's abstract type member is its own package's witness (`∃X`), which the solver opens
  per value apart from the receiver's `X`; only a constructor witness, which no package binds,
  stays refused. Core `?`: 90 to 79.
- A constructor position takes the method side's fallbacks for every refusal but a recursive
  one, which keeps the stored estimate (eo's given instances over cats capabilities whose
  overridden members may call the constructor, 26 rows): core `?` 79 to 68. Of those rows, 11
  go to `~`; 13 now meet a constructor position that mixes type parameters with ground values,
  and 2 an inline method's quote.
- A constructor position mixing type parameters with stored values (ruling 2026-12-08) is read
  field by field: a tuple's fields each on their own, a closed field as its value space, a
  function, an application or a polymorphic member over a type parameter as the choice the
  supplied values build, a sequence of such elements as a list of any length of them (ω,
  or ε₀ where a closed field is infinite). A sum mixing them is an estimate: the product of its
  alternatives, each optional, an upper bound.
  This counts `C[A](p: (A, Boolean), y: A)` as 8, as `(a: A, b: Boolean, y: A)` is (it was 64,
  the Boolean read as a function of the input). Core `?`: 68 to 55 (eo's given instances over
  cats records); no exact eo count changed.
- An abstract type member on a parameter's path as the argument of an uninterpreted constructor
  (eo's `F[o.X, B]` and an anonymous optic's `F[X, A]` with `type X = o.X`, 12 rows) is read
  exactly as the path's own type: only its identity is read there, so what else the parameter
  holds does not matter (`TypeMemberSpec.underConstructor`). Core `?`: 55 to 44 (11 rows to `~`,
  their other estimates still standing; one meets an inline method's refusal); no exact eo count
  changed.
- The state budget (eo's `Optional.andThen`, `MultiFocusK` givens, 7 rows): past it, a goal
  recorded is built by nothing, as a goal past the depth cut is, a lower bound
  (`EstimatesSpec.stateCut`). A context proved absurd counts one implementation however many its
  unproved reading has, so a cut an absurdity proof reaches could raise the count: such a row
  stays refused, and each goal's absurdity goal is now read before its rules, while the budget
  lasts. Core `?`: 44 to 39 (5 rows to `~`; eo's two `forgetPartial` rows stay refused); no exact
  eo count changed.
- Compile-time operations (ruling 2026-12-08), each a lower bound (`EstimatesSpec.summoned`,
  `EstimatesSpec.staged`):
  - `summonInline[T]` is the given each call site resolves, an input of type `T` of the method
    whose body summons it (a definition inside reads it as a capture). A body may summon other
    givens too, and a caller's expansion of it adds no input.
  - An inline method whose body is one splice counts as a `def` of its signature: a macro's
    expansion may also read its arguments' syntax and types.
  - `Expr[T]` is `T`, and `Type[T]` and `Quotes` carry nothing (a context bound of `Type` is not
    told apart, and need not be): a quote may build any code of its type.
  Core `?`: 39 to 26 (eo's `Optic.andThen` / `cross` and their nested definitions, `Traversal.two`
  / `three` / `four` and their macro implementations); jsoniter 13 to 7 (its prism macro). No
  exact count changed.
- A case clause whose whole pattern binds a parameter the definition captures, at a type below the
  parameter's (eo's `case lens: GetReplaceLens[S, T, A, B] @unchecked` on `o`, 4 rows), is read
  exactly: the binder is the parameter's value at the pattern's type, which adds no type equation,
  and the parameter is read at that type (`ReceiversSpec`, `PatWhole`). A pattern type not below
  the parameter's (`PLens[Int, Int]` on `POp[A, A]`) stays refused. Core `?`: 26 to 22, the four
  rows exact (`singletonTo` 1, `singletonFrom` 1, `from` 0: `pair._2.head` is partial, so no total
  `B`; `to` the second case's count); no other count changed.
- The solver's reading walk (the reasons a count carries) read a goal again on every path to it,
  exponential on a shared rule graph; it now reads each goal once, as its cycle walks do. A reason
  is kept in the order first met, so every row reads the same reasons; three eo rows that spent the
  step budget there (`either2multifocus.to`, `affine2multifocus.to`, `ForgetFold.andThen`) are now
  read (`~1`). Core `?`: 22 to 19; core runs in 48 s (was 53 s); no other row changed.
- Three exact readings from the "not read yet" rows (`ConstructionSpec.eta`, `ReceiversSpec`
  `PatFields`):
  - An eta-expanded constructor (`[F[_]] =>> Applicative[F]`, which the compiler writes for a bare
    `Applicative` argument) is the constructor on the stored side too. This also settles the
    pending `NamespaceScopingSpec` example `type Bare = Pair3`: a type constructor, as `Qual` is.
  - A case class's own extractor binding every field of a captured parameter (`h :: t` on `xs`,
    `Some(v)` on `y`) reads the parameter as those fields together; a field left unbound keeps
    the clause unread. `ReceiversSpec`'s `Pat` (`Some(v) => def inner = v`) is now 2^2 = 4, was
    refused.
  - A type a pattern binds (`case o: PBox[?]`'s `_$1`), unbounded, is a type of its own, as a
    method's type parameter is.
  Core `?`: 19 to 15 (`CanModifyAP` / `CanModifyFP` given constructors to `~1`, `PSVec.equals`'s
  `loop` exact, `Plated`'s `pushDown` to `~ε₀`); no counted row changed.
- A field the extractor leaves unbound (`PPair(a, _)`) is still read, at the type the compiler
  gave its pattern: the body reaches it through the parameter, so the parameter is all its fields
  as before (`part` is `pair`'s 2^4; `gen`, `PGen[Unit]`'s `_`, a Unit and a Boolean, 2^2). Two
  pins move with it: `PatNo` (`Some(_)` on `y: Option[Boolean]`), where `y` is a `Some`, its one
  Boolean field, 2^2 = 4 (was 2^3 over every `Option[Boolean]`); and `PatGen` (`Some(_)` on
  `Option[A]`, at its own type argument, so no type equation), `a` or `y`'s field, 2 (was refused).
  A field pattern that may refine a type stays refused (`PatRef`: `Some(_: Int)`). No eo row moved.
- Case clauses around a local definition are read by the values that reach them (`Spaces`, as
  Scala 3's exhaustivity check reads patterns). Where the match is on a captured parameter, the
  parameter is its clause's pattern less the earlier clauses' patterns, split into literals,
  objects, case-class fields and sealed cases; binders are parts of it and add nothing. A
  clause's type equations hold in its body (`PLens[Int, Int]` on invariant `POp[A, A]`: `A` is
  `Int`). This fixes over-counts the earlier reading gave as exact: `PatSpace.later` (`Some(v)`
  after `Some(true)`) is 2 (was 4), `rest` (`_` after `None`) 4 (was 8), `lit` (`Some(true)`) 2
  (was 8); `nilFirst` (`h :: t` after `Nil`) equals `nilDirect(h, t)`. Newly counted:
  `PatGadt.get` (`GBool` on `GTag[A]`: `A` is `Boolean`, `t` one value) 2, `PatRef`
  (`Some(_: Int)` on `Option[A]`: a test on an `A` adds no equation) 2, `PatWhole.gadt` equals
  `gadtDirect(o: PLens[Int, Int], s: Int)`, 2^(2^(2^38 + 37)). An open abstract type less a
  subtype's values is the whole type still: any tuple of its members is built by an
  implementation of its own (`PatWhole.wrap`'s second case stays 1).
- What clauses do not settle is a labelled bound (`EstimatesSpec.clauses`): a guard is read as
  passing every value (`guard`, `~4` above 2^1), a match on a value other than a parameter reads
  the environment whole and its binders beside it (`computed`, `~16` above 2^2), a type bound a
  pattern adds is left out (`cov`, `~1` below 3). Where estimates are off each keeps a refusal:
  "a binder of an enclosing case clause", "a case clause around that only some values reach",
  "a pattern of an enclosing case clause that may refine a type" (`PatCov`). No eo row moved.
- An estimate is a range where a site has a reading each way (`Estimates.ranged`): the row shows
  its upper bound and checks its lower bound against it, a contradiction being `?`. The type bound
  a clause adds is the first such site: up, `A >: Boolean` reads `A` as its own values and
  `Boolean`'s (`cov`: 3 × 2 × 2 = 12 over `a`, shown `~12`, above the exact 3), down it is left
  out (1, below it). A guard beside a type bound is so an upper bound, no longer refused (`both`:
  `~144`, (3 × 2 × 2)^2 over the guarded `b`). A wildcard or a type the pattern binds
  (`case list: List[?]`) adds no bound, and a bound is read only where the result has more than
  one value. No eo row moved.
- Two exact readings from the eo core refusals:
  - An array is the sequence of its elements where the definition holds the element's runtime
    class: an `Array[B]` among its parameters or captures (`StdlibModelSpec.abstractArray`:
    `read` counts as `readList`, `copy` as `copyList`). Building one with no array of that element
    at hand (`wrap`) still needs a `ClassTag`: refused. `PSVec.from(arr: Array[B]): PSVec[B]` is
    `ε₀`, a sequence to a sequence of one parametric element (was `?`).
  - An equality proof on a definition's own type parameter, `ev: S =:= List[A]` with `List[A]` not
    naming `S`, is passed only where `S` is `List[A]`: `S` is read as `List[A]`, as values and as
    a type, and the proof, now `List[A] =:= List[A]`, as one value (`Reflexive`;
    `EvidenceTransportCardinalitySpec.fixing`: `use`, `flip` and `boxed` count as their direct
    forms; `self`, `S =:= List[S]`, stays refused). Where the other side is a parameter or one
    applied, the solver reads the proof by identity as before. `GroundEnvironmentSpec.evidence`'s
    `f[A](ev: A =:= Int, a: A): Int` is now `f(a: Int): Int`, 2^(32 × 2^32) = 2^(2^37) (was
    refused). A class's parameter bound to a value is, as a type, the type written for it:
    `TypeParametersSpec.rebound`'s `held[G[_]](w: Wrap[G, Int]): G[Int]` reads `w.v` as a
    `G[Int]`, its one implementation, 1 (was refused). `collectList` (`S =:= List[A]`,
    `T =:= List[B]`) is `~ω`, a lower bound (was `?`).
  Core `?`: 15 to 13; jsoniter unchanged; no counted row changed.
- A match type over a class's parameter is read where the class was named, though the two sites
  bind that parameter apart (a class named again in its own argument: `Af.Miss[Xo]` inside
  `Af[Z, C]`'s `Fst[Z]`), where the match's cases name neither binding: the argument's site's
  binding then holds (`ShapeEnv.apart`; `MatchTypesSpec.nested`, eo's `Affine.assoc` shape:
  `Asc.to` is 2, derived per case of its two `Af` inputs). eo's `Affine.assoc.composeTo` /
  `composeFrom` are `~1`, guesses (their `Optic` refinements read as the parent; were `?`). Core
  `?`: 13 to 11; jsoniter unchanged; no counted row changed.
- A constructor whose estimated positions sit beside an exact infinite one multiplies them in the
  size algebra, as it did an exact finite one, where every coefficient of the exact space is a
  literal (`Card.literalTiers`; `EstimatesSpec.mixedSum`: `S[A](e: Either[A, Boolean], s: String)`
  is `~6ω`, 6 over `e` times `s`'s ω, an upper bound above the exact 3ω). It was refused ("constructor
  space has no estimate form"). eo's `Plated.transformMachine.Frame.<init>` is `~≤2^98·ε₀` (a
  guess: its reasons are bounds both ways); jsoniter's `JsoniterPrism`, `JsoniterTraversal` and
  `JsoniterInPlaceTraversal` constructors are `~ε₀` (a guess). Core `?`: 11 to 10; jsoniter 7 to
  4; no counted row changed.
- A record its factories build (a restricted constructor), whose observed fields name a type
  parameter, has no closed space to bound its builders with: it was refused ("a capability record
  whose observed fields' space is not read"). It is now read as its fields, as a public
  constructor builds them, an upper bound: each builder builds at most the fields' values (rule
  B; `StoredEstimatesSpec.factoryRecord`: `re(o: Un[B, D], f: B => T): Un[T, D]` is `~1`, the one
  `D => T`, exactly 1). eo's `Optic.andThen(o: Unfold[B, D, G])` and `Review.andThen` are `~1`
  (were `?`). Core `?`: 10 to 8; jsoniter unchanged; no counted row changed.
- Past the solver's state budget, a cut goal an absurdity proof reaches may hide that the context
  is absurd, where the count is exactly 1; otherwise the count is at least the reading without the
  cut goals' constructions. The lesser of the two, that reading capped at 1, is a lower bound either
  way (`EstimatesSpec.stateCut`: `(A, A)` over `x, y` at a budget of 1 is `~0`, below 4; with
  `n: A => Nothing` beside them, exactly 1, it is `~0` at 2 and exact at 3). It was refused. eo's
  `forgetPartial.<init>` and `forgetPartial.compose` are `~1` (guesses: their other reasons are
  upper bounds). Core `?`: 8 to 6; jsoniter unchanged; no counted row changed.
- A goal cut by the depth budget or by nesting hides an absurdity proof as a state cut does, but
  only a state cut capped the count at 1: over `x, y: A` and `n: A => Nothing` (exactly 1), the
  pair `(A, A)` at a depth budget of 2 was `~4`, labelled a lower bound. Every cut now counts, and
  that reading is `~1` (`EstimatesSpec.unmodelledCut`; the depth budget is gone since 2026-12-28). No exact count changed.
- The cap applies only where a proof could hide. A context with a two-valued model proves no
  `Nothing`: every rule of the solver keeps truth (a product is its fields, a sum one alternative,
  a function its result where its parameters hold, a polymorphic member each instance, a package
  its witness), so from values that are all true the empty sum, false, has no derivation, and a
  cut below an absurdity goal whose context has a model hides nothing (`ContextModels`). Free
  atoms are true; an application of a free constructor is read either as always true (it
  validates `Foldable`, `Monad`, `MonoidK.empty`) or as true when its arguments are (`Comonad`,
  `Reducible`), each reading over the whole context, the second failing on a nominal argument key
  such as `Nothing`. A polymorphic member must hold under every valuation of its binders'
  occurrences, a package under one. Evidence, constructor names and more than 10 binder
  occurrences give up: no model, the cap stays. `EstimatesSpec.modelledCut`: a `foldMap` over a
  `Foldable` and a `Monoid` reaching a nesting cut is `~ω` (was `~1`); `{x, y: A}` at a state or
  depth budget of 1 loses the cap reason (the count is 0 either way). `unmodelledCut`: beside
  `extract: ∀X. F[X] => X` an `F[Nothing]`, an `n: A => Nothing` or a `p: ∀X. X` keeps the cap;
  beside an `F[A]`, `extract` has a model and the cap goes. eo: the 12 rows (generics: 1) the cap
  had lowered to `~1` read as before it, 4 `~ω` `foldMap`s and 8 `~ε₀`-tier rows; 8 eo rows keep
  the cap, each `~1` before it too. cats-core: 123 of the 148 it had lowered read as before it; the
  other 25 stay `~1`, a true lower bound, because no model is found for their context (`Comonad`
  and `NonEmptyReducible` members, `AbstractNonEmptyInstances`). No exact count changed.
- A supplied callable is cased on at arguments of every first-order type, infinitely many included
  (register D25, amended 2026-12-27): `test: S => Option[A]` beside `step: S => S` is read exactly,
  ε₀. In the corpora 165 rows go from an estimate to a count, about 800 estimates move, most of
  them up a tier, and no exact count does. Five fall, four past the state budget. A lower bound past
  an application that nests without end rounds a number too large to write down
  (`Natural.rounding`), where it used to count the whole row as 1.
- A supplied sequence is split by its length wherever it sits (register D17, amended 2026-12-26), and
  the length that settles the longer ones is known where at most three types are told apart, so
  `f(xs: List[A], b: B): B` is exactly 1 and `g(a, b: A, xs: List[A => Nothing]): A` exactly 2. Past
  that the count at the lengths read is a lower bound (`EstimatesSpec.sequenceFloor`). The terms
  that read a sequence inside a sum, from a callable or in a built function are no longer left out:
  in the corpora about 90 rows go from an estimate to a count and about 1,100 estimates rise a tier.
  17 estimates fall, where cases now read pass the state budget (cats' `foldM`, `foldMapK`). The
  state budget is 4096 (was 1024), at no measured cost.
- An intersection of abstract types alone (`S & B`: type parameters, abstract members, rigid
  applications) is a type of its own below each part, exactly: a goal of it is built only from a
  value of it, and a value of it is also each part (`Shape.meet`, read in `GoalSolver.flatten`).
  It was refused ("an intersection with a part that is no class"). `TypeParametersSpec`
  (`Meet`): `both(x: S & B, s: S): (S, B)` 2, `back(s: S, b: B): S & B` 0, `twice(x: S & B,
  y: B & S): S & B` 2, `under(get: (S & B) => A, x: S & B): A` 1. eo's `Lens.pCurried` is 2 (was
  `?`): scalac infers `GetReplaceLens[S & B, T, A, S]`, whose `read` is `get(y)` (1) and whose
  `enplace(y, s)` is `replace(y)(y)` or `replace(y)(s)` (2). Core `?`: 5 to 4; jsoniter unchanged;
  no other counted row changed.
- A `Map` or `Set` over an open key or value lies between two readings (2026-12-28; it was a guess,
  the function `K => 1 + V` it tabulates, which is no bound). Exactly, it still refuses. The two
  differ only in how they read one the body is given.
  - *One the body builds* (`Shape.Entries`, both readings) is one optional value for each key it can
    make: `(1 + v)^k` over the `k` keys and `v` values its context builds (`Rule.over`). Distinct
    terms are distinct keys, as nothing in the context says two of them are equal. `Set(x, y)` is one
    of 4 sets, and without a key or a value only the empty map is built. Read as a list of entries it
    was ω there, lists that repeat an entry apart.
  - *Down, the one entry it may hold*, `1 + K × V`: a map of one entry gives that entry, any other
    `None`. Every such option comes from some map, so two bodies told apart at the options stay apart
    at the maps.
  - *Up, the list of its entries*. A map supplied is its entries at each size, and a sequence of `n` fresh entries gives a
    body all of them, in an order a map does not show. A lookup `m.get(k)` adds no answer, only a
    choice, by which entry `k` is, among those the entries give: finitely many ways at each size.
    Where the entries leave one answer it chooses nothing, and where they leave more the lengths
    already choose between them (Rule SE), which absorbs a finite power.
  - Where the two agree the count is exact (`EstimateRangeSpec`): `f: Map[K, V] => B` gives one `B`,
    `f(Map.empty)`. In the corpora 55 estimates become counts, cats' `groupBy`s (ε₀) and the empty
    maps and sets of its monoids (1) among them. Of the others about 175 rise a tier, most from a
    small finite guess: `s.exists(p)` was `~2` and is `~ω`, as a body may ask it of the size too.
    A few fall, most of them to 1, where the empty map or set alone is built.
  - A callable with a result to split (`f: Set[A] => Boolean`) that takes a map is called at the empty
    one alone, or going up at infinitely many: listing them split the search at each and ran it past
    the state budget, for no corpus row.
  - Two counts at ε₀ are never a contradiction: an infinite power is one ε₀, whatever multiple of it
    its base is, so `2ε₀` below may stand beside ε₀ above.
- Ruled a guess (group C): a bounded higher-kinded parameter reads as an unbounded constructor. It
  is no bound: it drops the bound's capabilities (fewer bodies) but also its narrowing of the
  instantiations (which may merge bodies). Exactly, it still refuses (`EstimatesSpec.guessed`:
  `pick[CC[X] <: Iterable[X], A](s, t: CC[A]): CC[A]` is `~2`).
- A callable that needs an atom nothing in the context builds is never applied, so it closes no
  cycle (`NeutralSaturation.callable`, 2026-12-26). eo's `PickMendPrism.andThen(inner: PLens)` is
  `~396ωⁿ + 1584ω + 1188` (was `~20ωⁿ + 80ω + 60`), a product over the three lens classes of the
  sum over the two result classes a body can build (`FromFunctions`, `Fused`). The read
  `S => Either[S, C]` has no `D`, so no write runs: 2 bodies for a `GetReplaceLens`, 3 for a
  `SplitCombineLens` (`OpaqueSumForwardingSpec.pickThenLens`), where the cycle through `mend` left
  1 of each. `Fused` has the same read, and its `to` over the witness `M0` (a guess): `S`, `A`, `B`
  give 2 + 2 + 1 = 5, and 3 + 3 + 1 + 3 = 10 with the lens's own `XA`. So 2 + 2·5 = 12 and
  3 + 3·10 = 33; the `SimpleLens` factor is `(ω + 1)(ω + 3)` as before; 12·33 = 396 (was 4·5 = 20).
  Since D49 (below) the `SimpleLens` factor is `2ω + 2`, so the row is `~792ω + 792`.
  The writes `(S, D) => S` do have a `D`: `pick(mend(enplace(a, d)))` iterates without end, ω
  bodies each, still read as 1. The number stays a lower bound there, as its reason says.
- A sealed case that passes one of its parameters to two slots proves their arguments one type
  (register D49, 2026-12-26). eo's `SimpleLens[S, A, XA] extends SplitCombineLens[S, S, A, A, XA]` is
  a `PLens[S, T, A, B]` where `S` is `T` and `A` is `B`; read without that, its branch built no `T`
  and the whole row fell to `~1`. `PLens.andThen(inner: PLens)` is now `~128ωⁿ`: a read `S => C` and
  a write `(S, D) => T` for each pair of lens classes. A `SplitCombineLens` reads its focus in 2 ways
  (`read`, `split`), a `GetReplaceLens` in 1; without a `SimpleLens` the pairs give
  1 · 2 · 4 · 8 = 64. Under a `SimpleLens` the write builds a source to read again, so its read and
  write are ω each, and an outer `SimpleLens` over an inner `SplitCombineLens` reads its `C` in 2
  ways: 64 · 2. `replace` is `~ω`, `modifyAt` and `modify` `~2ω`, `andThen(BijectionIso)` and
  `BijectionIso.andThen(PLens)` `~2ωⁿ`, `MendTearPrism.andThen(PLens)` `~1404ωⁿ` (3 · 26 · 18, as
  above). The overloads whose result is an `Optional` and whose inner is a prism or an `Optional`
  stay `~1`: they pass the state budget. cats' `Eval.Many.<init>` and `Eval.evaluate.loop`, held back
  by the `A <:< B` in `FnStack`'s case `Ident`, are read (were `?`).
- A package's witness is one choice for all the types the proofs make one (`Packages.choices`):
  chosen as `A` and as `B` where `A =:= B`, one package was counted twice. eo 1.3's
  `Traversal.andThen(inner: PickMendPrism)(using ev: A =:= B)` is `~5ω` (was `~6ω`).
- A record whose type constructor member the receiver holds too (`ReadCompose.compose` meets a
  `ReadCompose` through `Optic.andThen(using rc): rc.Out[S, C]`) refused. It now takes the guess
  a record with held values already takes: one rigid constructor its values and the receiver
  share (`EstimatesSpec.sharedOut`: `Rc.run[A](b: Box[A]): Out[A]` beside `Box.via(using rc:
  Rc): rc.Out[A]` is `~1`, `b.via(using this)`). eo's `ReadCompose.compose` is `~1` (was `?`).
  Core `?`: 1 to 0; jsoniter unchanged; no counted row changed.
- jsoniter's four `?` rows. A polymorphic function type (`[b] => (X, F[b]) => R`, unbounded
  parameters, a value method) is now read exactly as its `apply`, a polymorphic capability closed
  as a record's is (`PathTypesSpec.polyFunctions`: `w[A](id: [a] => (a, a) => a, x: A): A` 1,
  was refused; `sel[A](f: [a] => (a, a) => a, x, y: A): A` 4, `x`, `y`, `f(x, y)`, `f(y, x)`;
  `opt[A](f: [b] => b => Option[b], a: A): Option[A]` 4, a function of `f`'s two values into
  `Option[A]` over `a`). A wildcard of kind `F[_]` is one rigid constructor every value shares, a
  guess (`EstimatesSpec.kindWildcard`). A constructor storing a sealed family with an anonymous
  instance reads the family as its named cases, a lower bound, as the method side already did
  (`StoredEstimatesSpec.anonymousFamily`). jsoniter: `selectDynamicCommon`, `elementWise` and
  `eachImpl` `~ε₀`, `JsoniterInPlacePrism.<init>` `~1` (were `?`). jsoniter `?`: 4 to 0; core
  unchanged; no counted row changed.

- Stored-value rows now carry estimates as method rows do: the row reads under the same log, and
  a size resting on a fallback prints `~` and its `estimated:` reasons (`Definition.estimated`),
  merged into the summary like an exact row (ruling 2026-12-03). The first stored fallback is a
  restricted constructor's builder with no known bound: every builder builds at most the
  observed fields' space, an upper bound (`StoredEstimatesSpec.unboundBuilder`: `Buf(n: Int, b:
  Boolean)` built by `make(n)` and by `next` on a `Buf`, `~≤2^33`). eo's `TraverseBuf` is
  `~≤2^32·ε₀` (was `?`). Fallbacks the stored side already met now apply too: jsoniter's
  `InPlaceFocus` and `JsoniterInPlacePrism` are `~0`, the named cases of a family whose
  instances are all anonymous, a lower bound (were `?`). No exact row changed.
- Slice 8: a stored-value row whose only reasons are its own type parameters prints the formula
  the size algebra builds over their sizes in place of `?` (`Formula`, carried by `Stored.Held`
  beside the size). `|A|` is the size of the type the row is instantiated at; sums, products and
  powers are built by the algebra's own rules (fields and tuples multiply, a sealed family and
  `Either` add, `Option` adds one, a function is codomain^domain, `Set[A]` is `2^|A|`, `Map[K, V]`
  `(|V| + 1)^|K|`), normalized as they are built (literals folded, a repeated factor raised). A
  literal prints as the stored side prints sizes (`≤2^32`), bracketed inside a power. It is not an
  estimate: substituting an instantiation's sizes gives the row's size there. No formula is built
  through a sequence, a recursion, a restricted constructor's builders, a higher-kinded parameter
  or a match type stuck on a parameter (`Fst[A]` is a function of `|A|`, not `|A|`): such a row
  stays `?` (superseded for those two: the third and fourth steps below make `|Fst[A]|` and
  `|F[A]|` variables of their own). The row stays in the "instantiation-dependent" bucket of the
  summary, and a legend
  line explains `|A|` where a report prints one (`StoredFormulasSpec`: `FHold[A](x:
  Int, a: A)` is `≤2^32·|A|`, `FGet[S, A](get: S => A)` `|A|^|S|`, `FMap[K, V]` `(|V| + 1)^|K|`,
  `FStuck[A](f: FFst[A])` stays `?`, now `|FFst[A]|` by the third step). eo core: 15 of the 47
  stored `?` rows print a formula, each
  checked against its source: the optic classes (`Getter[S, A]` `|A|^|S|`, `Review[T, B]`
  `|T|^|B|`, `BijectionIso` `|A|^|S|·|T|^|B|`, `GetReplaceLens(read: S => A, enplace: (S, B) =>
  T)` `|A|^|S|·|T|^(|B|·|S|)`, `MendTearPrism` `(|A| + |T|)^|S|·|T|^|B|`, `Modify` `(|T|^|S|)^(|B|^|A|)`,
  `Optional.Fused` over `Affine[(T, M0), A]` reduced to `|T| + |A|·|M0|`, and the other lenses,
  prisms and folds), `PSVec[B]` `|B| + ≤2^64·ε₀ + 1` (`Empty`, `Single`, and `Slice`, which holds
  no `B`) and `MultiFocusK.AssocSndZ[Xo, Xi]` `2ε₀·|Xo|`. `Affine`, `Miss`, `Hit` and `ModifyF`
  hold `Fst[A]` / `Snd[A]` and stay `?`. jsoniter unchanged (its 3 stored `?` rows are open). No
  method row and no sized row changed.
- Slice 8, second step: a type alias's and an opaque type's own parameters are variables too, and
  so are an enclosing class's in a member alias or a nested class. A variable is keyed by its
  parameter's symbol, and a row keeps its formula only where every variable is a parameter it is
  written under and no two share a name (`Stored.scoped`); a parameter met anywhere else leaves it
  `?` (`StoredFormulasSpec`: `type FAl[S, A] = FGet[S, A]` is `|A|^|S|`, `FMem[S]`'s
  `type X = (S, Int)` `≤2^32·|S|`, `FOut[A]`'s `class In[B](a: A, b: B)` `|A|·|B|`). eo core: 10
  more rows, each checked against its source: `Iso[S, A] = BijectionIso[S, S, A, A]`
  `|A|^|S|·|S|^|A|`, `Direct[X, A]` (opaque, `= A`) `|A|`, `Modify#X = (S, A)` `|A|·|S|`,
  `ComposedTraversal#X = af.Z`, `AssocSndZ[Xo, Xi]`, `2ε₀·|Xo|`, and six member aliases naming one
  parameter (`GetReplaceLens#X = S` `|S|`, `Fused#M = M0` `|M0|`, …). Stored `?` in eo core: 32 to
  22: 11 open, 6 stuck match types (`Affine`, `Miss`, `Hit`, `ModifyF`, `Fst`, `Snd`), 4
  higher-kinded (`ForgetK`, `MultiFocusK`, `Unfold`, `TraverseTraversal#X`) and `Optional#X =
  (T, M)`, over an abstract member. jsoniter, method rows and sized rows unchanged.
- Slice 8, third step: a match type alias applied to parameters a row is written under that stays
  stuck (`Fst[A]`) is a variable of its own, `|Fst[A]|`, keyed by the alias and the parameters'
  symbols: its size is some function of `|A|`, not `|A|`. The alias's own row (`Fst[T]`) is that
  variable alone, which says nothing: it stays `?`, its reasons `T` and "unreduced match type
  Fst[T]" (`Definition.Unbound.Unreduced`, an instantiation gap). A match type stuck elsewhere
  (written in place, applied to anything but parameters) keeps no formula (`StoredFormulasSpec`:
  `FStuck[A](f: FFst[A])` `|FFst[A]|`, `FStuckFn[A, B](f: FFst[A] => B)`
  `|B|^|FFst[A]|`; `ReportSpec` `matchType`). eo core, each checked against its source:
  `Affine.Miss[A](fst: Fst[A])` `|Fst[A]|`, `Affine.Hit[A, B](snd: Snd[A], b: B)` `|B|·|Snd[A]|`,
  `Affine[A, B]` their sum, `ModifyF[A, B](modifier: (Fst[A], Snd[A] => B))`
  `|B|^|Snd[A]|·|Fst[A]|`; `Fst` and `Snd` name their match type. Stored `?` 22 to 18: 11 open, 4
  higher-kinded, `Optional#X` over an abstract member, and `Fst`, `Snd`. jsoniter, method rows
  and sized rows unchanged.
- Slice 8's examples moved to `StoredFormulasSpec` (`TastyFrontEndSpec` was at its line limit).
- Slice 8, fourth step: a higher-kinded parameter applied (`F[A]`) is a variable of its own,
  `|F[A]|`: its size is a function of the constructor and of the arguments as types, not of their
  sizes alone. The variable is keyed by the parameter, the arguments as written and the parameters
  they name, and a row keeps it where it keeps those; a bare constructor is a marker no row keeps.
  The application's reasons now include its arguments' (`Hk[F[_], A](x: F[A])` lists `A` beside
  `F[_]`; it listed `F[_]` alone). `StoredFormulasSpec`: `FHk[F[_], A](f: F[A], a: A)`
  `|A|·|F[A]|`, `FUnit[F[_]](g: () => F[Unit], h: F[Unit])` `|F[Unit]|^2`, `FWrapped[F[_]](w:
  FWrap[F])` (`FWrap[G[_]](g: G[Int])`) `|F[Int]|`, `FNest[F[_]](x: F[F[Int]])` `|F[F[Int]]|`.
  eo core, each checked against its source: `ForgetK[F, X, A]` (opaque, `= F[A]`) `|F[A]|`,
  `MultiFocusK[F, X, A]` (opaque, `= (X, F[A])`) `|F[A]|·|X|`, `TraverseTraversal#X = T[A]`
  `|T[A]|`, `Unfold[T, B, F](embed: F[B] => T, vestigialTo: () => F[Unit])` `|F[Unit]|·|T|^|F[B]|`;
  `ForgetFold[S, F, A](read: S => F[A])`, open on `Foldable`, now lists `A` among its reasons.
  Stored `?` 18 to 14: 11 open, `Optional#X`, `Fst`, `Snd`. jsoniter, method rows and sized rows
  unchanged.
- Slice 8, fifth step: an abstract type member of the row's class or of a class around it, named
  through `this` (`M` inside `Optional`), is what each instance chooses, a variable as a type
  parameter is, `|M|`; one named through a path stays open, with no formula (`StoredFormulasSpec`
  `scopes`: `FHasM#In(m: M, b: Boolean)` `2·|M|`, `FOpt2[S]`'s `type X = (S, M)` `|M|·|S|`,
  `FPath.h.M` none). eo core: `Optional#X = (T, M)` is `|M|·|T|` (the sealed `Optional`'s `type
  M`, which `FromFunctions` sets to `S` and `Fused` to `M0`). Stored `?` 14 to 13: 11 open, `Fst`,
  `Snd`. jsoniter, method rows and sized rows unchanged.
- An open class or trait, exact (owner's ruling, 2026-12-09): the stored side reads it as the
  method side reads a capability record, any tuple of the members a subclass supplies (an
  abstract member, or a concrete one a supplied template overrides), each its result raised to its
  parameters (`OpenRecords`, `OpenRecordsSpec`). What the reading does not take is the row's
  reason, no longer "open to implementations": a polymorphic or inline member, an abstract type
  member, a hidden member something shows (register D48), constructor parameters (a public field of the class itself is read as a
  member since 2026-12-23), a self type, a parent not read, unsettled
  overriders. A memberless trait's field is now one value, so pins over `trait Open` moved (each
  derived in its spec); JDK throwables stay open. eo core: `CanModify[S, A]` is `(|S|^|S|)^(|A|^|A|)·
  (|S|^|S|)^|A|` (`modify`, and `replace`, which `Modify` overrides) and `CanPut[T, A]`
  `(|T|^|A|)^(|A|^|A|)`; `CanModifyA`/`CanModifyF`, `ForgetFold` and `TraverseTraversal` name a
  polymorphic member, `ComposedTraversal` and `Indexed.Aux`/`PGrate`/`Grate` the abstract `X`;
  `Optional` keeps its open `Fused.M0`. Stored `?` 13 to 11. jsoniter's three `JsonValueCodec`
  rows stay `?`, now on the restricted `JsonReader` a member takes. Method rows and sized rows
  unchanged.
- Open classes, second step: a refinement that sets an open class's abstract type member to a
  type (`Optic[…] { type X = Xo }`) binds it in the members, read once outside a system, and the
  row is decided: every tuple has an implementation (`OpenRecordsSpec` `refinements`:
  `Carrier { type X = Boolean }` 16, `FixedGen[Xo]` `2^|Xo|·|Xo|^2`, an inherited `X` too). eo core
  moves no count: `ComposedTraversal` now names `Optic.andThen`, a polymorphic member, and
  `Indexed.Aux`/`PGrate`/`Grate` the curried type lambda `GlassF[I][X, A]`, behind which
  `andThen` waits too. jsoniter, method rows and sized rows unchanged.
- Open classes stop here (owner's decision, 2026-12-09). The rows left name a polymorphic member
  (`CanModifyA`, `CanModifyF`, `ForgetFold`, `TraverseTraversal`, `ComposedTraversal`'s
  `Optic.andThen`), and `Indexed.Aux`/`PGrate`/`Grate` reach one behind `GlassF[I][X, A]`.
  Counting such a member exactly means running the method side's solver on its ∀-closed
  signature. Over a row's own parameters that count depends on the instantiation's types, not
  their sizes (`∀G: Applicative. (A => G[A]) => S => G[S]` differs at `S = Boolean` and
  `S = Int`), so it is no formula. None of these rows is ground, and the cats typeclasses would
  likely be refused anyway, so the port (a few hundred lines, and a first dependency of the stored
  side on the method solver) would turn no row into a number. A cheaper variant, a polymorphic
  trait over the row's parameters as a variable (`|Foldable[F]|`), would give only `ForgetFold` a
  useful formula (`|F[A]|^|S|·|Foldable[F]|`), and was not taken either. `Optional` (`∃M0`) and
  `Fst`/`Snd` stay `?` by contract.

Refusals are layered: clearing one exposes the next, so a row turns `~` only once every refusal
on its path has a fallback. The second round (packages, dependency classes, polymorphic
capabilities, sequences) moved 23 core rows and 1 jsoniter row from `?` to `~` and changed no
exact count.

The third round changed no exact count either:

- An inherited capability's anonymous contextual parameter is read exactly, as a declared one
  already was (an input the caller supplies).
- An estimate of 0 is `~1` (above): about a hundred core rows.
- The solver cuts goals that nest a type constructor deeper than any supplied type plus one
  (cats' `flatten` and `Composer` capabilities ask for `F[F[…]]` without end); its state budget
  is 1024 (was 256); each environment is prepared once per run, not per goal. Core runs in 26 s,
  where the second round's took 37 s with fewer rows solved.
- tasty-query's symbols in the analyzer's own report (`self`): `ClassSymbol` and `TermSymbol` have
  a `private[tastyquery]` constructor, pass their name and owner to a parent, and hold trees and
  types that recur through a function's domain (`MatchTypeCase`). Three fallbacks read them: the
  stored side reads a class with no builder at the site as the method side does, a parameter passed
  to a parent is read as observed, and a class in the domain of a function it takes is one value
  (`StoredEstimatesSpec.unbuilt`, `toParent`, `negative`). A solved system is kept per set of classes
  (`Systems.fixpoints`): many rows reach the same one. 98 method rows and 65 definitions leave
  `?`; no count without a mark changed. Seven estimates rose, each a predicate or a constructor over
  a `TypeMemberSymbol`, whose name was left out before and is a string.

The parameters that are no public field were labelled as left out, a lower bound, where the reading
takes them as public fields: an upper bound (corrected 2026-12-27). 147 rows of cats and eo whose
method wraps a value in such a class (`catsSyntaxFoldOps(fa: F[A]): FoldableOps[F, A]`) are exactly 1
(were `~1`); no other count moves.

A value class a method builds is its field (register D54, 2026-12-27), and a class others extend shows a
parameter through a forwarding member none of them overrides. Nine estimates become counts of the same
size: seven `catsSyntax*` conversions of cats and `SplitCombineLens.andThen` in both versions of eo, 32.

A member that may call the measured one is read left out too, and a count it does not change is the count
(2026-12-28). 37 rows lose their mark and none moves: `NonEmptyMapOps.===` is 2, `Functor[NonEmptyMap[K, *]]`
1, `Order[A]` over two iterators ε₀. 147 rows of cats and 29 of cats-kernel had no other reason; the rest of
them have two bounds that differ.

Closed values are split in one step, a closed sum such as `Boolean` included (2026-12-28). It was split as
an open sum is, one goal deeper for each, so a body that may ask 64 Booleans ran past the depth budget: five
predicates at 16 pairs of values are 2^(2^80). The `Eq`, `Hash`, `PartialOrder` and other instances of
cats-kernel for tuples of up to 22 are counted (115 rows). The state budget cuts 41 corpus rows, where it cut
408.

The depth budget is gone with its estimate: no corpus row reached it any more. The state budget bounds a
search, and every search runs on a thread with room for the recursion (`Workers`). With estimates off, a goal
that nests a type without end is refused for that.

A function space that reaches ε₀ is one ε₀ (owner ruling 2026-12-28, register D55). A size with no upper bound
came from such a power alone, so that `?` is gone: `(Int => Int) => Option[String => String]` is ε₀.
