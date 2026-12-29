# Agent guide

This file is for coding agents working on `scala-cardinality`. The [README](README.md) is the
entry point for people; this file repeats the rules an agent must not get wrong.

## The modelling assumption: no side effects

Every count assumes that **the measured code has no side effects**. That applies to the
stored-value capacity of definitions and to the method-side implementation counts. Hold to it
in code, tests and docs:

- **Treat a `var` as a `val`.**
  - A `var` member, local or constructor parameter holds the value it was given.
  - Reassignment is never modelled.
  - Never refuse a count, or add a reason, because something is mutable. A `var` field of a
    capability record or class is read like a `val` field, and a captured `var` is an ordinary
    capture.
  - Only Scala's own typing rules still distinguish a `var`. It is not a stable path, so
    `p.type` and `p.T` through a `var` do not typecheck. Word any such refusal as a typing fact,
    not as mutation.
- **Ignore throwing.**
  - A `throw`, or a call that may throw, is neither a value nor an implementation. A body or
    default whose result is a throw supplies nothing.
  - Never withhold a count because code might throw.
  - Exceptions used as data are ordinary values of open `java.lang` classes: a `Throwable`
    passed, stored or returned.
- **Exclude every other effect the same way**, like the universal members of `Any`: I/O,
  logging, `printStackTrace`, `fillInStackTrace`, `addSuppressed`, `initCause`, and so on.
  Divergence, a `null` the type does not declare, unsafe casts, reflection and unrestricted
  runtime type or equality tests are outside the model too.

Further idealizations stand beside it (v1.md §2):

- **Key equality is lawful; a single-pass read is replayable.** A `Map` or `Set` is its abstract
  value (a finite partial function, a finite subset), counted over closed arguments; an
  `Iterator`, `IterableOnce`, `ByteBuffer` or `InputStream` is the sequence it yields. Never refuse
  one for equality-building or single-pass reading; a key over a type parameter is still refused.
- **A library trait of one abstract member may be that member.** `Ordering[T]` and `Comparator[T]`
  are `(T, T) => Int`, `Equiv[T]` `(T, T) => Boolean`, `Hashing[T]` and `Comparable[T]` `T => Int`,
  `Callable[V]` `() => V`, on both sides: their other members agree with it, library overrides
  included (owner ruling 2026-12-26, register D47). No order law is asked of the function. It holds
  for the traits listed (`StdlibModel.Observed`), not for every library trait.
- **`cats.Eval[A]` is its value, `A`**, on both sides (owner ruling 2026-12-28, register D58).
- **A `NonEmpty*` collection of cats has an element** (owner ruling 2026-12-29, register D59), though only
  a private constructor and a check at run time say so. `NonEmptySeq`, `NonEmptyVector`, `NonEmptyChain` and
  `NonEmptyLazyList` of `A` are `A × List[A]`; `NonEmptySet` and `NonEmptyMap` are the sets and maps less the
  empty one. These and `Eval` are the only names outside the standard library the model reads
  (`StdlibModel.Foreign`); no other invariant a constructor checks is read.
- **An override agrees with the body it replaces, where that body builds its result from the class's other
  members** (owner rulings 2026-12-29, register D60). A concrete member adds nothing, overridden or not, when it gives
  a value of a constructor `G[_]` of its own (`foldM`, `foldMapK`, `traverseVoid`) or a new instance of its own class
  (`reverse: Semigroup[A] = new Semigroup[A] { … }`, `intercalate`, `compose`). By type and body, never by name (`Capabilities.derived`). An abstract one, an instance of another
  class, an `F[G[B]]` and a `this` (`def next: Node = this`) stay capabilities. Every other overridden member still varies, but for those beside a traversal (D61) or a fold (D62).
- **Assumed laws are a list.** A member with the type of `map` (or `contramap`, `dimap`, `bimap`,
  `lift`, …), over an `F` that is a type parameter, maps by the identity to the same value, and an
  `imap` beside a `map` is that map, a `void` the map to the unit (owner rulings 2026-12-28, register
  D56). `pure` with `flatMap` obeys the monad laws, and with `ap`, `map2` or `product` the applicative ones (owner ruling
  2026-12-28, register D57), `flatten`, `map2`, `productL`, `ifA`, `whenA`,
  `map2Eval` and the like being what cats defines them as. A `tailRecM` loop that runs a source at every
  pass is a value though it may never end; one that runs none is divergence. `traverse` over an applicative
  obeys the traversal laws (owner ruling 2026-12-29, register D61): an `F[A]` is its n elements in order and
  what puts n others in their places, so `map`, `foldLeft` and the like add nothing beside it, and a concrete
  member of its class that takes an `F[A]` (`size`, `zipWithIndex`) agrees with its body. `foldLeft`,
  `foldRight` and `reduceLeftTo` obey the fold laws (owner ruling 2026-12-29, register D62): all of one `F` give the
  same list, so without a `traverse` an `F[A]` is its elements in order and an unread `F[A]`, and the concrete members
  beside them agree with their bodies the same way. `pure(a)` of the same `F` holds one element, `a`
  (owner ruling 2026-12-29, register D64), and no law says what a `flatMap` or an `ap` holds (register D63): each run of
  sources holds a list of its own. By type, never by name.
  A law is assumed of what the code is given, never asked of what it builds. No other law is
  assumed: each further one needs the owner's ruling, an entry in v1.md §2 and the register.
- **A value class is its field.** A value class (`extends AnyVal`) a method builds counts as its one
  field, `private` or not, once something at the site reads that field (owner ruling 2026-12-27,
  register D54). It is not checked that the members tell all the field's values apart:
  `class Half(private val n: Int) extends AnyVal { def even = n % 2 == 0 }` is 2^32. A field nothing
  reads stays one value, and a value class the method is given stays an estimate: its body may not
  read the field.
- **Builtin names are never shadowed by what is not supplied.** An unsupplied wildcard, parent,
  self type or any unresolved reference rebinds no root-import name (`Int`, `Option`, `Any`, …). An
  explicit, resolved declaration or import still shadows it. A JDK or standard-library wildcard
  binds the names it declares by their rooted names (`import java.util.*`: `List` is
  `java.util.List`), and rooted names with the same values count the same (Java and mutable
  collections, boxes, `Optional`) while keeping their own identity as type arguments.
- **A top type is read by its place in its own arrow.** Input = a parameter or constructor slot,
  read by the code receiving it; output = a result. Each function type and each method is read on
  its own, innermost first: `Any` (and `AnyRef`, `Object`, `Matchable`, `AnyVal`) in that arrow's
  input is one value, in its output ω. Nothing flips through nesting: `f: Any => A` has a
  one-valued input, `g: A => Any` an ω output. `Option` values, `Set` elements, `Map` keys and
  values and sequence elements take the place they sit in; an input `Set[Any]` is 2 (its size is
  unknown), an output one ω. Arguments come before the method: an argument whose only content is
  an output top the body cannot observe is one value (`g: Unit => Any` is 1, so
  `def h(g: Unit => Any): Boolean` is 2), constructor parameters included. A top result is not
  one-valued. `AnyRef` / `Object` / `Matchable` are `Any` everywhere (unions and `&` included);
  `AnyVal` keeps its reading. `A <:< Any` carries nothing. On the stored-value side `Any`,
  `AnyRef` / `Object` and `Matchable` are ω. Never refuse because a top-typed position cannot be
  enumerated.
- **Constructor = a method; type = a value whose accessible state is observed.** A constructor
  (`<init>` row) is counted like any method: its parameters are inputs, read by the method side, so
  a top in one (spelled or behind `type Top = Any`, whatever is beside it) is 1, and the row never
  hands a top to the stored-value estimate. The type as a value (definitions row, top-level `val`)
  is the stored side's: a top there is ω. `final class Walk(val cur: Any, val n: Int)`: constructor
  2^32, type ω. The same holds for a function from an empty domain (1 on the method side, 0 on the
  stored side), for a top inside a parameter's class (`Holder(w: Anything)`, `Anything(x: Any)`:
  1) and for a root-import throwable (ω on the method side, open on the stored side; register D26
  (3)): the stored estimate, compared under its own conventions for those constructs, never
  refuses a constructor row over them (owner ruling 2026-12-21). `K1(e: Throwable)`: constructor
  ω, type `open[Throwable]`.
- **`X*` is a possibly empty list** (`Σ_{n≥0} Xⁿ`): `def first[A](xs: A*): A` is 0, `Any*` ω.
- **A count has four tiers**, `a·ε₀ + b·ωⁿ + c·ω + n`, on both sides (docs/plans/omega-polynomials.md).
  `ωⁿ` is every finite power of ω above one; method counts may exceed ω. A recursion settles at its
  Kleene sup with the degree tracked (`Nat` ω, `(Nat, Nat)` ωⁿ, `List[String]` ε₀); a cycle reached
  through a rule that carries a reason is `?` (register C11). A function space that
  reaches `ε₀` is one `ε₀` on both sides, whatever finite factor its cases bring (owner ruling
  2026-12-28, register D55): `Option[List[String]] => Boolean` is ε₀. A product keeps its factor:
  `(Boolean, List[String])` is 2ε₀.

## The modelling assumption: a closed world

The supplied sources, with the supplied dependency declarations, are **the whole program**. No
subclass, override or implementation exists outside them.

- A concrete class that no supplied template extends (an anonymous `new C { … }` and a given
  included) is final. A concrete member of a class or trait that no supplied template overrides is
  final. The TASTy front end reads them so (`compiled.ClosedProgram`), so every rule about final
  classes and members applies to them. A class with a non-public constructor is final too where
  nothing supplied extends it: only its scope may extend it, and its values are what its public
  factories build (Rule B).
- A member a supplied template does override varies across receivers, so it stays a free
  capability, as an abstract member is.
- Abstract members stay capabilities (v1.md §2), and a goal of an abstract template is still any
  tuple of them: the counted body is the one new piece of code, and it may implement an abstract
  template. It does not override concrete code.
- On the stored-value side a reference to an unsealed class or trait is likewise any tuple of
  the members a subclass supplies (abstract ones, and concrete ones a supplied template
  overrides), each its result raised to its parameters (`compiled.OpenRecords`, user decision
  2026-12-09). A trait with no members holds one value, and so does a library trait whose every
  member gives `Unit` or the trait again (`ExecutionContext`, `Runnable`), on both sides. Never
  report such a reference as "open to implementations"; what the reading does not take yet is a
  specific reason.
- In a sealed family, a subtype that is itself an open trait or abstract class is the sum of the
  supplied classes that extend it (owner ruling 2026-12-22, `OpenLevelsSpec`), not the tuple of its
  members it is by itself. One that no supplied class extends is that tuple there too (owner ruling
  2026-12-22): `sealed trait S`, `trait Mid extends S`, `case object K extends S` is 2 values. A
  concrete subtype that something extends is its own values and those of the supplied classes that
  extend it (owner ruling 2026-12-24): `class V(val b: Boolean) extends S`, `class W extends
  V(true)` are 2 + 1. Each is `?` only where its subclasses are not all known.
- A supplied instance is of two templates only when one extends the other or a supplied template
  extends both. That decides which record member may be the measured declaration (`Reentry`).
- An intersection of open templates is not limited to supplied instances (owner ruling
  2026-12-21, register D44). Where every part is a trait or abstract class that is not sealed, the
  counted body may implement them all at once: `V & W` holds any tuple of the members of all its
  parts, a member they share counted once (`OpenRecords`). `trait A { def a: Boolean }`,
  `trait B { def b: Boolean }`: `A & B` is 4 values, `(a, b)`, and `def pick(x: A & B): A` is
  2^4 = 16. Two unrelated abstract classes still meet in no value; a closed part keeps the
  classes of the program below every part.
- A union of open templates stays the plain sum (owner ruling 2026-12-22, register D44): each value
  counts under one alternative, and what a new class implementing both would add or merge is not
  counted. `V | W`, no members, is 2; `A | B` above is 4. Never correct it by `|A & B|`. A supplied
  template that extends both still refuses the union on the method side.
- The closed world settles which templates exist. It does not settle a name the analyzer cannot
  resolve. An unresolved identity, an alias it does not follow or a scope it does not enumerate
  keeps its refusal.
- Templates are the compiler's symbols: a parent is the class the compiler resolved, the module's
  or a dependency's, and two classes of one simple name in different packages are two templates. A
  parent whose members are not known (a class the classpath does not hold) may define anything: a
  member only such a parent may override is refused; `scala.Product` and the markers keep their
  known members.
- A method of a class that is final in the closed world and extends a parent the classpath does
  not hold is counted, provided the class passes that parent no argument (owner ruling
  2026-12-22, register D46): nothing overrides the parent's members and its code gets nothing from
  the class, so it adds no input. `final class Impl extends lib.Base { def g(): Box = ??? }`, `Box`
  of 2 values: `Impl.g` is 2. It stays `?` where the class is not final, where an argument reaches
  the parent by any route (a constructor clause, a trait parameter, a using clause), where the
  compiler bound a signature name to the parent's member, and where the parent may hide something
  the body reaches only by simple name (an enclosing method's parameter, the class's anonymous
  using evidence). A Unit goal is 1 regardless (D12). This is not the overriding rule above. The
  front end does not meet it yet (tasty-query cannot linearize such a class): its examples are
  `Pending.knownLoss`.

The analyzer does not certify that a body obeys the assumptions. A `0` means "no pure, total,
parametric implementation", not "no Scala body compiles".

Three conventions sit beside these assumptions (v1.md §2, "Modelling conventions"):

- **Rule B, public constructors build the receiver.** A receiver's fields (or a field-bearing
  argument's) hold what its public constructors build: the largest space any of them builds, not
  the sum. "Public" means callable from the measured declaration's site: a `private[p]`
  constructor counts inside `p`, a `private` one inside its class or companion; any other
  restricted constructor is ignored. A restriction on the class
  or trait itself, on a template around it, or a class local to a block is disregarded: its
  constructors count as public. A public primary builds every field value. A public secondary
  builds at most min(its parameters' space, the fields' space), read only where both are closed.
  A class (or sealed case) with no constructor callable from the site is counted by its public
  factories too: the methods and `val`s callable there whose result (through blocks, local `val`s
  and branches) is a direct construction of it (`new C(…)`, `C(…)`), a family-typed factory
  constructing the case it builds. A result calling a method that constructs it is read through
  that method and one more call (two levels). Only the fields the site observes count (a field it
  may select, or one a member it may call reads); none observed is one value. Each factory builds
  at most min(its parameters' space, the observed fields' space); one declaring the class whose
  body is read as no construction (deeper than two calls, unreadable) counts 1; the class is the
  MAX over them, not the union: it is one object whichever factory built it (a sealed case: one
  summand of that space). Neither a public constructor nor a factory is `?`: `a capability
  record with no constructor or factory the site may call: C` (a sealed case: `a restricted
  constructor: C`). The stored-value side (definitions row) counts a restricted-constructor
  class the same way from its companion's and body's public factories. A class with a non-public
  constructor that nothing supplied extends is final in the closed world.

  Whichever way the class is built, a public constructor included, a field nothing at the site
  reads is one value (owner ruling 2026-12-21), guarded by inhabitation: a field of an empty type
  leaves the class no value (`class CNothing(n: Nothing)`: `CNothing => Boolean` is 1). A field
  read but not injectively stays `?`, as do one whose space is not closed and any field where the
  site is in the class or its companion (TASTy pickles a `private` member read on `this` alone as
  `private[this]`). A case class's first-clause field is read wherever the class is, whatever its
  modifier: the compiler gives it a public synthetic `_N`, which the extractor selects too.
- **Rule T, a member without a result type has the compiler's type.** The build plugins pass the
  module's compiled classes, and the analyzer reads TASTy alone: every type, that of an untyped
  member, local, anonymous-class member or pattern name included, is the one the compiler gave it.
  A source without compiled classes, or whose classes are another text's, is refused (`no compiled
  classes for this source`, `compiled classes do not match the source`); reading uncompiled
  sources is future work. A `transparent inline` result stays Rule X's. Never refuse a member
  because its type is inferred. Core's tests compile their fixtures in-process
  (`cardinality.Compiled`): a fixture scalac rejects has no rows and is listed in
  `rejected-fixtures.txt`; one that names an unsupplied declaration on purpose compiles against
  withheld support (`Compiled.withheld`), which the analysis is not given.
- **Rule F, an opaque type outside its scope is one value.** Where its representation is hidden,
  an opaque type counts 1 on both sides (it reads as `Unit`; as a type argument it keeps its own
  nominal identity). Inside its scope the representation is read as before. Never refuse a count
  because a representation is hidden. An abstract type member an object declares or inherits, and
  no code defines (cats' `Newtype.Type`), is one value the same way, inside the object too
  (owner ruling 2026-12-23): only a cast builds one. A member an instance chooses (`this.X` of a
  class, `p.X` of a parameter) is not: it stays that instance's own type.

## Inline methods count as methods

Count an `inline def` exactly like a `def` unless its body uses a compile-time operation.

- Compile-time operations are `inline if`, `inline match`, anything from `scala.compiletime`
  (`summonFrom`, `summonInline`, `erasedValue`, `constValue`, `codeOf`, `compiletime.ops`, …),
  quotes and splices. They count wherever they appear: in the body, in a definition nested in it,
  or in an inline method it calls.
- `transparent` and `inline` parameters do not disqualify a method by themselves. An `inline`
  parameter has its argument's value, since nothing has side effects (boxing aside: only the
  excluded universal members see it).
- Rule X still applies: a `transparent` result is `?` unless its declared type is a singleton,
  because callers see the type of what the expansion returns.
- An abstract `inline def` counts like an abstract `def`: an inline body may call it as a
  capability, and an override implementing it is read through its own body.
- An implicit conversion the body may meet is typed where the body is written, like any call. The
  closed world supplies every conversion, so one refuses only when it is inline and its own
  expansion fails. That includes an applied selection a conversion may answer: it refuses only when
  a supplied inline method of that name fails.
- A conversion, or an inline or contextual extension, is a candidate for a body only where the
  body may find it (contract rule, v1.md §2, register D43):
  - in its lexical scope: a definition around it or an import; or
  - as a member of an object in the implicit scope of a type the body can reach: the types written
    in the body, the enclosing signatures, and the signatures of every declaration the body
    references or given it may summon, repeated to a fixed point. Implicit scope = the companions of
    those types' parts and of their supplied base classes, the objects those classes are members of,
    and what those objects extend.
  - Every inferred type is built from those signatures, so nothing Scala may insert is missed. A
    type the reading cannot resolve, or a declaration outside the body without a declared type,
    keeps every candidate.
- Other channels to the call site without a compile-time operation still refuse:
  - a member a supplied subclass overrides with an inline method whose expansion fails, selected
    on a parameter or on `this` / `C.this` (a function parameter's `apply` included, and the
    `apply` an extra argument clause selects on a call's result);
  - a runtime class that depends on a type parameter, which is type reification in any form: a
    type test, `Array[A]`, `classOf[Array[A]]`;
  - a given left to implicit search, a local method's clauses included;
  - an inline or contextual extension the body may meet (a candidate by the D43 rule above).
- Local definitions are read like supplied ones, and `this` inside a nested template is that
  template.
- Example: `inline def pick[A](x: A, y: A): A = x` counts `2`. With `inline erasedValue[A] match`
  in its body it is `?`, and the reason says so.
- A name the check cannot resolve refuses: never assume an unknown callee is harmless.

## Where the model is defined

The analyzer's code does not define what a number means; these documents do.

- [docs/plans/v1.md §2](docs/plans/v1.md), "Agreed counting contract". It sets the two
  questions (implementation cardinality and stored-value cardinality), the scope and
  equivalence, the assumptions and what each output means.
- [docs/site/arithmetic/counting-methods.md](docs/site/arithmetic/counting-methods.md) covers the method side:
  observational equivalence, parametric atoms, sums, products and exponentials, least fixed
  points and absurd elimination.
- [docs/site/arithmetic/counting-data.md](docs/site/arithmetic/counting-data.md) covers the stored-value side.
- The per-rule notes are in [docs/research/](docs/research). The evidence register,
  [code-cardinality-foundations.md](docs/research/code-cardinality-foundations.md), records the
  sources and the status of each rule.

## Correct numbers before coverage

- The order of preference is: **an exact count, then a marked estimate, then `?`, and last a wrong
  number.**
  - **Exact is best.** An unmarked number is exact within the model, always.
  - **An estimate is better than `?`.** Where the exact reading refuses and an argued fallback
    reading exists, give `~count` (docs/plans/estimates.md), its reason saying whether it is a
    lower bound, an upper bound or a guess. A fallback is a general rule with a pinned fixture in
    `EstimatesSpec` or `StoredEstimatesSpec`, never a per-signature patch. Core specs pin
    the exact model (estimates off in the test JVM).
  - **`?` is better than a wrong answer.** Where no reading bounds the count, report `?` with a
    specific reason: an unsupplied declaration, an overridable member, an inferred type that
    cannot be typed soundly. A wrong answer is an unmarked number that is not exact, or an
    estimate whose label misstates it (a "lower bound" above the exact count). Never use `ω`, `ε₀`
    or a convenient finite answer as an unknown-value fallback.
- Follow the working loop in v1.md §1:
  - Derive the expected count independently of the analyzer.
  - Add a regression that contains the relevant source and scope.
  - Implement the general rule, never a special case for one signature.
- Every changed count in a report run must be explained. A pinned expectation that changes needs
  its derivation.
- An example the TASTy front end does not meet yet runs under `cardinality.Pending.<class>`
  (pending while it fails, a failure once it passes), its class from the spec inventory of
  docs/plans/compiled-own-types.md; `docs/plans/compiled-own-types/pending.txt` lists them. Turning
  one back into a plain example needs the count's derivation, as any changed pin does.

## Build and gates

The build uses sbt 2 (`project/build.properties`); `core` is on Scala 3.10.1, tasty-query's, and the
plugins on their tools' Scala (`build.sbt`). `core` is the calculator, a pure library tested with
specs2. `plugin` and `sbt1-plugin` are the sbt 2 and sbt 1 plugins, tested with scripted;
`mill-plugin` is tested with Mill's testkit.

```bash
sbt core/testFull                    # core test suite, uncached
sbt plugin/scripted sbt1Plugin/scripted millPlugin/testFull   # plugin end-to-end tests
sbt scalafmtAll scalafixAll          # formatting and semantic rules (CI checks both)
sbt coverageAll                      # coverage report; CI gates on a floor
bash scripts/check-file-metrics.sh   # per-file length and comment-ratio gate
```

CPD (PMD, duplicates of 25 or more tokens) also gates in CI. sbt 2 keeps a machine-wide task
cache, so a re-run can report "no tests to run"; see the README's note on cold runs.
