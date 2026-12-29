# Evidence register: defending the counting decisions

**Purpose.** This is the body of material behind the [v1 counting contract](../plans/v1.md#_2-agreed-counting-contract):
for each decision the analyzer makes — and will keep making as it audits codebases — the sources
that justify it, how far each source was verified, and the boundary beyond which it must not be
stretched. When a review questions a number, this is the register to answer from.

**Verification levels.** Every source states one:

- **Executable** — a runnable artifact in this repository (a spec, the analyzer itself).
- **Inspected** — the text (abstract, page, or PDF) was read in the session cited.
- **Bibliography-verified** — the item's reference list was inspected (via Crossref), but the full
  text was not.
- **Metadata-verified** — publication metadata was confirmed via Crossref; content not read.
- **Classical** — a foundational result stated as such, not re-verified this session.

No entry below claims more than its level. The [Russell citation inventory](russell-citation-inventory.md)
records the database-reported line of descent in full.

## D1. Fix the collection before counting

**Decision.** A count is only meaningful once the language, the accessible environment, the
equivalence, and the model assumptions are fixed ([plan §2](../plans/v1.md#_2-agreed-counting-contract)).
A free type parameter is one atom per binder, never "a type of unknown finite size"; binder
identity is per declaration.

**Evidence.**

- Russell 1907, *On Some Difficulties in the Theory of Transfinite Numbers and Order Types*
  ([DOI](https://doi.org/10.1112/plms/s2-4.1.29)) — **metadata-verified**; the paper's argument is
  documented via the [Stanford Encyclopedia's Russell-paradox entry](https://plato.stanford.edu/entries/russell-paradox/)
  (**inspected**), which places this paper in Russell's struggle over which collections a
  definition may form: the zigzag theory, limitation of size, and the no-classes theory that
  preceded the vicious-circle principle. The lesson the analyzer takes is not any one of those
  systems but the shared constraint: **a definition does not automatically license a collection**,
  and unrestricted comprehension fails.
- Luna & Taylor 2010, *Cantor's Proof in the Full Definable Universe*
  ([DOI](https://doi.org/10.26686/ajl.v9i0.1818)) — **abstract inspected**. Cantor's powerset
  argument restricted to the definable universe "seems to be countable on one account and
  uncountable on another"; the resolution is that **definitional contexts restrict the scope of
  quantifiers**. That is precisely our rule: the same type expression counted in different scopes
  (different environments, different languages) is a different question.
- Fan 2020, *Hobson's Conception of Definable Numbers*
  ([DOI](https://doi.org/10.1080/01445340.2020.1731784)) — **bibliography-verified** (cites
  Russell 1907 directly); language-relative definability in the Hobson–Richard tradition, with
  the diagonal generation of definitions connected to computability. Full text paywalled.

**Boundary.** None of these sources says *which* scope rules Scala has; they justify requiring
explicit scope rules at all. Our particular rules (lexical chain, package peers, `this.x`
surviving shadowing) are defended by our own regressions, not by 1907.

## D2. Mathematical inhabitants are not expressible implementations

**Decision.** The analyzer reports a finite count, an infinite count in the tiers
`a·ε₀ + b·ωⁿ + c·ω + n`, or `Unresolved` — never an uncountable implementation count.
Stored-value estimates are kept in a separate report section.

*Revised 2026-12-03 (issue #39).* Every tier is a countable family: the tiers rank the countably
many expressible implementations structurally, by the finite-program reading, and claim no
cardinal difference. A method count may therefore exceed ω. `def f(b: Byte): String` is
`ω^256`, reported `ωⁿ`; `def f(b: Boolean): Option[Any]` is `(ω + 1)² = ωⁿ + 2ω + 1`; and
`def f(s: String): String` is `ω^ω = ε₀`, whose finite programs are the finite exception tables
plus a default (`GroundTypesSpec.stringGoal`, `TopTypesUnionSpec.containers`). The earlier saturation of every method power at
ω is withdrawn. A finite base over an infinite exponent `cω + n` is `ω^c · b^n`, so
`b^(x + y) = b^x · b^y` holds over the tiers. Recursion settles at the Kleene sup with its degree
tracked (docs/plans/omega-polynomials.md, "Decided rules"). A sequence is that recursion too, on
both sides and wherever it stands: `Σₙ |X|ⁿ` is ω over a finite `X` and ε₀ over an infinite one, so
`def f(xs: List[String]): Boolean` is `2^ε₀ = ε₀` (it read ω; corrected 2026-12-26).

**Evidence.**

- The set of finite program texts over a finite alphabet is countable (an elementary
  enumeration argument; **classical**). Restricting to well-typed, pure, total programs and
  quotienting by observational equivalence cannot increase that cardinality. So for any fixed,
  finitely-described environment, the expressible implementations of a signature form a set of at
  most countably many observation classes — even where the *mathematical* function space the
  signature ranges over is uncountable (`2^ℵ₀` functions exist; only countably many are
  finitely expressible).
- Reynolds 1984, *Polymorphism is not set-theoretic*
  ([DOI](https://doi.org/10.1007/3-540-13346-1_7)) — **abstract inspected**: "we will prove that
  the standard set-theoretic model of the ordinary typed lambda calculus cannot be extended to
  model this \[polymorphic\] language extension." A naive reading of types as sets of *all* values
  breaks down exactly where our analyzer works — at polymorphism. This is why our generic-method
  counter never treats a type variable as "all values of some unknown set".
- Pitts 1987, *Polymorphism is set theoretic, constructively*
  ([DOI](https://doi.org/10.1007/3-540-18508-9_18)) — **metadata-verified**, bibliography
  inspected: a constructive model of the same calculus exists. Together with Reynolds 1984 this
  says the choice of semantic model is a real decision with consequences — which is why the plan
  states the model assumptions explicitly rather than inheriting them from the `Size` algebra.
- Russell 1907 (D1) — the definability paradoxes are the historical root of the same separation:
  "all definable" and "all" are different collections.

**Boundary.** Countability does not mean effective enumerability with decidable equality or
totality (D7). Reynolds and Pitts argue about specific idealized calculi, not Scala; they
justify our *shape* of answer, not any particular number we emit.

## D3. Parametricity constrains generic implementations

**Decision.** A universally quantified signature is counted uniformly across its admissible
instantiations: `∀a. a -> a ~ 1`, `choose[A](x: A, y: A): A ~ 2`, `Pair`'s four-construction
count. Concrete types mention concrete sizes.

**Evidence.**

- Reynolds 1983, *Types, Abstraction and Parametric Polymorphism* (Information Processing 83,
  pp. 513–523) — **bibliography-verified** via Reynolds 1984's reference list; the origin of
  relational parametricity for the polymorphic λ-calculus.
- Wadler 1989, *Theorems for free!*
  ([DOI](https://doi.org/10.1145/99370.99404), FPCA '89, pp. 347–359) — **metadata-verified**:
  from parametricity alone, a polymorphic function satisfies free theorems (e.g. `r (map f as)
  = map f (r as)`), which is the formal statement of the uniformity our counts depend on.
- Milewski 2014, *Parametricity: Money for Nothing and Theorems for Free*
  ([blog](https://bartoszmilewski.com/2014/09/22/parametricity-money-for-nothing-and-theorems-for-free/))
  — **inspected** (earlier session): the accessible statement of the same argument that motivated
  this project's scope-relative reading.
- Knvl 2018, *Counting type inhabitants*
  ([archived](https://web.archive.org/web/20181221193229/https://alexknvl.com/posts/counting-type-inhabitants.html))
  — **executable**: the worked examples our `ReferenceInhabitantsSpec` encodes, including
  `∀a. (a,a) -> (a,a) ~ 4` — the pair-construction count on the type level.

**Boundary.** Free theorems hold for *ideally parametric* languages. Scala has `asInstanceOf`,
reflection, and side effects; our model excludes them explicitly, and a signature whose result
depends on such features must read `?`, not a parametric count. Laws (functor, optic) are
*additional* constraints on top of parametricity, never consequences of it; the few assumed of
supplied members are listed (D56) — counting
law-abiding implementations is a separate, unsolved mode ([plan §8](../plans/v1.md#_8-boundaries-and-decisions-still-open)).

## D4. Recursion requires productivity

**Decision.** A supplied endomorphism with a seed admits `x`, `step(x)`, `step(step(x))`, … —
countably many (ω); without a seed, the same cycle supplies nothing (0). Recursive type
equations are read as least fixed points. A declaration may not supply its own implementation.

**Evidence.**

- Knvl 2018 (**executable**, D3): `∀a. (a -> a) -> a -> a ~ μx. 1 + x ~ ℵ₀` and
  `∀a. (a -> a) -> a ~ 0` — the seeded/unseeded distinction with the least-fixed-point reading.
- Smyth & Plotkin 1982, *The Category-Theoretic Solution of Recursive Domain Equations* (SIAM
  J. Computing 11(4)) — **bibliography-verified** via Reynolds 1984's reference list: the
  standard machinery giving recursive type equations their least-fixed-point semantics. A
  schematic `X ≅ (X -> Bool)` has no set-theoretic solution with unrestricted functions
  (`|X| = 2^|X|` contradicts Cantor); the least-fixed-point reading in a restricted model is
  what makes "recursive type" a well-posed question at all.
- Russell 1907's road to the vicious-circle principle (D1, SEP **inspected**): no collection may
  be defined in terms of itself. Our analogue is narrow and practical — the signature being
  measured is excluded from its own supplied slots — but it is the same discipline: circular
  "definitions" do not create inhabitants.

**Lazy recursion (stored side, type-arithmetic.md §8; owner's ruling).** A cycle through a lazy
position is the greatest fixed point, counted as its per-lap label space raised to ω under the
finite-program reading (D2). The label space is what a lap may choose: an arm's fields, which of
several continuing arms or children. Holes alone choose nothing (`νX.X·X` = 1, the one knot). An
arm with one hole ends the unfolding where it takes a value outside the cycle; an arm with two
holes or more continues through one and holds, in the others, any value of their node — the
cycle's own type included — which is a label like any other (`Rb(b: Boolean, l: => Rb, r: => Rb)`:
`r` ranges over ω values each lap, `ε₀`). An arm's holes are read from how its fields' width grows with the cycle's, once per
hole.

**Boundary.** Least-fixed-point semantics justifies *reading* a recursive type; it does not
justify assuming a program terminates. Divergence is excluded by model assumption, not proven
away, and any recursive signature our fragment cannot decide stays `?`.

## D5. Cardinality is not order type

**Decision.** The analyzer's `ω` means countably infinite cardinality (ℵ₀) and nothing else:
no claim about ordering, construction depth, or evaluation cost.

**Evidence.**

- Russell 1907 — **metadata-verified**: the paper's own title distinguishes transfinite
  *numbers* (cardinals) from *order types* (ordinals). Ordinally `ω + 1 > ω`; cardinally
  `ℵ₀ + 1 = ℵ₀`. A count of implementations is a cardinal statement, so our iteration family is
  "countably many", not "at depth n" for any n.

**Boundary.** If we ever report construction depth or ordering — for instance, to bound the
canonical forms counted in an `ω` family — that is a new quantity requiring its own evidence,
rendered separately from the cardinality.

## D6. Approximate counting must be labeled approximate

**Decision.** Estimates from probabilistic counting (HyperLogLog) would live in a separate,
opt-in mode, never mixed into exact or unresolved rows.

**Evidence.**

- Ertl 2017, *New cardinality estimation algorithms for HyperLogLog sketches*
  ([paper](https://oertl.github.io/hyperloglog-sketch-estimation-paper/paper/paper.pdf)) —
  **inspected** (PDF read this session): the estimator's error characterizes uncertainty about
  *the elements supplied to the sketch*, not about inhabitants the generator or workload failed
  to produce. Even Ertl's improved joint estimator for overlapping sets operates on recorded
  elements. Recorded in [plan §10](../plans/v1.md#_10-future-exploration-hyperloglog-measurement)
  as deferred exploration.

**Boundary.** A sketch estimate is evidence about a sample, never about the full inhabitant
set; it cannot turn `?` into a number, prove ω, or prove a count impossible.

## D7. `?` is a first-class answer, not a failure

**Decision.** Unsupported syntax, incomplete scope, or an exhausted analysis budget yields
`Unresolved` with a reason — never a finite guess, never an invented infinity.

**Evidence.**

- The halting problem (Turing 1936; **classical**, not re-verified this session): for any
  Turing-complete language there is no general decision procedure for which programs terminate.
  Totality — a precondition of our pure, total fragment — is therefore undecidable in general,
  which is why the *fragment* is explicitly restricted and why the fragment's boundary is a
  report row rather than an error.
- Luna & Taylor 2010 (D1, **abstract inspected**) and Fan 2020 (**bibliography-verified**):
  the definability literature's repeated conclusion — quantifier scope must be fixed before
  a count means anything — is the same reason our report names the scope it did *not* resolve,
  instead of printing a number over an environment it did not fully read.

**Boundary.** "Undecidable in general" does not mean "undecidable here": specific fragments
(pure, first-order, finite sums and products) are decidable and we count them exactly. `?` is
for the cases outside the fragment, and the reason recorded with it is the work item.

## D8. Resource limits report, never approximate silently

**Decision.** The solver's state and arithmetic budgets exhaust into `Unresolved` with the
budget's name, rather than returning a partial count.

**Evidence.**

- **Executable**: `InhabitationSpec` pins the budget behaviors, and `ReferenceInhabitantsSpec`
  pins the algebra they guard. The design is the report's honesty rule applied to computation
  itself: an incomplete computation is an incomplete answer.

**Boundary.** A budget hit is an obligation to raise the limit or restructure, not evidence
about the signature.

## D9. Ground scalar types are transparent

**Decision.** `Byte`, `Short`, `Char`, `Int`, `Long`, `Float`, `Double` and `String` are closed
enumerations of literals on the method side: a supplied one is split by case analysis into
`|G|` identical branches (one memoised goal raised to `|G|`), a goal of one is its `|G|` literals,
and any value whose type mentions no type parameter splits the same way with exponent its value
space. Counts above 65,536 bits are exact symbolic naturals (`Count.Symbolic`).

**Evidence.**

- Knvl 2018 (D3, the [solver's reference](../counting-type-inhabitants.md)) — **executable** as
  far as `ReferenceInhabitantsSpec` encodes it; its `Int ~ 2^32` and `a -> b ~ |b| ^ |a|` are what
  the split reproduces for closed signatures (`def f(x: Int): Int` = `2^(2^37)`).
- [type-arithmetic.md](../type-arithmetic.md) §2–3 — the repository's own fixed-width sizes and
  extensional function spaces; the stored-value side reads `Int => Int` as the same `2^37`-bit
  capacity.
- Decision-tree definability of every function on a finite domain from literals and equality
  (**classical**), and D2 for the countable `String`: `c^ω` is 0, 1 or ω under the finite-program
  reading, never `2^ℵ₀`.
- JLS §4.2 for the integral and `char` value sets, and the JDK's `Float.equals` /
  `floatToIntBits` for one NaN class and two zeros — **classical**, recalled, not re-inspected
  (docs.oracle.com is outside this session's network allow-list).
- Scala 3.9.0 compiler fixtures (**compiler fixture**): an object or final class must implement
  every inherited abstract member, a class has one member per name and signature (two abstract
  parents' `def g(x: Int): X` are one member), and a member type reached through a parent, a self
  type, an enum's cases, a wildcard-imported object's parents, a package object's parents or an
  export shadows the builtin name, while a primary constructor's parameters do not see the
  template's members (`GroundEnvironmentSpec` reproduces each).
- **Executable**: `GroundTypesSpec`, `GroundEnvironmentSpec`, `NaturalSpec`, `InhabitationSpec`.

**Boundary.** Transparency licenses equality on a ground type, never on an abstract or top type.
A ground *result* of an opaque callable (`A => Int`) is not eliminated: it stays `?`. The split
multiplies exponents, so it is sound only where each closed value is one independent supplied
value: inherited declarations a template implements or restates are dropped or refused (a parent
two enclosing templates both inherit is two members, one per receiver — D10), and a member of an
enum or sealed template, whose receiver is not bound, keeps only a terminal or (inhabited enum) ω
count. A builtin name a channel lookup does not walk may bind to a supplied member is refused,
constructor positions resting on it included. `String`'s ω is an idealization (the JVM bounds its length). See
[ground-scalar-types.md](ground-scalar-types.md).

## D10. The environment holds what a body can reach

**Decision.** A value joins a signature's environment only when the body can reach it the way
Scala binds it: by name, as an inherited member under the substitution its `extends` chain gives,
or — for an anonymous contextual parameter — through an implicit search that provably selects it.
A name means the declaration Scala binds it to — an explicit import before a wildcard, a wildcard
before a package member of another file, an inherited member or an export (which defines one,
D19) before both, for a path's first segment as for a simple name — and a first segment bound to a
value is no object (D19). A family is a sum only when its named summands are all its values.
Anything the reading cannot settle (an overlapping candidate, a parent instantiated twice, a self
type, an anonymous, inner or local summand, a name an unsupplied parent may declare) is `?` with
that reason. Details: [environment readings](environment-readings.md).

**Evidence.**

- **Executable**: `EnvironmentSoundnessSpec` and `NameLookupSoundnessSpec` pin each reading,
  positive and adversarial.
- **Compiler fixtures** (Scala 3.9.0, compiled — and where marked run — this session): anonymous
  evidence of one type declared by one method (an extension's clauses included) or one template
  (its own givens, named imports and exports included) is an ambiguity error; nested evidence beats
  an enclosing one; a block's later given is selected (run); a parent's given loses to the class's
  own evidence (run); an inherited alias beats a package-level one and an import, and is ambiguous
  against an enclosing class's, object's, method's or type parameter's (E049); `package a.b` does
  not open `a`; a covariant diamond gives an intersection member type; enum cases take the enum
  parameters their fields or `extends` clause mention; an earlier import binds a later import's
  prefix; a wildcard import beats a package member of another file (an outer wildcard against an
  inner package member is E049); an inherited member beats an import inside the body; two
  same-shaped classes of two scopes are two overloads (E231 when only one is implemented); evidence
  of two distinct final classes is selected by type (run), and so is evidence of two unrelated
  traits (`probes/b4fix2/overlap/o3`, compiled).
- The Scala Language Specification's binding precedence (ch. 2) and base-type / matching-member
  rules (§5.1) (**classical**, not re-read this session; the fixtures pin the behaviour used).

**Boundary.** Only lexical contextual candidates and supplied parents are read: the implicit scope
of companions matters only when the lexical search fails, which a counted parameter rules out, but
members of a parent outside the source set stay unknown (a name such a parent may declare is
refused where an inherited member would shadow its outer meaning), and same-level ranking
(specificity, derived-over-base, which Scala has changed between versions) is never relied on.

## D11. A name denotes the declaration Scala binds it to

**Decision.** The stored-value estimate, and the constructor-slot reading it lends the method side,
resolve a type name as Scala binds it: types and terms are separate (an object never stands in for a
type), `O.T` is the member of the object or package `O` and nothing else (no last-segment fallback),
a qualifier's first name is the innermost term binding (pattern variables and self aliases
included), bare names follow the precedence local, inherited or exported definition > explicit
import > wildcard import > another file's package member > root import (an export defines members of
its template, D19), an import binds only the statements after it and an export its whole template, a
wildcard over a namespace no source supplies may bind any name the reading file does not define,
package clauses open exactly the packages they name, each file reads with its own clauses, a binder
(an abstract type member too) is innermost, a match type's case body reads where the match type is
written, and a slot is read where its constructor is written — a ground slot it refuses leaves no
number on the method side either. The method side's own lookup reads wildcards the same way:
a name, or a path's first name, that a wildcard over an unsupplied namespace may bind is refused
wherever it would otherwise be another file's package member, an outer scope's wildcard member or
a root package (`unresolved type: Fst (may be imported by compose.*: compose may be imported by
cats.instances.function.*)`) — in a goal, an input, a capability record's field, a constructor
slot or a projection's prefix — while a definition of the reading file (another block of its
package in that file included), an inherited member, an explicit import, a same-scope supplied
wildcard and a `_root_` path keep the name (Scala rejects a reference they and the wildcard both
bind, E049). A `given` selector binds the given instances of its prefix, terms of any name (no
type); an importer whose prefix is no path binds a value's members, not followed; a supplied
wildcard binds what its namespace holds, a value or an enum case class included, neither read; the
root imports' reading refuses a builtin a wildcard behind a doubted prefix may bind, and the
`Singleton` marker is read only where nothing may rebind the name. A path's first name is a term:
a clause over a supplied namespace binds it to a member that namespace has under the name and the
clause imports — a wildcard every accessible member but a given, a `given` selector the given and
implicit ones; no private member outside where it is accessible — among its own definitions (a
package's subpackages included; a type or a class of the name is none), the aliases its export
clauses define, and what an object's or a package object's parents pass on; a parent outside the
sources may declare any name, so the head is refused. An object, a subpackage or a companion is
read on; a value is not followed. A first name nothing around the reference binds is the nearest
package the scope opens that has that member among the sources, not every package that holds the
selected name. An enum's class case is a type its companion's wildcard binds; a singleton case is
a value. A package some supplied file declares a member in — a package object counts — is read as
complete (the closed-package assumption: no dependency adds to it), while one the sources spell
only as a prefix of a deeper package holds what a dependency declares there, so its wildcard may
bind any name but its subpackages. The stored side refuses a name a wildcard over an object or
package object with parents or export clauses may bind and a private member, which it does not
follow. Both sides read the stdlib namespaces whose members are known from one table
(`ListedNamespaces`, D16). A name whose binding is outside the sources, or a clause the calculator
does not follow, is a reason naming that clause, never a same-named declaration found elsewhere.
Rows that would rest on an uncomputed value say why: `sealed family not summed`, `sealed child
parameter not pinned`, `lazy cycle not completed`, `cross-package cycle not solved`, `type
constructor`. See [stored-value names](stored-value-names.md).

**Evidence.**

- Scala 3 draft specification, ch. 2 \[28\], and SLS 2.13, ch. 2 \[32\] — both **Inspected (full
  text)** by the literature verifier: "There are two different name spaces, one for types and one
  for terms"; the precedence list (local, inherited or package-clause definitions of the same unit,
  then explicit imports, then wildcard imports, then other units' package members and the root
  imports); inner-scope shadowing ("Scopes are nested").
- **Compiler fixture** (Scala 3.9.0, this session): scalac rejects `Foo.B` for a trait `Foo` with
  no companion, rejects `W` under `package a.b` when only `a` defines it, rejects a sealed
  subtype in another file, and accepts the readings the rules give for chained clauses, an inner
  subpackage over an outer object, wildcard imports over another file's package member, a
  package's own `Int` over `scala.Int`, inner terms over outer objects, class members read in
  their class's body, local classes in method bodies, and a lazy knot through a blocked cycle;
  it rejects an outer definition and an inner wildcard that both bind a name as ambiguous, and
  accepts the readings for positional imports, object wildcards, `import x.*` naming a package's
  own object `x`, wildcard exports, package values and pattern variables as first names, self
  aliases, match-type case bodies in their own scope, and abstract type members.
- **Compiler fixture** (Scala 3.9.0, `probes/a7/prec`, `probes/a7/plain`, `probes/a7/spec`): an
  unsupplied wildcard's member beats another file's package member, rebinds a later wildcard's
  prefix (`import zzz.v.*; import compose.*`), a named import's first name (`import dev.other.Y`)
  and a qualified type's (`dev.r.optics.BijectionIso`, but not its `_root_` spelling), and an inner
  one shadows an outer supplied wildcard; a same-file definition, a named import and a supplied
  wildcard of the same scope win; an outer definition, an outer named import, a same-scope
  supplied wildcard or an inner package's member of another file against a wildcard binding the
  name are each E049.
- **Compiler fixture** (Scala 3.9.0, `probes/review-A7/r5`, `r8`, `r9`, `r11`, `r12`, `r14`–`r16`,
  `probes/review-A7q/sc`): a definition in a sibling `package p { }` block of the same file beats
  `import zzz.*`; `import zzz.given` binds a given `zzz.compose` over another file's package
  `p.compose`; `import zzz.{Boolean as _, *}` then `import compose.*` (or
  `scala.jdk.CollectionConverters.*`) binds a `zzz.compose.Boolean` (`zzz.scala.jdk…`); a member of
  `zzz` from a separate compilation unit is bound through `import zzz.*` when the sources supply
  only `package zzz.inner`; `import Lib.*` binds `val Lib.compose`, `import E.*` the case class
  `E.A`, `import Outer.this.o.*` the value's `o.Two`, each over another file's declaration; under
  `import zzz.*` a `zzz` declaring `type Singleton = Nothing` makes `O.type & Singleton` empty.
- **Compiler fixture** (Scala 3.9.0, `probes/review-A7/round2/*`, `probes/a7fix2/spec`,
  `probes/a7fix2/stored`): `import Lib.*` binds an object, a value or a type alias `Lib` inherits
  or exports, and a package object's parents' members through its package's wildcard; it binds no
  given, no private member, no type or class as a path's first name, and no singleton enum case as
  a type; `import Lib.given` binds an inherited given; `c` in package `a.b` is `a.b.c` when the
  sources declare it, whatever the root `c` holds.
- Bekić's lemma (**classical**): solving an object's members jointly with the enclosing body
  gives the same least fixed point as solving the body and then the object.
- **Executable**: `NamespaceSpec`, `NamespaceScopingSpec`, `ReportSpec`, `ImportClausesSpec`,
  `UnsuppliedWildcardSpec`.

**Boundary.** This decides only *which* declaration a name denotes, and refuses where the value
is not computed; it adds no counting rule. It reads an enum as a namespace only through an
explicit companion, whose class cases it refuses as types (D29), and does not read
a namespace no source supplies — the standard library's included, beyond what `ListedNamespaces`
lists (D16) — each stays `?` with its reason. It does not argue that a rebinding would make the
rest of the program fail to typecheck (no rule licenses that; the B3 delta audit's dissent on
`ModifyF.map.map`). The closed-package assumption is an assumption, not a fact Scala checks: a
dependency may declare members in a package the sources also declare members in; the decision reads
such a package as the sources give it. The stored side, and the constructor slots it reads, read
each package block with its own definitions only (another block of the file is refused through a
wildcard there). Explicit imports and sealed families are D15's.

## D12. Top types carry nothing in an input; a goal with one value has one implementation

**Decision.** On the method side `Any`, `AnyRef` / `Object`, `Matchable` and `AnyVal` in an input
are the terminal type `1`: inputs of them carry no information, `Any => R ≅ R`. D38 supersedes the
reading of results: a top result is ω, not one implementation. Every universal member — `==`, `!=`, `equals`, `hashCode`, `##`, `eq`, `ne`,
`isInstanceOf`, type patterns, `asInstanceOf`, `getClass`, the default `toString`, `synchronized` —
is outside the model on a value of an abstract, top or top-like type. A declared result with exactly
one value (`Unit`, a singleton type, products of those, a function into one, a closed type of value
space 1) counts 1 whatever the environment leaves unresolved; a top result is not one (D38). The
stored-value side reads `Any` as every value, ω (D38); constructor positions are read through the
method-side model.

**Evidence.**

- Mitchell and Plotkin 1988, *Abstract types have existential type* (TOPLAS 10(3)) —
  **classical**: a type with no operations is `∃X. X`.
- Reynolds 1983 / Wadler 1989 (D3) — the free theorem `k[U] ∘ g = k[T]` gives
  `∀X. X → R ≅ R`, hence `∃X. X ≅ ∀R. R → R ≅ 1`; `ReferenceInhabitantsSpec` encodes
  `∀a. a → a ~ 1` (**executable**).
- Observational equivalence, the counting rule of the
  [reference](../counting-type-inhabitants.md) — the contract's own rule, **executable** through
  `ReferenceInhabitantsSpec`: a goal with one value admits one implementation up to observation,
  and an empty context the unique absurd one.
- Scala 3.9.0 compiler fixtures (**compiler fixture**): `-language:strictEquality` rejects `==` on
  `Any` and on an unbounded `A`; under `-source:future` a type pattern on either warns that it is
  not `Matchable`; `(Red | Any) =:= Any` and `(Red & Any) =:= Red` hold; four `Set[Any]` values
  have sizes 0–3; an `inline match` on an `Any` parameter separates `isInt(1)` from `isInt("s")`;
  constructor parameters are typed outside the template's body, parents and companion.
- **Executable**: `TopTypesUnionSpec`.

**Boundary.** Only inside the stated model: an idealized terminal top type is not unrestricted
Scala `Any`, and the exclusions above are what make it terminal. A `transparent inline` result
whose declared type is not a singleton stays `?`, even a one-valued one: the call site observes the
expansion's type (Scala 3.9.0 compiles `mk(true).n` against a declared `Foo` whose expansion is
`new Sub(true)`, and gives a returned stable path its singleton type — **compiler fixtures**, D27);
a top-typed parameter of an `inline` method refuses nothing by itself (D38): only a compile-time
operation such as an `inline match` does. A clause that may rebind a builtin name keeps its
reason, and so does a channel name lookup does not walk that reaches declarations the sources do
not supply (a self type, the parent of a wildcard-imported or package object, a wildcard namespace,
the outer clause of a chained package no supplied unit declares into): there every builtin and
model name is refused (D16) and the one-value rule does not fire. `Any*` is not one value (its
length is observable); an input `Set[Any]` is `Set[Unit]`'s 2 values, since the type fixes no
size (D38). See
[top-types-unions.md](top-types-unions.md).

## D13. A union of disjoint, discriminable classes is a coproduct

**Decision.** `A₁ | … | Aₙ` is the tagged sum `A₁ + … + Aₙ` when each alternative has a runtime
class, no class carries two alternatives, and the classes are pairwise provably disjoint (neither
derives from the other, and one is final, both are classes, or one is sealed and its enumerated
subclasses are each disjoint from the other). Exact type equalities (`T | Any = Any`, absorption of
a known subclass, idempotence, `Nothing` / `Null` empty) apply first.

**Evidence.**

- The universal property of the coproduct — **classical**: the class-test `match` is a total,
  well-defined, well-typed copairing, unique for every map out of the union.
- Scala 3's `TypeComparer.provablyDisjoint` (SIP-56) — **classical**, not re-read this session;
  the fixtures pin the behaviour used (**compiler fixture**): final class vs unrelated trait,
  unrelated classes, sealed trait with final leaves vs open trait, object vs `Tuple2` are disjoint;
  non-final class vs open trait, two open traits and type parameters are not; `case _: Box[Unit]`
  after `case _: Box[Boolean]` is unreachable (erased type arguments).
- **Executable**: `TopTypesUnionSpec`, `MethodUnionNullabilitySpec`.

**Boundary.** Type arguments never separate alternatives (runtime tests are by erased class).
Ancestry rests on supplied declarations: a parent that does not resolve refuses the pair unless no
supplied declaration carries its name (a dependency cannot extend the sources depending on it).
A sealed family whose file holds a subclass this reading cannot enumerate — or a parent clause that
names it only in an argument (`extends Id[S]`), which a parameterised alias may dealias to it —
refuses the union even when the other side proves the pair apart, since the sum adds the family's
shape. Union aliases
are read as their alternatives at the use. Builtins are a fixed list of final or
standard-library-sealed classes. A callable that returns a union is still not eliminated.

## D14. A rigid constructor is an uninterpreted base type

**Decision.** An unbounded higher-kinded binder with plain holes is rigid: `F[τ…]` is a base type
over its arguments' nominal keys, equal only to the same head over the same keys, with no
constructor or eliminator. A higher-kinded argument is an operator read where it is written (a
closure, applied by β-reduction in that scope). A context bound is one more contextual parameter;
a subtype bound an ambient `<:<` proof — between binders or rigid applications a directed view, to
a closed structural type an elimination-only view (upper) or a construction (lower). Details:
[higher-kinded binders](higher-kinded-binders.md).

**Evidence.**

- Strong normalisation of System Fω (Girard 1972) and the absence of eliminators for an abstract
  application in a β-normal term (**classical**); completeness of the set-theoretic model over ℕ
  for βη (Friedman 1975, **metadata-verified via secondary sources**) and with coproducts
  (Dougherty & Subrahmanyam 2000, **metadata and abstract verified**) — instantiating each rigid
  head as a constant constructor separates distinct normal forms.
- Relational parametricity for higher kinds (Atkey 2012, **metadata-verified**) and the
  identity-only inhabitation of an equality type (Vytiniotis & Weirich 2010, **metadata and
  abstract verified**): the semantic form of the rule, and the licence for rewriting under `=:=`
  through any `F`.
- Undecidability of F<: subtyping (Pierce 1994, **metadata-verified**) bounds the fragment: a
  finite graph of binder bounds plus closed structural views.
- **Compiler fixtures** (Scala 3.9.0, this session): context bounds are `using` parameters, two of
  one type ambiguous (E172); for `A <: B` with evidence of both, `summon[B]` selects the `B`
  parameter (run); every positive fixture of the spec compiles; `F[?]` for an abstract `F` is
  E043; `[A >: Flag <: Boolean]`, `[A >: Flag <: AnyVal]` compile and every call is E057; bounds
  referring back through bounds alone are E140, F-bounds compile; view bounds and constructor
  arguments of the wrong kind are rejected.
- **Executable**: `HigherKindedBindingSpec`, `HigherKindedRefusalSpec`, `BinderBoundsSpec`,
  `KindedIdentitySpec` (positive and adversarial: nominal keys separate `Option[A]` from
  `Either[Unit, A]`, hygiene, closure scope, views of views, bounds, refusals).

**Boundary.** Nothing structural is assumed of a rigid `F` — no law but those of a supplied mapping (D56), monad or applicative (D57), traversal (D61) or fold (D62), none that ties the last two to the others (D63), no variance (a variant hole is
refused), no bound (a bounded higher-kinded binder is refused). A key never identifies two types
by their shapes: a structurally substituted argument, a union of distinct keys, a path, an
abstract member or an unsupplied name has no key and stays `?`. A subtype proof below
which a rigid application stands is refused beside a callable, a sum or a sequence (a polymorphic
member may give that application); a callable producing a structurally bounded value is refused (its output would be eliminated). Structural lower and upper bounds
that share a supertype are refused: a viewed value and a lower-bound construction may be one value,
and the bounds may admit no type (a vacuous context); so is a structural lower bound under
`AnyRef` / `AnyVal` / `Matchable` whose declared class does not fit. A bound whose structure holds
its binder again (an F-bound through a structure, directly, via bounds or via a proof) is refused:
its inhabitation is a fixpoint question; bounds referring back through bounds alone, and view
bounds, are invalid programs, refused whether or not the binder is read and whatever the result
(D12's one-valued goal presumes a program). A top or `Nothing` bound is a no-op only past every
channel that may rebind the name (D12). An opaque type outside its
scope is its own declaration's key (D35). Bounds to open traits wait for the
capability records.

## D15. Sealed families are tagged sums; a number rests on everything it reads

**Decision.** In the stored-value estimate (and the constructor-slot reading it lends the method
side):

- A sealed trait or abstract class is the sum of the direct subtypes its file declares in its body
  and nested objects: each case or final class, enum, object or sealed intermediate a member of
  every instantiation. Its parameters bind the parent's slots exactly once, or slots are pinned
  bottom-up with the standard `Nothing`/`Any` where the clause is written; its bounds are the
  slot's, read alike (beside the parent); it varies as the slot does, holding a parameter through
  a covariant slot only by a constructor its name denotes or a standard one no source binds.
- Otherwise the family is a refusal naming why: an anonymous or given instance; an open, inner,
  aliased or renamed subtype; a subtype whose parent name a scope may rebind; a GADT pin (read
  since D50 where the argument's type is known); an
  unpinned, bounded or wrongly varying parameter (the reason names the subtype and the parameter);
  an overlap. The parent's name is read where each clause is written, inherited members and
  exports included.
- An instantiation that recurses on its own parameters through positive positions is its own
  least fixed point. A cycle through a function's domain, a constructor no reading knows (a
  constructor's slots are its declaration's, wherever its name is written) or a type member of a
  value has no count.
- A match type in a subtype reduces on the parent's arguments as written, matching a pattern by
  spelling only where its names mean one declaration, and passing a case only when provably
  disjoint from it.
- Explicit imports and exports are followed into the supplied sources, an export outranking an
  import and reading its path with the imports before it; a selector binds the namespaces its
  member has, a body's own definition outranking it in that namespace only.
- A row carries the non-parameter reasons of every definition it reads, transitively. Context
  bounds are stored evidence. A finite collection is at least its element's tier. An enclosing
  template's abstract type member and a match type stuck only on the reading's free parameters are
  instantiation-dependent. A lossy width survives `+` and `×`. Reason classes rank unresolved >
  open > instantiation, all rendered.

See [stored-value families](stored-value-families.md).

**Evidence.**

- \[30\] Scala 3 draft specification, ch. 5, and \[33\] SLS 2.13, ch. 5 (**Inspected (full text) —
  bibliographer**, bibliography T5): `sealed` and `final` inheritance. \[24\] Scala 3 reference,
  *Translation of Enums and ADTs* (**Inspected (full text) — bibliographer**, T5): enums as sealed
  abstract classes, cases as final case classes, explicit `extends` pins. \[22\] Scala 3 reference,
  *Open Classes* (**Inspected (full text)** (verifier), T5): a sealed class is extended only in its
  source file. \[29\] Scala 3 draft specification, ch. 3 (**Inspected — bibliographer**, T5): a
  sealed class is disjoint only "without anonymous child".
- \[15\] Scala 3 reference, *Context Bounds* (**Inspected (full text) — bibliographer**, T2): a
  context bound is a `using` parameter of the bound applied to the type parameter.
- Sum of products and the least fixed point for recursive types (type-arithmetic §2, §8;
  **classical**); `|List[A]| = Σₙ aⁿ` ≥ `a` (type-arithmetic §4; **classical**); no set X ≅ 2^X
  (Cantor; **classical**), so a negative recursion has no count.
- Scala 3 reference, *Match Types*, and the Scala 3 draft specification, ch. 3: a case is passed
  only when provably disjoint (**Inspected (full text) — bibliographer**, bibliography T4).
- **Compiler fixture** (Scala 3.9.0, this session): every fixture of `StoredValueSoundnessSpec`
  compiles; scalac accepts a subtype and an anonymous instance through an alias of a sealed
  parent and a bounded subtype parameter, rejects an inner import or wildcard rebinding an outer
  family's name in the family's file as ambiguous, and rejects an enum case relying on the enum's
  context bound (cases do not inherit it); it types a subtype under an object that inherits or
  exports the parent's name as that other type, accepts `C[Any]` in a contravariant slot of
  `P[Boolean]`, rejects a GADT enum case and a shadowed `Nothing` pin as members of other
  instantiations, leaves `H[Any]` unreduced past an undecided case, and binds an exported name
  over an imported one; it rejects a subtype's bound read in an object that rebinds its names
  (E057), accepts a subtype through a renaming import, distinguishes closed values of a negative
  recursion through a source `List` or a value's type member, reduces a spelled `case Int` only
  for the same `Int`, and scopes renamed, term-only and body-shadowed selectors as the page says.
- **Executable**: `StoredValueSoundnessSpec`, `NamespaceSpec`, `NamespaceScopingSpec`,
  `ReportSpec`, `CounterSpec`, `SizeSpec`.

**Boundary.** A model-level rule over constructor inputs; it does not decide `|Any|` or
`|Double|` (D12, D9) and leaves the method side's own collection and family readings to it.
Mutual recursion between generic families, a match type over another match type's result,
absorption by an exact 0, an instantiation's recursion through `&` that settles late, negative
recursion, recursion through an unread constructor or a value's type member, and a match case only
subtyping would match stay `?`, as the page's limits state. In the closed world (D39) a leaf no
supplied template extends is final. A case-class leaf a supplied class extends is no closed
summand when a subclass may override a member it has (its own — an extension method
included —, a source parent's body member or `val` parameter, or one the stdlib model lists): both
sides refuse the family (`sealed family leaf may be extended: S1 (overridable member m)`); the
compiler's synthesized case-class members and the leaf's own fields (its first clause and `val`
parameters, not a later clause's plain parameter) are outside the reading (an override of a field
is another value of its type). A parameterless member fixed anywhere in the ancestry (final,
inline, a given or a `var`; a private one is no member of a subclass) fixes its name for every
subclass, so a final override in a parent between the leaf and the declaration closes it (scalac
rejects overriding it again, E164); a member with parameters fixes nothing, since the member it
overrides depends on the types its parameters resolve to (a final `d(i: Int)` leaves an inherited
`d(s: String)` open). Every parent is read before a member is: one not read is the reason. Each parent is the
declaration its name denotes where the clause is written: the method side resolves it as any
parent (imports, enclosing scopes), the stored side reads a class or trait of the file the name
denotes lexically there, or the stdlib model's parent (one table for both sides,
`StdlibModel.leafParent`) only where no source binds the name at the clause — an imported source
`Product` is `(parent not read: Product)`, another package's `Exception` no import brings is not the
one a leaf extends. A case class a supplied class extends (D39), with more than its product, is
refused for what it is (`case class open to extension: NC (overridable member hit)`).

## D16. Library declarations are read from a versioned model; absent ones are reported

**Decision.** Declarations the sources do not supply are read only through a small table keyed by
fully qualified name (`stdlib-model/1`, Scala 3.9.0 on 2.13 collections): tuples, `Some`, `Left`,
`Right`, `EmptyTuple`, `NamedTuple` as products; `Option`, `Either` as sums; `FunctionN` as
arrows; `List`, `Vector`, `IndexedSeq`, `Seq`, `ArraySeq` and `Array` of a class as finite
sequences `Σₙ Eⁿ`, and so the single-pass `Iterator`, `IterableOnce`, `ByteBuffer` and
`InputStream` (D36); `Map` and `Set` as the finite functions they tabulate (D36);
reflective and type-revealing (`ClassTag`, `TypeTest`, `Mirror`) types excluded; classes and Java
interfaces whose members it does not hold (open ones, and the final `Integer`) refused. The table
answers after every binding of the sources, under the root imports' spellings only; a wildcard of an
unsupplied namespace rebinds no builtin or model name (D37), and a wildcard of a listed namespace
binds the type and term names it lists ahead of another file's package member, and nothing else
(`quotes.reflect`, whose members are not listed, any name but a root spelling the reading side
reads — of the root imports' names it declares `Singleton` and `Symbol`, which the table records);
one table, `ListedNamespaces`, holds them for both the method side and the stored-value estimate.
A name nobody declares is `declaration not supplied: <fqn> (<binding>)`. An open owner's foreign
parent is reported, not ignored.

**Evidence.**

- Scala 3 draft specification, ch. 2, `docs/_spec/02-identifiers-names-and-scopes.md` (main) —
  **inspected (full text)** by the literature verifier (a draft, not versioned for 3.9.0): the
  root imports "are taken as lowest precedence, so that they are always shadowed by user code"; a
  wildcard import outranks them.
- Odersky 2024, SIP-58, and the reference page *Named Tuples* — **inspected (full text)** by the
  verifier: "`NamedTuple` is an opaque type alias of its second, value parameter", with
  `toTuple`.
- Knvl 2018 (D3, D4) — **executable**: sums, products and the list fixed point; Smyth & Plotkin
  1982 (D4) — **bibliography-verified**: least fixed points.
- Scala 3.9.0 compiler fixtures — **compiler fixture**: the 93 root spellings the analyzer reads
  mean the library's under `scala.quoted.*`, `quotes.reflect.*`, `scala.jdk.CollectionConverters.*`
  and inside an `IterableOnce` subclass; `NoSuchElementException` is `java.util`'s;
  `new Array[A](0)`, `Array.empty[x.type]` and `Array(x)` for `x: A` (or a member type `h.T`) need a
  `ClassTag` nobody supplies (E172), while an array of every non-rigid element builds — `new
  Array[E](0)` for `Nothing`, `Null`, `Box[A]`, `List[A]`, an opaque type, an object's singleton and
  `x.type` for `x: String` or `x: Box[A]`, `Array.empty[F[A]]` and `Array(x)` for `x: F[A]` (`new
  Array[F[A]](0)` itself crashes the 3.9.0 back end, so it is not the fixture); a listed namespace
  reached through a rebound head (`import lib.quotes; import quotes.reflect.*`) is `lib`'s; under
  `import scala.quoted.*` a package member `Expr` of another file is not what `Expr` names (E008 on
  its field). The scala-library 2.13 class file of
  `IterableOnce` (**inspected**, `javap`): `iterator` abstract, `knownSize` and `stepper` default.
  The scala-library 3.9.0 jar (**inspected**, `javap` and its entries): `scala.quoted` holds
  `Expr`, `ExprMap`, `Exprs`, `FromExpr`, `Quotes`, `ToExpr`, `Type`, `Varargs`, the top-level
  `quotes` and the subpackage `runtime`; `CollectionConverters` the twenty conversion methods of
  its implicit classes; neither, nor `Quotes#reflectModule`, a member `scala` or `java`. The TASTy
  of `scala.quoted.Quotes` (**inspected**, decompiled with the 3.9.0 compiler): `reflectModule`
  declares 323 type members, abstract ones among them (which `javap` cannot show); `Singleton` and
  `Symbol` are the only ones a `scala.*`, `scala.Predef` or `java.lang.*` type also spells — a
  compiler fixture accepts `summon[Symbol =:= quotes.reflect.Symbol]` and `Singleton <:< TypeTree`
  under `import quotes.reflect.*` (`probes/review-A7/r4/m.scala`).
- **Executable**: `StdlibModelSpec`, `ImportClausesSpec.listedWildcards`,
  `UnsuppliedWildcardSpec`.

**Boundary.** The table describes one library version and must be refused for others. Readings hold
under the contract's exclusions (identity, mutation, runtime equality): an `Array` is its contents,
a `Map` or `Set` is not counted at all. An unapplied entry is an operator of the higher-kinded
reading (D14) and is read only where applied; every entry the model reads is a nominal key there,
one per declaration whatever its spelling. An `Array` of a type parameter, or of a singleton of one,
is refused even as an input (the reading has no polarity). The table is consulted only where the
root imports bind the name — a model parent or a listed namespace under a rebound head or an
unsupplied wildcard is not the model's — and under one **assumption**: no package outside the
sources is named `scala` or `java` inside a source package (a supplied one refuses). Dependency
declarations are not read; absence stays `?`. See [stdlib-model.md](stdlib-model.md).

## D17. A supplied sequence is eliminated by length

**Decision** (amended 2026-12-26: the solver splits a sequence as it splits a sum, wherever one is
supplied). With `c(n)` the count with `n` fresh elements in the sequence's place, the count is
`Πₙ c(n)`: 0 where `c(0) = 0`; `c(r)^ω` where `c(r) ≥ 2`; the product of the shorter lengths' counts
where `c(r) = 1`. `r` is the number of types only some case of a supplied value gives, at least 1.

**Evidence.**

- [type-arithmetic.md](../type-arithmetic.md) §4, §7 — `List[A] ≅ Σₙ Aⁿ`, and a function out of a
  sum is a product of functions (shapes are lengths): an implementation is a family indexed by
  length, chosen by a total length test.
- D2 (**classical**): at most ℵ₀ finite programs, so infinitely many distinct families are ω.
- Weakening (an inhabitant ignores a new element) carries existence to every length; distinctness
  needs a nonzero length, whose valuation extends by repeating an element; an absurd element merging
  the answers is the analyzer's own derivation (`varAbsurd`).
- One answer at `r` is one at every longer length, the analyzer's own derivation: an answer that uses
  elements still uses them when two that give one type are taken to be one element, so no more than
  one element for each type is needed to find a second answer.
- Related work, **metadata-verified**: Scherer & Rémy 2015 (ICFP) report that the simply typed
  λ-calculus with sums has 0, 1 or ≥ 2 inhabitants under βη, decided by saturating focused search;
  Scherer 2017 (POPL) reports that βη-equivalence with sums and the empty type is decidable and
  coincides with contextual equivalence.
- **Executable**: `SequencesSpec` (each of 504 systems against its elements supplied one by one, and
  the same sequence as a callable's result, in a sum and as a built function's parameter),
  `SequenceEliminationSpec` (`varAbsurd` is 2, `varBranch` 2ω), `RepeatedParameterFragmentSpec`.

**Consequence.** Two opaque sequences are told apart by both lengths, as two closed ones are:
`(List[A], List[A]) => Boolean` is `2^(ω²)`, ε₀, and `(List[A], Boolean) => Boolean` `2^(2ω)`, ωⁿ
(docs/plans/omega-polynomials.md). Both read ω before, by the total length alone.

**Boundary.** `r` past 3, or a case that gives a type of a polymorphic member's own, leaves the lengths
undecided: 0 and ε₀ stand, anything else is `?`. Premise (1) needs the empty sequence to be an admissible input: the fields
of a receiver whose class has a non-public constructor are what its factories build (D42), which
may never build one (`NonEmpty.of(a, rest*)` takes a type parameter, so its space is not compared and
`NonEmpty.head`, true ω, stays refused). Infinite `Seq` inputs are covered by continuity (a total
program reads a finite prefix), not by a separate rule. See [stdlib-model.md](stdlib-model.md).

## D18. An abstract member of a stable path is a rigid atom

**Decision.** A type member is a member of a stable path (`this`, a parameter, a declared `val`, a
singleton alias of one). Along the path's linearization the first alias is its meaning, read where
it is declared with `this` still the path — so a parent's declaration reads its receiver's members
(`Optic.to` in `PickFold` is `S => Affine[(Unit, Unit), A]`). A member every level leaves abstract
and unbounded is the atom `member:<path>#N`, counted as a class type parameter is; a type-only
trait or class has one value; a single-case tuple projection on a rigid atom is the atom
`proj:n:i:(α)` when one arity per scrutinee lets one instantiation reduce them all; an irrefutable
first case reduces. A final root's inherited declaration another level implements is that level's
code (members gate G1). Details: [type members](type-members.md).

**Evidence.**

- Mitchell & Plotkin 1988 (C-10, **metadata-verified**: the abstract reports abstract data type
  declarations typed as existential types); reading a parameter path as the opening of that
  package, whose witness the caller picks, is this register's derivation. Cardelli & Leroy 1990
  (**metadata-verified**, background only): dot notation.
- Scala 3 draft specification ch. 3 (\[29\], **inspected**): abstract types have bounds, and the
  lower-bound rule breaks transitivity, so only unbounded members are free atoms; Hu & Lhoták 2020
  (**metadata-verified**: the abstract reports undecidable `D<:` subtyping and decidable
  fragments without bad bounds) is why bounded members stay `?`.
- Match types: Scala 3 reference *Match Types* (\[18\], **inspected**), SIP-56 (\[1\], **inspected**)
  and \[29\]: reduction only past provably disjoint cases, otherwise stuck, "just an abstract type";
  Blanvillain et al. 2022 (**metadata-verified**: the abstract reports match types formalized in
  a calculus based on F<: and proved sound).
- **Compiler fixtures** (Scala 3.9.0): two paths do not share a member, `q: p.type` does; a final
  class may leave a member undefined; an inherited alias beats a package alias inside the body;
  `Fst[T]` does not type from a `T` nor as `Snd[T]`, `First[T]` is `Fst[T]`, `case _` reduces on
  an abstract scrutinee (`TypeMemberSpec`, `memberfixture`; members design session `c01`–`c08`);
  `Boolean { type X }` and a final class refined against its own alias have no value, an alias
  cannot be overridden by another, a value class or a private constructor admits no outside
  subclass (`TypeMemberBoundarySpec.refinementFacts`); an inherited `O.this.X` stays the outer
  instance's in a receiver extending `O`, a parameter hides a self alias, a parent's private alias
  is not the receiver's, a class member cannot be overridden (B2 review fixtures, compiled with
  scalac 3.9.0); inside a refinement `this` and a member the refinement or its base declares are
  the refined value's, a subclass may narrow a field an alias reads, `=:=` rewrites a stuck
  projection (`substituteCo[Fst]`), and a `final abstract` class, a member with two bounds, a
  private constructor below a trait and a private template's scope admit no instance or no outside
  subclass (`TypeMemberScopeSpec.facts`).
- **Executable**: `TypeMemberSpec` (parity with a type parameter, distinct paths, singleton and
  self aliases, refinements, receivers, projections and their arity refusal, G1/G2),
  `TypeMemberBoundarySpec` (outer paths, shadowing, class members, unsubclassable templates,
  private aliases, unsatisfiable refinements, X6), `TypeMemberScopeSpec` (refinement bodies, a
  field read for its receiver, closed scopes, bounded templates, evidence on stuck projections),
  `MethodMatchProjectionSpec`, `MethodRefinementSpec`.

**Boundary.** Only a member someone may pick is an atom: a final class (abstract or not, a value
class too), object or given never instantiates it; a private constructor (the template's own or an
ancestor class's), a private or local template's scope, and a sealed family whose cases are all
closed keep every subclass where none is enumerated (inside the family the receiver gate answers;
an open case lets any file pick); a `val` fixed by its definition (local, private or final, or of
a closed template) is no choice; and an unsupplied parent may define it — each refused with its
reason; a member some level declares as a class is no atom. A field an alias reads is the
receiver's field, at its most derived declaration. Inside a refinement `this` and the members it or
its base declares are the refined value's; a projection `R#X` whose body reads either is refused.
A stable input's type-only refinement is read as its base only where some value of the base may
have its members (open supplied template, nothing it pins already fixed or bounded, bounds exact
or one-sided and uncontradicted); otherwise the input may be empty and is refused. Bounded and higher-kinded members, `R#X`
projections of abstract members, structural refinements with term members, nested or bounded
stuck projections, projections on nominal, opaque or bounded scrutinees and projections whose
scrutinee type evidence mentions stay `?`. Opaque types outside their scope are not atoms. The
empty record covers only templates with no parent, parameter, constructor modifier or self type (a
constructor argument must exist for an instance to exist), that are not `final abstract` and whose
members have at most one bound each (Nothing meets an upper bound, Any a lower one).

## D19. Concrete code nothing can override adds no implementation

**Decision.** Over readable inputs and goal, a closed helper the target can call — a module or
package member, a local definition, a given, an export forwarder, a member of a final template, a
concrete `var` — denotes one of the parametric inhabitants the solver already counts, so it is
neither bound nor reported; the `qualified member environment not resolved` diagnostic is gone.
This rests on the contract's assumption that helper bodies obey the model (no effects, casts,
runtime type tests, `null`). Overridable concrete members of open classes are capabilities, not
fixed code (cross-check X5; the environment memo's "closed-world dispatch" is superseded; the
capability records classify them, D20, so `ow.Box.target` reads 3 and the final `FBox.target` 2). The
model excludes mutation, so a `var` reads as the value it was given. An export defines members of
its template (they rank with its own declarations, an object's inherited members included), a
path whose first segment is a value is no object, a protected inherited member is not selected
from outside, a `given` selector binds no type name, an unimport leaves its name out (under a
foreign wildcard too), `=> A` reads as `A`. A local capture another binding of an inner scope
makes ambiguous (a definition — every variable of a pattern definition included —, extension
method, export, import or inherited member) is out of reach. An inferred result is typed only where
syntax fixes it: the overridden declaration (a method, an abstract `var`'s getter or setter, a
given), matched by name, clause shape and parameter types and read with the subclass as `this`,
when no base class outside the sources (`Any`, `Object`, `Product`, `Equals`, an enum's, a stdlib
or unsupplied parent) may declare the name, since Scala intersects every one; a literal; an
ascription to no singleton (written or aliased); explicit construction; a call of the one declared
method the nearest binding of the name reaches, in Scala's precedence, with explicit type
arguments, its declared result widened as Scala widens an inferred one (a literal type to its
class, an object's singleton kept, any other singleton refused). Details:
[environment completeness](environment-completeness.md).

**Evidence.**

- Reynolds 1983 (\[9\], **bibliography-verified**) and Mitchell & Plotkin 1988 (C-10,
  **classical**): a closed term's denotation is parametric and its internals are unobservable
  through readable types. Pitts & Stark 1998 (**metadata-verified**: the abstract reports that
  local state must be handled for representation independence) is why mutation must be excluded,
  not the `var`-as-value reading itself, which is the contract's.
- Scala 3 reference, *Export clauses* (**inspected**, extraction — cross-check): export clauses
  define aliases for selected members; Scala 3 draft specification ch. 2 (\[28\], **inspected**):
  the precedence list, read with exports among the definitions.
- **Compiler fixtures** (Scala 3.9.0, this session): no member overrides a `var` (E164); an
  overriding member without a declared result is typed by the overridden one (`Some(1)` overriding
  `Option[Int]` is no `Some[Int]`), but not across differing parameter types or a private parent
  member, and by `Any`'s, `Object`'s, `Product`'s or `Equals`' member where those declare it
  (`clone()` is an `Object`, a case class's `productPrefix` a `String`), and by an abstract `var`'s
  getter or setter or an abstract given it implements (`Any`, `Unit`); a singleton ascription is
  widened through an alias, and so is a call's singleton result (`1` and `1 | 2` to `Int`,
  `this.type` to the class, `E.A.type` to `E`; `Int | String` is kept); a pattern definition's
  variables are members that hide an enclosing parameter, and a pattern-bound function value is
  what a call of its name applies; a call resolves to an inherited overload or to an explicit import over
  another file's package member; `import p.{given T}` and `import p.given` bind no type; an
  unimport and a rename leave the standard `Option`; an export beats an outer definition and an
  import of its body, a rename exports only the new name, an export of an inherited member is
  read; a protected inherited member is not importable; an inherited export beats another file's
  package member and is ambiguous against an enclosing definition (E049), as an inner import or an
  inherited member is against a local capture; a declaration and an export of one name is E161.
- **Executable**: `EnvironmentCompletenessSpec`, `InferredResultsSpec`;
  `MethodAnalysisSpec.concreteProducers`,
  `EnvironmentSoundnessSpec.varParameter`, `GroundEnvironmentSpec` (exports and inherited members
  through imports).

**Boundary.** The premise is readability: classes neither a public constructor nor a factory
builds (D35, D42), opaque
callables with transparent results and names outside the sources
keep their own reasons, which is where a concrete producer could matter. The premise also needs
the values: a capture the target cannot name (hidden by a member, an inherited member or its own
parameter) that a member nothing overrides still holds is put back when the member is the capture
itself (a parent's field the template can read passed exactly it, `def seed = b`) at the
capture's own type, adds nothing when the member's type has one value (`def seed: Any = b`, a field
of a binder the template gives `Any`: D-top), and is refused otherwise — a wider type, a field a
nearer level overrides (the parent's constructor still read the argument: a 3.9.0 run shows a
strict val of the parent keeping it), any other reading (`local capture held by a member that hides
it: n`; `mk`: 16, it read 4). The same holds for a local definition around the target — a method, a
lazy value or a given of an enclosing block, before or after the target (`def seed = b` beside
`def target(b: Boolean)`: 16, it read 4) — and a local object or class reading the capture is
refused (`class H { def seed = b }`, which the target may build). No subclass overrides a given (a deferred one, `= deferred`, is
abstract: each class extending its trait supplies it) or a `var`, nor a final, inline or
unqualified-private member (E164, `Overrides`); in an
open template such a member implements an inherited declaration for good only when the
declaration is parameterless (a same-shaped overload is not an implementation). Exported or imported
terms that may hide a local capture, the names an ancestor's exports define, a foreign wildcard
export, a
package-level export of another file, a path through a value, an override a base class outside
the sources may intersect, a call an import, export or inherited member may bind, and inference
that matches argument types stay `?` with their reasons.

## D20. A value of a source class is the record of its observations

**Decision.** A value is observed only through its accessible members, the universal ones (runtime
equality and reflection: `Any`'s `toString`, `hashCode`, `equals(Any)`) excluded. A member an
instance may replace — abstract, or concrete and not effectively final, a parent's constructor `val`
included — is a free capability of its type; a member none may replace (`final`, `private`, concrete
`inline`, a given or member object, any member of a final class, object or given) is concrete code
over the receiver's observable state and adds no choice. So an open trait, or an open class whose
constructor parameters are all public `val`s, is the product of its open members and fields, as
input and as goal; a final class with a public constructor whose every parameter is a `val` the
use site reaches (unrestricted, or a `private[p]` one inside `p`, a `private` one in its class),
exposed by an η-alias member, or passed verbatim to a parent's constructor parameter observed so
in turn (no nearer level overriding the observer) is the product of its parameters (eo's
`SimpleLens`, `Unfold`; privacy, never mutation, hides a field); a `final abstract` class is the
empty sum. On the measured declaration's own receiver (and on enclosing ones) the same
classification holds for its own and inherited concrete members (a member is overridden by the
levels before it in the receiver's linearization). A member whose default evaluates the declaration
whenever it is evaluated (the one member its arguments select, every value clause applied, at a
position the compiler wraps in nothing that defers it: no extension, conversion or `==` overload
taking it by name, no context-function parameter, no implicit search) is a view: dropped when
definite, a reason when it depends on arguments, on a by-name operand, on a nested template's body,
on `super`, on an η-expansion or on such an insertion. An inherited member is the measured
declaration when parameters match as seen from the receiver, through every level, keyed by the
declarations the scope-correct lookup binds; results are not compared. Details: [capability
records](capability-records.md).

**Evidence.**

- Scala 3 reference *Open Classes* (\[22\], **inspected**): traits and abstract classes are always
  open and any non-final class may be extended; Scala 3 draft specification ch. 5 and SLS 2.13
  ch. 5 (\[30\], \[33\], **inspected**): a final member may not be overridden, members of final classes
  or objects are implicitly final, a concrete definition overrides an abstract one; *Inline* (\[17\],
  **inspected**): inline methods are effectively final; *The Matchable Trait* (\[19\],
  **inspected**): the universal members excluded. Member matching by parameters (SLS §5.1.3) is
  **classical**.
- Cook 2009 (**metadata-verified**: the abstract reports abstract data types and objects as two
  distinct forms of data abstraction); Cook & Palsberg 1989 (**metadata-verified**: the abstract
  reports self-reference as a fixed point, so late binding leaves overridable members open); Pierce
  & Turner 1994, Bruce, Cardelli & Pierce 1999 (**metadata-verified**, background only). The
  record reading, the coincidence condition and the view rule are this register's derivations.
- Environment readings' §3.0(1) "closed-world dispatch" is **superseded** for overridable members
  (crosscheck X5): an open class's concrete member is a capability (`ow`: `Box.target` 3, `FBox`
  2).
- **Compiler fixtures** (Scala 3.9.0, B3 probes): every `CapabilitySpec` and `TargetViewsSpec`
  fixture compiles; a class leaving an inherited abstract member undefined must be abstract; a
  given or member object cannot be overridden; a parent's `val` parameter can (a warning), and the
  override is what the parent's code reads (run); a by-name left operand of a right-associative
  operator is not evaluated (run); review round 2 (Scala 3.9.0 runs): a diamond `R extends C with
  B` reads B's final `m` though a breadth-first walk meets A first; a by-name extension receiver,
  `==` overload or conversion, a context-function parameter and `summon[T]` of `given self: T =
  this` each behave as the view rule says; at landing (Scala 3.9.0 runs, `probes/b3land/fix`): an
  extension with a by-name receiver imported by the file, the template or a block, or exported by
  the template, never runs its receiver.
- **Executable**: `CapabilitySpec` (open siblings, fixed siblings, definite and possible views,
  open implementations, outer receivers, Unit members, the reviewed views; multi-level, imported,
  covariant and arity identity; trait inputs and goals, restated members, final records, the
  composed-getter laws; hidden members, unexposed fields, X6, `final abstract`, existentials, self
  views; file-closed templates, givens, universal members, overloads, parent fields and unpassed
  parent state; linearization diamonds, refined restatements, body `var`s, file-closed mixins,
  tentative keys), `TargetViewsSpec` (arity, η-expansion, operators, `using` clauses, local
  bindings, `Outer.this`, enclosing and nested templates; every definite position; by-name
  `==`, extensions and conversions, context functions, SAM lambdas, implicit search, `super`,
  imported or exported extensions, block imports),
  `MethodAnalysisSpec.openMembers`,
  `OverrideIdentityImplementationSpec`,
  `ContextualOverrideIdentitySpec`, `GroundEnvironmentSpec.openImplemented`.

**Boundary.** Records with abstract type members, self types, trait parameters, extension or
pattern-defined members (a `var` reads as its value: D26), members hidden at the use site, hidden
state of an open class or of a parameterized parent no class passes arguments to (no instance may
exist: X6), unexposed or non-injectively exposed final fields, non-public or scoped constructors,
recursive records (the type reading's cycle guard) are refused with their reasons, and
polymorphic open members are read by D24; a member's type is read at the record's arguments, its
template's aliases included (`type T = A` is the record's argument, never the template's binder or a
member binder that shadows it), its proper parameters remembering their arguments as written so a
match-type field reduces on a tuple argument (eo's `pickFoldMiss`: 1); case classes, sealed
families and enums keep their own readings, except that a final case class with more than its
product (members, parents, a later clause, a constructor modifier) is a final class's record (eo's
`JsonPathScanner.Span`: 2^64 values). A possible view (but see D31), a record member that may be
the declaration on its receiver, a view through code the compiler inserts, and an override
identity resting on foreign or opaque declarations stay `?`. The
view rule assumes no unsupplied *named* import brings a by-name implicit conversion and no
unsupplied class overloads `==` by name; every other unsupplied channel (wildcard import, parent,
self type, an import or export of the selected name, a block's import) refuses. Open: a by-name
conversion or extension in the companion of a type outside the sources is not seen (a definite view
read where none exists: fixture `fc`, 4 for true 16). Only a member that builds Unit is dropped
regardless of unreadable parameters; any other unreadable member type fails the environment eagerly.

## D21. Named tuples are products; a literal type has one value

**Decision.** `(x: A, y: B)` reads as `A × B` (a match type is stuck on it; names are part of a
rigid argument's key). A literal type is a singleton without a widened binding: one value as a
goal, nothing as an input; a union of literal types is the set of its distinct constants; both
are closed spaces (one point, n points), so callables over them are counted as over `Unit` or a
sum; a key is the literal's class and constant. A call's result that its type argument makes a
literal type is widened to the literal's class. A floating zero is refused (the parser drops its
sign).

**Evidence.**

- Odersky 2024, SIP-58, and the reference page *Named Tuples* — **inspected (full text)** by the
  verifier: "`NamedTuple` is an opaque type alias of its second, value parameter"; "The order of
  names in a named tuple matters."
- Scala 3 draft specification, ch. 3 (\[29\]) — **inspected (full text)**: "A literal type `lit`
  denotes the single literal value `lit`." SIP-23 (\[3\]) — **inspected (full text)**: literals
  designate "the corresponding singleton type".
- **Compiler fixtures** (Scala 3.9.0): a match on `(x: Int, y: String)` reduces neither `case (a,
  b)` nor `case Int` and proves neither disjoint (`m1`, `m4`); `def nul: "a" = null` is rejected
  (`m3`); `case 1` matches `1L` and `case 97` matches `'a'` (cooperative equality, `eq`), so
  constants of different classes are told apart by a class test; `idc[1](1)` of `def idc[T](t:
  T): T` types an inferred result as `Int` and `opt[1](1)` as `Option[1]` (`review-A5 r2 inf3`).
- **Executable**: `SyntaxFeaturesSpec`.

**Boundary.** Dependent function types and named-tuple patterns are not read; `1 | Int` is
refused; a call instantiated with a value's singleton or a union of literals is refused. See
[syntax-features.md](syntax-features.md).

## D22. A context function is a function whose binders are givens around the body

**Decision.** `T ?=> R` reads as `T => R`. The binders of the context-function chain a
definition's result starts with — followed through aliases and their arguments, applied lambdas,
members as seen from the receiver and an overridden declaration's result — are contextual
candidates nested inside it, each `?=>` one level deeper, which the anonymous-evidence rule (D10)
checks: for the target they are its result's arguments; for an enclosing definition they are
anonymous evidence of everything nested in its body, refused where a deeper candidate may shadow
them and ambiguous within one clause. A candidate of type `A ?=> R` also answers searches for
`R` (and a search for `A ?=> R` finds a plain `R`), so the rule compares every type a search may
select a candidate for. A call or ascription yielding a context function is not an inferred
result (Scala applies it).

**Evidence.**

- Scala 3 reference, *Context Functions* and *More Details* (\[16\]) — **inspected (full text)**:
  context function types "erase to normal function types"; the literal's parameters "are available
  as givens in E". No source states `?=>` ≅ `=>` as a theorem; the reading rests on these.
- **Compiler fixtures** (Scala 3.9.0, cross-check `cf`, `cf2`; design `cf3`): `g(using 1)(using 2)`
  prints 2 for a block body, a helper call, a local definition, an alias and an override's
  inferred result; a value read before a nested wrapper (`hoisted`) prints the outer 1. Review
  fixtures (a5-fix1 `r1`–`r8`, `w1`–`w4`; review-A5 `o1`–`o3`, `i3`): a deeper binder, a nested
  `using`, a body's given and a nested context-function result each win over an enclosing binder;
  `(A, A) ?=> A` is ambiguous inside; unions, intersections and singletons are not wrapped,
  projections, match types and refinements declaring `apply` are; an ascription to a context
  function is applied. Review fixtures `review-A5 r2` (`cf4`, `cf6`, `amb2`–`amb5`): `using A ?=>
  B` and `using B` make `summon[B]` and `summon[A ?=> B]` ambiguous; a binder `k: A ?=> B` wins
  `summon[B]` over an outer `B`.
- Related work: Odersky et al. 2018, *Simplicitly* (PACMPL 2, POPL) — **metadata-verified**.
- **Executable**: `SyntaxFeaturesSpec`, `ContextBindersSpec`.

**Boundary.** `def g[A](using A): A ?=> A` reads `?` (true 1): the overlapping outer evidence is
refused, not dropped, and so is a shadowed enclosing binder; likewise `a4[A, B](using A ?=>
B)(using B)(a: A): B` (true 1) and `b1[A, B](using A)(using B): (A ?=> B) ?=> B` (true 1). A chain the reading cannot follow —
match type, projection, path, refinement of a context function, applied inherited alias, a
parameter an `extends` clause substituted with a function, an unsupplied or undeclared name —
refuses nested definitions with its reason. See [syntax-features.md](syntax-features.md).

## D23. Compile-time and type-revealing evidence is not parametric

**Decision.** `ClassTag`, `Manifest`, `TypeTest`, `Typeable` and every `Mirror` are excluded from
the stdlib model as type-revealing evidence, as `scala.quoted` is as compile-time reflection. An
`inline` method is refused only when its body uses a compile-time operation (D27, which revises
the refusal of every inline method this entry first recorded).

**Evidence.**

- Scala 2.13 library, `ClassTag` (\[11\]) — **inspected (full text)**: "can serve as an extractor
  that matches only objects of type `T`"; *TypeTest* (\[25\]) and `scala.deriving.Mirror` (\[14\]) —
  **inspected**.
- Related work, **metadata-verified**: Washburn & Weirich 2005 (LICS; the abstract reports that
  run-time type analysis breaks standard parametricity); Neis, Dreyer & Rossberg 2009 (ICFP; the
  abstract states that "type abstraction and intensional type analysis are features seemingly at
  odds").
- **Executable**: `SyntaxFeaturesSpec`.

**Boundary.** `ValueOf` is not excluded (it supplies a value). See
[syntax-features.md](syntax-features.md).

## D24. A polymorphic capability member is read up to its free theorems

**Decision.** A supplied member's own type parameters are not free choices of type: supplied
members are parametric (D3), and free theorems identify terms that instantiate them differently. A
binder the member's type never mentions is irrelevant (PB0) when some type meets its bounds: a
one-sided bound always is met (`Nothing` below an upper bound, `Any` above a lower one), a two-sided
one need not be (`M >: Int <: String` admits no type, so no call typechecks) and is refused as
`polymorphic capability binder: M (bounded)`. A binder met only in generators `P → M`
and at positive positions of the rest is the sum of the generators' domains — `∀M. (P₁ → M) → … →
(Pₖ → M) → G(M) ≅ G(P₁ + … + Pₖ)` for covariant `G` — for an input and a goal alike (PB1): a fold is
its focus, a known identity is `1`, `∀M. M → M → M` a tag, and `∀C. C` the empty type, which makes
an environment holding it vacuous (count 1). Any other member stays polymorphic: a goal of it gets
fresh rigid binders; as an input, a path that mentions none of its binders is an ordinary producer,
and any other is instantiated only where matching its result against a goal fixes every binder it
mentions (PB2), and then only a count of 0 or 1 is reported, or any where nothing in the context
takes a value of the result's constructor; a result no goal meets builds nothing
(PB3); a binder no goal fixes, or a result eliminated by cases, keeps `polymorphic capability
binder: M (not determined by the result of C.m)` (PB4). A binder that occurs in an applied
parameter is fixed by the applied values the environment supplies — its values and fields, its
monomorphic producers' results and the instances' own results — each distinct instantiation one
monomorphic callable, counted like any other, whether the applied head is a rigid or a concrete
type constructor (PB5, owner decision 2026-11, restated 2026-11-06); a producer that can be
applied and builds such a value at a type it chooses keeps the path refused (`… (instantiations not
closed: a polymorphic producer builds an argument of C.m)`). A member with a path whose result is a
bare binder PB5 does not fix leaves only ω and absurd contexts reported (`… (instantiations at
compound types not searched for C.m)`): a normal form may instantiate it at a compound type and
eliminate the value. A
context bound is the `using` parameter it stands for (D14; higher-kinded binders R4), spelled into
the member's callable; bounded, view-bounded and higher-kinded binders keep their own reasons. A deferred (abstract) `inline`
member is no term of a body that is not inline — the compiler rejects the call — so it is dropped
when its type is built from nothing (it then constrains no instance), and refused otherwise (`deferred
inline member whose type may be empty: C.m`); in an inline body each expansion calls the override
of its receiver's static type (`deferred inline member resolved at each expansion: C.m`). Details:
[polymorphic members and saturation](polymorphic-members-and-saturation.md).

**Evidence.**

- Reynolds 1983 \[9\] (**bibliography-verified**), Wadler 1989 \[37\] (**metadata-verified**): D3. The
  Yoneda lemma (**classical**); its parametric-model form and PB1's admissibility condition
  (generators plus a syntactically covariant rest) are this register's derivation. Pistone &
  Tranchini 2021, CSL, DOI 10.4230/LIPIcs.CSL.2021.35 (**metadata-verified**: the abstract reports
  that the Yoneda isomorphisms induce a quantifier-eliminating rewriting of types); Plotkin & Abadi
  1993 (**metadata-verified**: the abstract reports data-type encodings under parametricity);
  Hasegawa 1994, Bainbridge, Freyd, Scedrov & Scott 1990 (**metadata-verified**, background only);
  Wadler 1990, unpublished draft (**metadata-verified**), cited for excluding algebra premises.
- Urzyczyn 1997 (**metadata-verified**: the abstract reports System F inhabitation undecidable;
  C-7 **classical**): no instantiation bound computable from the goal is complete, so counts above
  1 need an exact reduction. Scala 3 reference *Polymorphic Function Types* \[23\] (**inspected**).
- PB2's upper bound (crosscheck X7) rests on coverage, which holds for members with no bare-binder
  result: every application of a path ending in a rigid constructor `F[M]` stands at a goal whose
  match fixes it, so every long normal form has a representative; quotienting only merges. Round 1
  claimed coverage for every member, which is false (review round 2, `probes/review-B4/r2/i1`:
  `c.run[(B, B)](swap, (b1, b2))._1` has no representative instantiating `run` at `B`); a bare-binder
  result now leaves only ω and absurd contexts reported. A record member's type is read at the
  record's arguments, template aliases included (`probes/review-B4/r2/a1check`: scalac types
  `b.get[String](1)` on a `Box[Int]` whose `type T = A`).
- **Compiler fixtures** (Scala 3.9.0, `probes/b4/spec` poly1–poly4, `probes/b4fix/spec` inl and
  bounds): every `PolymorphicMemberSpec` fixture compiles. `probes/review-B4/pb0c`: scalac rejects
  every call of `f[M >: Int <: String]` and of `f[M >: X <: String]` (E057). `probes/review-B4/inlc`,
  `inlc2`, `inl2c`: a call of a deferred inline member from a body that is not inline is rejected
  ("Deferred inline method … cannot be invoked"); `probes/b4fix/inl`: an inline body may call one,
  and its expansion at a receiver whose static type has an inline override compiles.
- **Executable**: `PolymorphicMemberSpec` (phantom, fold 1 where naive is ω, chooser 4 and its goal
  2, constant Boolean 4, `Option[M]` 2, known identity 1, `∀C. C` 1 and its goal 0, a two-sided
  phantom refused and a one-sided one ω, a tuple generator `(2^33 + 1)^(2^33 + 1)` and a spread
  tuple parameter 4; PB2 1 and 0, a naive 2 refused beside a consumer and counted without one, PB3 irrelevance, PB4, the `Monoid`-like
  algebra, Church goal ω, bounded, context-bounded and higher-kinded; deferred inline members 2, 4,
  2, 2, 2 and their refusals; template aliases at the record's arguments 4 and 1, a monomorphic
  path ω and its refused Boolean twin, a bare-binder result refused at 0, records of unrelated
  traits as evidence), `InheritedOverrideSpec.otherGeneric` and
  `OverrideIdentityImplementationSpec.foreignBinder` (`∀C. C`: 1),
  `OverrideIdentityImplementationSpec.nominal` (`∀X A. X → A → A ≅ 1`).

**Boundary.** PB1 does not read through rigid constructors, sequences, proofs, packages or another
member's binders; a reduction for higher-kinded binders needs type-lambda shapes; algebra premises
(`Monoid`, `Applicative` evidence, foreign or source) are never reduced by laws, but for those of
a mapping (D56), a monad and an applicative (D57), a traversal (D61) and a fold (D62). PB2
reports no count above 1 beside a consumer of the result's constructor, and never instantiates at a type a goal does not fix; beside a
member with a bare-binder result it reports no finite count at all (`zero[A](c: Church): A`, true
0). A member whose result is a bare binder matches every goal, so beside a constructor it can grow
(`unwrap[A](fa: F[A]): A` at `A := F[B]` needs `F[F[B]]`, …) the goals never repeat and the state
budget answers (`Inhabitation state budget exceeded`). A deferred inline member whose type is not
built from nothing is refused even where the count is known to be 0 (whether an instance implements
it together with the rest is not decided).

## D25. A supplied sum is eliminated once per argument and path

**Decision** (amended 2026-12-27: arguments of every first-order type, infinitely many included). A
supplied callable whose result is a nonempty sum, a sequence or a ground value is cased on once for
each tuple of arguments the context can build, as soon as they exist, and never again on that path;
its cases are counted independently by the solver's split, and answering with the call itself is the
η-case of that split. Arguments are terms in constructor form: variables, applications of producers
that are not themselves eliminated, and the products, cases and sequences built from them; a closed
part is every value of its type, counted and not listed. Infinitely many arguments are split by the
cases the calls take: `p` is as many values of each case taken as wanted, once for each of the
infinitely many ways to take them. A callable whose cases lead back to its own arguments, these
staying finitely many at each step, is `sum elimination over an unbounded argument space: p`;
lower-bounded argument types, and types a polymorphic input may build, are `sum elimination over an
argument space not enumerated: p`; higher-order arguments keep the elimination reason. A root whose rules carry
reasons is `?` with those reasons, even when it reaches a reason-free cycle: such a cycle proves
only "at least ω", and the reasoned rules may add a higher tier (C11, option 1, ruled 2026-12-03;
it replaces the restricted ω of crosscheck X3). Details: [polymorphic members and
saturation](polymorphic-members-and-saturation.md).

**Evidence.**

- Scherer 2017, POPL (**metadata-verified**: the abstract reports βη-equivalence with sums and the
  empty type decidable and coinciding with contextual equivalence); Scherer & Rémy 2015, ICFP
  (**metadata-verified**: the summary reports 0, 1 or ≥ 2 inhabitants decided by saturating focused
  search; background for "cut only new sums"); Scherer 2016, thesis (**metadata-verified**). The
  once-per-path elimination with argument enumeration and the restricted ω conjunction are this
  register's derivations; the empty-type part rests on the solver's per-node absurd rule, never on
  an at-most-two cutoff (crosscheck X8).
- Espírito Santo, Matthes & Pinto 2021, TYPES 2020, DOI 10.4230/LIPIcs.TYPES.2020.4
  (**metadata-verified**: the summary reports finiteness of focused inhabitants decidable with
  disjunction); David & Zaionc 2009 (**metadata-verified**, background). D2 (finite texts) bounds ω
  from above; D4 (productivity) supplies the cycle.
- **Compiler fixtures** (Scala 3.9.0, `probes/b4/spec` sums1 and c11, `probes/b4fix/spec` sat,
  low and keys; `research/xprobe/c11`): every `NeutralSaturationSpec` fixture compiles.
- **Executable**: `NeutralSaturationSpec` (composed getters 2, `FromFunctions` 2, prism modify 1 and
  replace 2, built arguments 16, Boolean results 16 and 4, an absurd case 1, a sum argument 16, a
  literal's 2^(2^(2^37 + 37)), infinitely many arguments ε₀, ω and 0; payload cycle,
  lower-bounded, polymorphically built and higher-order refusals, a record's
  callable named by its field; neutrals identified by structure, not by spelled names: 2^(2^16)
  however the values are named; `branchCycle` ω, `branchAbsurd` and `reasonedAbsurd` never ω,
  `branchAbsurdPlain` 1, `siblingZero` 0, `siblingEmpty` 0, `reasonedCycle` `?`, a cycle
  through a polymorphic instantiation never ω),
  `FamilySpec` (a callable against its results supplied one by one: at each argument where they are
  finitely many, at each set of cases where they are not), `OpaqueSumForwardingSpec` (one opaque sum forwarded: 2, 1, 1, 2, and 2, 12, 2, 3 beside a callable
  that is never applied; 12, 12, 4, 1, ω, 6, 6, 2, 2, 2), `InhabitationSpec`, `GroundTypesSpec.groundCallable`,
  `TopTypesUnionSpec.callableSum` (27), `EnvironmentCompletenessSpec.opaqueCallable` (4).

**Boundary.** Arguments over lower-bounded types or polymorphic producers are not enumerated, nor
are infinitely many calls of a result with more than six open cases, nor more than four values of a
closed argument under an open result. A callable whose cases give new arguments without end is not
counted, nor are more than two at once whose first calls may. ω for them is never claimed beside a
reason-carrying rule (C11, option 1).

## D26. Code has no side effects: a `var` is its value, a throw supplies nothing, a throwable is data

**Decision.** The analysis assumes the code it measures has no side effects (the owner's model
decision, v1 §2), and every reading obeys it.

1. **A `var` reads as a `val`.** A `var` holds the value it was given:
   - a public `var` constructor parameter is a field (an open record's, a final record's, a case
     class's or a sealed leaf's); a plain class's parameter with neither `val` nor `var` is no field
     (E173), so a sealed leaf with one is refused;
   - an abstract `var` is its getter (its setter is an effect);
   - a concrete `var` is derived code (no override exists, E164).

   No reason cites mutation. Only Scala's typing rules still refuse: a `var` is no stable path
   (`not a stable path: x is a var`).
2. **A throw supplies nothing.** A term that only throws is typed `Nothing`, as Scala types it:
   `throw e`; the root imports' `???` or `sys.error(…)`; a block whose result throws; a conditional
   or match whose every branch throws. In particular:
   - an inferred result from such a body is `Nothing`, and a conditional's throwing branch joins
     nothing to the other branch;
   - concrete code nothing can override is never a producer (D19); its throw supplies nothing, so
     the template around it is built;
   - an overridable member whose default only throws reads exactly as its abstract twin: a free
     capability of its declared type, the default being none of its behaviors (`class C { def get:
     Boolean = ??? }` keeps every Boolean an override gives it). Where that type is empty, no
     override implements it either, so the record or receiver has no instance and is vacuous, as
     D20 reads the abstract twin. The default instance is no value: were it one, every member
     calling a throwing `get` would throw on it and the open reading would undercount. The reading
     is taken at the record's or receiver's type arguments (`K2[Int]`, `K4 extends K2[Int]`), and
     a subclass whose member only throws counts as its parent with the abstract one;
   - a template whose primary constructor evaluates a parent argument, a strict `val` or `var`
     initializer or a statement that only throws is never built, by any subclass either: its record
     is empty (an input vacuous, a goal 0), and a declaration that runs in it — or in a template
     its instances carry (an outer instance, a local template's receiver, a member object's owning
     instance, and for a top-level definition its file's synthetic object; not a static object
     around a template) — is never called: 1. A name there is read in its own level's scope (its
     parameters, members and inherited members, never a subclass's; the imports before it; the
     exports of its template); one an unread scope may bind leaves the construction unresolved
     (`construction not resolved: C`). The measured declaration's own body is excluded, and
     constructor rows keep their convention. A sealed case, family or enum whose construction
     (every template it extends, and for singleton enum cases the companion) would only throw is
     refused, since that reading resolves no term names (`sealed family construction not
     resolved`, `enum construction not resolved`);
   - a throw's operand reads nothing that a result is built from (a final implementation's hidden
     capture). A re-entry inside it still counts as a view, because the operand is evaluated.
3. **A throwable is data.** Every root-import throwable is an ω transparent value on the method
   side:
   - as a goal, `new T(s)` gives a value per string, and `getMessage` tells them apart;
   - as an input, it is observed only through strings and throwables, which are closed data built
     from nothing, so it is eliminated by the uniform split;
   - subtyping adds only producers of types that are already inhabited;
   - a `null` message is read by the `T | Null` rule.

   On the stored side a throwable is an open class: `open to implementations (Throwable)`, never a
   size. The difference is deliberate, the third beside a top in an input and a function from an
   empty domain: a constructor is a method, so its row takes the method side's ω and the stored
   side's open reason never refuses it (owner ruling 2026-12-21, v1.md §2): `K1(e: Throwable)`'s
   constructor is ω, `FailureException(val failure: Failure)` with `Failure = Missing(at: Int) +
   Failed(cause: Throwable)` ω + 2^32, while each type's definitions row stays `open[Throwable]`. Its stack trace (reflection), `initCause`, `addSuppressed`, `printStackTrace` (effects)
   and `getSuppressed` are outside the model. Details: [code without side
   effects](pure-code.md).

**Evidence.**

- \[29\] Scala 3 draft specification, ch. 3 (**Inspected (full text) — bibliographer**): "´p.x´ is
  a stable type if an only if `t` is a `val` or `object` definition". \[30\] Scala 3 draft
  specification, ch. 5 (**Inspected (full text) — bibliographer**): a `var` class parameter adds a
  getter and a setter `x_=`; "A stable member can only be overridden by a stable member".
- **Compiler fixtures** (Scala 3.9.0, `$S/probes/c4/fixtures`): `throw`, `???`, `sys.error` and a
  block ending in a throw are `Nothing` (each conforms to `Int`, `String`, `Boolean`, `Unit`);
  `if (c) 1 else throw …` is an `Int`; a source `???` is the member called; neither a `def` nor a
  `val` overrides a `var` (E164); a `var` has no singleton type (E083).
- **Tool output**: `javap -public` (OpenJDK 21) on the twelve root-import throwables gives the API
  the model reads: constructors from `()`, a message, a message and a cause, or a cause; the
  overridable `getMessage`, `getLocalizedMessage` and `getCause`; and the excluded members.
- **Compiler runs** (Scala 3.9.0, `$S/probes/c4-fix1/run`, `$S/probes/review-C4/run*`,
  `$S/probes/review-C4/r2`, `$S/probes/c4-fix2`): `def get = ???` overriding `get: Boolean` is
  overridden with `true` and with `false`; a strict `val` initializer (a trait's included), a body
  statement, a parent's argument and a `var` initializer throw in every constructor, an overriding
  subclass's included, and a `lazy val` does not; an object's nested class and object run while
  the object's initializer throws, a member object's class needs its owning instance, and calling
  a top-level `def` runs its own file's top-level `val`s; a parent's body and arguments bind `???`
  lexically, never to a subclass's member, and an import only after its position; a singleton
  enum case needs its companion, a class case does not.
- The tier argument for throwables (ω as goal; uniform split as input; subtyping and `null`
  change no tier), the throw rule's case split and the emptiness and construction readings are
  this register's derivations. The no-side-effects assumption is a model decision, not a cited
  theorem; reading a `var` as its value remains a model decision. Related work: Pitts & Stark 1998
  (**metadata-verified**: the abstract reports that local state must be handled for
  representation independence and for memoising functions) and Ahmed, Dreyer & Rossberg 2009
  (**metadata-verified**: the abstract reports that representation independence holds even when
  representations depend on state) show why the exclusion is load-bearing; Banerjee & Naumann 2005
  (**metadata-verified**, background).
- **Executable**: `PureCodeSpec`, `ThrowableSlotsSpec`, `StdlibModelSpec.open`,
  `KindedIdentitySpec.modelKeys`, `CapabilitySpec.unreadMembers`,
  `MethodRefinementSpec.mutablePath`, `StoredValueSoundnessSpec.taint`,
  `TypeMemberSpec.valuePaths`.

**Boundary.** These stay `?`, each with a named reason:
- a union with a throwable (no runtime class the class test tells apart yet);
- an open subclass of a throwable (its parent's overridable reads named);
- a wildcard import that may bind a throwable's name;
- a `try`;
- a match mixing throwing and returning cases;
- `Try`, `NonFatal` and `MonadThrow` (not modelled or not supplied);
- an open member without a result type (`overridable member's result type is inferred`);
- a polymorphic open member, abstract or with a throwing default, where D24 leaves it so (its
  bounded, higher-kinded or undetermined binder named); a throwing default is read by D24 exactly
  as its abstract twin;
- a sealed case, family or enum whose construction would only throw (its names unresolved).

`Throws` recognizes its forms by syntax and never follows a body into a callee. An object whose
initializer throws is still one value as a singleton type, and a class a static object encloses
is built without it. An inline member of a static object or of a file's top level is counted as
in a built owner: its expansion does not build the owner (Scala 3.9.0 runs print no `K init` for
`K.f(true)`), and the owner's own members supply nothing — an object or a file declares no slot
and has no open member, so none is an input; a class's, a trait's or a member object's inline
member keeps 1. A parameterless `given … with` instance is such an object (Scala 3.9.0 compiles it
to a module, which `G.f(true)` does not initialize either). These runs were session fixtures (Scala
3.9.0, not retained). The sealed-family reading reads no leaf member: an abstract empty member of
a family's root does not empty it (predating D26, it belongs to D15); a non-final case-class leaf a
subclass may extend with an override is no closed summand (D15). Open (owner): a member nothing
overrides that implements a declaration of an empty type (`object OQ extends P { def k(x: Int): Nothing = ??? }`,
eo's `PSVec.Empty.apply`) is code no pure program contains; its template is read as built (`OQ.f`
4) while its parent's record has no instance (1).

## D27. An inline method free of compile-time operations is a method

**Decision** (owner decision D-inline). An `inline def` counts exactly as a `def` when its body —
its parameter defaults, its nested definitions, and, transitively, every inline method it calls —
uses no `inline if`, no `inline match`, no `scala.compiletime` member (however its name is bound),
no quote or splice. `transparent` and `inline` parameters do not disqualify it. An `inline`
parameter is its argument substituted by name, which with no side effects (D26) has its value.
A2's rule X still refuses a `transparent` result callers may see narrowed, which is every declared
result but a singleton type. Every name the body calls must resolve, as Scala binds it, to:

- a supplied method that is not inline,
- a supplied inline method that passes, or
- a member of the library table (methods the compiler reads as regular).

Refused besides, because each reaches the call site without a compile-time operation in the
source:

- a member an expansion may select on a narrower class: one a supplied subclass overrides (the
  closed world, D39) while an inline method of its name in a supplied template that may extend
  the receiver's class (never an extension method, nor a member of an unrelated template) is not
  one function of its values, selected on a parameter of the expanded method, on `this` or `C.this` of a template a
  class may extend, on a lambda's parameter, or on a field or result selected on one of those
  (every function type's `apply` included); an argument clause a callee does not take selects
  `apply` on its result, which is checked the same way (an unread result refuses);
- a runtime class an expansion reifies from a type variable: a type test or `classOf` whose
  erased class depends on one, `Array[A]` included;
- a contextual clause left to implicit search — a callee's, its extension group's, a context
  bound, an eta-expanded method's, a local method's or given's — a value of a context function
  type read without an explicit `using`, `summon` and `implicitly`;
- an applied selection whose name an inline or contextual extension the body may find also
  declares, or one a conversion the body may find may answer when an inline conversion it may
  find, or a supplied inline method of the name, fails itself;
- a body when an inline conversion the body may find fails itself (or is an instance whose inline
  `apply` this reading does not place), or when a channel outside the sources is open where the
  method is written, unless it returns a parameter of the result's own type.

A conversion is typed where the body is written, as any call is, and the closed world (D39)
supplies every one: a conversion that is not inline, or an inline one whose own body passes, is
the same function at every call site. Scala inserts only an accessible implicit, so a conversion
`private[p]` to a package `p` is no candidate outside `p`. A qualifier `e` of an applied selection
is converted, or answered by an extension, only with an implicit of the scopes around the body
(declared, inherited, imported, exported) or of the implicit scope of `e`'s static type (Scala 3
reference, *Changes in Implicit Resolution*: the companions of its anchors and the objects those
are members of): where `e` is a path whose declared type the reading resolves — its parts, their
supplied base classes, a type parameter's upper bound — only those scopes' candidates count; any
other qualifier, or a part not resolved, keeps the candidates of the implicit scope of the types the
body can reach (D43). A body's own expressions, whose types this reading does not compute, meet
those candidates too: the scopes around the body and the implicit scope of what the body can reach.

Definitions written in the body are read as supplied ones, under their own frames: a local
method's or given's clauses, defaults and declared types; a local object's members; `this` and the
inherited names of an anonymous class, a local class or a local given instance (their template,
not the enclosing one). A local type whose name the reading resolves outside the body refuses.
An abstract inline declaration counts as an abstract `def` does: an inline body that may call it
reads it as a capability, as any body reads an abstract member, and an implementation is read
through its own body (owner decision, revising the earlier refusal of both). A definition nested
in a refused inline method stays refused. With those refused, the body is at
every call site the same function of its signature's values as the method's own body, up to the
universal members and reflection the model excludes (D12): boxing lets an expansion read
`getClass` and `==` on a type variable's values differently from the `def`.

**Evidence.**

- Scala 3 reference, *Inline*, *Compile-time operations*, *Macros* (\[17\]) — **inspected (full
  text)**: the inline match "is examined statically and … reduced accordingly"; `erasedValue`,
  `constValue`, `summonFrom`, `summonInline` and quoted patterns read the call site; inline methods
  are effectively final. The decision rests on this enumeration plus the channels the fixtures
  below found (an inline override of a non-inline member among them): nothing else in a body is
  resolved at the call site.
- Scala 3 draft specification, ch. 2 (\[28\]) — **inspected (full text)**: name binding and
  precedence, which the resolution follows (D11).
- **Compiler fixtures** (Scala 3.9.0):
  - a6 `b1`: an overload picked in the body is the same at every call site, and a plain `if` is a
    function of the value; `isInstanceOf[A]` is reified in an expansion; an inline given the
    body's search chose is expanded at the call site.
  - a6 `r`: a by-value parameter's constant reaches a callee's `inline match`; a passing-looking
    `wrapper` dispatches through its `summonFrom` leaf; renamed, qualified, rooted, aliased and
    relative spellings of `constValue` compile.
  - a6 `fb`: an inline extension answers `r.m(5)` beside an inapplicable member `m(String)`.
  - a6 `inventory`: the compiler, reading scala-library's TASTy, finds no inline member in the
    table's classes and objects, and `Predef`'s and `Tuple`'s inline members, which are left out.
  - review-A6 `h3`, `h7`, `h8`, `h9`: an inline override is expanded when the body selects the
    member on a parameter or `this` (5, then 9 under a call-site `given Int = 9`; the `def` twins
    stay 5), eo's `BijectionIso.modify`, `SimpleLens.transfer` and `JsoniterPrism.scanRange` shapes
    included; a6-fix1 `d1` maps the receivers re-selected (parameters, `this`, members and results
    selected on them, a lambda applied in place) and those not (a local `val`, an ascription).
  - review-A6 `h4`, `h7`: an extension group's `using` clause, a context function read as its
    result and an eta-expanded method's `using` clause each expand an inline given at the call
    site. `h5`: `isInstanceOf[Array[A]]` reads `A`. `h10`, a6-fix1b `ex2`: an inline conversion
    reached through a `given … with`, an alias of `Conversion`, an export or a given local to the
    body is expanded. `h1`: boxing (`getClass`, `NaN == NaN`) differs between expansion and `def`.
  - review-A6 r2 (`l4`–`l6`, `m1`–`m3`, `o1`, `a1`, `c2`; a6-fix2 `locals`, `clauses`,
    `templates`, `reified`, `aliases`): a local method's `using` clause, context bound or default,
    the inline `apply` a further clause selects on a callee's result, `Outer.this.f` re-selected on
    a subclass, `this.h` in an anonymous or local class or a local given, `classOf[Array[A]]`, and
    a conversion nine aliases deep each make an expansion read the call site (5, then 9 under a
    call-site `given Int = 9`; `intArr[Int]` true, `intArr[String]` false); the `def` twins do not.
  - a6-land `dip`: an expansion of `t.f` calls the static type's implementation of a deferred
    inline `f` (`g(new A)` true, `g(new B)` false; `g` at a `T` does not compile).
  - review-A6 `h11`–`h14`, a6-fix1 `t1`, a6-fix1b `dv`: a transparent expansion is typed by what
    it returns — a sealed case, `None`, a literal, an opaque representation, a returned stable
    path's singleton type — and an overload tells it from an equal-valued body ascribed to the
    declared result.
- Scala 3 reference, *Implicit Conversions* — **classical** (not re-verified here): a conversion is
  inserted only where an expression's type does not conform, a member is missing, or no member
  applies.
- Related work: Stucki, Biboudis & Odersky 2018; Stucki, Brachthäuser & Odersky 2021 (GPCE) —
  **metadata-verified**, background.
- **Executable**: `InlineMethodsSpec`, `InlineScopesSpec`, `TransparentInlineSpec`,
  `SyntaxFeaturesSpec`.

**Boundary.** An extension or conversion in the companion of a type outside the sources, or brought
by a named import of a declaration outside them, selected because a member does not apply, is not
seen (the view rule's assumption, D20); likewise a given of the sources whose class is declared
outside them is not read as a conversion (its parents are not supplied). Which conversions and
extensions the body may find is over-approximated, never narrowed: every scope Scala may search,
an import matched by its last segment; aliases and export chains are followed to their end. An
extension that restates the selected member (an invariant base class receiver, the same parameter
names and resolved types under the qualifier's final class's base type, or a receiver no base class
of it) is never taken, since the member applies wherever it would (eo's `Getter.andThen`,
`BijectionIso.andThen`, `Review.andThen`: 1); anything less keeps the fallback reason. The
library table is what the check needs, not the library:
any member outside it refuses. Untyped lambda parameters, pattern variables and most library
results are not typed, so a selection on them refuses. A local class, trait or enum is read through its
companion and its own body only, so a value of its type has no members the reading resolves. A
passing body is then read by the solver exactly as its `def` twin, polymorphic members (D24) and
sum elimination (D25) included; a deferred inline member of a receiver or record is a capability
of an inline target, as an abstract member is (a body that is not inline still has no term of it,
D24). See [syntax-features.md](syntax-features.md).

## D28. Rows beyond defs, each measured by the rule its translation has

**Decision.** The report has rows for the definitions beyond defs and concrete classes' primary
constructors: given aliases (a method of their clauses, nullary without one) and abstract givens,
member `val`s and `var`s (a nullary signature of their type; a `final` or `inline` `val` of a
literal keeps its literal type, a `var` never does), members of anonymous classes (a final
class's), definitions in a body's nested blocks, function literals, case clauses and
comprehensions, parameterized enum cases (the case class constructor, typed where the enum is
declared, with the enum's binders when the case has none of its own, `extends` clause or not), the
primary constructors of abstract classes, traits with a parameter clause and conditional
structural givens (a class's), secondary constructors (a choice of the primary constructor's
arguments over their parameters: the tuple of the primary's parameter types, typed in the class's
enclosing scope with its binders, never a value of the class) and the definitions of their bodies
(local definitions of a method of the class, under `<init#k>`). A value or given that implements a
declaration of its name is that declaration, never its own slot — an anonymous given under the
name 3.9.0 synthesizes from its type (`given A = a` is `given_A`); of a definition of several
names each is a row and the others are its slots. A nested definition's environment is its typing
context, the parameters and captures of every enclosing owner (D19's Γ), each ranging over its
type — the signature lambda lifting gives it. Control flow narrows nothing: a branch, a loop, a
short-circuit operand, a case arm, a guard, a by-name argument or a dead branch leaves the
admissible inputs those of the types, as a method's callers leave its parameters' (a reading by
the inputs that reach a definition at run time would narrow a local def's own parameters by its
call sites, and a function literal's or by-name argument's by code the reading does not have). A
case clause's or comprehension's binders, given binders included, are refused, since one may alias
a value the scope has; a pattern that may add a type equation (a constructor, typed or object
pattern with a type parameter of an enclosing method or class in scope) refuses every count but a
one-valued result's; a context-function literal's parameters are contextual parameters of its
scope and bind its clause once (the definition's result does not wrap the literal again).
Inherited concrete code reading a parent's constructor parameter no public field exposes holds the
argument the template passed. Where a member, field or import of the template's body rebinds a name
the argument reads, that argument is one more value. The model counts it (owner ruling 2026-12-21).
The TASTy reading refuses it for now (`a capture a nearer scope binds again, held by other code:
a`). An `inline
given` alias is read by D27 as an inline method, and a row in a scope of an inline method's body
shares that method's verdict (counted when it passes, refused as `definition inside an inline
method` when it does not). Local block values and local nullary given aliases, singleton enum
cases and unconditional structural givens are no rows. Details:
[definition inventory](definition-inventory.md).

**Evidence.**

- \[24\] Scala 3 reference, *Translation of Enums and ADTs* (**Inspected (full text) —
  bibliographer**, T5): rules 6 and 9, a class case expands "analogous to a final case class in
  `E`'s companion object", with the enum's type parameters when it has none and no `extends`;
  rule 7, with an explicit `extends` it takes them only if "at least one of the parameters `Ts` is
  mentioned in a parameter type in `<value-params>` or in a type argument in `<parents>`".
- Parreaux, Boruch-Gruszecki & Giarrusso 2019, *Towards improved GADT reasoning in Scala*, Scala
  Symposium (**Metadata-verified**; the abstract reports both scalac and Dotty have GADT-related
  type soundness holes): why a pattern that may refine a type is refused, not reasoned about.
  Kennedy & Russo 2005, *Generalized algebraic data types and object-oriented programming*, OOPSLA
  (**Metadata-verified**; the abstract reports GADTs are expressible through generics and
  subclassing) is background: reading a subclass that fixes its parent's type argument as a GADT
  case is this register's inference, not the abstract's claim.
- \[30\] Scala 3 draft specification, ch. 5 (**Inspected (full text) — bibliographer**, T5):
  *Constructor Definitions* — a secondary constructor's "signature and the self constructor
  invocation … are type-checked and evaluated in the scope which is in effect at the point of the
  enclosing class definition, augmented by any type parameters of the enclosing class", and the
  invocation "must construct a generic instance of the class"; *Overriding* — "a stable member can
  only be overridden by a stable member"; *`final`* — "constant value definitions … require an
  explicit `final` modifier".
- **Compiler fixtures** (Scala 3.9.0, this session; `$S/probes/b5`): a given alias is a `given def`
  (a `lazy given val` when nullary), a conditional structural given a `given class` with a `given
  def` building it, an unconditional one a module (`-Xprint:typer`); an enum case finds neither the
  enum's members (E006) nor its companion's ("illegal reference … from enum case") and needs a
  parameter list (E004); a `val` implements a parameterless `def`; an untyped `val` overriding a
  context-function `val` sees its binder; `final var x = 3` is an `Int` (E007 against `def useX:
  3 = x`) while `final val` and `final lazy val` keep `3`; `case D(y: A) extends E[Int]` of `enum
  E[A, B]` prints `final case class D[A, B](y: A)` (`$S/probes/b5-fix1`, `-Vprint:typer`); a
  secondary constructor's body reads the class's members and parameters; a context-function
  literal under a context-function result is one closure (no second wrapper); an anonymous given's
  name is `given_` and its type's names (`given_A`, `given_Ord_List`, `given_Int_String`,
  `given_String_to_Int`, `given_&_Ord_Show`, …, `$S/probes/b5-fix2/gname`), and `new C[A](x,
  y).given_A` selects one; matching `case TInt()` makes a method's or a class's type parameter `A`
  Int in the arm (`def h: A = 42` compiles), while abstract type members, path-dependent types,
  literal, binder and wildcard patterns refine nothing (`$S/probes/b5-fix2/refine`).
- **Executable**: `DefinitionInventorySpec`; `MethodAnalysisSpec.abstractCase`,
  `ReportHygieneSpec.operatorNames` (abstract-class constructor rows).

**Boundary.** Not a counting rule: each row is measured by the existing rules, and its `?` keeps
their reasons. Control flow is not part of the reading by decision (the typing context is); a
binder of a pattern is refused rather than read, and so is any count under a pattern that may
refine a type (whether the pattern's class pins an argument is not read); an intermediate level
passing a parent's hidden argument is not followed; definitions in default arguments and in a
named template's parent arguments are not indexed.

## D29. A stored read binds what templates, packages and enum companions pass on

**Decision.** The stored-value estimate, and the constructor slots it lends the method side, bind
three kinds of members D11 did not read. (1) *Template members*: inside the body of a class, trait,
enum or object, a bare type name or a path's first name binds the template's members — those its
parents and its self type pass on — before any enclosing package member, import or root import; a
declaration at or inside the body keeps its meaning (an enclosing class, object, method or block
declaring it too is E049, so a valid program never asks); parent clauses and primary constructor
parameters read outside the body. A member is read in the body of the supplied parent that declares
it, through every supplied ancestor — a body member, or a `val` or `var` parameter (a case class's
first clause included), which is a member too; a plain parameter is not. A `private` one is not
inherited, a qualified-private one (`private[q]`) is — Scala binds the name to it from anywhere and
rejects an access from outside `q` (E173). An abstract one is the implementing instance's (`member
T`); an opaque one is outside its scope (D30); one under the `extends` clause's type arguments is
refused (`inherited type member not resolved: X (type arguments of P)`). A parent's export clauses
define alias members it passes on like its declarations; they are not followed, so a name one may
define — a selector that names it in a namespace that has one, a wildcard whose namespace binds it,
or a namespace not read — is refused (`inherited type member not resolved: Boolean (exports of B)`).
A parent outside the sources may declare any name, but the TASTy front end reads the name the
compiler bound against the real parent (rule T): a name bound to a member such a parent declares is
a member the analysis cannot read, refused (`a member the classpath does not hold: p`), and a name
bound to a package, an import or the root imports keeps that meaning (D37). (The source front end
refused every such name, `inherited type member not resolved: X (unsupplied parent P)`, with the
method side's guard `InheritedTypeMembers`; neither exists now.) What the parent's members add to
a method of the class is D46's: counted where the class is final and passes the parent nothing
(owner ruling 2026-12-22), refused otherwise. (2) *Package members*:
a package holds what its package object's parents pass on and what its files' top-level exports
define; a read inside the package that finds a name nowhere nearer binds such a member over the root
imports. An export over an object the package defines, written where its file imports nothing before
it, is followed, for a type name and a path's first name alike (a renamed selector binds only its
new name, a wildcard no given, a private member is refused); a parent or any other export may bind
any name the files do not define, which is refused (`X (may be a member of package lib, an inherited
member not followed)`, or `of the empty package`), a path's first name included. (3) *Enum
companions*: `enum E`'s cases are members of its companion — an explicit `object E` or the one Scala
synthesizes — a class case as a type and a term, a singleton case as a term. Through an explicit
companion they bind for `import E.*`, `export E.*`, `E.A` and a bare name in `object E`'s body; with
or without one, the cases' parameters read in the companion (its members, its parents' and the
cases, under the case's own copy of the enum's type parameters), and the enum's own body imports the
cases by name. A case class is a type of its own: its fields, as in the enum's sum, on both
sides. Details: [stored-value
names](stored-value-names.md).

**Evidence.**

- \[28\] Scala 3 draft specification, ch. 2 (**Inspected (full text)** (verifier)): the precedence
  list puts "same-unit local, inherited or package-clause definitions" first, then explicit
  imports, wildcard imports, and other-unit package members and compiler-supplied imports; "A
  binding in some inner scope shadows bindings of lower precedence in the same scope as well as
  bindings of the same or lower precedence in outer scopes."
- \[24\] Scala 3 reference, *Translation of Enums and ADTs* (**Inspected (full text) —
  bibliographer**): a class case expands "analogous to a final case class in `E`'s companion
  object" — the companion holds the cases. That the enum's body imports them by name is the
  compiler's (fixtures below), not the reference's.
- **Compiler fixtures** (Scala 3.9.0, this session: `$S/z1b/fx/inh`, `$S/z1b/fx/chk`,
  `$S/z1b/fx/spec`; the integrated review's `probes/stored/{inh,self,inst2,inhterm,unsup,t3,en,
  en2,en3,en4,pkgobj,pkgobj2}` and `probes/indep-*`): an inherited alias binds over a same-unit
  package member and the root imports, and an outer object's definition beside it is E049 ("It is
  both defined in object Outer and inherited subsequently in object O"); a nested object's own
  definition is nearer than what its owner inherits; inherited `val p: H.type` and `object Inner`
  bind a path's first name over the package's objects; a primary constructor's parameter reads
  `scala.Boolean` while the body reads the inherited alias; a self type's alias binds in the body;
  `import G.*` binds no type for `case Boolean`; `package object lib extends basep.Base` and
  another file's `export Src.*` (or `export Src.{Boolean as Flag}`) bind `Boolean` (`Flag`) inside
  the package as `Int`; `import E.*` over an explicit companion binds the case class `E.A`. Fix
  round (`$S/probes/review-Z1b/{a,a2,en9,en10,en5n,x6,x8}`, `$S/z1bfix/{qp,en,t3,t4}`):
  `private[pa] type Boolean = Int` binds `Boolean` in `O extends Base` (`O.U(42)`), and from outside
  `pa` it is E173, not the builtin; `case C(a: A)` builds `E.C(E.A(true))` beside another file's
  `type A = Unit`, with or without an explicit companion, and `e.In(())` is rejected for an
  enum-body `In(a: A)`; a companion's own alias is "illegal reference to type T from enum case",
  its parent's is read (`G.K(true)`); a followed `export Src.*` passes on no `scala`, so
  `scala.Boolean` stays the root's. Second fix round (`$S/z1bfix2/fx/{ex,vp}`, the review's
  `probes/review-Z1b/r2/{inh,inh2}`): a parent's `export Src.Boolean`, `export Src.q` and `export
  Src.*` bind `Boolean`, `q` and `Flag` in a subclass's body (`O.U(42).b: Int`, `OW.UW(42L).f:
  Long`), a self type's export alike; a `val` parameter and a case class's parameter are inherited
  (`OP.UP(42).x: Int`), a plain or private one is not (`OC.UC(()).x: Unit`).
- **Executable**: `StoredScopesSpec` (positive and adversarial; `inheritedTerms` and
  `inheritedExports` for the parameters and exports), with the expectations it moved:
  `GroundEnvironmentSpec.shadowedPosition`, `constructorScope`, `symbolicDisagreement` (the lent
  slot now agrees with the method side: 2^64, 2, 2^(2^16)), `StdlibModelSpec.constructorExempt`
  (`In(b: Boolean)` in `trait Outer extends lib.Base`: refused, not 2), and the method side's
  term-head wording (`UnsuppliedWildcardSpec`: `inherited term member not resolved: c`;
  `NameLookupSoundnessSpec.unsuppliedObjectPath` read so too, and is now D46's target, 1).

**Boundary.** Not a counting rule: it decides which declaration a name denotes. Members of a
parent applied to type arguments, export clauses that read imports or name anything but a plain
object of the package, package objects' parents and a template's inherited members met past an
unread parent where a method parameter or block outside every template declares the name are
refused, never followed; class cases are never read as types; a companion's own members, which
Scala forbids a case to name, are read as the companion's; a parent's export clauses are refused,
never followed. No eo 1.0.0 count moves; four eo rows keep `?` with a reason naming the unread
parent.

## D30. An opaque alias is its representation only where it is visible; a value row is min(1, |T|)

*Superseded in part by D35:* a reference outside the scope is one value, no longer refused.

**Decision.** (1) A reference to an opaque alias reads its representation's size where the
representation is visible: inside the template that declares it, or, for a top-level alias, inside
its file's synthetic package object — that package block's top-level definitions (a class nested in
one of them included), its implicit classes and implicit objects and its `given` instances, which
Scala 3 wraps there too, and the companion objects of its top-level types; not its other top-level
classes, traits, enums or objects, nor another file. Anywhere else, and for a type rebuilt with no
source position, the reference is refused (`opaque type read outside its scope: p.Ids.Id`), and so
is a constructor slot lent to the method side, whose own reading follows the same scope; the opaque
type's own row still reads its representation. This replaces the reading of an opaque reference as
one value, which made `U(id: Ids.Id)` 1. (2) A stored value row is `min(1, |T|)` for its declared
type `T`, read as inhabitation: 0 when `T` is empty, 1 when it has a value or none is declared,
`T`'s reasons when neither is decided; the initializer is never read. A function type has a value
when its result type has one or a parameter type is empty (the absurd function), although the
algebra counts it 0; a witness — a standard-library type the library gives a value of, an enum's
parameterless case, a sealed family's module that is a member of every instantiation — decides the
rest of the type. A value of a class, enum or module exists only if one is built, which runs every
ancestor's primary constructor (D26, CROSSCHECK X6): the arguments of its `extends` clauses, the
defaults its parents fall back to, the strict members and statements of its body, and an enum's
companion for its singleton cases. Where one of them throws, where the constructor is private or
protected, where implicit search supplies a parent's context argument, or where a parent is not
read, the reading is refused (`value not decided: K holds K, whose construction evaluates a throw`)
— never the 1 the algebra's count of what `K` stores gives, nor the 0 that would follow for `K =>
Nothing`. A singleton type `p.type` holds what `p` denotes: an object with no parents whose body
throws nothing is built, a standard-library object is; a value's singleton and any other path are
refused (`value not decided: n.type, a value's singleton type`), and so is a class holding a
singleton type. Adopted on a 2/3 vote of the integrated review: the dissent held that a value row is
documented as one inhabitant with its declared type unmeasured. Details: [type arithmetic
§10](../type-arithmetic.md), [pure code §2](pure-code.md).

**Evidence.**

- \[21\] Scala 3 reference, *Opaque Type Aliases* and *More Details* (**Inspected (full text)**
  (verifier)): the alias is transparent inside its defining scope and abstract with its bounds
  outside it; the scope is the whole defining scope, not a companion.
- **Compiler fixtures** (Scala 3.9.0, `$S/z1b/fx/opq`; the integrated review's
  `probes/stored/opq`, `probes/indep-opq`, `probes/model-opq`): a top-level `def`, a class nested
  in one, `object Flag` beside `opaque type Flag` and `object Al` beside `type Al` read `Flag` as
  `Boolean`; a top-level class, another object, another file and a subclass of the declaring trait
  reject it (E007). Fix round (`$S/z1bfix/op`, the review's `review-z1b-quality/p2`): `implicit
  class R(f: Flag)`, `implicit object IO` and a `given … with` body read `f` as `Boolean`; a plain
  `class R(f: Flag)` does not. Scala 3's desugaring wraps "implicit classes and objects" into the
  package object (compiler behaviour, not a reference text). Second fix round
  (`$S/z1bfix2/fx/{ub,sg}`, the review's `probes/review-Z1b/r2/x6`): `final case class K() extends
  Base(???)`, `case object E extends V(???)`, `enum En extends Base(???) { case X }`, `final class P
  private (i: Int)` and `val sn: n.type = n` for `val n: Nothing` all compile; none of them
  builds a value (`???` throws, `P` has no caller, `n` holds none).
- **Register D26** (this file): building an instance runs each level's parent arguments, strict
  initializers and statements, and one that only throws leaves no instance — the method side's
  `Construction`, read here by `Builds` with every simple name taken for the root imports'
  (refused, never read as empty).
- **Classical** (set theory): a value of type `T` exists exactly when `T` is inhabited; `B^∅` has
  one element (the empty function), so the stored algebra's `0` for a function from an empty
  domain ([type arithmetic](../type-arithmetic.md) §3: it never runs) is a capacity, not
  emptiness. Its intersection is the smaller side, an upper bound (`Int & String` is empty, its
  bound 2^32), and a refinement is the type it refines. Elsewhere its numbers are counts or
  rounded-up counts of at least 128: its 0 is emptiness and any other number inhabitation (sums,
  products, powers and least fixed points of inhabited parts are inhabited).
- **Executable**: `StoredScopesSpec.opaqueMembers`, `opaqueTopLevel`, `opaqueLending`;
  `ValueRowsSpec.valueReasons`, `sumDropsEmptySummand`; `OpaqueTypeScopeSpec` (unchanged); moved
  expectations `ReportSpec.crossSourceOpaque` and `CardinalitySpec` (a reference from another file
  or a top-level class: refused, not one value). Since pruned to what the corpora exercise: a
  value row is 1 only for a nonzero capacity read with no reason; every other reading is refused
  (no witnesses, no 0).

**Boundary.** A value row reads inhabitation, not the algebra's capacity: where the algebra's 0 for
a type rests on a function from an empty domain met inside a definition (`P(f: Nothing => Int)`),
the row is refused (`value not decided: P`), and so is a number read through an intersection or
refinement (`value not decided: Int & String`), a template whose construction is not read, or a
singleton type. A value of an unresolved type keeps its reasons (`Box[Json]` for a case class
`Box`), and an opaque alias read outside its scope is one value here too (D35). A construction step that
does not throw is read as yielding a value of its type (concrete code obeys the model,
D-env-concrete); one that throws only if a simple name is the root imports' is refused, whatever
binds the name. An opaque alias inside a template is not visible in a subclass's body; a reference
rebuilt without a position (a substituted slot) is one value even inside the scope (D35).

## D31. A count refused only by possible views is read between two bounds

**Decision.** C6's views see every way the receiver's code may run the measured declaration: a
local definition is mentioned by the name its block binds to it (a name bound again is another
binding, and its own body is the choice being counted), so the enclosing member whose body runs it
at a definite position is a definite view (`C.m.h`: 16, not 2^32) — a named argument of an eager
clause too — and one that mentions it anywhere this reading enters loosely (a match arm, a `try`,
an interpolation, a partial function, a loop) a possible view; constructing a class (`new C(…)`,
`extends C(…)`, a secondary constructor's `this(…)`, a creator application `C(…)` or `C.apply(…)`
where C names a supplied class, `copy(…)`) may run the secondary constructors, template statements
and strict initializers of every receiver level among the class's supplied base classes — a
subclass of the receiver's own included — a possible mention of what they run; a level of the
class outside the receiver's that runs code of its own (statements, strict initializers, parent
arguments, secondary constructors) may run any member it inherits, the measured one too (`new
Sub().x` with `class Sub extends C { val x = h(true) }`); a class outside the sources extends
none; one this reading cannot follow (an unread parent, `q.copy(…)` on another value, a name a
block import may rebind) may be any. Implicit search may select the measured declaration itself
when it is a given or implicit member, abstract or not (`given g: Boolean` beside `def other =
summon[Boolean]`: `?`, not 4). A body that only returns one of its parameters, declared with
exactly its result type, searches nothing, nor does a literal of the declared result type (or of
`Any`, `Matchable`, `AnyVal`/`AnyRef` above it); a literal at another type may be converted
(`def other: Boolean = 5` is `conv(5)`). Where the only reasons left are possible views P, two
more readings bound the count R of recursion-free implementations: P bound as free capabilities
(upper) and P left out (lower). If the upper reading is 0 the count is 0; otherwise the reasons
stay (the lower reading's 1 was dropped in the corpus-coverage prune).

**Derivation.** Every recursion-free implementation is a term over the environment that, in every
admissible receiver, never re-enters the declaration; reading each member of P as a free
capability of its type admits every behavior its default or an override has, so every such term is
among the upper reading's terms and is told apart from another no less finely: R ≤ upper. A term of
the lower reading uses no member of P (and no definite view), so it re-enters nothing: lower ≤ R.
Hence upper = 0 gives R = 0, and upper = 1 with lower ≥ 1 gives R = 1. One proviso: a member of P
whose type is empty makes the upper reading vacuous (every goal has its one absurd answer), so it
is no bound then — but no implementation can use that member either (it never returns), so R =
lower, and both cases stand (a vacuous reading is 1, never 0). Agreeing bounds past 1 fix R as
well once the upper reading is known not to be vacuous; the rule decides only 0 and 1 as a
deliberately narrow choice, not because agreeing bounds could miss the count. A member of P whose
binding the upper reading refuses refuses the row.

**Extension (2026-12-28).** With estimates on, a row whose two readings agree is that count, at any size
(`Readings.estimated`): a count or a tier between two equal ones is the same one. A capability record's
member of P is left out as one value. That is a lower bound too: the member is concrete, so its own body
gives it a value from the record's other members, and one value is a retract of any type that has one, so
reading it so never raises a count. A 0 stays the upper
reading's to give. With estimates off the row stays `?`, as below.

**Evidence.**

- First principles (the derivation above), over D4's recursion-free terms and D20's free
  capabilities.
- **Compiler fixtures** (session fixtures, Scala 3.9.0, not retained): a run overflows the stack when
  `C.m.h` delegates to `other`, and one for `given g` read through `summon`; one with a constructor
  re-entering its helper does not terminate; twin programs with the possible view left out (lower)
  and bound to an arbitrary function (upper) print the two bounds.
- **Executable**: `ReentrySpec`, `TargetViewsSpec`, `CapabilitySpec.openSteps` (an open step
  distinguishes every iterate).

**Boundary.** A lambda applied in place, a local definition calling the declaration, an
η-expansion and a constructor run are possible views, not definite ones. With estimates off the sandwich decides
only 0 (`ReentrySpec`'s `E3.to`, with both bounds 4, stays `?` by that choice), and never
substitutes a reachability test for a view (`Opt.to` stays `?` although every instance the sources
declare fixes the dependent member away from the goal: the closed-world reading is unsound for an
open class, X5). eo's `ComposedGetOptionLaws.getOptionInner` is 1.

## D32. An open record's unbounded abstract member opens as the witness of each value's package

**Decision.** A capability record (C0–C5) whose template's linearization leaves an abstract type
member `X` — unbounded, first order, defined by no level — no longer refuses: the record's members
are read over a witness named by the member, and the record is the package ∃X. members-over-X
(`Shape.Existential`), which the solver opens per supplied value with a witness fresh to that
value, exactly as it opens a wildcard input (ExistentialInputs). Two supplied values never share a
witness, and one value's members share theirs. The witness itself is unobservable: a record whose
members return only the witness contributes no input factor of its own. A *goal* of the record is a
result construction — the implementation would pick the witness — and stays at the existential
result boundary (`existential wildcard result construction and repackaging requires witness-choice
analysis`). Bounded or higher-kinded members keep
`capability record with abstract type member not read: C.X`, and so does any member the measured
signature names through a path (`p.X`, `T#X`): the projection reads as an atom keyed by the path
(TypeMembers), and the opened witness and that atom would have to be one — a sharing this reading
does not yet agree on.

**Derivation.** A value of C is the existential package ∃X. members-over-X (Mitchell–Plotkin 1988;
Cardelli–Leray dot notation, both already the register's for parameter paths). Eliminating a
*supplied* package is parametric in the witness: the body cannot inspect it, choose it, or compare
two witnesses for equality, which is precisely a fresh rigid atom per value — the opening's
soundness is the same argument that makes the wildcard fragment's opening sound. The *goal*
direction packages a witness (the anonymous subclass the count realizes picks X), which is result
construction, outside the supported fragment (existential-inputs boundary 1). The observable
content of an input record is its members' results over the witness: `sub(c: Sub): Boolean` with
`Sub extends Base { def b: Int; type X }` is Boolean^Int = 2^(2^32) — implementations are the
functions from `c.b`'s value to the result, and the witness adds nothing.

**Evidence.**

- **Executable**: `CapabilitySpec.existentialRecords` (`run(p: Pair): Boolean` = 4 — the four
  Boolean functions of consume's behavior at the value the body can supply; `solo(p: Source)` = 2 —
  a record of one witness-returning member leaves the literals alone; `both(p, q)` = 2^4 — two
  independent packages, never crossed; a goal and a `p.X` mention refused),
  `CapabilitySpec.existentials` (the `Opt` goal at the result boundary),
  `TypeMemberBoundarySpec.typesOnly` (`sub` = 2^(2^32)), `TypeMemberScopeSpec.boundedTemplates`
  (bounded members keep the refusal).

**Boundary.** A signature that names the member through a path stays refused; so do bounded and
higher-kinded members; witnesses of two values never unify. Lifting the path case needs the two
readings to agree on one atom for `p.X` — the next slice of the same feature.

## D33. A listed dependency namespace binds only the members its artifacts declare

**Decision.** The wildcard-shadow guard (builtins D11's rank rules) treats a wildcard over a
namespace no source supplies as binding any name. For a namespace whose surface the artifacts
give, the guard instead reads its member list: a wildcard over it binds exactly the listed names,
so a root spelling that is not one survives (`import cats.syntax.functor.*` beside `def f(i: Int,
b: Boolean): Boolean` counts — the previous run refused it with `builtin name Unit may be shadowed
through a reference not supplied`), a member the namespace declares is refused as the import it is
(`import _root_.kyo.*` beside `def f(s: Stream): Boolean` names `kyo.Stream`), and a source name's
doubt chain through the wildcard dissolves when no link declares the name (`Fst (may be imported by
compose.*: compose may be imported by cats.instances.function.*)` reads past the doubt). The
listed namespaces are the corpus's: cats-core 2.13.0's syntax objects (`functor`, `either`,
`flatMap`, `coflatMap`, `applicative`) and its `instances.function`, and kyo 1.0.0-RC7's `kyo`
package. A namespace no artifact covers keeps the blanket refusal (`hearth.fp.instances`, whose
package object's members the class entries cannot complete).

**Derivation.** Shadowing is a name question, and the artifacts answer it completely: a wildcard
binds the namespace's own and inherited members, and the sources jars (cats-core) and the class
entries plus sources (kyo — whose package has no package object or `package.tasty`, so its
top-level surface is wholly enumerable) enumerate them. The listed sets are supersets checked
against the analyzer's vocabulary: no member of any listed namespace is a root spelling, so a root
spelling under such a wildcard keeps the model's reading — which is the same reading the compiler
gives, since nothing in the namespace can shadow it. The recovery this unlocks is the one the
integrated review deferred to "the dependency name index": eo's `Optic.id` and `ModifyF.map.map`
count 1 — `id`'s `BijectionIso` fixes `X = Nothing` and its two `A => A` fields are the identity
each (parametricity over the rigid binder), and `map`'s continuation is uniquely `f ∘ inner` with
`fa.modifier._1` the only `Fst[X]` — together with `ModifyF.<init>`, its two `coerceToModify`
members and `Modify.from`'s pair.

**Evidence.**

- **Inspected**: cats-core 2.13.0 sources jar (`cats/syntax/package.scala` — objects only;
  `functor.scala`, `either.scala`, `flatMap.scala`, `coflatMap.scala`, `applicative.scala` —
  methods and the one `private[syntax]` nested class; `Functor.scala`'s `ToFunctorOps` — no type
  members); kyo 1.0.0-RC7 sources jars (prelude, kernel, data, schema, schema-json) and the class
  entries of all ten cached artifacts — 397 types, 82 terms, none a root spelling.
- **Executable**: `StdlibModelSpec.dependencyNamespaces` (the root spellings survive
  `cats.syntax.functor.*` and `_root_.kyo.*` at Boolean^(2^33); `kyo.Stream` refused as the
  import it is), `StdlibModelSpec.nowhere` (the kyo wildcard's doubt names `kyo.Frame`).

**Boundary.** A namespace the artifacts do not cover keeps the blanket refusal. The listed sets
are the artifacts': a dependency upgrade re-checks them (the table names the versions). Terms and
types are listed separately — a term name the namespace declares does not shadow the same spelling
as a type.

## D34. A capability member's higher-kinded binder is a rigid constructor, gated on the result

**Decision.** A capability member's own higher-kinded type parameter (`Optic.andThen[C, IB,
G[_, _]]`) no longer refuses the record that holds it: the binder is read as the rigid constructor
`TypeOperators.rigid` binds, and the member's type applies it uninterpreted — the same reading the
method side gives its own higher-kinded binders, and the same one the compiler's typechecker
gives (an abstract constructor applied to arguments is unreducible but well-kinded). The member
stays polymorphic in its first-order binders (PB0–PB4 unchanged: the rigid applications sit
outside the atom-based Yoneda and matching, so neither reaches them). A member whose *result*
instantiates its own binder refuses — `polymorphic capability binder: G (the result instantiates
the binder)` — because there the caller instantiates the binder, and the solver's terms from such
a member never search the instantiation: counting without the search could report a 0 where an
andThen-composition is the only implementation.

**Derivation.** As an input, the member's terms exist only where a producer path's output meets a
goal. The binder stands in the member's parameters — the caller fills them from its own
environment, which holds no value of a rigid binder's application — so every path is either
irrelevant (its result reaches no goal: the result is an uninterpreted application over atoms and
constructors, which no eliminator of the model takes apart) or refused where the goal matches and
the binder is undetermined (PB4). Both are exact: an implementation that calls the member must
choose the binder's instantiation, and the choice's evidence would have to come from the same
fixed environment — the enumeration of those choices is the open boundary, not a silent
assumption. As a goal (the record's anonymous-subclass realization), the override is itself
universally quantified in the binder, so the rigid reading is the parametric one and exact.

**Evidence.**

- **Executable**: `KindedIdentitySpec.kindOverloads` (the un-overridden `K[_, _]` overload refuses
  with the result-instantiation reason), `PolymorphicMemberSpec.boundedAndKinded` (`Kinded.m[G[_]]
  (x: G[Int]): G[Int]` — the result instantiates G), `TypeMemberSpec.boundedMember` (`def g(p: H,
  x: p.F[Int]): p.F[Int]` = 1 — the higher-kinded abstract member `p.F` reads as the path's rigid
  constructor applied at its arity, and the only `p.F[Int]` value the environment builds is `x`).
- The cats-eo run: 291 rows reason-only, zero counts moved — the corpus's `G[_, _]` blocker
  (297 rows) dissolves into the per-member reasons behind it.

**Boundary.** A member whose result instantiates the binder stays refused; so do bounded,
context-bounded and view-binded binders. The instantiation search — enumerating the constructors
the environment can witness for the binder (`witness-kind analysis`) — is the feature's open half.


## D35. Public constructors build the receiver; an opaque type outside its scope is one value

**Decision.** Two modelling conventions the user decided (2026-11-05; [v1.md §2, "Modelling
conventions"](../plans/v1.md)). (B) The values a receiver's fields hold together — and a final
class's record, a sealed summand — are what its public constructors build: the largest space any
one of them builds, not their sum. A constructor is public where the measured declaration may
call it (`private[p]` inside `p`, `private` inside its class or companion), else ignored; a
restriction on the class or trait itself, on a template around it, or a class local to a block is
disregarded (such a class has no use site outside its scope), so its constructors are public. A
public primary builds every field value; otherwise a public secondary builds at most
`min(|its parameters|, |the fields|)`, read where both are closed, and the receiver is one value of
the largest such space (`ConstrainedReceivers`). No public constructor refuses (`a capability record
with no constructor or factory the site may call: C`); a public secondary over a non-closed space
refuses (`a capability record whose observed fields' space is not read: C`, D42). (F) Outside its scope an opaque type counts 1: the
method side reads it as `Unit` (`OpaqueTypes.single`) and keys it as its own declaration
(`NominalKeys`), the stored side as `UnitSize` (`Counter.hidden`). This supersedes D30 (1)'s
refusal of a reference outside the scope, and the refusals `receiver fields constrained by …`,
`sealed subtype (constructor) not visible at use site` and `opaque representation is not visible
at use site`.

**Derivation.** (B) Every secondary constructor ends in a call of the primary, so what a public
secondary builds is a subset of the primary's space: with a public primary the largest space is the
fields' own, the reading before this rule. A secondary is a pure function of its arguments, so it
builds at most as many receivers as it has arguments, and at most the fields' space; a method of a
receiver with closed fields is a function of the receiver's value alone (a closed value is
eliminated by a uniform split, `ClosedSpaces`), so binding one value of that space
(`Shape.Ground`) in place of the fields counts it. (F) is a convention, not a derivation: two
values of an opaque type are identified, and an upper bound (`opaque type T[A] <: A`) is not read.

**An object's type no code defines** (owner ruling 2026-12-23). An abstract type member an object
declares or inherits, with no alias and no bounds that pin it, reads as (F) reads an opaque type
outside its scope, on both sides and inside the object too (`PathTypes.undefined`): nothing extends
an object, so no code can define the member, and a value comes from a cast alone. It is the older
encoding of an opaque type (cats' `Newtype.Type`; the collections cats builds with it are read by name, D59), and rewriting it as `opaque type` moves
no count outside the object. The other reading, an unknown type as a type parameter is, would make
every constructor of such a type 0. As a type argument it is its own type, named by the object. A
member an instance chooses (`this.X`, `p.X`) keeps its reading (docs/research/type-members.md).
The stored side read it as `open[V]` before.
Evidence: `OpaqueTypeScopeSpec.undefinedType`, `undefinedKeys`; `StoredScopesSpec.undefinedMembers`;
`NamespaceScopingSpec.objectMember`.

**Evidence.**

- **Executable**: `ReceiverConstructorsSpec` (two public constructors: 4; a private primary and a
  public `this(u: Unit)`: 2; two public secondaries building 1 and 2 of 4: 4, not 16; a
  `private[rc]` class and trait: 4; a factory-only class refused; a private sealed leaf summed: 8);
  `SequenceEliminationSpec.scopedReceivers` (non-public and local classes read as public: 0, ω);
  `OpaqueTypeScopeSpec.oneValue` (`f(a: Id, b: Id): Id` 1, `g(a: Id): Boolean` 2);
  `StoredScopesSpec.opaqueMembers`, `opaqueTopLevel`, `opaqueLending`; `ReportSpec.crossSourceOpaque`.

**Boundary.** A class built only by factories is read by D42, which extends (B) to them. A public
secondary's space is compared only where it and the fields are closed. (F) gives counts the
representation would not: `def get[A](t: Box[A]): A` outside `Box`'s scope is 0 even where
`Box`'s companion offers an unwrapping member, as for any member of another object that is not in
the environment.

## D36. Key equality is lawful, and a single-pass read is replayable

**Decision.** Two idealizations the owner adopted (v1 §2). (1) The equality and hashing a `Map`
or `Set` uses on its keys is lawful — structural, consistent with the value identity the model
gives the key type — so a `Map[K, V]` is its abstract value, a finite partial function, and a
`Set[E]` a finite subset; iteration order and hash structure are not observed. Over closed
arguments the value space is `(|V| + 1)^|K|` (`2^|E|`), ω over an infinite key, exactly the
closed space of `K => 1 + V` (`E => Boolean`) under the tiered power of D2, so the method
side reads it as that function (`StdlibModel`, reading `Tabulated`); the stored-value side
already read the same formulas (`Counter`). An open argument is refused: no parametric program
has the key equality. A top type among the keys takes the container's place (D38): one value in
an input, where only the set's size could tell two sets apart and the type fixes none, ω in an
output. (2) Reading a single-pass `Iterator`, `IterableOnce`, `java.util.Iterator`,
`ByteBuffer` or `InputStream` changes it, an effect D26 excludes, so each is the sequence it
yields: `Σₙ Eⁿ`, bytes for the last two (a buffer's position and capacity are more state of one
countable value). An infinite iterator changes no count, by D16's continuity argument for `Seq`.
Both readings hold on both sides: the stored-value algebra takes each name's modelled type from
`Algebra.read` (owner ruling 2026-12-21), so a field `it: Iterator[Boolean]` is ω.

**Evidence.** **Executable**: `StdlibModelSpec.singlePass` (`List[A] => Iterator[A]` ω, an
`Iterator[Nothing]` 1, `ByteBuffer => Boolean` ω), `.keyed` (`Set[1 | 2]` 4, `(1 | 2) =>
Set[1 | 2]` 16, `Map[1 | 2, Boolean]` 9, `Map[1 | 2, 1 | 2] => Boolean` 2^9, `Set[Nothing] =>
Boolean` 2, `Map[String, Nothing]` 1, `F[Set[String]] => F[List[String]]` 0, `Set[Boolean]` 4,
an enum-keyed `Map` 9, `Set[Any]` / `Map[Any, Boolean]` by place), `.openKeys`;
`KindedIdentitySpec.modelKeys` (`F[Map[Int, Int]]` keyed); `TopTypesUnionSpec.mergingCtor`. Knvl 2018 (D3) for the powerset
and partial-function arithmetic.

**Boundary.** It is an assumption about the measured code, not checked: a key type with a
reference `equals` (a plain class, a function) is read as if its equality were its value's. Open
keys stay refused by the exact reading. With estimates on (2026-12-28) a map or set over an open key
or value a body builds is one optional value for each key it can make, `(1 + v)^k`; one it is given
lies between the one entry it may hold and the list of its entries, and the count is exact where the
two agree (docs/plans/estimates.md; `EstimateRangeSpec`).

## D37. No declaration outside the sources rebinds a builtin name

**Decision.** The owner's idealization (v1 §2): a channel the reading cannot follow or that leaves
the sources — a wildcard import or export of an unsupplied namespace, an unsupplied parent or self
type, a package clause no supplied unit declares members of, a wildcard whose prefix's first name
such a wildcard may rebind, a search that meets itself, a top-level package outside the sources
named like a root import's member (`util.Either`, `Predef.String`) — binds none of the names the
root imports bind (the builtins, the model's spellings, the top types). A declaration a channel
does reach still shadows one (a supplied member, an enum case, an export selector, a listed
namespace's member such as `quotes.reflect.Singleton`), and so does a channel into the standard
library or the JDK binds the names its package declares by their full rooted names:
`ListedNamespaces` lists every JDK 25 and scala-library 3.9.0 type whose simple name the root
imports bind to another declaration (generated from `jimage list` and the jars' entries), so
`import java.util.*` makes `List` mean `java.util.List`, and a wildcard into a library package
binds no other root name — on both sides. A rooted name whose values are a modelled type's counts
as that type under its own identity (`StdlibModel`'s equivalent entries: the Java and mutable
collections, the boxes, `Optional`), on both sides: the stored-value algebra reads the same table
(`Algebra.read`, owner ruling 2026-12-21; `NamespaceSpec.standardSpellings`:
`java.util.List[Boolean]` ω, `java.util.Set[Boolean]` 4, `java.util.Map[Boolean, Boolean]` 9,
`java.lang.Integer` 2^32, `java.util.Optional[Boolean]` 3, an `Iterator[Boolean]` field ω); one the model does not read is its rooted declaration, read
like any supplied class through the dependency stubs, which render every JDK module's packages a
source or stub names; only a declaration no stub supplies is refused by name
(`declaration not supplied: java.awt.List`). The stored-value estimate still refuses a name an
unsupplied non-library wildcard may bind (`unresolved type: Int (may be imported by zz.*)`): its
namespace reading answers `Absent` both for a package no source supplies and for a supplied enum
or companion it does not follow, and taking the first for the second read `scala.Boolean` where
an enum case `Boolean` was meant (`StoredScopesSpec.enumTerms`). A channel's reach for anything else — an
implicit conversion a body may meet, a source name — is unchanged.

**Evidence.** **Executable**: `StdlibModelSpec.wildcardRefusal`, `.relativePaths`,
`.wildcardParent`, `.selfReachingParent`, `.javaWildcard`, `.listedHead`;
`GroundEnvironmentSpec.wildcard`, `.foreignWildcard`, `.nestedParentName`;
`UnsuppliedWildcardSpec.doubtedBuiltins`, `.singletonMarker`; `TopTypesUnionSpec.foreignSelf`,
`.packageObject`, `.chainedPackage`; `BinderBoundsSpec.rebindableTops`;
`HigherKindedRefusalSpec.boxedNames` (java.lang's boxed names read by their rooted names: their
scalars' counts, their own keys), `StdlibModelSpec.javaWildcard` (`java.util.List` a sequence,
`java.awt.List` refused unsupplied), `.javaWildcardStub` (4 through a supplied declaration) and
`.boxes` (`Integer`, `Optional`); `TastyStubsSpec` (a `java.sql` enum 16 and
`java.awt.List` resolved through rendered JDK-module stubs) was deleted with the stubs (422ad4e),
`NamespaceScopingSpec.unsuppliedWildcard` (the stored side under `scala.collection.mutable.*`); the Shadowed-builtin-names group of `GroundEnvironmentSpec` (declarations still shadow).
Scala 3.9.0 fixtures r5, r8 and review-A7q/sc show a rebinding the assumption sets aside.

**Boundary.** A count under an unsupplied wildcard is exact only if that namespace declares no
root spelling; the report does not check it.

## D38. A top type is read by its place in its own arrow

**Decision.** The owner's decision (v1 §2), superseding D12's terminal reading in outputs,
ideal-dc's polarity flip and the ε₀ output tier: each function type and each method is read on its
own, innermost first. *Input* is a method's or function's parameter or a constructor slot, read by
the code receiving it; *output* is a result. `Any`, `AnyRef` / `Object`, `Matchable` and `AnyVal` in
an input are `1` (D12's argument: the code receiving it observes nothing of it) and in an output ω
(any value a finite program builds, the tier `String` has). Nothing flips through nesting
(`TopTypes.polarized`); a container's contents — an `Option`'s value, a sequence's elements, a
`Set`'s elements, a `Map`'s keys and values — take its place (`TopTypes.keyed`): `Option[Any]` is 2
as an input and ω as an output. A `Set[Any]` in an input is 2 values (its size is the only thing
that could tell two apart, and the type fixes none; a size known a priori determines the set), ω in
an output or a `val`; a `Map`'s keys alike. Arguments are read before the method: an output top in
an argument is one the body observes nothing of, so the argument carries it as one value and the
count is the result's choices (`Inhabitation.count`, a constructor's parameters alike; owner ruling
2026-12-21, which replaced "two or more choices over such an argument are ω"); no count is refused for a
top-typed position the solver cannot enumerate. A top result is not one-valued (rule O does not
apply). `AnyRef` / `Object` and `Matchable` are read exactly as `Any` everywhere — on the method
side, on the stored side, and in unions and intersections (`T | AnyRef` is `AnyRef`, `T & AnyRef`
is `T`); `AnyVal` keeps its reading (a top on the method side, unmodelled on the stored side,
refused in a union). `A <:< Any` (`AnyRef`, `Object`, `Matchable`) is a proof that carries nothing:
one value. An `inline` method's top-typed parameter refuses nothing. On the stored-value side `Any`,
`AnyRef` / `Object` and `Matchable` are ω everywhere (it was ε₀ for `Any`, unresolved for the
others), a top behind a source alias too. Constructor = a method, type = a value whose accessible
state is observed: a constructor row reads its parameters as inputs on the method side and never
hands a top (aliased or not) to the estimate, while the type's definitions row is the stored
side's: `final class Walk(val cur: Any, val n: Int)` is 2^32 as a constructor and ω as a type. A
repeated parameter is a possibly empty list (`first[A](xs: A*): A` is 0). The solver's `Card` has no ε₀ tier any more: it was added only for tops.

**Evidence.** **Executable**: `TopTypesUnionSpec.polarity` (`r(b: Boolean): Any` ω), `.anyOut`,
`.consumer` (`call[R](f: Any => R): R` 1), `.twoConsumers` (2), `.feed` (1), `.loop` (2; `h(g: Unit
=> Any): Boolean` 2, `: String` ω), `.unseeded` (1), `.existential`, `.structural`, `.otherTops`, `.containers`,
`.equalsOverride`, `.inlineTop`, `.referenceTops`, `.evidence`, `.topLike`, `.walkCtor`, `.walkType`,
`.outputSlot` (`K(f: Unit => Any, b: Boolean)` 2), `.aliasSingletonCtor`, `.repeated`, `.mergingCtor`, `.nullCtor` (4), `.aliasedTopCtor` (`TC(f: Any => Boolean)` 2);
`ReentrySpec.literalSearch` (`V.conv` 2^(2^32) beside a `def other: Any` capability); `StdlibModelSpec.keyed`
(`Set[Any]` and `Map[Any, Boolean]` as input and output); `ReportSpec` (`Anything(x: Any)` and
`Elements(xs: Array[Any])` ω); `StoredValueSoundnessSpec.containers`.

**Boundary.** The output tier is a decision, not a derivation. In an argument it is read by what
the body can observe of the top, nothing: the parametric count (2 for `h`), not the extensional
choices raised to ω arguments the rule used before the 2026-12-21 ruling.

## D39. The supplied sources are the whole program (closed world)

**Decision** (owner decision, an idealization like D26). No subclass, override or implementation
exists outside the supplied sources and dependency declarations. `ClosedWorld` reads the sources
with a `final` written on every concrete class no supplied template extends (an anonymous `new C
{ … }` and a given instance included) and on every concrete member of a class or trait no supplied
template overrides; every rule about final classes and members then applies (D19's derived
concrete code, final records, closed sealed leaves, fixed receivers). A member a supplied template
does override varies across receivers, so it stays a free capability, as an abstract member is
(C5), and its possible re-entry stays a view (C6). A supplied instance is of two templates only
where one extends the other or a supplied template extends both: that settles which record member
may be the measured declaration (C6). It does not bound an intersection of open templates, which
the counted body may implement at once (D44, owner ruling 2026-12-21). Abstract members stay
capabilities (plan §2), and a goal of an abstract template is still any tuple of them: the counted
body is the one new piece of code, and it may implement an abstract template, never override
concrete code.

**Derivation.** Every receiver and every input is an instance of a supplied class. A member no
supplied class overrides runs its own body on all of them, so a call of it computes from the
environment the receiver shares: concrete code, which adds no choice (D19). A class no supplied
class extends has no instance of another class, so its value is its constructor arguments.

**Evidence.**

- **Executable**: `ClosedWorldSpec` (an override in another file, through an alias, by a mixin;
  braceless and annotated members; literal and constructor `val`s; a class's value; a compiled
  stub's parent read by its qualified name), and the
  closed twins beside the open fixtures of `CapabilitySpec`, `OwnersAndRecordsSpec`,
  `PureCodeSpec`, `MethodAnalysisSpec`, `EnvironmentSoundnessSpec`. `ReentrySpec` and
  `TargetViewsSpec` read the open world (`MethodAnalysis.analyzeOpen`): their open members stand
  for members a supplied template overrides.

**Boundary.** Templates are matched by the simple name their declaration or parent clause spells,
aliases followed. A compiled dependency stub names the parent the compiler resolved: its full
path, or the simple name of a top-level template of its own package (`StubDeclarations`), so a
stub's parent is the template of that qualified name alone, never a same-named one of another
package, whether or not a stub declares it (an undeclared one, a stdlib-held `java.util.Map`, is a
parent outside the sources; the markers, `Product` and `Equals` keep their members by their
qualified names). A stub template is asked about by its qualified name: only stubs whose parent is
it and sources spelling its simple name may extend it (2026-11-10: scalameta's `Tree.begOffset` had
read open because JDK `Map` implementors, reached through `Member.Function` / `Type.Map`, shared
the simple names). A parent outside the sources whose members are not known (all but the markers
and `Product`, `Equals`) may override anything: a member only such a parent may override is refused
(`member may be overridden through a parent outside the sources: C.m`). Same-named templates of
different packages share their subclasses, so a member one of them overrides stays open — the open
world's reading, which may overcount (open: resolving parent clauses before the index exists). A class with a non-public constructor that no supplied template extends is final
too (D42: its scope is supplied, and its public factories say what it holds); one a supplied
template does extend keeps the refusal of a record only its scope instantiates. A constructor `val` and an untyped literal `val` keep their spelling (`final` would
change the signature or the type): a receiver asks the closed world for them instead
(`Resolver.overriding`). The closed world does not settle a name the analysis cannot resolve:
unresolved override identity, a sealed family extended through an alias, and the stored-value
estimate's open abstractions (a trait any implementation may extend) keep their reasons. A final
class whose parent the classpath does not hold is D46's (owner ruling 2026-12-22): its methods are
counted where it passes that parent nothing; that is not the overriding refusal above.

## D40. A value built before the receiver is not the receiver

**Decision.** A record value whose template may share an instance with the measured declaration's
keeps the reason `capability record member may be the measured declaration on its receiver` only
where the value may be that receiver (`this`). A value built before the receiver is not: a by-value
parameter of the receiver template's constructor that is no field, or of any definition lexically
around the template. Its member of the measured name is the declaration run on another, earlier
value, read as the closed world reads every member a supplied template overrides (D39): a free
capability. eo's anonymous optics (`outerProfunctor.dimap`, `innerProfunctor.dimap`, `reverse`,
the `Composer`, `Affine` and `MultiFocusK` conversions) lose the reason; their `Optic` record is then
refused as recursive (`recursive type not read`, parked).

**Derivation.** Evaluation is strict and effect-free (plan §2): a by-value argument is a finished
value when the call or `new` that receives it starts, so it was built before the instance that call
creates, and a finished value never contains an instance built after it (values are acyclic without
mutation or laziness). A class nested in a definition is instantiated while the definition runs, after
its parameters are evaluated; a template's constructor arguments are evaluated before it runs, and
Scala rejects `this` in a superclass constructor's arguments ("this can be used only in a class,
object, or template", scalac 3.8.3 on `class Sub2 extends Wrap2[Int, Int](this)`). A call of the
measured member on such a value runs on a receiver other than `this`, with the receiver's arguments:
no evaluation of the measured body re-enters itself on the same receiver through it. A by-name or
inline parameter is evaluated where it is read and may denote the receiver (`lazy val r: Opt[Int,
Int] = Ops.later(r, identity)` compiles, and `r.to` then calls itself); a constructor `val` is a
member a subclass may override with `this`; a parameter of the measured member itself may be `this`
at a call site. Those keep the reason.

**Evidence.**

- First principles (above), over D4's exclusion of a declaration's own implementation and D39.
- **Compiler fixtures** (scalac 3.8.3, `/tmp` fixtures, not retained): the `ReentrySpec`
  `builtBefore` source compiles, `Loop.r` included; `this` passed to a superclass constructor is
  rejected.
- **Executable**: `ReentrySpec.builtBefore` (dimap's and `Wrap`'s `to`: 1; a by-name `o`, a `val`
  field and the member's own parameter keep the reason), `CapabilitySpec.selfView`,
  `RecursiveTraitSpec`.

**Boundary.** Only the record the value's declared type spells at its own reference is exempt: a
record reached through it (a member's result, a type argument, a function's result, an alias's body)
may be built from the receiver and keeps the reason. A captured strict local `val` and an enclosing template's
`this` are built before too, but this reading does not claim them; an enclosing template's member
may be overridden with the receiver. The rule does not
touch possible views of the receiver's own members (C6, D31): eo's `Optic.to` and `Optic.from` stay
`?` through `andThen`, whose supplied `ReadCompose` instances do run `outer.to`.

## D41. A sealed family's own receiver is an input of its sum

**Decision.** A member declared in a sealed trait, sealed abstract class or enum (or a definition
nested in one) reads `this`, which is one of the family's cases. Where the family reads as a tagged
sum at the declaration (D15: every case closed, its fields readable there), `this` is an input of
that sum (`SealedReceivers.split`): its implementations are functions of the case and of its
fields, so the count is the solver's over that input. No member of the family's own template, nor
one it inherits, binds a capability of its own: every case is a final, supplied template (D39), so
each member is concrete code over the case's fields (D19), and an enum's class parameters are
fixed by each case. Where the family does not read as a sum (a hidden field, an open leaf, an
anonymous instance), the receiver is not split and the earlier rule stands: the count only for a
terminal goal or ω over an inhabited enum, else `receiver is a sealed family this measurement does
not split: F`.

**Derivation.** A body in the family runs on an instance of exactly one case, and by D39 there is
no other. Pattern matching on `this` reaches each case and its readable fields, so every function
of the sum is a body; a case member computes from the fields, so nothing else distinguishes two
receivers. `enum E { case A(x: Int); case B; def f: Int }` is Int^(2^32 + 1); an enum whose only
case holds a `Nothing` has the empty sum, and each member the one vacuous implementation. eo's
`PSVec[B] = Empty + Single(b: B) + Slice(arr: Array[Any], offset: Int, length: Int)`: `apply` and
`head` are 0 (the `Empty` case holds no `B`; `Slice`'s is a cast, outside the model), `length` ω.

**Evidence.**

- \[30\] Scala 3 draft specification, ch. 5, and \[24\] *Translation of Enums and ADTs*
  (**Inspected**, as D15): every direct subtype of a sealed template is in its file; enum cases
  are its cases.
- **Compiler fixture** (Scala 3.9.0, this session): every fixture of `splitMembers`,
  `receiverRefused`, `uninhabited` (`GroundEnvironmentSpec`) and `sealedReceiver`
  (`TypeMemberSpec`) compiles.
- **Executable**: those examples.

**Boundary.** A family nested in another is split only where each reads as a sum. A constructor
of a family reads its parameters only. The stored side is unchanged (D15).

## D42. A class no callable constructor builds is counted by its public factories

**Decision.** (User decision, 2026-11-06, extending D35 (B); [v1.md §2, "Modelling
conventions"](../plans/v1.md).) A class or sealed case with no constructor callable from the measured
declaration's site is counted by its public factories as well as its public secondaries: the
methods and single `val`s callable from that site (every template around them accessible there)
whose result — through blocks, local `val`s, `if` and `match` branches and ascriptions — is a direct
construction of it: `new C(…)`, a creator application `C(…)` or `C[T](…)`, a case class's
`apply` (`ReceiverFactories`). The declared result does not decide: a factory typed as the family
(`PSVec.of[B](b0, b1): PSVec[B]`, `unsafeWrap`'s `case _ => new Slice(…)` branch) constructs the
case it builds. The constructed name is resolved where the factory is written (or selected through
the class's enclosing template). A result calling another method (callable or not) whose result
constructs the class is read through it, and through one more call (two levels, user decision
2026-11-06). The fields are those the site observes: a field it may select, or one a member it may
call reads, directly or through members it may not call (`FactorySyntax.observed`); none observed is
one value. Each factory builds at most `min(|its parameters|, |the observed fields|)`,
its own type parameters read as atoms (so a parameter mentioning one is not closed); one running on
a receiver of a class or trait has that receiver as an input too, so its space is not known; one
declaring the class as its result whose body is read as no construction (a value it was given, a
delegation deeper than two calls) counts 1; the measured declaration is no factory (its body is the choice counted). The
class holds the largest of these: the fields' space as soon as one reaches it, else the largest
where all are closed and comparable, else `a capability record whose builders' spaces cannot be
compared: C` (`a capability record whose observed fields' space is not read: C` where one is not
closed); with neither a secondary nor a factory, `a capability record with no constructor or factory
the site may call: C`.
The space is bound as one ground value (`Shape.Ground`), whether or not the fields are readable at
the site: a final class's record, an enclosing receiver, and a sealed case, which becomes one
summand of that space (so `sealed subtype hides a parameter` no longer applies to it). A class with
a non-public constructor that nothing supplied extends is final in the closed world (D39): only its
scope may extend it, and the scope is supplied.

**Derivation.** A factory is a pure function of its arguments (and of a receiver, where it has one),
so it returns at most as many values as its inputs have, and never more than the fields hold: the
secondary-constructor argument of D35 applied to any definition that constructs the class. In the
closed world every value of the class comes from some construction in the sources, and a site that
cannot call the constructor obtains one only through what it can call. Two values that differ only
in fields nothing the site may call reads give every body there the same observations, so they are
one value (observational equivalence, as rule F identifies an opaque type's values). Taking the
largest factory rather than the union is the user's convention (2026-11-06): a value is one object
whichever factory built it, and which factory built it is no choice the measured code makes. eo's `PSVec.Slice` read from
package `optics`: its constructor and `arr`, `offset` are `private[data]`; its factories are
`PSVec.of[B](b0: B, b1: B)` (`B²`, not closed), `PSVec.unsafeWrap[B](arr: Array[Any])`,
`Slice.slice` (on a `Slice` receiver: not known) and `MultiFocus.forPSVec.fromArraySlice[A](arr:
Array[Any], from: Int, size: Int)` (a parameterless given), which takes `Array[Any] × Int × Int`, the
fields' own space (ω): `Slice` is ω values and `PSVec[S] = 1 + S + ω`. `def g[S](v: PSVec[S]):
Option[S]` is 2 (`None`; the `Single` element), and `selfChildren`'s `from(pair: MultiFocus[PSVec][X,
S]): S` is 0 (rule F: the opaque `MultiFocusK` is one value, and no capture yields an `S` without
one). In os-lib `RelPath` and `SubPath` (`private[os]` constructors, nothing supplied extends them)
are final: inside `os` their constructors are callable and their `toString`, `segments`, `make`,
`equals`, `hashCode`, `os.sub` read ω (`String` and `Array[String]` state). `os.Path` keeps
`capability record of a template only its scope instantiates`: `ZipRoot` extends it.

**Evidence.**

- First principles (above), over D35 and D39.
- **Executable**: `ReceiverConstructorsSpec` (`twoFactories`: factories building 2 and 1 of 4
  values, 2^2 = 4; `unreadFactory`: a factory returning its private cached value and one returning
  its argument, 2 each; `noFactory` refused; `noPublic`: `Factory.on`, 2; `familyFactory`: a
  sealed case built in a family-typed factory's branch, one of its two hidden fields read by a
  public member, 8 outside its package, 32 inside; `hiddenFields`: no field read, 2; one read, 4;
  `delegation`: one and two delegating calls 4, three 2), `StoredFactoriesSpec` (definitions rows:
  a factory read through a private one, 2 of 4; hidden fields, 1; no factory refused),
  `EnvironmentCompletenessSpec.privateConstructor` (a `val` factory: 1),
  `TypeMemberBoundarySpec.typesOnly` (`class Priv private ()`: final, no factory, refused).

**Boundary.** The max is not the union: values two factories build apart are counted once by the
larger. A factory delegating deeper than two calls counts 1 though the method it reaches may build more
(the user's convention); a factory on a class receiver is not known. Constructions are recognized
only syntactically in result position, and a call's callee by its name (a bare name around the
caller, or a template named as its qualifier's last segment): one reached through a `try`, a lambda
or a pattern binder is not. Observation is read syntactically too: a member mentioning a field's
name observes it, a parameter or local of the same name included. The stored-value side reads only
the factories of the class's companion and body, and keeps the fields' product for a class with
type parameters; a value row still notes a private constructor's construction as unread
(`Builds`). A compiled dependency's factory (its stub body `compiledBodyNotRead`) is no body read
as no construction: the dependency's code is not supplied, so its space is not known (counting it
1 made `scala.meta.Dialect`, built by many dependency factories, one value).
## D43. A conversion or extension is a candidate only where the body may find it

**Decision** (owner decision, adopted idealization; v1.md §2). A conversion, or an inline or
contextual extension, counts as a candidate for an inline body only if (1) it is in the body's lexical scope — a definition around it or an
import — or (2) its object is in the implicit scope of a type the body can reach. The types a body
can reach are the types written in it, the enclosing signatures, and the signatures of every
declaration it references or given it may summon, repeated until nothing new is added (a fixed
point). The implicit scope is the companions of those types' parts and of their supplied base
classes, the objects those classes are members of, and what those objects extend (the notion D27
already uses for a typed qualifier). Reading the names a type spells by Scala's scoping, without
typing (below), is accepted by the owner as precise enough.

**Derivation.** Scala tries an extension of a selected name, and inserts a conversion, only from the scopes around the expression or the
implicit scope of the types involved (the expression's type and the expected type). In well-typed
code every inferred type is built from the signatures named above: an expression's type is a
declaration's declared type, instantiated with types the body writes or infers in turn, and a least
upper bound is a supertype of the branch types, whose companions are reached through their base
classes. So the candidates of rule (2) contain every conversion and extension of the implicit
scope Scala searches, and rule (1) every one of the scopes around the body.

**Reading.** `expansion.Reachable` computes the fixed point per inline body, cached per target, and
`InlineBodies` passes its scopes to the conversion and extension candidates (`Conversions.visible`,
`Conversions.extensionsOf`); an applied selection whose qualifier's own implicit scope is not read
waits for the body's. It reads:

- the types written in the body and in the signatures around it (methods, extension groups,
  templates' parents, constructor and type parameters), and each template around it;
- the meanings the body walk resolved (values' declared types, methods' signatures, objects,
  templates), a constructor a `new` in the body calls, and the members of a reached template or a
  scope found that a name the body selects may denote (a conversion's result);
- the implicits of every scope found so far, lexically or in the implicit scope: givens it may
  summon, a given instance's own template included.

A type is read by the names it spells, resolved as Scala's scoping does without typing: a name a
type parameter around it binds brings that parameter's bounds; a type member of a template or
refinement around it, that member; a selected path, every supplied template or type member whose
path ends with it (a path none ends with selects through a value: every type member of the name and
every class nested in a class); a simple name, what the templates around it declare or inherit
(by their parents' names), what an import or export around it brings, and the members of its
packages, and otherwise a root import's — a library type, which anchors no supplied scope. A name
in a tree no source holds, or under an import this reading cannot follow, stands for every
declaration of the name. A template brings its parents, its companion and the objects it is a
member of (and what they extend); an alias its body; an opaque or abstract type its body or bounds
and the object of its name. Matching by name is a superset of resolution, so the scope found is a
superset of the implicit scope (sound). A declaration outside the body without a declared type, a
value whose singleton type is spelled and whose declaration is untyped, or a name the walk did not
resolve leaves the scope unknown, and every candidate is kept.

The lexical branch also finds a class or trait an imported object (or a value it imports) inherits:
a conversion an imported `object functor extends FunctorSyntax` brings is declared in
`FunctorSyntax` (eo's `toFunctorOps`). Before, a typed qualifier's anchored candidates missed it.

**Evidence.**

- Scala 3 reference, *Changes in Implicit Resolution* and *Implicit Conversions* — **classical**
  (not re-verified here): the implicit scope of a type is its anchors' companions and the objects
  they are members of; a conversion is searched in the scopes around the expression and in the
  implicit scope of the types involved.
- **Executable**: `ConversionClosureSpec` (an inline conversion in an unrelated object's companion
  is no candidate, the body counting as its `def` twin, 2^(2^69); one in the companion of a type the
  body writes, reaches through a referenced member's declared type, through a given it may summon,
  or through a given of a reached companion, or one imported, still refuses; likewise an inline
  extension: unreached no candidate, 2^(2^37), reached through a signature or imported it refuses),
  `InlineScopesSpec.privateConversions`, `InlineScopesSpec.anchoredConversions`.
- **Corpus**: eo-core's optics no longer meet specs2's `FileName.ToFileName` (a test library's
  companion on the build's classpath, which no eo signature reaches); 16 rows become counts, each
  derived by hand (the eo-closure report).

**Boundary.** An extension local to a method around the body still keeps every candidate (no scope
this reading resolves it in). Names are matched, not typed: a simple name collision in a reached scope brings that scope in, which can keep a
candidate Scala would not consider (a refusal, never a wrong count). A given instance anywhere in the
program is no longer a scope a body finds by itself: it is found when the scope declaring it is.

## D44. A reference to an open class holds any tuple of its supplied members

**Decision** (owner decision, 2026-12-09; v1.md §2, definitions table). On the stored-value side a
reference to an unsealed class or trait, of the module or of a dependency read by its declaration,
holds any tuple of the members a subclass supplies: each abstract member, and each concrete member a
supplied template overrides (`ClosedProgram.Overriding.Supplied`), is worth its result raised to the
product of its parameters (`compiled.OpenRecords`). A concrete member nothing overrides adds
nothing. An abstract type member that a refinement sets to a type (`Optic[…] { type X = Xo }`) is
that type in the members. It replaces the reason `open to implementations (C)`, which now applies
only to open JDK classes (`Exception`) and to witnesses no instantiation gives (`Fused.M0`, `x.Z`).

**Derivation.** A value is observed through its accessible state (v1.md §2), and the state of an
abstract template is its members. In the closed world (D39) the members a subclass may supply are
the abstract ones and those a supplied template already overrides; every other member is final
code computed from them. Every tuple of member behaviours is implemented by some new subclass, the
counted body being one new piece of code, as the method side reads a capability record. Two values
that agree on every member give every observer the same observations, so they are one value.

**Evidence.** `OpenRecordsSpec`: `trait Flag { def on: Boolean }` beside a Boolean is 4; `Two`
(`a`, `b`, `c(x: Boolean)`) 16; an inherited abstract member counts, a concrete one only when
overridden (`OverImpl`); a curried member is 2^(2·2); `CanModify[Boolean, Boolean]` 256, and
`CanModify[S, A]` `(|S|^|S|)^(|A|^|A|)`; `Carrier { type X = Boolean }` 16. Corpus: eo core's
`CanModify` and `CanPut` print formulas (docs/plans/estimates.md).

**Boundary.** Each of these is the row's reason, not a count: a polymorphic or inline member, an
abstract type member no refinement fixes (each value picks its own, `∃X`), a member hidden at a use
site that something shows (D48), constructor parameters (state), a self type, a parent the reading does not take, overriders it
cannot settle. A polymorphic member over the row's parameters has an implementation count that
depends on the instantiation's types, not their sizes, so no formula exists for it (owner decision,
2026-12-09: not pursued).

**Intersections of open templates** (owner ruling 2026-12-21: "tuple of both traits' members and
fix the documentation"). Where every part of an intersection is an open template (a trait or an
abstract class, not sealed, its subclasses all read), its value is any tuple of the members a
subclass supplies of all the parts, a member they share counted once, on both sides: stored
capacity, and an input or a result on the method side (`World.meet` answers `Met.Record`,
`OpenRecords.held` reads it). It replaces two readings: the reason `an intersection a class outside
the program may implement`, and an empty meet for parts no supplied template extends both of.

*Derivation.* The counted body may implement an open template (D39), so it may implement two at
once: one new class extending `V` and `W` gives every tuple of their members a value, whether or
not a supplied template extends both. A value is observed through its members (above), so two
values agreeing on every member of every part are one. A member both parts inherit from one parent
is one member of that class, and two abstract members of one name and one signature are one member
a subclass implements once. Where they differ, the member is the one that overrides or implements
the other: with `s: Boolean` in one part and narrowed to `true` in the other, `s` is `true`. A member
that is code nothing overrides in one part is that code in every value of that part, so it adds
nothing in the intersection, though the other part leaves it abstract or some class overrides it
there. Two overloads are two members. So `trait A { def a: Boolean }; trait B { def b: Boolean }`: `A & B` is
`(a, b)`, 4; `def pick(x: A & B): A` is 2^4 = 16 (with `Int` members as many as `def f(a: Int,
b: Int): Int`), and `def mk(c: Boolean): A & B` is 4^2 = 16.

*Evidence.* `StoredValueSoundnessSpec.openIntersections`: `V & W`, no members, 1; `A & Bb` 4; `V2 &
W2`, which `X` extends, 1; `V3 & W3`, whose `v` `X3` overrides, 2; `V4 & W4`, `b` inherited by both
from `Base` beside `c`, 4; two abstract `s` alike, 2; a trait beside an abstract class 4; `GP[Boolean]
& GQ[Unit]` 2; two unrelated abstract classes 0. `SingletonIntersectionMethodSpec.unsupported`:
`pick` 16 and `(2^32)^(2^64)`, `mk` 16.
`SingletonIntersectionMethodSpec.shared`: a member two parts declare alike, inherit from one parent,
generic or not, or name through type parameters of their own, counted once;
`sharedConcrete`: one a part implements and a supplied class overrides; `sharedNarrower`: one a part
narrows, and one that is a part's code; `sharedPolymorphic`: one with type parameters of its own
(on the method side: the stored side does not read such a member yet).
`OpenTemplatesSpec.intersections`: code that implements the other part's member 1, two overloads 64.

*Boundary.* A closed part (final, sealed, an unextended concrete class) keeps the closed world's
meet: the program's concrete classes below every part, none where two parts share no instance. Two
abstract classes neither of which extends the other have no common subclass: no value. Each of these
is a reason: a concrete class something extends beside an open template; a sealed part with an open
class below it; parts whose subclasses are not all read (two JDK interfaces); two parts reaching one
class with other type arguments; a name two parts declare apart (results neither of which
stands for the other, two overloads of one erasure, or code of two parts a value of both would have
to override); whatever keeps one part from being read alone (above);
and a part reached again inside its own reading. A name is
declared apart where its signatures differ as the parts written see them (`P[Boolean] & Q[Boolean]`
compares `p: Boolean` with `p: Boolean`, not the parameters `X` and `Y`). The method side reads the
product of the parts' capability records, a shared member left in one record alone. A member
one part implements and a supplied class overrides varies there too, and is the member another part
leaves abstract (cats-kernel's `Order[A] & Hash[A]`, `eqv`). A part whose record leaves the member
out at the site refuses (`an intersection whose open templates share a member`).

**Unions of open templates** (owner ruling 2026-12-22: the plain sum stays). `V | W`, two open
templates no supplied template extends both of, is `|V| + |W|` on both sides: each value counts
under one alternative. This is a convention, not a consequence of the rule above. A new class may
implement both, so a class test need not succeed for one alternative only; the values it would add
(`only V`, `only W` and `both` would make `V | W` 3 and `A | B` 8) are not counted. The alternatives
are told apart as before, by the supplied instances (`ClosedProgram.mixes`): where a supplied
template extends both, the method side refuses the union and the stored side still adds.

**Unions of sealed families** (stored side). The cases of a sealed family are all known, so the
overlap of two is too: `|P | Q|` is the sum of their distinct cases, the inclusion-exclusion count
of a finite union of disjoint cases. A case is the same in both where both name it at the same type
arguments; otherwise the plain sum stands as an upper bound (`DiamondFamiliesSpec`). The method side
still refuses such a union: no class test tells its alternatives apart.

*Evidence.* `StoredValueSoundnessSpec.openUnions`: `V | W`, no members, 2; `A | Bb`, one Boolean
member each, 4. `MethodUnionNullabilitySpec.openTraits`: `pick(c: Boolean): V | W` 2^2 = 4,
`pick(x: A | B): Boolean` 2^4 = 16.

**Library traits that only have effects** (both sides). A trait of the standard library or the JDK
is not read by its declaration, except where every member gives `Unit`, or the trait again
(`ExecutionContext.prepare`, `Consumer.andThen`). Its tuple is then $1^P \cdot X^Q$ with $X$ the trait
itself, and reading $X$ coinductively, as an object observed through its members, no observation
tells two values apart: $\nu X.\, X^Q = 1$. What an implementation does is an effect, outside the
model. A program's override of a concrete member changes nothing, since it gives the same types.

*Evidence.* `EffectTraitsSpec`: a class of a `Boolean` and an `ExecutionContext` is 2 on both sides,
with or without a supplied `prepare`, and so is one of a `Boolean` and a `Consumer[?]`;
`Supplier[Boolean]` stays `?`.

## D45. A generic stored row is a formula in its parameters' sizes

**Decision** (slice 8, docs/plans/estimates.md; v1.md §2, definitions table). A stored-value row
whose only reasons are its own type parameters, an enclosing class's, an applied higher-kinded
parameter (`|F[A]|`), a match type stuck on a parameter (`|Fst[A]|`) or an abstract type member of
its class (`|M|`) prints the formula the size algebra builds in their sizes (`Formula`):
`Holder[A](value: A, count: Int)` is `≤2^32·|A|`. A row that would be one variable alone, and any
operation the algebra does not build a formula for (a sequence, a recursion, a restricted
constructor's builders), stays `?`.

**Derivation.** The stored side's sizes compose by products, sums and powers (§2 to §4 of
counting-data.md); with the parameters' sizes left symbolic, the same composition gives the row's
size at every instantiation, so the formula is exact. A higher-kinded constructor applied, a stuck
match type and an abstract member depend on the parameters' types, not only their sizes, so each is
a variable of its own rather than a function of `|A|`.

**Evidence.** `StoredFormulasSpec` (`algebra`, `kinded`, `matchTypes`, `scopes`); the plugin's
`report` scripted test pins `≤2^32·|A|` and the legend line. Corpus: 36 eo core rows, each checked
against its source (docs/plans/estimates.md).

**Boundary.** Variables are kept only where each is a parameter or member the row is written under
and no two share a name (`Held.scoped`); a member through a path (`h.M`) stays open.

## D46. A final class's method is counted past an unsupplied parent it passes nothing

**Decision** (owner ruling 9, 2026-12-22, option a; v1.md §2, closed world). A method of a class
that is final in the closed world (D39: written `final`, an object, or a concrete class no supplied
template extends) and extends a parent the classpath does not hold is counted as if the parent
added nothing, provided the class passes that parent no argument by any route.
`final class Impl extends lib.Base { def g(): Box = ??? }`, `Box(b: Boolean)`, `lib.Base` withheld:
`Impl.g` is 2.

**Derivation.** The class is final, so nothing overrides the parent's members, and the parent's
code gets no argument from it. The parent cannot name the sources (it was compiled before them), so
whatever its members compute is a function of nothing beyond the class's own fields and members,
which the count reads already: concrete code, which adds no choice (D19), as an object's or a final
class's supplied parents do (D39). The compiler bound every name of the signature against the real
parent (rule T), so a name the parent declares reads as that member and is refused on its own.

**Evidence.** Targets, pending while the front end refuses them (`Pending.knownLoss`):
`EnvironmentSoundnessSpec.unsuppliedParentName` (`w.C.g` 1, `w.C.b` 2, `w.I.g` 1,
`w.Holder.Impl.g` 2, `v.S.g` 1), `NameLookupSoundnessSpec.unsuppliedObjectPath` (`w.W.g` 1),
`TopTypesUnionSpec.ctorOutsideParents` (`E.k` ω²) and `unreadParent` (`O.pq` 2),
`StdlibModelSpec.fixedParent` (`O.f`, `C.f` 1). Refusals the ruling keeps, plain:
`EnvironmentSoundnessSpec.unsuppliedParentReach`, `TypeMemberSpec.foreignParent` (abstract `C`,
`D`), `StdlibModelSpec.openParent`, `nestedObject` and `constructorExempt`'s `K.g`.

**Boundary.** Each of these keeps `?`: a class that is not final (abstract, a trait, or extended by
a supplied template); an argument passed to the parent by a constructor clause, a trait parameter
or a using clause the compiler fills, or to an unsupplied ancestor by a supplied class between
(the parent may store it and show it); a signature name the compiler bound to the parent's member;
and whatever the parent may take away rather than add: a name the class body reaches only by its
simple name — an enclosing method's parameter or local, which has no qualified path (a local class
capturing `seed`) — and a class's anonymous using evidence, which a parent given may tie with in
implicit search (`EnvironmentSoundnessSpec.anonymousUnseen`, `E.f`). A Unit goal is 1 whatever is
unresolved (D12). This is not D39's refusal of a member only such a parent may override, which is
about overriding. Not implemented yet: tasty-query cannot linearize a class whose parent the
classpath does not hold, and every reading that walks the class's linearization or its members
(`World.templates`, `Scopes`, `Receivers`, member resolution through `this`) refuses with `a member
the classpath does not hold: p`.

## D47. An ordering is its `compare`

**Decision** (owner ruling 2026-12-26, option a; v1.md §2). Six library traits are read as their one
abstract member, on both sides: `Ordering[T]` and `java.util.Comparator[T]` as `(T, T) => Int`,
`Equiv[T]` as `(T, T) => Boolean`, `Hashing[T]` and `Comparable[T]` as `T => Int`, `Callable[V]` as
`() => V`. The other members are assumed to agree with it, a library override included, as key
equality is assumed lawful (D36). No order law is asked of the function: a law would be another
mode (v1.md §8).

**Derivation.** A value of a trait is the tuple of the members that vary (D44). Every other member
these traits declare is code over the abstract one, so without overrides the tuple is that member.
The library does override some of `Ordering`'s (`Ordering.Reverse`, `Ordering.Double`), which D39
would read as varying: the ruling sets those overrides aside as faster code for the same value.

**Boundary.** The assumption is not a fact of the library: `Ordering.Double.TotalOrdering` and
`IeeeOrdering` share `compare` and differ in `lt` at NaN, and count as one value. It holds for the
traits named, not for every library trait of few abstract members: `PartialOrdering`, `Numeric` and
its subtypes have several, `java.nio.file.Path` and `Future` hold state their signatures do not
show. Those stay a guess, one opaque value (docs/plans/estimates.md).

*Evidence.* `LawfulTraitsSpec`; `MethodAnalysisSpec.incomplete`: `choose[A: Ordering](x: A, y: A): A`
is 2^(2^128), one of two answers at each of the (2^32)^4 values `compare` has on x and y.

## How to extend this register

A new source earns an entry only with: the decision it defends, the exact claim relied on, its
verification level as defined above, and the boundary past which it must not be cited. A new
*decision* earns an entry only when it can name at least one source or one executable artifact
in this repository as evidence. Assertions that cannot meet either bar do not belong in the
register; they belong in the [plan's open-decisions list](../plans/v1.md#_8-boundaries-and-decisions-still-open).

## D48. A hidden member that nothing shows is one value

**Decision** (a consequence of D39, D44 and rule B; v1.md §2). A concrete `protected` or
`protected[this]` member of an open class is left out of what a value of the class holds, on both
sides, where the only code that reads it is in members a subclass supplies. cats' `Semigroup` is
`combine`, `combineN` and its other overridden members, without `repeatedCombineN`.

**Derivation.** A value is what the code outside the class's line can observe of it. That code may
not select the member, so it sees the member only through another one it may select. A member a
subclass supplies is any function of its type already (D39): two values that agree on it are not
told apart by what its code here would have read. A member that is the same code in every value does
show what it reads, directly, through a hidden member, or through the member it replaces and calls
on `super`. The class's companions may select a `protected` member too. Where none of these reads
it, two values that differ in it alone are one. The class has a body for it, so leaving it out
gives no value to a class that has none.

**Boundary.** Something that shows it keeps the row `?`, or the member read as observable where a
row estimates: `Group.combineN` is overridden by nothing and calls `repeatedCombineN`. So do an
abstract hidden member, whose type may have no value; a site in the class's line or a companion,
which may select it; and a member private or protected to a package, which any code there may read.
Readers are matched by simple name, so an unrelated member of that name refuses too.

*Evidence.* `HiddenMembersSpec`: `Semi` (`op`, `many` and a hidden `rep`) is 4 × 4 = 16, and
`def ask(s: Semi): Boolean` 2^16; seven classes that show theirs stay `?`. Corpus: the estimate's
lines go from 2925 to 279, and 40 stored rows held back by it to 2.

## D49. A case that passes one parameter to two slots proves their arguments one type

**Decision** (method side; a consequence of v1.md §2, "sealed families"). `Refl[X] extends Same[X, X]`
is a case of `Same[A, B]` as its fields beside the proof `A =:= B`. The proof is a value of the case:
code that reads the case has it, and code that builds the case must give it.

**Derivation.** The values of `Same[A, B]` built by `Refl` are those of `Refl[X]` for an `X` with
`Same[X, X]` the type `Same[A, B]`. In invariant slots that is `X = A` and `X = B`, so the summand is
`(A =:= B) × fields(A)`: the encoding of an indexed family by equality, whose proof has one value at
most. A function out of a sum is one function per case, so the equation holds in that case's branch
alone. Two type parameters nothing relates have no proof, so no value of the case is built at them.
Two closed types are compared as the compiler compares them, never by their number of values.

**Boundary.** The reason stays (`a sealed subtype that does not pass its own parameters to its
parent`) where the parameter or a slot is bounded, variant or a type constructor. A proof that fixes
a type parameter to a declared type, one between two applications, a pinned slot and the stored side
are D50's. A callable whose call gave the proof is that call from then on, where it takes nothing
(`Unit => Flag[A, B]`): read again, closed by the proof, it would be counted beside the call; one
that takes something is refused if the proof leaves it closed. A proof a supplied sum holds is read once the
sum is split, a sum a callable returns included; one a callable returns by itself is still refused.

*Evidence.* `EqualSlotsSpec`. Corpus: eo's `PLens` rows (docs/plans/estimates.md).

## D50. A case that pins a slot to a type is in the family at that type alone

**Decision** (both sides; a consequence of v1.md §2, "sealed families"). `Lit extends Expr[Int]` is a
case of `Expr[A]` as its fields beside the proof `A =:= Int`. Where the family is named at a type, the
case is in it or it is not.

**Derivation.** The encoding of D49 at a pin: the summand is `(A =:= Int) × fields`. A function that
takes it at every `A` is one at `Int`: `∀A. (A =:= Int) → F(A) ≅ F(Int)`. So in that case's branch
everything typed with `A` is read with `Int` in its place, its values where a value stands and its
name where a type argument does (`F[A]` is `F[Int]`). Two cases that pin one argument to two types
have no value together: that branch is the function from the empty type, 1. An application is its
class's: `Option[A]` is `Option[Boolean]` where `A` is Boolean, and never a `List`. Two types of
classes are compared as the compiler compares them: the same in an invariant slot, the pin below the
argument in a covariant one (`Co[Any]` holds a `Co[Int]`), above it in a contravariant one.

**Boundary.** The reason stays where the argument is a bounded type parameter, or one in a variant
slot; where the pin names a type parameter (`extends G[Option[X]]`), a path or an opaque type, is
`Nothing` in an invariant slot of a type parameter, or holds a top type, whose reading depends on its
place; and, on the stored side, where the argument is not a type of classes alone or the definition
reaches itself. The solver refuses an intersection, a stuck match type or a bound that names the
fixed parameter, and a callable already called that the proof changes, unless it takes nothing (D49).

*Evidence.* `PinnedSlotsSpec`, `StoredValueSoundnessSpec` (`|W[Boolean]|` is 0 for `IntW extends
W[Int]`, `|E[Boolean]|` 2 without `Y extends E[Int]`). No row of the corpora has such a case.

## D51. Recursive data over no type parameter is one value space

**Decision** (method side; a consequence of v1.md §2, the closed-value rule). `enum Nat { case Z; case
S(n: Nat) }` is a value space, the least fixed point of its declaration, as the stored side reads it.
A goal of it is one of its values and an input of it one branch raised to them.

**Derivation.** A value of such a type holds closed values alone, so code that has one has nothing it
could not build without it: it can only choose by it. What it can choose by is which value it is,
and a pure total function may answer each value differently. The number of values is the least
solution of the equations its declarations state (`Nat = 1 + Nat`, ω; `Str = 1 + ω·Str`, ε₀; `Rose`,
lists of itself, 1, ω, ε₀), since each value is built in finitely many steps. An equation is the
class read from the site as any class is, so a field nothing there reads is one value (rule B):
`Sec(private val s: String, val next: Option[Sec])` is its length, ω, and not ε₀. Two types of one
number of values are two types: `Tree[Boolean]` and `Tree[Two]` have an equation each, by the types
written.

**Boundary.** `recursive type not read` stays for a class over a type parameter, whose values hold
supplied ones (D52 reads the regular ones); for a cycle through a by-name or function type or an open template's member, which a
value may tie lazily, so that its space is a greatest fixed point; for one through a set, a map or a
function's domain; for data that holds a top type, which counts by its place; for a system with an
empty class, since a field nothing reads is taken as one value; and past 1000 classes.

*Evidence.* `RecursiveDataSpec`, `ReceiversSpec` (`Rose`, `Thorn`, `Bush`), `ThrowableSlotsSpec`
(`Chain`). Corpus: no row of the six libraries moves, whose recursive types all have a type parameter
or a function member; 354 rows of this project go from an estimate to a count.

## D52. Recursive data over a type parameter is a list of its nodes before a leaf

**Decision** (method side; a consequence of D51 and of rule SE, docs/research/stdlib-model.md). A class
`X = P(X)` made of sums, products and sequences is `B` after any number of `P'(B)`: `B = P(0)`, its
values with no `X` inside, and `P'` the derivative of `P`, its one-hole contexts. `enum L[A] { case E();
case C(h: A, t: L[A]) }` is `List[A]`, `Tree[A] = A + Tree[A]²` an `A` after a list of `A`s.

**Derivation.** Read a value from its root: each inner node, one hole where a subtree goes and a leaf
in each other hole, then the last leaf. A tree of `nᵢ` nodes of kind `i`, each of `kᵢ` subtrees, has
`1 + Σ nᵢ(kᵢ - 1)` leaves, and so has the list. For each choice of the `nᵢ` both hold the same
supplied values, in at least one arrangement and finitely many (the cycle lemma counts them, and
one-hole contexts are the derivative of a type: both **classical**, no source inspected here). A function out of either is a product over the
arrangements and a goal of either a sum over them, so neither is moved to another tier, and with no
inner node there is one arrangement on both sides: what is finite is the same number. A supplied one
is then eliminated by length (rule SE), its leaf a value of every environment.

The limit is one unit of its tier, as every cycle's is (docs/plans/omega-polynomials.md). Where each
cycle goes through a sequence's elements (`R = A·R*`), the tier is reached in finitely many steps and
the solution is `P` of it, with its coefficients.

**Boundary.** `recursive type not read` stays where a case holds a proof (`Expr[A]`), for D51's lazy
cycles, set, map and top cases, for a class that names itself with ever new arguments, where a system
has both kinds of cycle, whose coefficient depends on what is supplied, and where one class of a
system is a list of its own inside another (`X = Y + 1, Y = X + Y`): a list of lists would be a tier
too high.

*Evidence.* `RegularDataSpec` (6,547 closed systems of one or two equations, each the size
`Fixpoint` solves it to, and 142 not read), `RecursiveDataSpec`. Reading an equation no longer names the
values of a type a proof mentions (`Up[E]`, 16). A constructor's list of mixed elements is now read
with a sum's closed alternatives too: `List[Either[A, String]]` is ε₀, where it was ω. Corpus: 123 rows
move, each one an estimate before and after, 122 of them on cats' `Chain`.

## D53. A library class whose values are known is read as them, by one table for both sides

**Decision** (both sides; a consequence of D26, D36 and D37). `StdlibModel` names, beside the classes it
held, the collections that hold a sequence, a finite map or a finite set; `Try[T]` = `Throwable + T` with
its two cases; `FiniteDuration`, `Deadline` and `Duration`; the `BitSet`s; and `UUID`, `Symbol`, `Path`,
`File`, `URI` and the Java arbitrary-precision numbers as transparent values. The stored-value algebra no
longer keeps a list of its own: it folds the shape the table gives an entry over the sizes of its
arguments (`Algebra.read`).

**Derivation.** A queue, a lazy list or a sorted map differs from a `List` or a `Map` in representation and
order alone, which are not observed (D37); a lazy list may be infinite, which changes no count (D16). `Try`
is a sealed family of two case classes, a sum of their fields, a throwable ω (D26). A finite duration is
what its public constructor is given (rule B), a `Long` and one of seven units, 7·2^64: two that `equals`
relates (`1.second`, `1000.millis`) are told apart by `unit`. `Duration` adds two infinities and an
undefined value. A `BitSet` is a set of the 2^31 integers that are not negative, 2^(2^31). A `UUID` is its
128 bits. A symbol or a path is told from another by its text, one of ω.

**Boundary.** One opaque value, an estimate, stays for a class whose members say more than one of those
types: the numeric traits and `PartialOrdering`, `Future`, `Regex`, `Builder`, `TailRec`. A class is not
read as the nearest one above it: `Range`, `::` and `PriorityQueue` hold fewer values than the sequences
they extend.

*Evidence.* `LibraryClassesSpec`; `CardinalitySpec` (`LazyList`, `Stream`), unchanged. A power of one unit
of a tier to an exponent too wide to write is one unit too: `BitSet => String` is `ωⁿ`, where its count
was refused. Corpus: 351 estimates and 2 rows without a number become
counts, 182 estimates change, none to a lower tier, and no count changes.

## D54. A value class a method builds is its field

**Decision** (method side; owner ruling 2026-12-27). A class that extends `AnyVal`, built by a method that
is not given one, counts as its one field where something at the site reads that field, a private field
included. The count is unmarked.

**Derivation.** None: it is a convention. A value class is a name for the value it wraps. Its members
decide what is observed, and this does not ask whether they tell every two values of the field apart:
`class Half(private val n: Int) extends AnyVal { def even = n % 2 == 0 }` shows 2 values and counts 2^32.

**Boundary.** A field nothing at the site reads is one value, as in any class (owner ruling 2026-12-21);
one of no closed space keeps its estimate. A value class the method is given, or one its result only
holds (`Option[Bit]`), keeps the estimate too: the body may not read a private field. A class that is no
value class needs a member that is its field's alias (capability-records.md, C4), which now serves a class
others extend where none of them overrides that member.

*Evidence.* `EstimatesSpec.wrappers`, `EstimatesSpec.forwarded`.
Corpus: nine estimates become counts of the same size. The seven of cats are value classes with a member
that gives the whole field back. The two of eo are `SplitCombineLens.andThen`, 32: a source has two ways to
an `A` and each `A` two to a `C`, so `read` is 4, `split` 2 · 4 and `combine` 1.

## D55. A function space that reaches ε₀ is one ε₀

**Decision** (both sides; owner ruling 2026-12-28). A power, and the product of the functions out of each
case of a sum, that reaches the ε₀ tier is one unit of it. A product of fields or arguments keeps its
coefficients. The ruling was on `Option[List[String]] => Boolean`: method rows said 2ε₀, by cases, and
stored rows ε₀, by the power.

**Derivation.** The two readings must agree, since `b^(x + y) = b^x · b^y`. The power already gave one ε₀
for a finite base over ε₀ arguments, 2^(1 + ε₀) included, while the cases gave 2 · 2^ε₀ = 2ε₀. Taking the
unit on both sides makes the law hold for every base and every exponent of two or more: `(2ε₀)^2`, a
function from Boolean, is one ε₀ whether read by its two cases or as a power. A case with one answer is no
choice, so `Either[Nothing, A] => 2ε₀` stays 2ε₀, as the power to 1 does.

**Consequences.** The solver splits a closed sum with the other closed values, at once. A coefficient too
wide at ε₀ arose from a power alone, so no size lacks an upper bound: `Size.NoBound` is gone. A finite map
is `(1 + V)^K`, a choice for each key: `Map[Boolean, String => String]` is ε₀, not 3ε₀ + 1.

**Boundary.** Below ε₀ the coefficients stay: `Option[String] => Boolean` is 2^(ω + 1) = 2ω.

*Evidence.* `SizeSpec.epsilonPower`, `NeutralSaturationSpec.closedAtOnce`,
`StoredValueSoundnessSpec.containers`. Corpus: 45 counts and 163 estimates of the seven corpora read
`k·ε₀` as ε₀, some with a finite part beside it.

## D56. A supplied mapping satisfies the identity law

**Decision** (method side; owner ruling 2026-12-28; v1.md §2, "Assumed laws"). A supplied member with
the type of `map`, `∀X Y. F[X] → (X → Y) → F[Y]`, `F` a rigid constructor, maps by the identity to the
same value. So do `contramap`, `dimap`, `bimap` and any member moving some arguments of `F`, each by one
function. An `imap` beside a member that moves the same argument one way is that member, and a `void`, `F[X] → F[Unit]` beside a `map`, is the map
to the unit. Members are recognized by type, not by name.

**Derivation.** Purity is not enough: `fa => f => fa.reverse.map(f)` is pure and has the type. Given
`map(e)(id) = e`, the free theorem of the type gives `map(map(e)(h))(k) = map(e)(k ∘ h)`, and that two
such members of one `F` agree. The free theorem of a member that takes `F[X]` and is natural in `X`
gives its value at `map(e)(h)` from the one at `e`. So every value is a source, one that no mapping
built, mapped once. The solver writes that normal form as types: sources have a constructor `F°`, one
action goes from `F°` to `F`, and nothing takes a mapped value. `map(e)(h)` and `map(e)(h')` with `h`
and `h'` different functions differ in the free such structure over the sources, so none is counted
twice. The law for `imap` does not follow from the identity law: it is assumed beside it, as cats'
`Functor` defines `imap(fa)(f)(g) = map(fa)(f)`. So is `void(fa) = map(fa)(_ => ())`. The owner confirmed
both the same day.

**Boundary.** The law is assumed of what the code is given. What it builds is not asked for it:
`imap` counted in a trait that has a `map` is ω. The laws of `flatMap`, `ap` and `product` are D57's. No
other law is assumed: beside `combineK` or `coflatMap`, which take a mapped value at a type they do not
keep, the context is read as before (PB5). `imap` alone, an arrow's `compose` beside its `dimap`, a bounded or a nominal `F`, are not read.
D47 is the same kind of assumption, for the library's orderings.

*Evidence.* `MappingMembersSpec`; `PolymorphicMemberSpec.produced`. Rule PB6 and the counts it moves:
[polymorphic members and saturation](polymorphic-members-and-saturation.md). Corpus: 140 estimates of
the seven corpora become counts, 63 estimates change, and no count changes. `void` as the map to the unit
then moves 10 counts of cats, each by the calls of `void` on its own result it no longer has
(`Kleisli.tap` ω + 1 to 1, `OptionT.liftK` ω + 2 to 2).

## D57. A supplied monad or applicative satisfies its laws

**Decision** (method side; owner ruling 2026-12-28; v1.md §2, "Assumed laws"). Supplied members of a rigid
constructor `F` with the types of `pure` and `flatMap` satisfy the monad laws, and those with the types of
`pure`, `ap`, `map2` or `product` the applicative laws. Members are recognized by type, not by name, so a
second member with the type of `product` is `product`.

A member with the type of `flatten`, `map2`, `ap2`, `productL`, `productR`, `mproduct` or `flatTap` is what
cats defines it as from the others, which the owner confirmed the same day, and so is `void` (D56). By a
further ruling of that day so are these, which do not by themselves tell that a context has the laws:

- `ifA` and `ifM`, `F[Boolean], F[A], F[A] → F[A]`: `map2` or `flatMap` choosing by the `Boolean`;
- `whenA` and `unlessA`, `Boolean, F[A] → F[Unit]`: the action, or `pure(())`;
- `map2Eval`: the type of `map2` with the second source and the result inside the same data. The data is
  products, sums and results of functions, so it maps by itself: inside a `G[_]` nothing maps, the member
  is a capability of its own.

`productL`, `productR` and `flatTap` do not tell it either: each loses what one source gives, so beside a
`map` alone nothing pairs what `fa` and `fb` give (`Left` in `SequencingSpec`, 0).

**Derivation.** By associativity and the units every value is `pure(y)` or `flatMap(s)(x => m)`, `s` a source
no member built and `m` such a value; two of these normal forms differ in the free monad over the
sources. An applicative's are `s₁, …, sₙ` run in order and one function of what they give (the free
applicative). `s` may be run before any value `m` that has one, so a goal that can use a source has none
or infinitely many, which is why each type need be bound only once. The value of `raiseError[A](e)` is
that of `raiseError[Nothing](e)`, mapped, by its free theorem and D56, so `flatMap` after it changes
nothing. That needs no law of errors.

`tailRecM`, `A, (A → F[Either[A, B]]) → F[B]`, is `flatMap` until a `Right`, under the monad laws. It is not
built from the others: its loop may never end. By a ruling of the same day a loop that runs a source at every
pass is a value, the tree of what it runs, and one that runs none (`pure(Left(a))` for ever) is divergence. So
a goal `F[B]` with a source is always built, and one without is as before: `pure(a)` is the one `F[A]` of an
`a: A`. The trees are those a finite program describes, so there are as many, by tier, as finite ones where
runs may end. Where none can (`F[B]`, nothing giving a `B`), there is one if every run has one source to run
(`foreverM(fa)`), and else infinitely many, a choice at each run without end.

**Tier.** With `T` the values of a goal, `T = Σ ends + Σ sources · T^e`: the rest is chosen for each value a
source gives that the code can tell from the others. `e` is ω for an infinite type, 2 where one more run
gives more ways to build a flag, and 1 where it does not. So `F[String]` from an `F[Boolean]` is
`Σ_k ω^(2^k)`, of no degree: ε₀. It was ωⁿ before 2026-12-28, `e` read as 1. Where the flags are infinitely
many either way, the count is refused.

**Boundary.** The laws are assumed of what the code is given, never asked of what it builds. No law is
assumed of `combineK`, `coflatMap`, `attempt` or `handleErrorWith`: beside one the
count is refused, or estimated without it.

*Evidence.* `SequencingSpec`. Rule PB7: [polymorphic members and
saturation](polymorphic-members-and-saturation.md). Corpus: 1049 estimates of the seven
corpora change, most from the least count, 1, to an infinite one, and no count does. With `void` defined
too, 92 estimates of cats become counts, `map2` and its like over a `Functor` and a `Semigroupal` (ω).
`map2Eval`, `ifA` and `whenA` then move no count: 1383 estimates
lose them from their reasons, each keeping another. `tailRecM` moves 119 estimates of cats, most from the
least count, 1, to an infinite one, and no count.

## D58. `cats.Eval[A]` is the value it computes

**Decision** (both sides; owner ruling 2026-12-28; v1.md §2). `cats.Eval[A]` is read as `A`, an entry of the
standard library's model though it is a class of cats, read by its name.
The name is matched where cats itself is measured too.

**Derivation.** An `Eval[A]` gives one `A`, at `value`. `Now`, `Later` and `Always` differ in when and how
often they compute it, which code without side effects cannot observe. `map` and `flatMap` give another such
value, and `Eval.now(a).value` is `a`. So `Eval[A]` and `A` hold the same values, each way.

**Boundary.** Which class holds the value is a runtime type test, outside the model. `Now[A]`, `Later[A]` and
the other cases, used as types of their own, are read as their declarations say. An `Eval` that never ends is
divergence.

*Evidence.* `LawfulTraitsSpec` (`evaluated`, `sequenced`). Corpus: 464 estimates of cats become counts and
394 change, 3 of eo become counts, and no count changes. A method over an `Apply` or a `FlatMap` is then mostly
counted, `map2Eval` being read. `Eval.Many.<init>` becomes `?`: it takes a `<:<`, which the stored side does not
model.

## D59. A `NonEmpty*` collection of cats has an element

**Decision** (both sides; owner ruling 2026-12-29; v1.md §2). By name (`StdlibModel.Foreign`):

- `NonEmptySeq[A]`, `NonEmptyVector[A]`, `NonEmptyChain[A]`, `NonEmptyLazyList[A]`: `A × Σₙ Aⁿ`.
- `NonEmptySet[A]`: `2^|A| - 1`. `NonEmptyMap[K, V]`: `(1 + |V|)^|K| - 1`.

**Derivation.** cats builds each through a private constructor or a cast, behind a check or beside an element, so
every value it hands out has one. A sequence with an element is its first and the others, one way. A set or a
map is the finite subset or partial function it was (D36), less the empty one. Over an open key one that a body
builds is `(1 + v)^k - 1`, over the `k` keys and `v` values its context builds: 0 without a key. One it is given lies
between the one entry it holds and an entry beside a list of them (estimates.md). In its own class (`NonEmptySeq.head`)
the instance is that value too, for the class is final.

Before, the check was not read: a `NonEmptySeq` was a `Seq` that may be empty (Rule B), and the types cats casts to one
value (Rule F). So `head`, `reduceLeft` and `nonEmptyTraverse` had no implementation, 0.

**Boundary.** Six names, not a rule about checks: no other invariant a constructor checks is read. A
builder that checks (`fromVectorUnsafe`) is 0, as a possibly empty collection gives no element and a throw is no value. The
row of `NonEmptySeq` itself, and of its private constructor, is what its declaration says. `2^k - 1` for a
`2^k` wider than a literal holds is refused.

*Evidence.* `LawfulTraitsSpec` (`filled`, `elements`, `inside`), `EstimateRangeSpec`. Corpus: the 72 methods over these
collections in cats that counted 0 count at least one, and nine that make one from a possibly empty collection
(`create`, `fromVectorUnsafe`) count 0. 126 counts of cats become estimates, most of them over a `NonEmptySet` or
`NonEmptyMap` (one value before), and 73 estimates become counts. `NonEmptyCollection.toNem` becomes `?`: its proof
`A <:< (T, V)` is not read beside a goal that holds a `T`.

## D60. A member whose body restates the others of its class adds nothing

**Decision** (both sides; owner rulings 2026-12-29: `compose`, of every class whose `compose` gives its own class;
then `foldM`, `traverseVoid`, `foldMapK` and `traverse`; then concrete members that give their own class, as `reverse`
and `intercalate` do; v1.md §2). A member of a class `C` is no capability when it is concrete and it, or one it
overrides, gives

- a value of a type constructor parameter `G` of its own: `def foldM[G[_], A, B](fa: F[A], z: B)(f: (B, A) =>
  G[B])(implicit G: Monad[G]): G[B]`; or
- a `C` its body makes, by `new` or by a function read as a trait of one abstract member: `def reverse: Semigroup[A] =
  new Semigroup[A] { … }`, `def intercalate(middle: A): Semigroup[A] = (a, b) => …`, `def compose[G[_]: Applicative]:
  Applicative[[A] =>> F[G[A]]] = new ComposedApplicative[F, G] { … }`.

By type and body, never by name (`Capabilities.derived`). `ClosedProgram.overriding` reads it as a member nothing
overrides.

**Derivation.** The body of such a member has the class's other members and what the caller gives, `G`'s instance
included, so what it gives is a term over what the caller holds already. Where no supplied template overrides it, that
needs no assumption. cats overrides `Applicative.compose` in `NonEmptyAlternative` and `Foldable.foldM` in the
instance for `List`, so the closed world says only that some body runs. That an override agrees with the first body is
assumed, as D47 assumes it of `Ordering.reverse`. It is an assumption about supplied code, not a law of the class.
With it `lift(a: A)(using F: Ap[F]): F[A]`, `Ap` of `pure`, `ap` and `compose`, is `pure(a)`, 1, and `both(a: F[A], b:
F[B]): F[(A, B)]` is ω, as without `compose`.

The body must make its instance. In `trait Node { def on: Boolean; def next: Node = this }` the default says only that
a node may be its own next, and a class that overrides `next` with a field is a list of nodes: agreement would count 2
where there is no bound. `CommutativeSemigroup.reverse` gives `this` too, but it overrides `Semigroup.reverse`, whose
body makes one, and agrees with that.

**Boundary.** A `next` whose default makes a node is read as derived, for the source does not tell the two apart (accepted by the owner 2026-12-29). An
abstract member has no body to agree with: `traverse` is one in `Traverse`, so D60 reaches it only where a class gives
it a body (`NonEmptyTraverse`), and D61 where it has none. One that gives an instance of another class
(`composeFunctor`) or an `F[G[B]]` (`Distributive.cosequence`) stays a capability, and so does every other member
something overrides (`updated_`, `size`), but beside a traversal (D61) or a fold (D62). Reading those with a `G` as derived too moves no count of cats or eo.

*Evidence.* `LawfulTraitsSpec` (`composed`, `ran`, `owned`, `remade`, `held`, `chosen`). Corpus, for a `G`: 333
estimates of cats become counts and two constructors that were `?` become estimates; four estimates of eo and three of
eo 2.1.1 become counts. No count changes. Among them 47 rows of cats and `CanModifyAP.modifyA` go from `~1` to 0: each
asks for an instance or an `F[A]` that nothing in scope gives without the measured member (`modifyA[G[_]](f: A =>
G[B])(using Applicative[G]): S => G[T]` has no `T`), and the estimate had accepted one unknown implementation.
`foldM`, `foldMapK` and `traverseVoid`, left out of 818, 660 and 660 readings, are left out of none. Most rows over a
`Foldable` stay estimates for other reasons: `traverse` and `updated_` in a `Traverse`.

Corpus, for an instance made: 144 more estimates of cats become counts, 57 of its kernel, nine of eo and one of eo
2.1.1, and no count changes. No `Semigroup` or `Monoid` is read as a recursive occurrence any more (1808 and 1296
readings of cats). `MapMonoid.empty: Map[K, V]` goes from `~ε₀` to 1, the empty map, for nothing gives a `K`.
`Eq[Comparison] & Monoid[Comparison]` is `(2^18·3^12884901898)·ωⁿ`: `eqv` and `neqv` are `2^9` each, `empty`,
`combine` and `combineN` are `3`, `3^9` and `3^(3·2^32)`, and `combineAll` and `combineAllOption` read a sequence of
any length.

## D61. A supplied traversal satisfies its laws

**Decision** (owner ruling 2026-12-29; v1.md §2). A member the code is given with the type of `traverse`,

`∀G A B. F[A] → (A → G[B]) → Applicative[G] → G[F[B]]`

`F` a type parameter, is a lawful traversal. So an `F[A]` is

`Σₙ Aⁿ × (∀B. Bⁿ → F[B])`,

n elements in order and what puts n others in their places (rule PB8). By type, never by name: the evidence is any
record of members the applicative laws define (D57). Two consequences are read with it:

- a `map`, `void`, `foldLeft` or `foldRight` of the same `F` is what the traversal gives, and adds nothing;
- a member with a body, in the traversal's class, one it extends or one that extends it, that takes an `F[A]` for an
  `A` of its own (`size`, `exists`, `zipWithIndex`, `updated_`) agrees with its body, overridden or not, on both sides
  (`ClosedProgram.traversed`).

**Derivation.** The laws of a traversal (naturality in the applicative, identity, composition) make a functor with
one the same thing as a finitary container, by the representation theorem of Jaskelioff and O'Connor: each `F[A]` has
one length, one list of elements and one refill. The traversal is then that decomposition run in `G`, so the code may
be given the decomposition in its place. Naturality holds for the applicative operations alone: a `G` with more
(`raiseError`) is a different premise and is not read. Where `G` is an `Apply` there is no way to give a `G[F[B]]`
from no element, so there is at least one.

Counts, each derived by length and pinned in `TraversingSpec`:

- `F[A] => F[A]`: at length n each of the n places takes one of the n elements, `nⁿ`, and `Π nⁿ` is ω. With `map`
  alone it is 1.
- `F[A] => F[Unit]` is 1: one refill, one filling. `F[A] => F[B]` is 0 at length 1, so 0.
- `F[A] => Option[A]` is `Π (n + 1)`, ω, and `F[A] => A` is 0 for length 0; from an `Apply` it is `Π n` over
  n ≥ 1, ω.
- `F[A], (A => G[B]), Applicative[G] => G[F[B]]` is ε₀: effects run in any order, any number of times.

**What goes beyond the law.** The laws of `traverse` alone do not say that `foldLeft` visits the same elements in the
same order, nor that an overriding `size` counts them. cats states both as laws of `Traverse` and `Foldable`
(`foldMap` derived from `traverse`, `size` consistent with `foldMap`), and the owner confirmed both on 2026-12-29. It
is an assumption about what the code is given; the bodies counted for a goal `Traverse[F]` include unlawful ones.

**Boundary.** Not read, and left out of the record as before (an estimate): the traversal of a named constructor
(`Traverse[List]`), `bitraverse`, `traverseFilter`, one beside a value of `F` at a type whose values are not known, and one a goal builds. Evidence of a class that
declares no member of its own (`CommutativeApplicative`) is refused: `unorderedTraverse` promises no order, and its
type does not say so. A `Foldable` alone is D62's, and one beside a monad or an applicative of the same `F` D63's.

*Evidence.* `TraversingSpec`. Corpus: 37 estimates of cats and two of eo-generics become counts, no exact count
changes and no row becomes `?`. `Traverse.zipWithIndex` and `mapWithIndex` are ω (`~1` before), `traverseTap` ε₀,
`Traverse.updated_` ωⁿ, the 21 `TupleNSemigroupalOps.traverse` ε₀, `PlateMacro.mapTraverse` ωⁿ. Another 103
estimates change value and stay estimates, most from `~1` to `~ε₀`. Rows whose reasons leave out a member like
`traverse` go from 503 to 379.

## D62. Supplied folds satisfy their laws

**Decision** (owner ruling 2026-12-29; v1.md §2). Members the code is given with the type of `foldLeft` or
`foldRight`, or of `reduceLeftTo` or `reduceRightTo`,

`∀A B. F[A] → B → ((B, A) → B) → B`, `∀A B. F[A] → (A → B) → ((B, A) → B) → B`

the step in either order, `F` a type parameter, are lawful folds: all of one `F` give the same elements in the same
order. So where nothing traverses `F`,

`F[A] ≅ List[A] × F°[A]`,

its elements and itself, of which nothing more is known; the list is not empty where the second type is met (rule
PB9). By type, never by name. As beside a traversal (D61), a member with a body, in the fold's class, one it extends
or one that extends it, that takes an `F[A]` for an `A` of its own (`size`, `exists`, `toList`, `get`) agrees with its
body, overridden or not, on both sides.

**Derivation.** `∀B. B → ((B, A) → B) → B` is the Church encoding of `List[A]`, and `∀B. (A → B) → ((B, A) → B) → B`
that of `A × List[A]`, so by parametricity one such member is exactly a natural map from `F[A]` to a list. That is
no assumption. What the ruling adds is that several agree. Nothing is said of what else an `F[A]` holds, so the value
itself stays, mapped as D56 maps it. Naturality of the list in `A` makes the elements of a mapped value the mapped
elements.

Counts, each derived by length and pinned in `FoldingSpec`:

- `F[A] => Option[A]` is `Π (n + 1)`, ω, `F[A] => Boolean` `Π 2`, ω, `F[A] => List[A]` ε₀, and `F[A] => A` 0 for the
  length 0; with a `reduceLeftTo` it is `Π n` over n ≥ 1, ω.
- `F[A] => F[A]` is 1, the value itself, and with a `map` `Π (n + 1)`: each element goes to itself or to one of the
  n. `F[A] => F[Unit]` with a `map` is 1.
- `F[G[A]] => A` with both reducible is ε₀, one element of n lists of m.

**What goes beyond parametricity.** That `foldRight` gives the list of `foldLeft`, and `reduceLeftTo` too; and that
an overriding `size` counts the same elements. cats states these as laws of `Foldable` and `Reducible`, and the owner
confirmed on 2026-12-29 that all folds of one `F` agree, `reduceLeftTo` included. It is an assumption about what the code is given; the bodies counted for a goal `Foldable[F]` include unlawful ones.

**Boundary.** Not read, and left as before: a fold beside an `imap` alone; one beside a member that gives values of `F` at a type no source is taken at
(`one[A](a: A): F[A]`, `mapFilter`, `empty` beside a `map`), for what those hold is not known (`one(a)` holds `a`, but
how often is not said); one beside a value of `F` at a type whose values are not known; `Foldable[List]`, `bifoldLeft`,
an abstract `foldMap` over a `Monoid`, and an `UnorderedFoldable`, which promises no order.

A proof that an abstract type is below a record of `F`'s members (`type TypeClassType <: Foldable[F]` in cats' `Ops`
classes) no longer keeps PB6, PB8 and PB9 from reading the context: a value of the type is read as the record already,
and the proof itself adds nothing.

*Evidence.* `FoldingSpec`. Corpus: 323 estimates of cats, eight of eo and eight of eo 2.1.1 become counts, no exact
count changes and no row becomes `?`; 87 estimates of cats change value and stay estimates. `Foldable.exists` is ω
(`~2` before), `Foldable.get` ωⁿ (`~1`), `sliding2` ε₀ (`~1`), `Reducible.reduceLeftToOption` ε₀ (`~ω`),
`Foldable.compose` ε₀ (`~2.95e20·ε₀`). The proof read moves the `Ops` classes: `Bifunctor.Ops.bimap` is 1 and
`Apply.Ops.ap` ω (`~1` both), and `Applicative.Ops.self` is 0, for its trait gives no `F[A]` without it. eo's
`pickSingletonOrThrow` is 0 (`~1`): an empty value gives no element, and its throw is no value. Some estimates fall:
`NestedReducible.reduceLeftTo` `~ω` to `~1`, and the instances over tuples from `~ε₀` to `~ωⁿ`.

## D63. No law says what a run of a monad or an applicative holds

**Decision** (the owner asked for it on 2026-12-29; v1.md §2). Where the code is given folds or a traversal of a type
parameter `F` and also a monad or an applicative of it, D57, D61 and D62 hold together. No law says how many elements
`flatMap(fa)(f)` or `product(fa, fb)` holds (rule PB10); D64 says what `pure(a)` does.

**Derivation.** By the monad laws a value of `F` is some runs of sources mapped, and by naturality its elements are
those of the runs, mapped. What is left open is the length each run holds, and lengths of different runs say nothing of
each other. Witness, for any lengths `m₁, m₂, …` of at least one: `F[A] = Σₖ A^(mₖ)` with `m₀ = 1`, `pure(a)` the one
element of degree 0. `flatMap(x)(f)`, `x` of degree k with elements `aᵢ`, is `f(a₀)` where k is 0; `x` with each `aᵢ`
replaced by the one element of `f(aᵢ)` where every `f(aᵢ)` has degree 0; and otherwise the first element of `f(a₀)` in
every place of the degree k + the degree of `f(a₀)`. The monad laws hold by these cases, and as a finitary container `F`
has a lawful traversal. There a source `fa` of degree 1 run k times holds `mₖ` elements.

Counts, each pinned in `HoldsSpec`, with `fa: F[A]` unless said:

- `Option[A]`, `Boolean`, `F[A]` and `F[Unit]` are ε₀: an answer of at least two is chosen for each sequence of
  lengths, and no degree bounds how many of them a body reads. Without the monad they are ω, ω, 1 and 1.
- `A` is 0, for `fa` may be empty and then every run of it is, and ε₀ from a `reduceLeftTo`. `F[B]` is 0.
- From an `a: A` alone, `F[A]` is `pure(a)`, 1, with a traversal too.

**Boundary.** As D57, D61 and D62. A member the laws do not define (`combineK`) is left out, a guess, as in D57.

*Evidence.* `HoldsSpec`. Corpus: three estimates of cats, four of eo and four of eo 2.1.1 become counts, no exact count
changes and no row becomes `?`. `ForgetFold.andThen(using FlatMap[F])` is ε₀ (`~1` before). The constructor of eo's
`Composer.direct2forget` is 0 (`~1`): its `from` takes one `B` out of an `F[B]`, which may hold none or many, and the
code there throws unless it holds one. Another 27 estimates of cats go from `~1` to `~ε₀`, among them the 21
`SemigroupalArityFunctions.traverse`. A member two pieces of evidence give is read once beside PB7's laws too, which
keeps `catsDataMonadForIndexedStateT` within the state budget: ε₀ (`~1` before).

## D64. `pure(a)` holds one element

**Decision** (owner ruling 2026-12-29; v1.md §2). Where the code is given folds or a traversal of a type parameter `F`
and a `pure` read by D57's laws, `pure(a)` holds `a`, once.

**Derivation.** By naturality `pure(a)` holds copies of `a`; the ruling sets their number. Its fold is then a term over
`a` and its refill is `pure` again, so neither adds a value. The monad of D63's derivation has it, `m₀` being 1, so the
other counts of PB10 stand. From an `a: A` alone, `Option[A]` is none or `a`, 2, and `A` is 1 (`HoldsSpec.lifted`).
Without the ruling `Option[A]` was `2^ω`, ω, a choice for each length.

**What goes beyond the laws.** This is no law of cats, and some of its instances break it: `pure` of `Tuple2K[F, G, *]`
holds two elements, one from each side, with a `Monad` and a `Foldable`, and `pure` of `Const[C, *]` holds none, with an
`Applicative` and a `Traverse`. Code generic in `F` that asks whether `pure(a)` has one element is counted as if the
answer were always yes.
