# Intermediate power tier in both counting algebras

Status: implemented on `kryptt/omega-power-tier` (issue #39). The deviations from the decided
rules are listed under "Implementation notes"; the output audit is
[omega-power-tier-audit.md](../baselines/omega-power-tier-audit.md).

## Agreed scope

Add one tier between ω and ε₀ to both stored-value estimates and method
implementation counts. Write the tier as `P = ωⁿ`: it represents any finite power
of ω greater than one, without recording or comparing individual exponents.
Thus ω² and ω³ both report P. P is an analysis marker, not a variable exponent.

Preserve coefficients and distribute multiplication over sums. Cover collections
and recursion in this change. These decisions replace the earlier proposal for
sparse per-degree polynomials and a stored-value-only first stage.

The response becomes `aε₀ + bP + cω + d`, ordered lexicographically in that order.
A pair of Strings therefore ranks above `Either[String,String]`: P > 2ω.
This remains structural ordering by convention, not an ordinary cardinal
inequality between these countably infinite spaces.

## Arithmetic design

One additional coefficient field is sufficient. There is no degree map, no
representation of huge exponents, and no per-degree expansion: a count too wide to
materialize reads a tier above it, marked as an upper bound (below, "Decided rules"). Preserve each
algebra's finite precision: Size has exact/capacity/lossy finite estimates; Card
has exact or symbolic Natural expressions. Do not route exact method counts
through the rounded Size carrier.

Share the tier multiplication rules between the carriers, with separate coefficient
operations. The proposed basis multiplication table is:

| × | 1 | ω | P | ε₀ |
| --- | --- | --- | --- | --- |
| 1 | 1 | ω | P | ε₀ |
| ω | ω | P | P | ε₀ |
| P | P | P | P | ε₀ |
| ε₀ | ε₀ | ε₀ | ε₀ | ε₀ |

Extend this table bilinearly: multiply coefficients and add every contribution to
its output tier. In particular `2ω * 3ω = 6P`, `P * ω = P`, and
`(P + ω) * ω = 2P`. Collapsing degree does not mean dropping coefficients.
The ε₀ row is a proposed extension of the existing cap, retaining coefficients
so that distributivity also holds there. Existing finite rounding still limits
algebraic laws on estimated coefficients; test exact and approximate cases apart.

Addition is componentwise. Zero annihilates products, one preserves them, and
zero/one powers retain their current identities. Finite powers use repeated
squaring on the four coordinates; no exponent identity beyond zero, one or
greater-than-one is needed for a unit monomial. Coefficients may still become very
large: retain symbolic computation or honest bounds and existing arithmetic budgets.

The following power rules are proposed consistently for both algebras:

- A positive finite power greater than one of ω gives P; the same power of P gives P.
- An infinite base raised to an infinite exponent reaches ε₀.
- A finite base greater than one raised to an infinite exponent retains the existing
  finite-program convention of ω.
- Mixed sums raised to finite powers use the multiplication table; do not just
  select their highest tier. Powers involving finite bounds must retain their
  uncertainty rather than manufacture exact coefficients.

Keep the function-level eager empty-domain convention separate from arithmetic
`b^0 = 1`. Keep the positional reading of top types, opaque types, Rule B, purity,
closed-world rules and unresolved refusals unchanged.

## Collections and recursive boundaries

Planning assumption: retain the earlier proposed ε₀ cap for genuinely unbounded
degree. The user confirmed these boundaries are in scope; the precise cap rule
still needs its derivation in the counting contract. A finite pair or triple is
P; an arbitrary-length sequence of Strings can require unbounded degree and is
proposed to reach ε₀. Collapsing all finite powers does not by itself decide this
infinite-length boundary.

Derive collection equations from their models: finite sequences, finite subsets,
finite partial functions, and lazy streams. In particular, do not infer finite
Set/Map results solely from the total-function exponential after its approximations.
Preserve `List[Nothing] = 1` and established zero/one cases.

Analyze growth on recursive components before freezing results. The four-coordinate
carrier makes finite multiplication bounded in tier, but cannot alone distinguish
a fixed product from arbitrarily many ω factors: both eventually reach P. Retain
enough solver-local growth information, or analyze the recursive equations, to
justify promotion to ε₀. No exact exponent needs to be exposed or retained in counts.

Distinguish coefficient growth from multiplicative-depth growth. Cover finite-label
cycles, String-labelled cycles, multiple continuations, mutual recursion, lazy
completion and acyclic consumers. A settled Nat remains ω, while `(Nat,Nat)` is P;
a consumer must not collapse just because a child was recursive.

On the method side, `RuleGraph.Live.result` and `throughCycle` currently bypass
arithmetic with `Count.Countable`. Replace blanket saturation with a justified
cycle result and evaluate the surrounding rules using the new algebra. A proved
cycle establishes at least ω, not necessarily a precise structural tier when other
branches are unresolved. Revisit the C11 shortcut: preserve its evidence without
turning a lower bound into an unsupported exact tier; retain a reason when the new
contract cannot determine the result. Keep quotient/free-theorem guards intact.

## Decided rules (2026-12-03)

The owner settled the open points above as follows. These rules replace the "proposed" wording
where the two disagree.

**Recursion and cycles: the limit of the finite unfoldings.** A productive cycle, a stored type's
least fixed point or a method goal's rule-graph cycle, denotes the supremum of its Kleene iterates
`X₀ = 0, Xₙ₊₁ = F(Xₙ)`. The four-coordinate carrier forgets the degree, so the solver tracks one more
number per iterate: its degree, the most `ω` factors any of its terms multiplies, with `P` counted
as at least two. The limit is read from how the iterates grow:

- They stop changing: the last iterate, exact.
- The degree grows without bound: `ε₀`, which is `ω^ω` and above. This covers `List[String]`
  (`1 + ω + ω² + …`), a `String`-labelled tree and `μX. ω + X·X`. So is a function of an infinite
  type into one, `String => String` or `Nat => Nat`: `ωⁿ` is a finite power alone (owner ruling
  2026-12-26).
- The degree settles at `d` while the top coefficient grows: one unit of the tier above `d`. A
  finite top gives `ω` (`μX. 1 + X`, `List[Boolean]`, `μX. 1 + X·X`). An `ω` top gives `P`
  (`μX. 1 + ω + X`, whose values are `ℕ × (1 + ω)`). A `P` or `ε₀` top keeps its tier, since
  `ω·P = P` and `ω·ε₀ = ε₀`.

Iterates rise monotonically and the degree is a max-plus function of the previous degrees. So the
degree vector either repeats, and then it is stable for good, or it gains at least one per
`#variables` steps. The solver therefore iterates until the degrees repeat, or until one passes
`2·(#variables + 1)`, which is unbounded. A settled consumer is computed from its settled
components: `(Nat, Nat)` is `ω·ω = P`. Lazy-type completion (policy B) keeps its normalization to
one unit of the top tier, now with `P` among the tiers.

**C11.** A vouched cycle beside rules that carry reasons proves only "at least ω", so the root is
`?` with those reasons. The C11 conditions stay recorded as evidence. A 2026-12-03 probe on the
eo 1.1.1 core and jsoniter corpora found that C11 decides no row there.

**Stored coefficients are capacity-aware.** Each tier coefficient of `Size` is a `FinitePart`
(exact, capacity or lossy), as the finite part is, and it combines with the same rounding.
`(Int, String)` is `≤2^32·ω`, and `(Boolean, String)` is `2ω`. A coefficient too large to
materialize takes one unit of the tier above it, `c·t` becoming `ω·t`, for the finite and ω
tiers; at `ωⁿ`, where `ω·ωⁿ` is `ωⁿ` again and one unit would be below `c·ωⁿ`, it takes `ε₀`.
A power of a base at `ε₀` is one `ε₀` (owner ruling 2026-12-28, register D55), so none is past the
width there. This extends the rule that turns an
unmaterializable finite into `ω`. Each such result carries a mark (`Size.bounds`, owner rulings
2026-12-21): it is an upper bound, never an exact count, so its infinite tier is no proof of an
infinite count. A row holding one is an estimate (`~ω`, `estimated: an upper bound, …`), or
`?` with estimates off. Every result built from a
marked size is marked; the bound stays true through the monotone operations (sums, products,
powers in the base, powers in the exponent over a base of at least 2, maximum, minimum,
widening and limits), and a use that would read the mark as a lower bound refuses. An unmarked
infinite tier is proof of an infinite count.

**Method coefficients are exact `Natural`s.** A power with a finite exponent is computed by
repeated squaring on the four coordinates. A coefficient past `Natural`'s representation budget
makes the count `?` with the budget's reason, as any exceeded count does. `Natural` has no
subtraction, so no closed form is attempted.

**Method counts above ω.** D2 bounds the expressible implementations by countably many classes.
The tiers order those countable families structurally, by the finite-program reading, so a method
count may now be `P` or `ε₀`. `def f(b: Boolean): Option[Any]` is `(ω + 1)² = P + 2ω + 1`, and `def f(b: Byte): String` is `ω^256`, `P`.
`def f(s: String): String` is `ω^ω = ε₀`: its finite programs are the finite exception
tables plus a default. An output-top argument space gives a result's choices raised to `ω`
(`overUnbounded`). One or no choice stays 1 or 0, a finite number of choices gives `ω`, and an
infinite number gives `ε₀`.

**Delivery.** One branch, `kryptt/omega-power-tier`, with staged commits in this order: the
contract, the algebra, the solvers, the results, then the docs. One PR at the end, with an audit
of every moved count against the eo 1.1.1 core and jsoniter baselines measured at `6c0dce5`.

## Implementation notes

The code differs from the rules above in three places, each for a reason found while building it.

- **The ε₀ threshold counts rises, not the degree.** A group's degree may be large without
  growing: `Int => String` has degree `2^32` on its first lap. So `capacity/Kleene.scala` reads ε₀
  only when the degree rose in more than `2·(|group| + 1)` of the grown rounds, and a steady
  window of that length gives the tier-above limit. The window is per strongly connected group,
  once its upstream has stopped moving, and the limit is read for the whole group at once, so
  evaluation order does not change it (`A = 2S, S = 1 + 2A` gives ω for both).
- **A method coefficient past `Natural`'s budget is a bound, not `?`.** When exact iteration
  raises `Natural.Exceeded`, the same Kleene iteration runs over `Size`, the stored side's
  capacity arithmetic, and the count is exact if every coefficient stayed exact, else the bound
  `≤…`. A cycle with quotients still accepts only an exact ω. `Array[Any]` elements as outputs
  (`ε₀`) are the common case in the corpora.
- **Strict collections are read by tier, not iterated.** `List`, `Vector`, `Seq`, `IndexedSeq`
  and `Array` are `μX. 1 + E·X` read in closed form: 1 over an empty element, ω over a finite
  one, ε₀ over an infinite one. `Set[E]` is `2^E` and `Map[K, V]` is `(1 + V)^K`, both through the
  shared power, with no saturating special case.

## Code impact map

Core paths below are relative to `core/src/main/scala/cardinality/`. Audit entries
may work unchanged after shared operations change, but need source-level regressions.

| Area | Files | Work |
| --- | --- | --- |
| Stored algebra | `capacity/Size.scala`, `capacity/BaseTypes.scala` | Add the power coefficient; update construction, arithmetic, predicates, ordering, rendering and widening. Decide coefficient bounds/lossiness, preserving exact additive coefficients where possible. Base types keep their ω reading. |
| Method algebra | `analysis/inhabitation/Card.scala`, `Natural.scala` | Replace Exact/Omega-only saturation with four-coordinate counts; preserve exact and symbolic finite arithmetic and coefficient budgets. Share tier rules with Size without sharing its rounding. |
| Public method results | `analysis/inhabitation/Inhabitation.scala` | Extend Count, Card-to-Count and reverse conversion, rendering, threshold predicates and summary classification. Do not lose coefficients through Countable or label all new tiers as mathematically uncountable. |
| Method graph | `analysis/inhabitation/RuleGraph.scala`, `GoalSolver.scala`, `Sequences.scala` | Update productive-cycle results, surrounding sums/products/powers, result matching and sequence shortcuts. Preserve productivity, absurdity and quotient safeguards. |
| Closed shapes and builtins | `analysis/inhabitation/ClosedSpaces.scala`, `analysis/BuiltinTypes.scala`, `analysis/StdlibModel.scala` | Both readings gain the tier. Replace nonliteral-to-ω conversion shortcuts with explicit conversion. Derive repeated/collection shapes from elements rather than a fixed omega constant. |
| Top types and receivers | `analysis/resolution/TopTypes.scala`, `compiled/Receivers.scala`, `compiled/Sums.scala` | Audit every Card.Omega match and producer: distinguish intentional base ω from destructive saturation. Preserve innermost-arrow top semantics and Rule B. |
| Stored equations | `compiled/Algebra.scala`, `compiled/Stored.scala` | Audit tuples, class fields, sums, function domains/powers, intersections, Option/Either, Set/Map/PartialFunction, strict sequences and lazy streams. The finite-collection guard currently only notices ε₀. |
| Stored recursion | `compiled/Equations.scala`, `compiled/Systems.scala`, `capacity/Fixpoint.scala`, `capacity/Blocked.scala` | Revise productive-cycle widening/freezing, label products, cycle contribution and the ν completion. Keep termination and preserve settled tiers in consumers. |
| Constructor bridge | `compiled/Constructors.scala`, `compiled/Readings.scala` | Replace exact-Omega-only branches and collection-only saturation assumptions. Agree conversions across algebras while preserving finite precision differences. Constructor top input remains 1; stored top field remains ω. |
| Bounds and aggregation | `compiled/Factories.scala`, `compiled/Bounds.scala`, `capacity/Definition.scala` | Audit products, factory min/max, bound comparisons and settled values. Factories still combine by maximum, not sum. |
| Report and API | `reporting/Report.scala`, `Entry.scala` | Replace fixed-coordinate sorting with shared ordering, preserving unresolved-first/abstract-last/name ties. Update method and definition rendering and summaries. Size cells are already text; no new table column is needed. Assess public case-class/enum source and binary compatibility. |
| Integrations | `plugin/`, `sbt1-plugin/`, `mill-plugin/`, `core-native/` | Audit forwarding and report snapshots in all three plugins. Native shares core sources. No new plugin setting is expected. |
| Contract | `README.md`, `AGENTS.md`, `docs/plans/v1.md`, `docs/site/arithmetic/counting-data.md`, `docs/site/arithmetic/counting-methods.md`, `docs/research/code-cardinality-foundations.md` | Document four tiers in both questions, coefficient multiplication and approximations. Revise D2/C11 implications and recursive/collection derivations; remove outdated three-tier and universal method-saturation claims. |

Reading compiled classes (`tasty/`, `compiled/TastyFrontEnd.scala`) needs no change. Its
fixtures may have changed counts and belong in the output audit.

## Algebra library evaluation

An isolated JMH project ([bench-algebra](../../bench-algebra/REPORT.md)) compared Symja 3.2.0,
Rings 2.5.5, a hand-rolled sparse-map carrier and the existing `Size`/`Natural` baselines on
the two operations the analyzer performs: order comparisons (<, =, >) and the four-coordinate
projection, over a twelve-case corpus of cardinality shapes including ω in the exponent
(`Int => String` is `ω^(2^32)`, `Option[String] => String` is `ω^(1+ω)`, `String => String`
is `ω^ω`). Decision: no CAS dependency.

- Rings handles every finite-degree polynomial in the corpus exactly, then refuses at
  construction the moment the exponent stops being a small constant.
- Symja's `Exponent`/`Coefficient` queries — the only route to compare or project without
  expanding — fail from degree `2^20` (iteration limit) and return unevaluated forms at
  `Int.MaxValue`; at `2^32` and at symbolic exponents a comparison can be answered through
  collapsed degrees (0 vs 1), right or wrong by accident. For the polynomial-exponent cases
  its projection silently returns `-1 P + 1 w + 1` — a negative coefficient, impossible for
  a cardinality. `0^0` evaluates to `Indeterminate` and `ω^ω` stays unevaluated; the
  contract needs values for both.
- Current `Size` gets 0 of 7 corpus comparison signs right (its `mul` collapses `2·ω` to
  `ω`), but it is the only pre-existing backend that answers the ε₀ cases, and correctly:
  its power rules already encode the model's exponent conventions.
- The four-coordinate carrier is implemented in the evaluation itself (`ModelAlgebra`, 92
  lines): the only backend answering all twelve corpus cases exactly per the model — ω and
  ε₀ in the exponent included — and the fastest on both use cases; huge finite powers cost
  logarithmic work and never expand. `Natural` keeps huge finite coefficients compact.
- Both libraries are JVM-only (conflicting with `core-native`) and heavier than four fields.
- Multiplicative-depth growth stays a solver-local counter, not a polynomial representation.

## Implementation sequence

1. Update the agreed counting contract with the tier table, coefficient policies,
   power rules and independently derived collection/cycle rules. Capture baseline
   reports and derive expected changes before changing analyzer code.
2. Add failing algebra tests, implement shared tier operations, then extend Size
   and Card independently. Verify cross-algebra agreement where finite values are
   exact; preserve intentional precision differences.
3. Update both solvers, builtin interpretations, conversions and constructor
   handling. Add source-level tests with the relevant lexical scopes, factory
   accessibility and recursive dependencies.
4. Update public results, sorting, rendering, classifications and integration
   fixtures. Explain every changed report count before accepting snapshots.
5. Complete documentation and run targeted tests followed by repository gates.

## Acceptance cases and validation

These proposed outputs use `P` only as shorthand; reports display `ωⁿ`.

| Stored space or corresponding closed method result space | Result |
| --- | --- |
| `Either[String,String]` | `2ω` |
| `(String,String)` | `P > 2ω` |
| Three String fields | `P`, equal tier to two fields |
| `(Boolean,String)` | `2ω` |
| `(Option[String],Option[String])` | `P + 2ω + 1` |
| `Boolean => String` | `P` |
| `String => Boolean` | `ω` under finite-program convention |
| `String => String` | `ε₀` under proposed aligned power rules |
| `(Nat,Nat)` | `P`, after solving Nat |
| `List[String]` | proposed `ε₀`, subject to unbounded-degree derivation |

Add paired method/definition fixtures, including a parameterless method returning
each closed space. Test sums/products surrounding independent method cycles;
symbolic finite coefficients beside infinite tiers; coefficient bounds/lossiness;
finite versus unbounded repetitions; mutual and lazy recursion; zero/one cases;
top inputs versus stored tops; refusals; deterministic report ordering. Verify
that P*P stays P but addition retains coefficients, and test distributivity on
exact coefficients across all four tiers.

Primary existing suites: `capacity/SizeSpec`, `CounterSpec`, `CardinalitySpec`,
`StoredValueSoundnessSpec`, `StoredFactoriesSpec`, `ArticleCardinalitySpec`;
`compiled/SignatureSpec`, `StoredRecursionSpec`, `ProgramRowsSpec`;
`analysis/inhabitation/InhabitationSpec`, `NaturalSpec`, `SequenceEliminationSpec`,
`ReferenceInhabitantsSpec`; `analysis/ReceiverConstructorsSpec` and the top-type and
capability suites; `reporting/ReportSpec`, `ReportHygieneSpec`; `analysis/EoCaseLedgerSpec`
and the plugins' report snapshots. Add a dedicated Card algebra suite if direct coverage is
missing.

Run `sbt core/testFull`, `sbt plugin/scripted sbt1Plugin/scripted millPlugin/testFull`,
`sbt scalafmtAll scalafixAll`, `sbt coverageAll`, `bash scripts/check-file-metrics.sh`
and the repository CPD gate. Check all changed report rows against derivations.

The extra field is straightforward and substantially simpler than per-degree
polynomials. The cross-cutting work is aligning both algebras and replacing
cycle/collection shortcuts without claiming more precision than the model proves.
