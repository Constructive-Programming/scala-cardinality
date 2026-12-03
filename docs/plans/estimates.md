# Estimates instead of `?`

Status: rulings recorded 2026-12-03; slices below in progress on `kryptt/estimates`.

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
  in its type parameters (`Holder[A]`: `2^32·|A|`) instead of `?`.

This amends AGENTS.md "a wrong number is worse than a `?`": an unmarked number must still be
exact within the model, and `?` stays for what no reading bounds at all. A `~` number is a
measured guess, never a claim; its reason says what would make it exact.

## Mechanism

A refusal site that has a fallback reading records its reason in the row's estimate log and goes
on with the fallback, instead of returning `Uncovered`. A row that logged anything becomes
`Count.Estimated(count, reasons)`, rendered `~` + the count. A site with no fallback still
refuses. Tests pin each fallback with its derivation, as any changed count.

## Inventory and slices (eo 1.1.1 method rows)

| Slice | Refusal | core | jsoniter | Fallback | Kind |
| --- | --- | --- | --- | --- | --- |
| 1 | a type member through a parameter or around the definition (`rc.Out`, `o.X`) | 129 | 0 | one opaque atom per path, as a type parameter | guess |
| 2 | an overridden capability member that may call the measured method (`andThen`, `unit`) | 124 | 0 | count without that self-call channel | lower bound |
| 3 | capability record parts not read (hidden member, abstract type member, no public field, unread fields, no builder at the site) | 47 | 35 | the parts that are read | lower bound / guess |
| 4 | anonymous contextual parameter | 22 | 3 | an ordinary input | guess |
| 5 | sealed families with hidden parameters or local subclasses | 24 | 9 | the visible cases | lower bound |
| 6 | `transparent inline` result | 7 | 4 | the declared result type | upper bound |
| 7 | solver refusals beside a reason-free cycle (higher-order application, unbounded sum elimination, polymorphic binder) | 18 | 0 | the reason-free rules | lower bound |
| 8 | stored-value rows depending on their instantiation | — | — | a formula in the type parameters | exact in `T` |

The remaining refusals (restricted constructors, case binders, match types, unmodelled classes)
stay `?` until a fallback is argued for each.
