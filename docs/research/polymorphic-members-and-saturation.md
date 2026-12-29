# Polymorphic capability members and callable sums

How the method-side count reads a supplied member with its own type parameters, how it eliminates a
supplied callable whose result is a sum or a ground value, and when a productive cycle answers ω
although other producers carry reasons. Register entries:
[D24](code-cardinality-foundations.md#d24-a-polymorphic-capability-member-is-read-up-to-its-free-theorems)
and
[D25](code-cardinality-foundations.md#d25-a-supplied-sum-is-eliminated-once-per-argument-and-path).
Design memo: capabilities.md C8, C10 and C11 (restricted as SYNTHESIS D-capabilities and crosscheck
X3 require; X7 and X8 are answered below). Regressions: `PolymorphicMemberSpec`,
`MappingMembersSpec` (PB6), `SequencingSpec` (PB7), `TraversingSpec` (PB8), `FoldingSpec` (PB9), `HoldsSpec` (PB10), `NeutralSaturationSpec` (fixtures compiled with scalac 3.9.0; the C11 fixture is the crosscheck's
`c11`), `EnvironmentBinderSpec` (PB5; compiled with scalac 3.9.0), and the updated `OpaqueSumForwardingSpec`, `InhabitationSpec`, `GroundTypesSpec`.

## Rules

**PB0 — phantom binders.** A member binder its type never mentions is irrelevant: every
instantiation gives the same monomorphic type — provided one exists. A one-sided bound is always
met, whatever other binders it mentions (`Nothing` below an upper bound, `Any` above a lower one);
a two-sided bound need not be: no `M` has `Int <: M <: String`, and none provably has
`X <: M <: String` for a rigid `X`, so scalac rejects every call of such a member and the
environment has one value fewer than a callable `f` would give. A binder with both bounds is
therefore refused (`polymorphic capability binder: M (bounded)`), never dropped.

**PB1 — Yoneda.** After uncurrying (tuple parameters spread), a binder `M` met only in generators
`Pᵢ → M` (`Pᵢ` free of the member's binders; a bare `M` parameter is `1 → M`) and otherwise only at
positive positions of the rest `G(M) = Rest → Result` (functions, products and sums; any other
constructor mentioning `M` — a rigid application, a sequence, a proof, a package — fails the test)
is the sum of its generators' domains:

    ∀M. (P₁ → M) → … → (Pₖ → M) → G(M)  ≅  G(P₁ + … + Pₖ)

`∀M. (A → M) → S → M ≅ S → A` (a fold is its focus), `∀C. C → C ≅ 1` (a known identity),
`∀M. M → M → M ≅ 1 + 1` (a tag), `∀M. M → Boolean ≅ Boolean` (a constant), and with no generator
`∀C. C ≅ 0`: a supplied member of that type is a value of the empty type, so the environment is
vacuous (count 1), and a goal of it has none (count 0). Unit parameters are dropped afterwards
(`1 → A ≅ A`). The reading is a type isomorphism, so it applies to an input and to a goal alike.

A member's type is read where its level declares it, at the record's arguments: a template alias
`type T = A` is the argument the record gives `A`, never the template's own binder nor a member
binder that shadows `A` (on a `Box[X]`, `trait Box[A] { type T = A; def get[A](t: T): A }` has
`get ≅ ∀A'. X → A'`, the empty type once an `X` exists; scalac types `b.get[String](1)` on a
`Box[Int]`). Two records of one template at two arguments are read each at its own.

**PB2–PB4 — the rest.** A member PB1 does not reduce stays polymorphic (`Shape.Poly`). As a goal,
its binders are fresh rigid atoms. As an input, each producer path is matched against each goal
(first-order matching; the binders are the variables):

- the path mentions none of the member's binders: an ordinary producer (PB0), cased and applied like
  any callable's path (`f[M](a: A): (M => M, Boolean)` has the path `A → Boolean`);
- the match fixes every binder the path mentions: an application at those types, whose count is
  reported only when it is 0 or 1 or nothing takes the result (PB2), and refused above with `polymorphic capability binder: M
  (free-theorem quotient not modelled for C.m)`;
- no match: the path builds nothing for that goal (PB3);
- a binder the match leaves free, or a result eliminated rather than matched (a sum, a ground
  value, a sequence, a package): `polymorphic capability binder: M (not determined by the result of
  C.m)` wherever the path is relevant (PB4). An instantiation the goal fixes at an eliminated type
  keeps the quotient reason.

**PB5 — binders the environment supplies** (owner decision 2026-11). A binder that occurs in an
applied parameter (`get[X, A](fa: F[X, A]): A`, `getOption[X, A](fa: F[X, A]): Option[A]`) is
fixed by the values that parameter can be given. The search builds an applied type only from a
value or a producer, never by a constructor of its own, so those values are the context's applied
values (its fields included), the results of its monomorphic producers (`outer.to(s): F[outer.X,
A]` fixes `X := outer.X`) and, in turn, the results of the instances themselves (`get[A](fa: F[A])`
on `ffb: F[F[B]]` at `A := F[B]` supplies an `F[B]`, at which it applies again). Each distinct
instantiation the matches give is one monomorphic callable joined to the context, cased and applied
like any other (C10 included); binders no applied parameter mentions stay polymorphic in it and are
read by PB2–PB4 at the goal. The member itself then offers nothing further: no reason, and no PB2
boundary for its bare-binder result, since every instantiation of it is enumerated. A member none of
whose applied parameters any value matches is applied at no type and builds nothing
(`ForgetfulApplicative.pure` beside `map`, with no `F` value: 0).

An argument under a type constructor is a key, the name of a type. An atom's key is the type itself,
but a declared type's (`Boolean` in `F[Boolean]`, `(A, B)`, `Option[A]`) holds none of its values.
Where the goal (PB2) or a supplied value (PB5) fixes a binder at such a key and the path takes or
gives a value of the binder (`pure[A](a: A): F[A]` for a goal `F[Boolean]`), the binder is the key
under a type constructor and the type's own shape elsewhere (`Shapes.values`: the type the key was
written as, read at the measured site). So `def f[F[_]](a: Boolean, m: Mk[F]): F[Boolean]` is
2^2 = 4. A key written nowhere (`G[Option[B]]` that `via[A](x: G[Option[A]]): F[A]` asks for at `B`)
is the written type of the same form with its parameters standing for what the key has in their
places, kept only where that type reads back as the key. A top type the values hold is read by its
place in the instance (`pure` at `Any` takes one value, so `F[Any]` is 1), and a sequence of opaque
elements is built there as anywhere (`F[List[A]]` from an `a` is ω). The path is refused where the
instance would read such a sequence (`get` on an `F[List[A]]`: `polymorphic capability binder: A (an
instance reads a sequence of opaque elements, for C.m)`), and where the type's values are not read
or a proof or an intersection takes the binder (`… (a declared type's values are not read from its
key for C.m)`).

The set is open, and the path keeps a refusal, when a producer that can be applied builds a value of
one of those applied types at a type it chooses itself: one of its own binders (`make[X, A](a: A):
F[X, A]`, or `map`'s `F[X, B]` once an `F` value exists) or a witness each call opens afresh.
"Can be applied" is a least fixed point over heads: a head is available once a context value has it
or a producer whose applied parameters are all available builds it (any other parameter counts as
available). The reason is `polymorphic capability binder: X (instantiations not closed: a polymorphic
producer builds an argument of C.m)`; it replaces PB4's and the boundary's reason for that path.

A producer whose applied result names only fixed types, or binders its own applied parameters fix,
chooses no type and opens nothing: `compose[A, B, C](f: F[B, C], g: F[A, B]): F[A, C]`, `up[A](fa:
F[A]): F[A]`, `flatten[A](ffa: F[F[A]]): F[A]`. Its instances are finitely many. `compose` on a `g:
F[A, B]` and an `f: F[B, C]` gives one `F[A, C]`, and on two values of `F[A, A]` every word of them, ω.

**PB6 — mapping members** (register D56; `MappingMembers`). A member `∀X Y. F[X] → (X → Y) → F[Y]`, `F`
rigid, is assumed to map by the identity to the same value. Moving an argument backwards
(`contramap`), several at once (`dimap`, `bimap`) or giving a function (`lift`) is the same. A value is
then a source mapped once:

- each value and producer of the context gives sources, `F°[X]` for `F[X]`;
- one member `F°[X] → (X → Y) → F[Y]` stands for every mapping member of `F`, an `imap` beside a `map`
  included, and a `void` beside one is dropped, being the map to the unit;
- a member that takes an `F[X]` takes a source where it is natural in `X`: `X` is bare in one
  parameter, and what the member takes besides and gives moves with it (`foldMap`, `get`);
- `pure` gives an `F[Y]` at any `Y`, mapped or not, and stays as it is; beside a member that takes a
  source at its own binder it is not read this way.

`f: A => B` beside an `fa: F[A]` gives one `F[B]`, `F[Boolean]` from `fa` is 2, and from an
`F[Boolean]` 4. A context with a member that is not natural (`combineK`) is left as it was, and
PB5 refuses it, but for the members of PB7. If such a member comes later, from a goal's own parameter, the count is refused, or
estimated without the member (`a guess, a member that takes a mapped value at a type it does not keep,
beside one already mapped read as absent`).

**PB7 — monads and applicatives** (register D57; `Sequencing`). `F` rigid, of one argument. A context has
the monad laws for `F` where a member has the type of `flatMap`, `flatten` or `mproduct`, and the
applicative ones where one has that of `product`, `ap`, `ap2` or `map2` and none of those, provided it can
also map: by a `map`, or by `pure` with `ap`, `ap2`, `map2` or `flatMap`. Every such member is then
dropped for one action, with `productL`, `productR`, `void`, `ifA`, `whenA`, `map2Eval` and, under the
monad laws, `flatTap`, and sources are marked as in PB6. `productL`, `productR` and `flatTap` alone give no
laws: each loses what one source gives. A goal `F[Y]` is

- `pure` of a `Y`, where the context has `pure`;
- under the monad laws, a source run first, then the goal again with what it gave bound, or a source run
  last and mapped to a `Y`;
- under the applicative laws, sources run, then a `Y` from what they gave: no source is chosen by it;
- a source that gives nothing, last: `raiseError[A](e: E): F[A]` or `empty[A]: F[A]`. By naturality its
  value at `A` is the one at the empty type, mapped, so what follows it under `flatMap` is it.

Beside a `tailRecM` a monad's goal is also built by any source alone, run for ever. A loop that runs none is
no value.

Each type a source gives is bound once. A source that runs once may run again, so a goal with one has no
implementation or infinitely many, and further values of a type bound change neither. The count reads the
goals the runs lead to as one equation, `T = Σ ends + Σ sources · T^e`: `e` is ω where the source gives
infinitely many values the rest may tell apart, 2 where one more run gives more ways to build a flag, else 1.
So `fa: F[A]` alone gives ω values of `F[A]`, ωⁿ of `F[String]`, and an `F[Boolean]` or `F[String]` ε₀ of
`F[String]`. Where runs can only go on for ever, the goal has one value if each has one source to run, and
else those of `T = 1 + Σ sources · T^e`. Where the context has a sequence, or a callable giving infinitely
many closed values, or flags are infinitely many already, how often a value was given may move the tier: `a
source run again and again beside a call or a sequence of infinitely many values`.

A member the laws do not define (`attempt`, `handleErrorWith`, `get`) leaves
the context to PB6 and PB5. Estimate: where each such member gives an `F`, they are left out (`a guess, a
member the laws of its monad or applicative do not define read as absent: Err.attempt`). One that
joins after the context was read is refused, or left out the same way.

**PB8 — traversals** (register D61; `Traversing`). A member `∀G A B. F[A] → (A → G[B]) → E[G] → G[F[B]]`, `F`
rigid of one argument and `E[G]` a record of members the applicative laws define (PB7), with a `G[Unit]` or not,
is read where its type is closed as the member

`∀A. F[A] → μX. (∀B. [B] → F[B]) + A·X`

the elements of an `F[A]` in order, ended by what puts others in their places. Where `E[G]` has no `pure` there
is at least one element. In a context:

- each value and producer of `F` gives such a sequence, and the traversal is spent on it;
- the mapping members of `F`, `void`, `foldLeft` and `foldRight` are dropped;
- a sequence is split by its length (rule SE), and at length n its end is `∀B. Bⁿ → F[B]`. Two elements settle
  the longer lengths at least: `c(1)` may be 1 where `c(n)` is `nⁿ`;
- a callable called without end gives some values with no element and some with one (`Family`).

A goal `F[B]` is then built from an end and as many `B` (PB2), exactly where nothing takes an `F[B]` again. So
with `fa: F[A]`, `F[A]` is `Π nⁿ`, ω, and `F[Unit]` is 1. A traversal is not read beside a value of `F` at a type
whose values are not known; beside the laws of a monad or an applicative it is PB10's. Estimate: it is
left out of its record, as a member whose result instantiates its binder is, and so is one a goal builds. What
joins a context after it was read, and does not read so, is left out in its turn (`a guess, a value or a law
beside a traversal of its constructor, not read with it`).

**PB9 — folds** (register D62; `Folding`). `F` rigid of one argument, with no traversal and no monad's or
applicative's laws (PB10). A member `∀A B. F[A] → B → ((B, A) → B) → B`, its step in either order, is a natural
`F[A] → List[A]`, and one with `A → B` in place of the first `B` a natural `F[A] → A × List[A]`. All of one `F` are
the same. In a context:

- each value and producer of `F` gives the elements and then a source, `μX. F°[A] + A·X`, one element first
  where a member says there is one;
- the folds are dropped, and sources are mapped as in PB6: by the `map` of `F` where there is one, by
  `∀A. F°[A] → F[A]` where there is none;
- a source in the key of another (`F°[G[A]]`) names a type and holds nothing.

So with `fa: F[A]`, `Option[A]` is `Π (n + 1)`, ω, `F[A]` is 1, and with a `map` too `Π (n + 1)`, the element itself
or one of the n. A context is left as it was where a member gives an `F` at a type no source is taken at
(`one[A](a: A): F[A]`, `mapFilter`), since what such a value holds is not known, where a value's type is not read,
and beside another mapping (`imap` alone).

**PB10 — folds and traversals beside a monad or an applicative** (register D63; `Holds`). `F` rigid of one argument, with
the laws of PB7 and those of PB8 or PB9. The context is PB7's, its run reading what the sources hold, and

- each source `P → F°[X]` gives beside itself `(ω, P) → List[X]`, one list for each way it is run (`X × List[X]` where
  a member says there is an element), which `Family` counts;
- `pure` gives `List[1]`, one length;
- with a traversal each list ends in its refill (PB8), and `pure(y)` is the refill of `pure`'s length at `y, …, y`, so
  `pure` itself is dropped;
- the folds, the traversals and the maps are dropped.

A source then gives infinitely many values the rest may tell apart (`Repeated.many`). So with `fa: F[A]`, `Option[A]`,
`Boolean` and `F[A]` are ε₀, `A` is 0, and with an `a: A` alone `Option[A]` is `2^ω`, ω. The reading stops where PB7's
does; a fold is then left as it was and a traversal left out, as before.

A bounded binder that occurs, any view-bounded one and any with two bounds is
`polymorphic capability binder: M (bounded)`; a higher-kinded one `polymorphic capability binder:
G[_] (higher-kinded)`. A context bound bounds nothing: `[M: C]` is the `using C[M]` clause it stands
for (higher-kinded binders R4), one more parameter of the member's callable, read by PB0–PB4 like
a spelled one. `fold[M: Ord](m: M): M` is `fold[M](m: M)(using Ord[M]): M`; Ord's `(M, M) =>
Boolean` leaves M positive in the rest, so PB1 reduces it to `Ord[1] => 1`: it builds Unit (it read
`(bounded)`; `PolymorphicMemberSpec.contextBound`). In eo the bounds are cats' `Monoid`,
`Applicative` and `Functor`, whose records are recursive: those rows now say so.

**PB2's boundary.** A path whose result is a bare binder `M` can be instantiated at a compound type
whose value is then applied, projected or cased (`run[(B, B)](swap, (b1, b2))._1`), a term no
instantiation at a goal represents (derivation below). With such a member in the context only ω,
which such terms cannot lower, and a context proved absurd, which they cannot make consistent, are
reported; any other count is `polymorphic capability binder: M (instantiations at compound types
not searched for C.m)`. PB5 lifts the boundary for a path whose binders it fixes: the result's
instantiation is then a part of a supplied value's type, never a free choice.

Cats evidence (`Monoid`, `Applicative`) is never reduced by laws, but for the members of PB6 to PB10: it
is a foreign declaration, and a source algebra (`combine: (M, M) → M`) fails PB1's polarity test.

**Deferred inline members.** An abstract `inline` (or `transparent inline`) member — a method or a
value — can be called only from an inline body: scalac rejects the call anywhere else ("Deferred
inline method … cannot be invoked"), and an inline body's expansion calls the override of the
receiver's static type at that call site. So for a target that is not inline the member is no term;
its type only says whether an instance can exist. A type built from nothing (its atoms rigid: a
constant, a tag, `Boolean ⇒ Boolean`) is inhabited however the atoms are chosen, so the member
constrains no instance and is dropped: `def t(c: T): Boolean` with `inline def f[M](x: M): Boolean`
in `T` is 2. Any other type might be empty together with the rest of the environment (`inline def
neg: A => Nothing` beside an `a: A` admits no instance, count 1), which this reading does not decide:
`deferred inline member whose type may be empty: C.m`. For an inline target the member counts as an
abstract `def` does: a capability (owner decision, revising the refusal `deferred inline member
resolved at each expansion: C.m`).

**C10 — callable sums.** For every supplied producer path `p : P̄ → R` with `R` a nonempty sum, a
sequence or a ground type, the solver adds each new neutral `p(t̄)` to the context once per argument tuple and path
(an eliminated neutral leaves a marker, so a branch never cases on it again) and its existing split
— the uniform closed split for a closed result — counts the cases. The closed values are split once
no call is left, the results of the calls with those supplied: `def f[A](s: String, p: A => Boolean,
x: A): Boolean` is a Boolean for each of 2ω inputs, 2^(2ω) = ωⁿ, as with a `Boolean` for `p(x)`.
Splitting `s` first gave (2^2)^ω = ω (corrected 2026-12-28; no corpus row moved). Arguments are the terms of
first-order argument types in constructor form (`ArgumentSpaces`): variables, applications of
producers that are not themselves eliminated, and the products, cases and sequences built from them.
A closed part of an argument is every value of its type, so `p(n)` over an `n: Int` is one function
of the Ints. A sum-valued neutral is never also an answer: that is
the η-case of its split. A path is refused when:

- what its cases bind leads back, through any producer, to its own arguments, and these are
  finitely many before and after its first calls are cased on: `sum elimination over an unbounded
  argument space: p` (so are more than two such first calls at once, each of which at least doubles
  the contexts);
- an argument type has a structural lower bound or may be built by a polymorphic input, or the
  cases are too many to split (`Family.MaxCases`, `NeutralSaturation.MaxCalls`): `sum elimination
  over an argument space not enumerated: p`;
- an argument is higher-order or a package: the existing `Elimination of an opaque … unsupported`.

**C10, infinitely many arguments (`Family`).** An argument type holds infinitely many terms where
some producer takes a term of it to another of it (`step: S => S`), and a sequence of anything
built does. The calls are then one value: a function from ω indices to the result.

- A closed result is a closed value, `|R|^ω`, split as any other: `p: List[A] => Boolean` beside an
  `a: A` is `2^ω = ω` supplies.
- An open result `Σᵢ Yᵢ` is split by the set of cases some call takes. Taken by one call or by
  infinitely many, a case `Yᵢ` gives as many values as wanted, `ω → Yᵢ`, and a closed case gives
  nothing to build with. One case alone is taken in one way, two or more in ω ways, and a case with
  infinitely many closed values in ε₀.

A reason names the callable by the source name of the binding it is read from (`g:h` stays `g:h`),
and by the fields that lead to it when it is a member of a record or a field of a product:
`inner#0` is the first field of `inner`'s record (records are anonymous products, so the member's
own name is not kept). Neutrals are
identified by their structure — the callable, its path index and its argument terms — never by a
rendering of names, so two distinct neutrals never merge however their values are named.

A callable that needs an atom nothing in the context builds is never applied, so it closes no cycle
(`NeutralSaturation.callable`): beside `pick: S => Option[A]`, a `(S, C) => S` with no `C` leaves
`pick`'s arguments finite.

*Superseded 2026-12-03 (issue #39, option 1): a root whose rules carry reasons is `?`, cycle or
not, since the cycle proves only a lower bound once counts may exceed ω. The conditions below stay
recorded as evidence.*

**C11 — ω beside reasons (restricted).** A root whose rules carry reasons is ω when it reaches a
cycle along rules with no reason and no polymorphic instantiation, every child of every such rule
is built by rules with no reason, and at every goal on the way (the cycle included) the empty goal
is not built even when reason-carrying rules are allowed. Eager (resolution-time) reasons never
reach the solver.

## Derivations

*PB0, PB1.* Supplied members are parametric (register D3). For covariant `G`, the Yoneda lemma
(classical, C-6) read in a relationally parametric model gives the isomorphism above: the maps
`m ↦ m[ΣP](inj₁, …, injₖ)` and `m' ↦ ΛN. λḡ. G([ḡ])(m')` are definable and mutually inverse up to
parametricity. A count of implementations compares programs by their behaviour over every supply of
the environment; the isomorphism is a bijection between supplies of `∀M.τ` and of `G(ΣP)` that
preserves every program's behaviour, so the two environments have the same count. As a goal the
same maps carry implementations both ways. Why not instantiate naively: `foldMap(identity)(s)`,
`foldMap(a => foldMap(_ => a)(s))(s)`, … are pairwise distinct terms but one value under
parametricity (`PolymorphicMemberSpec.fold`: naive ω, true 1).

*PB2.* Instantiation is restricted to binders the goal fixes (crosscheck X7's alternative).
Coverage holds for a member none of whose paths ends in a bare binder. A path the solver
instantiates then ends in an application of a rigid constructor (`F[M]`), which no long normal form
eliminates further: every application of it stands at a goal of the solver's graph whose match fixes
its instantiation (any other path is refused by PB4 or mentions no binder), so every long normal
form has its representative among the enumerated derivations. Quotienting by free theorems
only merges terms, so the naive count bounds the true one from above; a found derivation is a real
term, so a naive 0 or 1 is exact (a derivation of the empty type proves the context absurd: 1). A
larger naive count is refused, with one exception. Where nothing in the context takes a value of the
result's constructor `F` (no parameter mentions it, no proof does), `F` may be the generalized
algebraic type whose constructors are the context's producers of it, each keeping its arguments.
That is one of the instantiations a caller may choose, and in it two applications are equal only
where the member and the arguments are, so no free theorem merges them: the naive count is exact
(`PolymorphicMembers.generates`; `lift(b1)`, `lift(b2)` are 2 beside no consumer of `F`).

Coverage fails for a bare-binder result, which a normal form may instantiate at a compound type and
eliminate afterwards: at a pair and project, at a function and apply, at a sum and case. With
`trait Church { def run[M](f: M => M, x: M): M }`, the term `c.run[(B, B)](p => (p._2, p._1), (b1,
b2))._1` is b1 for even numerals and b2 for odd ones. The search never has a goal `(B, B)` (it
builds products field-wise), and no term instantiating `run` at `B` denotes that function: every
`B → B` definable from `b1`, `b2` and `run[B]` is, at a fixed numeral, the identity or a constant,
so `fⁿ(x)` depends only on whether n is 0. So the enumeration misses terms, the naive count is no
bound, and a 0 or 1 found there is not exact; hence PB2's boundary. Two answers survive it: ω, since
missed terms only add to a set that is already infinite, and a context proved absurd, since a found
derivation of the empty type is a real term. (Round 1 claimed coverage for every member; that
lemma was false.)

*PB5.* Coverage: every application of the member in a long normal form has its applied arguments
built, and an applied value is built only by a variable, a field, or a producer's result. When no
applicable producer chooses the type of such a result (the closedness test), each argument's type is
one of the enumerated candidates, so each application is an application of one enumerated instance,
and every binder of the path is fixed — a bare-binder result included, which is why the boundary
does not apply. The candidates are finite: an instance's new applied result is a part of a candidate
(a bare binder's instantiation) or a type the member spells with no binder; a result that spells under
one of the heads a binder its applied parameters do not fix makes that member an opener, which refuses the path. Exactness above
1, unlike PB2: each instance is an ordinary callable of the supplied values, and terms differing in
which instance they apply, or to which values, are counted as distinct, as for any free callable.
Where the head is a rigid type constructor this is a separating supply: the supply picks the
constructor, so a value can carry its components and a token the parametric member reads. The owner
adopted the reading for every applied head (2026-11, "each distinct instantiation is a separate
callable instance"): a concrete type constructor (a supplied or library class, `List[A]`,
`Box[X, A]`) fixes its binders from the supplied values exactly as a rigid one does, and that is
what PB5 implements (owner, 2026-11-06). Binders left to the goal keep PB2's limit.

*C10.* Pure and total, a case commutes with every context, and casing twice on one scrutinee is
redundant (β and η for sums), so every term equals one that cases on each neutral of its context
exactly once, as soon as its arguments exist: the saturated normal forms of focused proof search.
Distinct neutral terms are distinct values for some supply of the free producers, so their cases
combine independently; a case that makes the context absurd is collapsed by the solver's per-node
absurd rule (crosscheck X8: the empty-type part rests on that rule, never on an at-most-two
cutoff). Finiteness is checked, not assumed: the argument enumeration tells infinitely many terms
from finitely many, and the case-to-argument graph refuses a callable that gives itself new
arguments without end.

*C10, infinitely many arguments.* A supply assigns each argument a case, and the count is the
product, over the assignments, of the count beside what their calls give. Write `c(S)` for the count
where the set `S` of cases is taken. An assignment that takes a case finitely often differs from one
that takes it infinitely often only in how many values it gives, and the assignments that take every
case of `S` infinitely often are already as many as all of `S`: the product is `Π_S c(S)^{ways(S)}`,
`ways` 1 for one case and ω (ε₀ over infinitely many closed values) for more. Where the context with
every case has a two-valued model no context here is absurd, so weakening is injective and `c` grows
with `S`: the product is zero exactly where a least `S` has zero, is one exactly where `c` of every
case is one, and is otherwise `c(all)^ω`, which absorbs the finitely many others. Only the least
sets and the whole one are read, for all such callables together. Without that model each `S` is
read. `first[S, A](s: S, step: S => S, test: S => Option[A]): Option[A]`: `c({None}) = 1`,
`c({None, Some}) = ω` (None or one of the values given), so `ω^ω = ε₀` (owner ruling 2026-12-26).
`FamilySpec` compares the solver with the full product over listed systems.

*C11.* Lower bound: the cycle's terms are pairwise distinct terms of every rule along the path, and
each sibling has a real term, so there are infinitely many. They stay distinct: further producers
can merge terms only by making a context absurd (crosscheck X3's `branchAbsurd`) or a sibling empty
(`siblingZero`), and both are excluded at every goal on the way. Upper bound: a program text is
finite (register D2).

## Limits (each stays `?` with the reason given)

- Non-reducible polymorphic members whose naive count exceeds 1 beside a consumer of their result,
  members whose binders neither the goal nor a supplied applied value fixes, members whose applied
  arguments an open producer builds (PB5), members instantiated at a declared type whose values are
  not read, bounded and view-bounded binders (reasons above).
- A higher-kinded member binder no longer refuses the record: it is read as the rigid constructor
  `TypeOperators.rigid` binds (`register D34`), the member's type applying it uninterpreted — the
  way a method's own higher-kinded binder reads. A member whose *result* instantiates its own
  binder refuses (`polymorphic capability binder: G (the result instantiates the binder)`): a
  caller instantiates the binder there, and the solver's terms never search the instantiation. The
  instantiation search over the constructors the environment can witness is the open boundary.
- PB6 reads no context where a member takes a mapped value at a type it does not keep: `combineK`,
  `coflatMap`, an arrow's `compose` beside `dimap`. `imap` alone has no law. PB7 reads none with a
  member its laws do not define (`attempt`, `combineK`). A cats `Apply` or `FlatMap` is read, its
  `map2Eval` over an `Eval` read as its value (D58). A member that has a body
  and restates the others for the caller's `G` (`compose`, `foldM`, `foldMapK`, `traverseVoid`) adds nothing (D60). A
  bounded one (`updated_[A, B >: A]`) keeps its record an estimate, but beside a traversal (D61) or a fold (D62).
- PB8 and PB10 read a traversal of a rigid `F` alone: `Traverse[List]`, `bitraverse` and `traverseFilter` are left out
  of their records. PB9 and PB10 read a fold of a rigid `F` alone: `Foldable[List]`, `bifoldLeft` and an
  `UnorderedFoldable` are not read. Beside an `Alternative` its `combineK` is left out, a guess (PB7).
- A run in an applicative `G` over the elements of infinitely many runs of `F` (`traverse2`) is a lower bound, by
  PB7's own limit on sequences of infinitely many values.
- PB1 does not see through rigid constructors (no functorial action), sequences, proofs or other
  members' binders, and does not uncurry a curried generator (`A => B => M`): those stay PB2–PB4.
- Callable sums over lower-bounded arguments, over arguments a polymorphic input may build, and of a
  callable whose cases give it new arguments without end (reasons above): `p: S => Option[S]` beside
  an `s: S`.
- C11 never fires through a polymorphic instantiation, a reason-carrying rule, or a goal whose
  context may be absurd.
- A context holding a member whose result is a bare binder PB5 does not fix has no finite count,
  even where the true count is 0 (`def zero[A](c: Church): A`).
- A member whose result is a bare binder matches every goal; beside a type constructor it grows the
  goals without end (`trait W[F[_]] { def wrap[A](a: A): F[A]; def unwrap[A](fa: F[A]): A }`: at
  the goal `F[B]`, `unwrap` at `A := F[B]` needs `F[F[B]]`, …), so `cyc[F[_], B](w: W[F], b: B):
  F[B]` (true count 1: `unwrap ∘ wrap` is `∀A. A → A`, the identity) and `W.wrap` (true 0) answer
  `Inhabitation state budget exceeded (256)` rather than the quotient reason.
- A deferred inline member whose type is not built from nothing is refused even when the count
  without it is 0 (`def t3[A](c: T3[A]): A` with `inline def get: A`, true 0).

## References

- Reynolds 1983 \[9\] (**bibliography-verified**) and Wadler 1989 \[37\] (**metadata-verified**):
  parametric uniformity, register D3. The Yoneda lemma (C-6, **classical**); its
  parametric-model form here is a derivation, not a citation.
- Pistone & Tranchini 2021, CSL, DOI 10.4230/LIPIcs.CSL.2021.35 (**metadata-verified**): the abstract
  reports that the Yoneda type isomorphisms induce a rewriting on types that eliminates quantifiers.
  PB1's exact condition and the counting use are not shown there.
- Plotkin & Abadi 1993, TLCA (**metadata-verified**): the abstract reports encodings of data types
  under parametricity. Hasegawa 1994 and Bainbridge, Freyd, Scedrov & Scott 1990
  (**metadata-verified**): background only.
- Urzyczyn 1997, TLCA (**metadata-verified**): the abstract reports that inhabitation is undecidable
  for the polymorphic second-order λ-calculus (C-7, **classical**) — why counts above 1 for
  polymorphic members need an exact reduction. Scala 3 reference *Polymorphic Function Types* \[23\]
  (**inspected**): a binder may be instantiated at a polymorphic function type.
- Wadler 1990, *Recursive types for free!* (unpublished draft; **metadata-verified**): cited for
  the exclusion of algebra premises (`Φ(M) → M`, an initial-algebra encoding) from PB1.
- Scherer 2017, POPL (**metadata-verified**): the abstract reports that βη-equivalence with sums and
  the empty type is decidable and coincides with contextual equivalence. Scherer & Rémy 2015, ICFP
  (**metadata-verified**): the summary reports 0, 1 or ≥ 2 inhabitants decided by saturating
  focused search; for "cut only new sums" background only. Scherer 2016, thesis
  (**metadata-verified**). No source states the per-path elimination or the restricted ω
  conjunction: both are this register's derivations, backed by the executable regressions.
- Espírito Santo, Matthes & Pinto 2021, TYPES 2020, DOI 10.4230/LIPIcs.TYPES.2020.4
  (**metadata-verified**): the summary reports finiteness of focused inhabitants decidable with
  disjunction. David & Zaionc 2009 (**metadata-verified**): background for counting normal proofs.
