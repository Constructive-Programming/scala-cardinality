# Atomic equality and subtyping evidence

The executable contract is `EvidenceTransportCardinalitySpec`. The frontend recognizes both
infix and prefix spellings of Scala's `=:=` and `<:<`, subject to its existing name-resolution
and environment-completeness checks.

## Derivation

In the pure, total model, a Scala equality witness is a proof and its application transports
the same value. It is not an arbitrary `A => B`. In particular, applying `A =:= A` repeatedly
cannot distinguish any new implementations. Witnesses themselves have one observable proof
value in this model: effects, reflection, identity tests, unsafe casts, and user-defined
counterfeit witnesses are excluded.

An **available** `A =:= B` restricts admissible instantiations to ones where those types agree.
Only within that environment, the counter canonicalizes their free-atom identities. It rewrites
product and arrow shapes using that equality, while retaining each term binding's provenance.
Thus `x: A`, `y: B`, `ev: A =:= B` provide two choices for `B`, not one and not an infinite
family. Multiple witnesses do not provide multiple copies of either input.

An available atomic `A <:< B` adds a directed view of an existing `A` value as `B`, retaining
the original provenance. The counter closes these views transitively. It does not identify
the binders or grant a reverse coercion. Cycles of evidence transport preserve the original
value rather than generating a productive opaque-callable cycle.

Reflexive atomic proofs are constructible without an input witness. Proven proofs, including
supplied equality, reflexivity and transitive subtype paths, normalize to the terminal shape
when counting results or constructor fields. This erases proof choices, not the data fields
alongside them.

## Supported fragment and limits

- Endpoints must resolve to free atoms or rigid applications (`F[A]`, keyed nominally — see
  [higher-kinded binders](higher-kinded-binders.md)). Structural representation equality does not
  prove nominal Scala type equality: two case classes can have identical product shapes. Therefore
  dependent and unresolved endpoints of written evidence remain `?`. A binder's bound to a closed
  structural type is the one structural proof, read as an elimination-only view or a construction.
- A proof between two **ground** types, which name classes and nothing else, is decided by their
  declarations: `List[Int] <:< Seq[Any]` holds and carries nothing, `Throwable <:< Unit` and
  `Int =:= Long` have no value. A class's own parameter is the type the class is named with, so
  `catchNonFatal(a)(ev: Throwable <:< E)` of a `MonadError[Option, Unit]` is never called. A side
  that is an opaque type, a path or a wildcard is not ground.
- A **declared type** beside a type parameter without bounds is read by its key, its name over its
  arguments' keys. `Throwable <:< Throwable` holds of itself and carries nothing. A supplied
  `A <:< Option[B]` or `Throwable <:< E` is the bound it states, over the values the key names; two
  different bounds of one type remain `?`.
- A proof **asked for** is judged where it is needed. A function the goal builds is handed its
  proofs: building a `MonadError[F, E]`, the body of `catchNonFatal(a)(ev: Throwable <:< E)` reads
  `ev`, and no other member does. A proof the context does not hold has no value where none can be
  composed. A proof is a chain of the available ones, so there is none when the types above its left
  side, or those below its right side, are all type parameters without a structural bound: every
  step from them is known. An equality needs a chain each way. So `catchNonFatal` is never called for
  an E the body does not choose, `EE <: E` in scope included. Otherwise the proof remains `?`: a
  declared type at both ends of a chain (`Other <:< E` in scope, `Tag <:< E` asked for, where `Tag`
  may be an `Other`), an intersection or `Nothing` on a side, or a proof held in what a key names.
- Equality is propagated through the supported shape algebra, including arrows. An ordinary
  opaque callable remains opaque; equality evidence does not make it an identity function.
- Nonreflexive subtype evidence supports atomic values and products only. Sums, callables,
  variance/lifting and higher-order interactions remain `?`, even when an obvious coercion
  could be written. This prevents the solver from silently omitting additional coercion paths.
- A proof under a sum, returned by a callable or handed by one to its argument is not an available
  assumption, and a context that holds one remains `?`. The counter does not merge
  two type binders merely because their evidence type appears in the result.
- Without any evidence, distinct binders remain independent; `x: A` alone supplies no `B`.
  Scope discovery and accessibility still precede the evidence rules.

The fragment extends the repository's parametricity/provenance contract, not its stored-value
estimates. It does not claim to solve the eo relationships `S =:= F[A]` or
`Tuple.Union[T] <:< A`: resolving those endpoints and supporting their structural transports
requires separate proofs and frontend rules.
