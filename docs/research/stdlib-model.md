# The standard-library model, sequences and absent declarations


The method side reads library declarations the sources do not supply through one small table,
`StdlibModel` (`stdlib-model/1`: Scala 3.9.0's library API on 2.13 collections, so `Seq` is
`immutable.Seq`). Each entry is keyed by its fully qualified name and read one way. A name the
table does not hold, and no source declares, is reported as absent information — never guessed at.
This page states the readings, the sequence-elimination rule they need, where the table answers,
and what stays `?`. Executable: `StdlibModelSpec`, `SequencesSpec`, `SequenceEliminationSpec`,
`RepeatedParameterFragmentSpec`.

## Singleton terms

The table also holds the library's two parameterless root-imported **terms**, `scala.None` and
`scala.Nil`, keyed by both spellings (`None`, `scala.None`, `Nil`, `scala.Nil`). The rule is
Scala's own singleton-type rule, not a model choice: a stable identifier's type `p.type` has the
one value `p` (draft specification ch. 3), so a goal of it has exactly one implementation — the
one returning `p` — and a `p.type` input carries exactly one value. The table's entries give the
two objects a canonical identity, so `None.type` and `scala.None.type` are the same value.

The same terminal reading answers a `p.type` whose path resolves to nothing this reading knows
(`SingletonIntersections.module`): the sources typecheck, so the written `p.type` is a stable path
of some term — of an unsupplied dependency, a top-level value, an enum case — and that term is the
type's one value whatever it is. The two cases differ only in identity: a table term is the same
value everywhere, an opaque path is its own spelling's. What stays refused is everything the
singleton rule itself refuses, unchanged: a `var`'s path (E083), a forward reference, a path not
an enclosing capture, and a source module the use site may not reach — the reading there needs the
module's member environment, not just its existence. A call's singleton *result* keeps its own
rule: an object's singleton widens to itself, anything else to a type this reading does not
compute (`InferredResults`), so a method's result of `E.A.type` stays refused while a *declared*
goal of `E.A.type` is 1.

## Readings

| Reading | Entries | Shape |
|---|---|---|
| product | `Tuple1`…`Tuple22` (≡ tuple syntax), `EmptyTuple`, `Some[A]` ≡ `A`, `Left[A, B]` ≡ `A`, `Right[A, B]` ≡ `B`, `Success[T]` ≡ `T`, `Failure[T]` ≡ `Throwable`, `FiniteDuration` and `Deadline` = `Long × 7` (a length and one of the seven units), `NamedTuple.NamedTuple[N, V]` ≡ `V` | `Product` |
| sum | `Option[A]` = `1 + A`, `Either[L, R]` = `L + R`, `Try[T]` = `Throwable + T`, `Duration` = `3 + Long × 7` | `Sum` |
| function | `Function0`…`Function22` ≡ the arrow they spell | `Function` |
| finite sequence | `List`, `Vector`, `IndexedSeq`, `Seq`, `immutable.ArraySeq`, `Array[E]`; the single-pass `Iterator`, `IterableOnce`, `java.util.Iterator` (reading is no effect, v1.md §2) | `Repeated(E)` |
| byte sequence | `java.nio.ByteBuffer`, `java.io.{InputStream, DataInputStream}`: the bytes they yield (single-pass, as above) | `Repeated(Byte)` |
| partial function | `PartialFunction[A, B]` = `A => 1 + B`: where it is not defined it gives nothing, so `isDefinedAt` and `apply` are one function, as the stored side counts it (`(1 + B)^A`) | `Function` of a `Sum` |
| one member | `Ordering[T]`, `java.util.Comparator[T]` = `(T, T) => Int`; `Equiv[T]` = `(T, T) => Boolean`; `hashing.Hashing[T]`, `java.lang.Comparable[T]` = `T => Int`; `java.util.concurrent.Callable[V]` = `() => V`: the rest of what they declare agrees with that member (register D47) | `Function` |
| computed value | `cats.Eval[A]` ≡ `A`, read by its name though of another library: when its value is computed is no observation (register D58) | the argument's |
| collection with an element | cats' `NonEmptySeq`, `NonEmptyVector`, `NonEmptyChain`, `NonEmptyLazyList` = `E × Σₙ Eⁿ`; `NonEmptySet`, `NonEmptyMap` = the finite subset or partial function less the empty one (register D59) | `Product(E, Repeated(E))`; `Entries` that is `filled` |
| finite map, finite set | `Map[K, V]`, `Set[E]` under lawful key equality (v1.md §2): the finite partial function or finite subset, read over closed arguments as the function it tabulates, a top among the keys taking the container's place (top-types-unions.md Rule P); over an open argument, refused | `Function(K, 1 + V)`, `Function(E, 2)`; refused: `<fqn> over an open type is not read (…)` |
| same value space, other name | `scala.collection.{Seq, IndexedSeq, Iterable}`, `immutable.Iterable`, `collection.LinearSeq`, `immutable.{LinearSeq, LazyList, Stream, Queue}`, `mutable.{Seq, IndexedSeq, Iterable, Buffer, ArrayBuffer, ListBuffer, Queue, Stack, ArrayDeque}`, `java.lang.Iterable`, `java.util.{Collection, List, ArrayList, LinkedList, Vector, Queue, Deque, ArrayDeque}`, `java.util.stream.Stream` (sequences); `collection.{Map, SortedMap}`, `immutable.{HashMap, ListMap, SeqMap, VectorMap, SortedMap, TreeMap}`, `mutable.{Map, HashMap, LinkedHashMap, SortedMap, TreeMap}`, `concurrent.{Map, TrieMap}`, `java.util.{Map, HashMap, LinkedHashMap, SortedMap, TreeMap}`, `java.util.concurrent.{ConcurrentMap, ConcurrentHashMap}` (maps); `collection.{Set, SortedSet}`, `immutable.{HashSet, ListSet, SortedSet, TreeSet}`, `mutable.{Set, HashSet, LinkedHashSet, SortedSet, TreeSet}`, `java.util.{Set, HashSet, LinkedHashSet, SortedSet, TreeSet}` (sets); the three `BitSet`s (a set of the 2^31 integers that are not negative); `java.lang.{Boolean, Byte, Short, Character, Integer, Long, Float, Double}` (their scalars); `java.util.Optional` (`Option`); `java.util.function.Function` (`Function1`) — mutability is a `var` read as a `val`, order and representation are not observed | the modelled type's shape, under its own name as a rigid constructor's argument |
| type constructor | any of the above unapplied: in a higher-kinded position (`Box[Either]`) an operator of the higher-kinded reading, applied where it is read; read as a proper type (no Scala program) | operator ([higher-kinded binders](higher-kinded-binders.md) R3); refused: `higher-kinded argument: scala.util.Either (type constructor [L, R] =>> L + R, needs higher-kinded instantiation)` |
| excluded (final) | `WeakReference`, `ReferenceQueue`; `scala.quoted.{Quotes, Expr, Type, …}`; `scala.reflect.{ClassTag, Manifest, TypeTest, Typeable}`, `scala.deriving.Mirror{, .Product, .Sum, .Singleton, .Of, .ProductOf, .SumOf}` (type-revealing evidence, [syntax-features.md](syntax-features.md)) | refused: `outside the counting model: <fqn> (<why>)` |
| transparent, open | the throwables (`Throwable` … `NumberFormatException`, `java.util.NoSuchElementException`): built from any message, observed through `getMessage`, `getLocalizedMessage`, `getCause` ([code without side effects](pure-code.md), register D26) | `Ground(<fqn>, ω)` |
| transparent | `BigInt`, `BigDecimal`, `java.math.{BigInteger, BigDecimal}`, `Symbol`, `java.io.File`, `java.net.URI`, `java.nio.file.Path`: each value is what its text says; `java.util.UUID`, its 128 bits | `Ground(<fqn>, ω)`, `Ground(<fqn>, 2^128)` |
| unmodelled, open | `Product`, `Equals`, `CharSequence` | refused: `open stdlib type with unmodelled members: <fqn>` |

**Products and sums.** `TupleN`, `Some`, `Left` and `Right` are `final case class`es with a public
total constructor and public fields, so their values are exactly the products of their fields;
`Left`'s second parameter is phantom. `NamedTuple` is an opaque alias of its value tuple with
total conversions both ways (SIP-58), so it holds the values `V` holds. These are the sum
and product rules of [type-arithmetic.md](../type-arithmetic.md) §2 applied to declarations whose
representation the language fixes. Every spelling of one entry is one key —
`Tuple2[X, A]`, `scala.Tuple2[X, A]` and `(X, A)` in override identity, `Either` and
`scala.util.Either` in evidence identity, `List` and `scala.collection.immutable.List` as the
argument of a rigid constructor ([higher-kinded binders](higher-kinded-binders.md) R2) — so the
reviewed `Accessor.tupleAccessor.get = 1` keeps its value.

**Sequences.** A strict list is the least fixed point `μX. 1 + E × X ≅ Σₙ Eⁿ`
([type-arithmetic.md](../type-arithmetic.md) §4, §8; register D4). A pure, total program observes a
`Vector`, an `IndexedSeq`, an `ArraySeq` or an `Array` only by its length and its elements by
position — identity and mutation are outside the contract — so one `Repeated` shape loses nothing.
Introduction is Nil/Cons (in the solver already). An `Array` is built only with its element's
`ClassTag` (`new Array[E](0)`, `Array.empty[E]`, `Array(e)`), which Scala 3.9.0 synthesizes for
every element type but a type parameter, an abstract type member, or a singleton whose widened type
is one (`x.type` for `x: A`: E172 for all three spellings). `Nothing`, `Null`, an empty sealed
trait, an opaque type, `Box[A]`, an object's singleton and `x.type` for `x: String` or `x: Box[A]`
build one with `new Array[E](0)`; `F[A]` with `Array.empty[F[A]]` or `Array(x)` (fixtures — `new
Array[F[A]](0)` crashes the 3.9.0 back end, which changes nothing here). So `Array[A]` and
`Array[x.type]` for `x: A` are refused (`Array of an abstract element type is not read: scala.Array
(building one needs ClassTag evidence, and the reading has no polarity)` — an input array needs no
`ClassTag`, but the reading does not tell inputs from goals), `Array[Box[A]]` is a sequence like any
other, and an array of an empty type is only the empty one. `scala.Seq` admits a `LazyList`: as a
goal an infinite sequence needs an element, and with one the finite sequences already give ω; as an
input, a total program inspects a finite prefix and its length tests (`lengthCompare`), so two
programs that agree on every finite sequence agree on infinite ones too (continuity): counting over
finite inputs is exact. The single-pass `Iterator` and `IterableOnce` are read the same way:
reading one is an effect, which the model excludes, so a total program observes the sequence it
yields as it would a replayable one; a `ByteBuffer` or an `InputStream` is the sequence of its
bytes (a buffer's position and capacity are more state of the same countable value).

**Finite maps and sets.** Under the lawful-equality assumption (v1.md §2) a `Map[K, V]` is its
abstract value, a finite partial function `K ⇀ V`, and a `Set[E]` a finite subset of `E`: iteration
order and the hash structure are not observed. Over closed arguments
([ground-scalar-types.md](ground-scalar-types.md)) the value space is `(|V| + 1)^|K|` and `2^|E|`
for a finite key, and ω for an infinite one (countably many finite maps; the empty one alone when
`V` is empty) — exactly the closed space of the function it tabulates, `K => 1 + V` and
`E => Boolean`, whose power saturates at ω over an infinite domain (register D2). So the model
reads it as that function, and the solver splits a supplied one and builds a goal of one like any
closed value; a rigid constructor's argument keeps the `Map` / `Set` key (`F[Set[Int]]` is not
`F[List[Int]]`). Over an open argument (`Set[A]`) it is refused: the keys are compared by an
equality no parametric program has. With estimates on, one a body builds is
one optional value for each key it can make, one it is given ranges from the one entry it may hold to
the list of its entries, and the count is exact where the two agree ([estimates.md](../plans/estimates.md)). A top type among the keys takes the container's place
([top-types-unions.md](top-types-unions.md) Rule P): one value in a parameter's `Set[Any]`, whose
size the type does not fix (2 sets), ω in a result's (2^ω).

**Closed sequences are transparent data.** A sequence of closed elements (`Array[Byte]`,
`List[Int]`, `Array[Any]` — `Any` is `1` on the method side, register D12) is a closed value like
any other ([ground-scalar-types.md](ground-scalar-types.md)): the solver splits it, and a goal of
one is ω by its lengths (`zigZagInt(n: Int): Array[Byte]`). An infinite closed input makes a
function space ω, never beyond (register D2).

## Rule SE: eliminating a supplied sequence by length

A sequence of opaque elements is split by its length wherever the solver meets one: a parameter, a
field, a capture, a vararg, a case of a sum, a callable's result, a parameter of a function the goal
builds. With `c(n)` the solver's count with `n` fresh elements in its place, and `r` the number of
types only some case of an element or of a callable's result gives (at least 1):

- `c(0) = 0` → **0**: the empty sequence is an input with no answer;
- `c(r) ≥ 2` → **`c(r)^ω`** in the tiers' arithmetic (ω for a finite `c(r)`, ε₀ for an infinite one);
- `c(r) = 1` → **`c(0) · … · c(r - 1)`**, a finite count where those are;
- `r` past 3, or not known (a case gives a type of a polymorphic member's own): 0 and ε₀ stand,
  anything else is `?` (`sequence elimination: …`), or a lower bound with estimates on.

*Derivation.* `Seq[E] ≅ Σₙ Eⁿ`, and a function out of a sum is a product of functions
(type-arithmetic.md §7: for `List` the shapes are lengths), so an implementation is a family `(fₙ)`,
`fₙ` an inhabitant of the environment with `n` elements, selected by a total length test and
positional patterns: `Πₙ c(n)`. (1) The empty input is admissible, so `c(0) = 0` leaves no total
family — which is why the fields of a receiver no public constructor builds are what its factories
build (register D42), and `NonEmpty.of(a, rest*)` never builds `Nil`: its type parameter leaves its
space not compared, so the row stays refused. (2) Weakening carries existence to every length: an
inhabitant at length 0 is one at every length that ignores the elements. Distinctness needs more: two
inhabitants told apart at a length `n ≥ 1` stay apart at `n + 1`, because the valuation extends by
repeating an element. So every length from `r` on has two choices, and the length is closed data of
size ω, which says nothing else: the choices count as over a closed list, and the finitely many
shorter lengths are absorbed. (3) One element gives every type an element can give, unless some case
gives different ones: `Either[B, C]` asks for two. With `r` elements every type has its giver, and a
term that uses more still uses its elements when those that give one type are taken to be one, so a
second answer at a longer length would show at `r`.

*Why not `c(0) ≥ 2`.* Weakening does not preserve distinctness through the empty type: a new
element can make the context absurd and merge every answer. `def f[A](n: A => Nothing, xs: A*):
Boolean` has `c(0) = 2` but `c(1) = 1`, and only the empty sequence can be passed, so its count is
2, never ω. With a branch that survives (`y: Either[A => Nothing, Unit]`), that branch is ω and the
count `2 · ω`.
That an absurd element merges the answers is this page's own derivation, pinned by `varAbsurd`.
Related work: Scherer & Rémy 2015 report that the simply typed λ-calculus with sums has 0, 1 or ≥ 2
inhabitants under βη, decided by saturating focused search; Scherer 2017 reports that
βη-equivalence with sums and the empty type is decidable and coincides with contextual
equivalence (both **Metadata-verified**).

A singleton alias of a value is that value (`q: p.type` beside `p: (List[B], A)` holds no second
`A`): the sequences under it are the referent's own, eliminated once.

## Where the table answers

Scala's root imports — `java.lang.*`, `scala.*`, `Predef.*` — have the lowest precedence of all
bindings (Scala 3 draft specification ch. 2, **Inspected (full text)**: they "are taken as lowest
precedence, so that they are always shadowed by user code"). So the table answers only after every
source declaration, named import, enclosing package and wildcard, under these spellings: the
simple names the root imports bind (`Map` and `Set` through `Predef`, `IllegalStateException`
through `java.lang`, `NoSuchElementException` as `java.util`'s), `scala.`-qualified ones, fully
qualified ones, and named imports of a model path (`import java.util.List` reads the open
`java.util.List`, never a Scala sequence).

**Wildcard refusal.** A wildcard import of a namespace the sources do not supply may declare any
name — but under the never-shadowed assumption (v1.md §2) it declares none the root imports bind:
`Int`, `String`, `Option`, `Map` and every other builtin or model spelling keep their reading under
`import lib.*`, an unsupplied parent or self type, or a package clause no supplied unit declares
members of. What still rebinds one is a declaration a channel reaches (a supplied member, an enum
case, an export selector, a listed namespace's member such as `quotes.reflect.Singleton`). A
wildcard into the standard library or the JDK (`scala.*`, `java.*`, `javax.*`, a `scala`
subpackage spelled relative to the root import) binds the root names its package declares by
their full rooted names: `ListedNamespaces` lists, for every JDK 25 `java.*` / `javax.*` package
and every scala-library 3.9.0 package, the types whose simple name the root imports bind to
another declaration (47 in 21 packages: `java.util` `List`, `Map`, `Set`, `Iterator`, `Vector`,
`Enumeration`; `java.lang` its boxed scalars, `Iterable`, `StringBuilder`; `scala.collection` and
`mutable` `Seq`, `IndexedSeq`, `Map`, `Set`, `Iterable`; `java.awt.List`, `java.sql.Array`, …).
`import java.util.*` makes `List` mean `java.util.List`, which the model reads as a sequence under
its own name; a rooted name the model does not read is its rooted declaration, read like any
supplied class through the dependency stubs (`java.awt.List` from `java.desktop`'s rendered
stubs), and `declaration not supplied: java.awt.List (wildcard import)` only when no stub
declares it. A step the reading cannot follow (`… not resolved`)
rebinds nothing. A relative
spelling through a root import (`util.Either`, `Predef.String`) is the builtin too: no top-level
package outside the sources is assumed to outrank it.

A `scala.Dynamic` parent is registered in the same table as a marker that declares no member
a count reads: the structural calls its subclasses enable (`selectDynamic`, `applyDynamic`, …)
are compile-time-generated members outside the model, and a run over sources that use them logs a
notice saying so — the assumption is that no counted implementation calls a structural member. — `import java.util.*` brings `java.util.List` over `scala.List`, read by that rooted name.
A `_root_`-anchored path is exempt. One table,
`ListedNamespaces`, which the stored-value estimate reads too, lists the stdlib namespaces whose
wildcards both readings know, with what each declares: `scala.quoted.*` (the types `Expr`,
`ExprMap`, `FromExpr`, `Quotes`, `ToExpr`, `Type`; the terms `Expr`, `Exprs`, `FromExpr`,
`ToExpr`, `Type`, `Varargs`, `quotes`, `runtime`), `scala.jdk.CollectionConverters.*` (its twenty
conversion classes, each with the implicit conversion of its name) and `quotes.reflect.*` (members
not listed) — scala-library 3.9.0 class files, read with `javap` and the jar's entries, and for
`quotes.reflect` the TASTy of `scala.quoted.Quotes` (its type members are abstract, which `javap`
cannot show). The same listing covers the dependency namespaces the analyzed corpora's wildcards
open, taken from their artifacts: cats-core 2.13.0's syntax objects (`cats.syntax.functor`,
`either`, `flatMap`, `coflatMap`, `applicative` — the ops converters their sources declare, the
syntax traits and their `To*Ops` parents carrying no type members) and its instances object
(`cats.instances.function` — its given methods), and the `kyo` package of kyo 1.0.0-RC7 (its
classes, traits, objects, top-level definitions and aliases, across the artifacts the corpus
pulls, from the sources jars and the entries). None declares a root spelling, so the 283 rows the
blanket doubt had stopped — `builtin name Unit may be shadowed …: cats.syntax.functor` and kin —
read the names behind it (`register D33`). A namespace no source supplies and no listing covers
(`hearth.fp.instances`, whose package object's surface the entries cannot complete) keeps the
blanket refusal. None of them declares one of the 93 root spellings the analyzer reads through the
model — the stdlib namespaces checked with Scala 3.9.0 fixtures (under each, `summon[N[…] =:=
_root_.<fqn>[…]]` compiles for all 93), the dependencies from their sources' declarations.
`quotes.reflect` does declare two names the root imports bind: of its 323 type members, `Singleton`
and `Symbol` are the only ones a `scala.*`, `scala.Predef` or `java.lang.*` type also spells (scalac
compiles `summon[Symbol =:= quotes.reflect.Symbol]` there), so the table records both as reflect's,
and the `Singleton` marker of a singleton intersection is not read under it (below). None declares
a term `scala` or `java`.

**Listed and unsupplied wildcards against the sources' names.** Scala 3 ranks the bindings of a
name (Scala 3 draft specification ch. 2, **Inspected (full text)**; register D11): a definition of
the reading file (or an inherited or exported member) > an explicit import > a wildcard import > a
package member of another file > the root imports and root packages, an inner binding shadowing
outer ones of the same or lower rank. So a wildcard outranks a package member of another file and
a root package, and an inner wildcard outranks an outer one. A wildcard of a listed namespace binds
exactly what the table lists: under `import scala.quoted.*`, `Expr` is the library's excluded
`scala.quoted.Expr` even where another file of the package declares an `Expr` (Scala 3.9.0
fixture: that `Expr`'s field is not a member there), and a name it does not declare is still the
package's. A wildcard over a namespace the sources do not supply — or one whose members the table
does not list, `quotes.reflect` — may bind any name, so the method side reads none it may bind
(the stored side already did, [stored-value names](stored-value-names.md)):

- a type name the reading would otherwise take from another file's package member or from an
  outer scope's wildcard: `unresolved type: Fst (may be imported by cats.syntax.functor.*)`;
- a path's first name — `compose` in a later `import compose.*`, `q` in `import q.Two` or in the
  type `q.Two` — which would otherwise be a package or object of another file or a root package:
  `unresolved type: Fst (may be imported by compose.*: compose may be imported by
  cats.instances.function.*)`, `unresolved type: Two (imported from q.Two, q may be imported by
  zzz.*)`, `unresolved type: q.Two (q may be imported by zzz.*)`. A wildcard whose own prefix is in
  doubt passes that doubt on, as the stored side words it.

What keeps its reading: a definition of the reading file (in its scope or an outer one, or in
another block of the same package in that file — a definition of the compilation unit, Scala 3.9.0
fixture `probes/review-A7/r9`), an inherited member, an explicit import, a wildcard of the same
scope over a supplied namespace that binds the name, and a `_root_` path. Scala rejects (E049) a
reference that one of them and an inner or same-scope wildcard both bind, so where the program
compiles the
wildcard does not bind it — a fact about the reference, not the whole-program argument that a
rebinding would not typecheck elsewhere, which no rule adopts. A name the sources do not declare is
left to the root imports' reading, which no unsupplied wildcard rebinds — a wildcard whose prefix's
first name is itself in doubt included (`import zzz.{Boolean as _, *}; import compose.*` keeps
`scala.Boolean`, though scalac binds `zzz.compose.Boolean` when it exists, fixtures r8 and r5: the
never-shadowed assumption). So does the `Singleton` marker of `O.type & Singleton`: it is
`scala.Singleton` unless the lookup finds a declaration of the name (under `quotes.reflect.*` it is
reflect's own; under `import zzz.*` a `zzz.Singleton = Nothing` is assumed away).

The same reading covers every clause that may bind a name besides a wildcard over a path:

- a `given` selector (`import zzz.given`, `import zzz.{given T}`) binds the given instances of its
  prefix — terms of any name, no type: over a namespace no source supplies it may bind a path's
  first name (`unresolved type: C (may be imported by compose.*: compose may be imported by
  zzz.given)`, fixture r11); over a supplied one it binds that namespace's given or implicit
  members by name, values a path through which is not followed;
- an importer whose prefix is no path (`import Outer.this.o.*`, `import Outer.this.o.Two`) binds
  members of a value: its wildcard may bind any name (`unresolved type: Two (may be imported by
  Outer.this.o.*)`) and its selectors bind theirs to members not followed (`path through a value not
  followed: Outer.this.o`), fixture r12;
- a supplied wildcard binds what its namespace holds, a value (`import Lib.*` binds `val
  Lib.compose`: `path through a value not followed: compose`, fixture r15) and an enum
  companion's class cases (`import E.*` binds `E.A`, read as its fields, fixture
  r16) included; a singleton case (`case B`, `case D extends E`) is a value, no type.

A path's first name is a term, so a clause over a supplied namespace binds it to a term member
the clause imports (`TermMembers`; Scala 3 reference, given imports, and the fixtures
`probes/review-A7/round2/*`, `probes/a7fix2/spec`): a wildcard binds every accessible member but a
given, a `given` selector the given and implicit ones, and neither binds a private member outside
where it is accessible. The members are the namespace's own definitions — a package's
subpackages among them, never a type or a class of the name (`import Lib.*` with `class two`
leaves `two.C` the package `p.two`'s) —, the aliases its export clauses define (followed into
the supplied namespace a named or wildcard export forwards), and what an object's or a package
object's parents pass on (`object Lib extends Base`: Base's object `two` is read, its value
`compose` is not followed; a parent outside the sources may declare any name, so the head is
refused: `inherited type member not resolved: compose (unsupplied parent zzz.Base)`). A
package object's parents pass type members on to its package's wildcard the same way. A first
name nothing around the reference binds is the nearest package the scope opens that has that
member among the sources (`c` in package `a.b` is `a.b.c` when the sources declare it, whatever
the root `c` holds), not every package that holds the selected name.

**The closed-package assumption.** A package some supplied file declares a member in (a definition,
not only a nested package clause or an import) is read as complete: a wildcard over it binds its
supplied members and nothing a dependency might add (`import zzz.*` with `package zzz; object Mine`
supplied binds no `Two`). A package the sources spell only as the prefix of a deeper one (`zzz` for
`package zzz.inner`, `dev` for `dev.constructive.eo`) is not: Scala binds a member another
compilation unit declares there (fixture r14 binds a `zzz.Two` of a separate unit), so its wildcard
binds its supplied subpackages and may bind any other name, like a namespace no source supplies. A
package object counts as a member of its package (both sides share `Trees.declaresPackageMember`).

Every reading goes through this lookup: a signature's goal and inputs, a capability record's
fields (read where the field is written), a constructor's slots, a projection's prefix (`H#M`), a
path through a parameter whose declared type it refuses (that refusal is the path's reason), and
the conversions an inline body may meet
— there the supplied declaration a wildcard may hide is what is read, the alternative being a
declaration outside the sources, which is not read as a conversion (register D27's boundary).
Scala 3.9.0 fixtures (`probes/a7/prec`, `probes/a7/plain`): `import zzz.w.*` binds `zzz.w.Fst` over
another file's `p.Fst`; `import zzz.v.*; import compose.*` binds `zzz.v.compose.Fst`; `import
zzz.v.*; import dev.other.Y` binds `zzz.v.dev.other.Y`, and the type `dev.r.optics.BijectionIso`
under `import zzz.syntax.functor.*` is `zzz.syntax.functor.dev.r.optics.BijectionIso` while the
`_root_` spelling is not; an inner `import zzz.w.*` shadows an outer `import a.*`; a same-file
definition, a named import and a supplied wildcard of the same scope win; and an outer definition,
an outer named import, a same-scope supplied wildcard or an inner package's member of another file
against a wildcard that binds the name are each E049.

*Future work, not adopted:* a per-version index of the NAMES a dependency exports (no sources)
would let a wildcard over a known library bind only those names, as the table does for the three
namespaces above.

**Absence.** A name no source declaration and no table entry answers is `declaration not
supplied: <fqn> (<how it was bound>)` — `(named import Schema)`, `(renamed import JList)`,
`(selected through named import Schema)`, `(selected through wildcard import)` for a member a
supplied package lacks, `(not declared in the sources or stdlib-model/1)`,
with `may be bound through <namespace>, which is not supplied (…)` when a channel exists or `may
be a member of quotes.reflect …` for a namespace the table does not enumerate. `unresolved type:`
is kept for gaps in reading the sources: a name some supplied declaration spells, a path through a
supplied term, an applied callee.

**Named imports and heads.** A named import of a builtin path reads the builtin (`import scala.Unit`
is `Unit`, `import java.lang.String` is `String`). Its own first name is read like any other: after
`import lib.scala`, `import scala.collection.immutable.List` names
`lib.scala.collection.immutable.List` (`declaration not supplied: … (selected through named import
scala)`), and a channel that may bind `scala` or `java` refuses the reading as for a qualified
spelling. A listed namespace counts only through the library's first name: `scala` not rebound by an
import or a source term, and `quotes` bound to `scala.quoted.quotes` — by a named import or a
`scala.quoted` wildcard before the clause. `import lib.quotes; import quotes.reflect.*` (and `import
quotes.reflect.*` alone, a top-level package `quotes` outside the sources) refuse every builtin as
an unsupplied wildcard does.

**Assumption.** No package outside the sources is named `scala` or `java` inside a package of the
sources: inside `package r7`, `scala.Option` is read as the library's, though an unsupplied
`r7.scala` would outrank the root package (Scala's reason for `_root_`). A package `r7.scala` the
sources do supply refuses the reading (`builtin name scala.Option may be shadowed by a
declaration: package r7.scala (a package of the sources)`). A relative path (`util.Either`) is refused without such
evidence, since top-level packages of those names are commonplace.

## Parents outside the sources

A method's environment includes what its owners inherit. An **open** owner — a trait, an
abstract or non-final class — may leave a foreign parent's abstract members to a subclass, and a
subclass may override its concrete ones: capabilities this reading cannot list. Such an owner's
rows are refused (`inherited parent declaration not supplied: org.typelevel.discipline.Laws (named
import Laws)`; a stdlib parent the model does not summarize, such as `Product`, reads alike since
the corpus-coverage prune: `inherited parent declaration not supplied: Product (not declared in the
sources or stdlib-model/1)`). A receiver no subclass
replaces — an object, a given, a final class — has implemented every inherited member, and
concrete code no subclass can override cannot change a count whose inputs and result are read (the
environment reading's rule for concrete code). Constructors are exempt: a constructor
chooses only its parameters. A sealed template whose subtypes are all fixed receivers in turn
(final classes, objects, sealed templates of such, with no anonymous or given instance) is one too:
its own receiver's family is what stays unread (`receiver is a sealed family this measurement does not split: P`). The table
summarizes the parents eo extends: the root and marker types (`Any`, `AnyRef`, `Object`,
`Matchable`, `AnyVal`, `Serializable`, `Dynamic`) declare no member a count reads, nor do `Product`
and `Equals`, whose members are reflection over fields and an equality test (v1.md §2);
`java.lang.Comparable` leaves `compareTo` abstract (JDK 25 class file); `IterableOnce`
declares no type member, leaves `iterator` abstract and lets a subclass override `knownSize` and
`stepper` (scala-library 2.13 class file), so an open owner must define all three (`inherited
parent declaration not implemented: …iterator`, `inherited stdlib member a subclass may override:
…stepper`). A summary holds only where the root imports bind the parent's name: under `import
lib.*`, `extends Serializable` may name `lib.Serializable` (`inherited parent declaration not
supplied: Serializable (may be bound through lib, which is not supplied (wildcard import of
lib))`), and its type members are unknown where the subclass reads `Int`.

## Counts

| Signature | Count | Why |
|---|---:|---|
| `widenLeft[L, R, L2](r: Right[L, R]): Either[L2, R]` | 1 | `Right(r.value)`; no `L2` |
| `both[L, R](r: Right[L, R]): Either[R, R]` | 2 | `Left(r.value)`, `Right(r.value)` |
| `pick[A](p: Tuple2[A, A]): A` | 2 | either field |
| `none[A]: List[A]` / `nothing: List[Nothing]` | 1 / 1 | Nil only |
| `some[A](a: A): Vector[A]` | ω | every length |
| `wrap[A](a: A): Array[A]` / `single[A](x: A): Array[x.type]` | ? / ? | no `ClassTag` (true 0 for both) |
| `wrap[A](x: Box[A]): Array[Box[A]]` / `empty: Array[Null]` | ω / 1 | every length of x / the empty array |
| `total[A](xs: List[A]): A` | 0 | `c(0) = 0` |
| `headOption[A](xs: List[A]): Option[A]` | ω | `c(0) = 1`, `c(1) = 2` |
| `f[A](xs: List[Nothing], b: Boolean): Boolean` | 4 | the list is Nil |
| `varAbsurd[A](n: A => Nothing, xs: A*): Boolean` | ? | true 2; `c(1) = c(2) = 1` |
| `pair[A](p: (List[A], A)): A` | ω | a field is a sequence of its own |
| `pairAlias[A, B](p: (List[B], A), q: p.type): A` | ? | true 1: unique at every length counted |
| `NonEmpty.head` (`private` constructor over `xs: List[A]`) | ? | true ω: only the factory builds receivers |
| `head` of a `private`, `private[p]`, protected, block-local class, or one nested in a private object | ? | only that scope's code builds receivers |
| `fromList[A](xs: List[A]): List[A]` (given over `List`) | ω | identity, tail, … |
| `zigZagInt(n: Int): Array[Byte]` | ω | closed sequence goal |

## What stays `?`

Excluded and unmodelled entries (above; neither is a nominal key of a rigid constructor's argument
either, since the table holds no parameters for them — `scala.quoted.Type` takes any kind); an
unapplied constructor read as a proper type; an `Array` of a type parameter or of a singleton of
one, even as an input (the reading has no polarity); the members of a class only its own scope
builds (a non-public constructor or class, a non-public enclosing template, a block) until its
factories are read; `Map`/`Set` over an open argument; names
under an unsupplied wildcard (a `given` selector, a package spelled only as a prefix and an
importer whose prefix is no path included), and the source names and paths' first names it may
bind; a definition in another block of the reading file's package on the stored side and in the
constructor slots it reads (the method side reads it); a foreign
parent of an open owner; SE where more than three
types are told apart; every name the sources and the table do not
declare — a written `p.type`'s path excepted, which its own spelling decides
([Singleton terms](#singleton-terms)). Not modelled: `LazyList`, `collection.Seq`, `Iterable`,
`scala.Symbol`; dependency declarations are not read (no
dependency-sources mode).

## Evidence

- Scala 3 draft specification, ch. 2, `docs/_spec/02-identifiers-names-and-scopes.md` (main) —
  **Inspected (full text)** by the literature verifier (a draft, not versioned for 3.9.0): root
  imports have the lowest precedence; binding precedence (register D11).
- Odersky 2024, SIP-58, and the reference page *Named Tuples* — **Inspected (full text)** by the
  verifier: `NamedTuple` is an opaque alias of its value parameter, with `toTuple`.
- Knvl 2018, *Counting type inhabitants* — **Executable** (register D3, D4): sums, products,
  `μx. 1 + x ~ ℵ₀`.
- Smyth & Plotkin 1982 — **Bibliography-verified** (register D4): least fixed points.
- Finite texts over a finite alphabet are countable — **Classical** (register D2): at most ℵ₀
  finite programs.
- Scherer & Rémy 2015, ICFP — **Metadata-verified**: reports that the simply typed λ-calculus
  with sums has 0, 1 or ≥ 2 inhabitants under βη (related work).
- Scherer 2017, POPL — **Metadata-verified**: reports that βη-equivalence with sums and the empty
  type is decidable and coincides with contextual equivalence (related work).
- Scala 3.9.0 compiler fixtures — **compiler fixture**: the 93 root spellings under each listed
  namespace and inside an `IterableOnce` subclass; `scala.NoSuchElementException =:=
  java.util.NoSuchElementException`; no `scala.IllegalStateException`, `scala.Map` or
  `scala.Set`; `Array.empty[A]`, `new Array[A](0)` and the same for `x.type` with `x: A` need a
  `ClassTag` nobody supplies, `new Array[E](0)` builds for `Nothing`, `Null`, an empty sealed
  trait, an opaque type, an object's singleton and `x.type` with `x: String` or `x: Box[A]`, and
  `Array.empty[F[A]]` / `Array(x)` for `x: F[A]` (not `new Array[F[A]](0)`, which crashes the back
  end); under `import scala.quoted.*` another file's `q1.Expr` is not what `Expr` names;
  `ArraySeq.untagged` builds without one; two anonymous `using Either[A, A]` /
  `scala.util.Either[A, A]` are ambiguous for `summon`; an override may respell `Unit => Unit` as
  `Function1[Unit, Unit]`; `lib.quotes.reflect.Int` and `lib.Serializable`'s members shadow the
  builtins as the rules above say.
- scala-library 2.13 class file (`javap scala.collection.IterableOnce`) — **Inspected**:
  `iterator` abstract, `stepper` and `knownSize` default methods.
- JDK 25 class file (`javap java.lang.Comparable`) — **Inspected**: `compareTo(T): Int`
  abstract, its one member. The stored side reads it as a witnessed comparison, so the JDK's
  rendered stubs leave it to this table (`CapabilitySpec.comparableParent`).
- **Executable**: `StdlibModelSpec`, `SequenceEliminationSpec`, `RepeatedParameterFragmentSpec`.
