# Counting Data

The stored-value side of the calculator: how many values a type can hold. This is a
reference, not a tutorial. The [evidence register](https://github.com/Constructive-Programming/scala-cardinality/blob/main/docs/research/code-cardinality-foundations.md)
carries the derivation behind each rule; the final section maps the rules to code and
tests.

The rules are an implementation-oriented condensation of Alex Knvl's
[“Counting type inhabitants” (November 24, 2018)](https://web.archive.org/web/20181221193229/https://alexknvl.com/posts/counting-type-inhabitants.html).
They describe the mathematical target, not a claim that the current calculator
implements every rule.

## 1. What are we counting?

Count **observationally distinct, total, pure values**, not expressions, allocation
identities, or implementations. `1 + 1` and `2` are the same inhabitant; two
functions are the same when no permitted observation distinguishes their results.
Ignore execution time, exceptions, nontermination, side effects, and unsafe casts.
In particular, a throwing expression does not make `Nothing` inhabited.

Write $\lvert A\rvert = a$ for the cardinality of type `A`. Write $A \cong B$ for an
isomorphism: functions in both directions whose compositions are identities. Isomorphic
types have equal cardinalities. In the formulas, $0$, $1$, and $2$ denote types with
that many values, **not Scala literal types**: Scala's type `3` has one value.

The polymorphic rules additionally require **parametricity**: implementations
cannot inspect a type argument, reflect on it, or invent a value of an arbitrary
type. They must work uniformly for every instantiation.

Important boundaries:

- The article's $\mathit{Any} \cong 1$ uses an abstract existential with no operations that
  reveal its contents. Ordinary Scala `Any` permits observations such as pattern
  matching, so do not hard-code $\lvert\mathit{Any}\rvert = 1$ for ordinary Scala semantics. The
  stored-value estimate reads `Any`, `AnyRef` / `Object` and `Matchable` as $\omega$ —
  every value a finite program builds, as `String` — wherever they appear,
  behind an alias too; `AnyVal` is not modelled. The method side reads a top by
  its place instead: $1$ in an input, $\omega$ in an output
  ([top-types-unions.md](https://github.com/Constructive-Programming/scala-cardinality/blob/main/docs/research/top-types-unions.md), v1.md §2).
- Abstract and opaque types are not automatically singletons. Their observable
  cardinality depends on their exposed operations and representation access.
- Finite function spaces can be enumerated. For infinite types, distinguish all
  mathematical functions from functions expressible by finite programs; there
  are only countably many finite programs. This page counts the latter, so a
  finite base over an infinite domain is $\aleph_0$. That follows the constructivist
  approach of §3, and it is the practical reality: a running program only ever
  holds values that some finite program produced. Above it sit two more tiers: a
  product of infinite types is a finite power of $\omega$, the $\omega^n$ tier, and a
  function space whose domain and codomain are both infinite is $\varepsilon_0$, the least
  fixed point of $\alpha \mapsto \omega^{\alpha}$, which caps everything from $\omega^{\omega}$ upward (§4). Sizes
  are reported as $a\cdot\varepsilon_0 + b\cdot\omega^n + c\cdot\omega + n$ — contributions counted per tier, plus the
  finite part — so two countable families are plainly $2\omega$. Use these readings
  everywhere; do not switch silently.

## 2. Base types, sums, and products

| Type or construction | Cardinality | Reason |
| --- | --- | --- |
| `Nothing` | `0` | No total values |
| `Unit`, `EmptyTuple`, a singleton | `1` | One value |
| `Boolean` | `2` | `false` or `true` |
| `Byte`; `Short` or `Char`; `Int`; `Long` | $2^8$; $2^{16}$; $2^{32}$; $2^{64}$ | Fixed-width integral values |
| `Either[A, B]` | $a + b$ | Disjoint, tagged alternatives |
| `Option[A]` | $1 + a$ | `None` plus each `Some(a)` |
| `(A, B)` | $a \cdot b$ | Independent choices of both fields |
| `(A, B, C)` | $a \cdot b \cdot c$ | Extend the product to all fields |
| ADT with constructors $C_i(\mathit{fields}_i)$ | $\sum_i \prod_j \lvert\mathit{field}_{ij}\rvert$ | Sum of constructor products |

An empty product is $1$: a constructor with no fields contributes one value.
An empty sum is $0$: a data type with no constructors contributes no values.
For example, `Bar | Baz(Boolean) | Baf(Int)` has $1 + 2 + 2^{32}$ values.
Constructors with an uninhabited field contribute zero.

Useful normalization laws:

```math
\begin{aligned}
a + 0 &= a                & a \cdot 0 &= 0 \\
a \cdot 1 &= a            & a \cdot (b + c) &= a\cdot b + a\cdot c \\
a + b &= b + a            & a \cdot b &= b \cdot a \\
(a + b) + c &= a + (b + c) & (a \cdot b) \cdot c &= a \cdot (b \cdot c)
\end{aligned}
```

These laws reduce nested ADTs to sums of products. Constructor tags matter:
`Either[Boolean, Boolean]` has four values, not two.

The calculator keeps those laws for the finite counts and reports every sum as a
polynomial $a\cdot\varepsilon_0 + b\cdot\omega^n + c\cdot\omega + n$ over four tiers (§4). Addition is the
**natural sum**: coefficients are kept, so `Either[String, String]` is $2\omega$ rather than one
absorbed $\omega$. That matches $\mathit{Either}[A, B] \cong \mathit{Either}[B, A]$ and lets two definitions
be compared more finely than "both infinite". Multiplication is bilinear: coefficients
multiply, and each pair of terms lands in the tier of its product. So `(Boolean, String)` is
$2\omega$ and `(String, String)` is $\omega^{2}$, in the $\omega^n$ tier:
`Either[String, String]` ($2\omega$) and `(String, String)` ($\omega^n$) differ even
though the two types are isomorphic. The $\omega^n$ tier reports no exponent, so $\omega^{2}$ and
$\omega^{3}$ read alike. Recursive widening and lazy-type completion
also deliberately lose precision (§8); neither changes general addition.

**Scala unions are not tagged sums.** For finite types, the cardinality of the union
type `A | B` is $\lvert A\rvert + \lvert B\rvert - \lvert A \mathbin{\&} B\rvert$: overlapping members must not be counted twice.
Intersection cardinality is not generally $\min(a, b)$ either; that shortcut needs a
proven subtype relationship, and neither overlap nor subtyping can be inferred from the
two cardinalities alone.

The stored-value side takes the overlap of sealed families from their cases: `P | Q` is the sum of
the distinct cases of `P` and `Q`, a case both hold counted once. Where the two may name a shared
case at other type arguments (`L[Boolean] | R[Unit]`), or two standard-library types may share
values (`Option[Boolean] | Option[Unit]` share `None`), the plain sum is shown as an upper bound.

One convention departs from that formula: a union of two open traits (or abstract classes) is
counted as the plain sum, each value under one alternative, although a new class may implement
both (owner ruling 2026-12-22).

## 3. Functions are exponentials

For fixed, non-polymorphic types:

```math
\lvert A \Rightarrow B\rvert = b^{a}
```

Choose one output from `B` independently for every input from `A`. This counts
extensional, total functions, not distinct function bodies. For a function with
multiple arguments, first multiply the argument cardinalities.

The zero and one rules are essential, not exceptional failures:

```math
\begin{aligned}
\lvert A \Rightarrow \mathit{Unit}\rvert      &= 1^{a} = 1 \\
\lvert \mathit{Nothing} \Rightarrow B\rvert   &= 0  & &\text{including } 0^{0} = 0 \\
\lvert A \Rightarrow \mathit{Nothing}\rvert   &= 0^{a} = 0  & &\text{when } a > 0 \\
\lvert \mathit{Unit} \Rightarrow B\rvert      &= b^{1} = b
\end{aligned}
```

The identities hold for the infinite tiers too: $b^{0} = 1$, $b^{1} = b$, $1^{b} = 1$
and $0^{b} = 0$ for every nonzero $b$, $b = \omega$ included. A finite base $b \ge 2$ over an
infinite exponent $c\omega + n$ is $\omega^{c}\cdot b^{n}$ in the ordinal arithmetic of §4: $2^{\omega} = \omega$,
$2^{2\omega} = \omega^{2}$ (reported in the $\omega^n$ tier), and an exponent reaching $\omega^n$ or
$\varepsilon_0$ gives $\varepsilon_0$. An infinite base over an infinite exponent is $\varepsilon_0$. A function
space that reaches $\varepsilon_0$ is one $\varepsilon_0$, whatever finite factor its cases bring:
$2^{1+\varepsilon_0} = \varepsilon_0$ and $(2\varepsilon_0)^{2} = \varepsilon_0$, where the pair of two such values is the
product $4\varepsilon_0$. With the functions out of each summand multiplied so, $b^{x+y} = b^{x}\cdot b^{y}$
holds over the tiers.

The empty-domain rule departs from set-theoretic arithmetic, where $b^{0} = 1$
counts the single empty function. Scala is eager: applying a function evaluates
its argument first, and no argument of type `Nothing` can ever be evaluated. A
function from `Nothing` can therefore never run, so it contributes no values,
`Nothing => Nothing` included. This is a constructivist approach: a value counts
only when it can be exhibited in use, and a function is exhibited only by
applying it to an argument someone has actually constructed. This applies to
function types only: `Set[Nothing]` and `Map[Nothing, V]` still hold their one
empty value.

Normalize function types with these isomorphisms:

```math
\begin{aligned}
((A, B)) \Rightarrow C           &\cong A \Rightarrow B \Rightarrow C \\
A \Rightarrow (B, C)             &\cong (A \Rightarrow B,\, A \Rightarrow C) \\
\mathit{Either}[A, B] \Rightarrow C &\cong (A \Rightarrow C,\, B \Rightarrow C)
\end{aligned}
```

Their cardinal forms are $c^{a\cdot b} = (c^{b})^{a}$, $(b\cdot c)^{a} = b^{a}\cdot c^{a}$, and
$c^{a+b} = c^{a}\cdot c^{b}$. Do **not** distribute an arrow into a sum in its result:
`A => Either[B, C]` is not generally `Either[A => B, A => C]`.

### Worked finite cases

| Scala type | Calculation | Count |
| --- | --- | --- |
| `(Boolean, Unit)` | $2\cdot 1$ | $2$ |
| `(Boolean, Boolean, Boolean)` | $2\cdot 2\cdot 2$ | $8$ |
| `(Nothing, Int)` | $0\cdot 2^{32}$ | $0$ |
| `(Int, Int)` | $2^{32} \cdot 2^{32}$ | $2^{64}$ (same as `Long`) |
| `Either[Boolean, Option[Boolean]]` | $2 + (1 + 2)$ | $5$ |
| `Boolean => Boolean` | $2^{2}$ | $4$ |
| `Option[Boolean] => Boolean` | $2^{(1+2)}$ | $8$ |
| `Boolean => Option[Boolean]` | $(1 + 2)^{2}$ | $9$ |
| `(Boolean, Boolean, Boolean) => Unit` | $1^{8}$ | $1$ |
| `Boolean => Boolean => Either[Boolean, Boolean] => Boolean` | $2^{(2\cdot 2\cdot (2+2))}$ | $65{,}536$ |

The article's last calculation writes $2\cdot 2$ for the `Either` subexpression.
It happens to equal $2 + 2$ here; the general rule for `Either` is still addition.

## 4. Sets, lists, and infinity

For a **finite** element type with `a` values:

```math
\begin{aligned}
\lvert\mathit{Set}_k[A]\rvert &= \binom{a}{k} = \frac{a!}{k!\,(a-k)!}  & &\text{for } 0 \le k \le a \\
\lvert\mathit{Set}_k[A]\rvert &= 0                                     & &\text{for } k > a \\
\lvert\mathit{Set}[A]\rvert  &= \sum_k \binom{a}{k} = 2^{a}
\end{aligned}
```

Sets ignore order and repeated elements. For a nonempty `A`, a subset is
equivalently represented by its membership predicate `A => Boolean`; for
`Nothing` the empty set still exists while the predicate does not (§3). Thus `Set[Nothing]`, `Set[Unit]`,
`Set[Boolean]`, and `Set[Option[Boolean]]` have `1`, `2`, `4`, and `8` values.
These are abstract sets with observational equality, not object-identity-based
sets.

Lists preserve order and repetition and permit every finite length:

```math
\begin{aligned}
\lvert\mathit{List}[A]\rvert      &= \sum_{n=0}^{\infty} a^{n} \\
\lvert\mathit{List}[\mathit{Nothing}]\rvert &= 1    & &\text{only Nil} \\
\lvert\mathit{List}[\mathit{Unit}]\rvert    &= \aleph_0  & &\text{one list per natural-number length}
\end{aligned}
```

Finite lists over a nonempty finite or countably infinite alphabet are countably
infinite ($\aleph_0$). The tiers of this page tell them apart: over a finite alphabet
$\omega$, over an infinite one $\varepsilon_0$, since each element multiplies by $\omega$ and the length
has no bound (§8). A `java.nio.ByteBuffer` or `java.io.InputStream` is the bytes it yields, a
finite byte sequence: $\omega$. A `Set[A]` is $2^{a}$ and a `Map[K, V]` is $(1 + v)^{k}$, read by §3. This is a least-fixed-point/finite-value interpretation, not a
statement about potentially infinite lazy streams; those are greatest fixed points
(§8).

For infinite sets of values, cardinal arithmetic and this page part ways:

- In cardinal arithmetic the full powerset of a countably infinite type, and its
  full space of Boolean predicates, has $2^{\aleph_0}$ values, strictly more than $\aleph_0$.
  So does $\aleph_0^{\aleph_0}$, and in every model of ZFC the two are equal:
  $2^{\aleph_0} \le \aleph_0^{\aleph_0} \le (2^{\aleph_0})^{\aleph_0} = 2^{(\aleph_0\cdot\aleph_0)} = 2^{\aleph_0}$, with Cantor–Schröder–Bernstein
  giving the bijection.
- This page counts only what a finite program can produce (§1), and there are
  countably many of those. So `String => Boolean`, and every other finite base
  over a countably infinite domain, counts $\aleph_0$ — written $\omega$ in the ordinal
  arithmetic used below.
- It also keeps two **tiers** above that, by the ordinal laws of §3 rather than by
  cardinal arithmetic. Every finite power $\omega^{n}$, $n \ge 2$, is the $\omega^n$ tier (printed
  `ωⁿ`; the analysis tracks $n$ but reports the tier): a product of two infinite types,
  `(String, String)`, is $\omega^{2}$. Then $\omega^{\omega}$, and everything from there up to the
  least fixed point of $\alpha \mapsto \omega^{\alpha}$, is reported as the $\varepsilon_0$ tier. A count is
  $a\cdot\varepsilon_0 + b\cdot\omega^n + c\cdot\omega + n$ (docs/plans/omega-polynomials.md). So `String => String` is $\varepsilon_0$,
  and so is `String => String => String`. $\varepsilon_0$ is a countable ordinal, so this is
  a *ranking* of function spaces, not a claim that they have different
  cardinalities. It keeps a space between two infinite types apart from one into
  a finite type, and it never claims the two differ as cardinals.
- The **finite subsets** of a countably infinite type are countable under either
  reading; Scala's finite `Set[String]` is $\aleph_0$.
- $\aleph_0^{n} = \aleph_0$ for positive finite $n$, and finite sums and products of countable
  sets remain countable, apart from zero annihilating a product.

Two arguments motivate keeping the distinction, neither of which makes it a
cardinal inequality:

- **Different structure.** With application in the signature, the sentence
  $\exists c_0\, c_1.\, \forall f\, \forall x.\, f(x) = c_0 \lor f(x) = c_1$ holds for $\mathbb{N} \Rightarrow 2$ and fails for
  $\mathbb{N} \Rightarrow \mathbb{N}$. The two spaces are not even elementarily equivalent, and injections
  exist both ways ($f \mapsto 0^{f(0)}\, 1\, 0^{f(1)}\, 1\, \ldots$ embeds $\mathbb{N}^{\mathbb{N}}$ into $2^{\mathbb{N}}$), so any
  strict ordering between them is a convention of this analysis, not a theorem.
- **Constructive models.** In a continuous model — Brouwer's fan theorem,
  Kleene–Vesley function realizability — every function is continuous, $2^{\mathbb{N}}$ is
  compact and $\mathbb{N}^{\mathbb{N}}$ is not, and no bijection between them exists:
  Schröder–Bernstein is not constructively valid, which is exactly where the ZFC
  chain above breaks.

Sizes are therefore written as polynomials over the four tiers:

```math
a\cdot\varepsilon_0 + b\cdot\omega^n + c\cdot\omega + n  \qquad a, b, c, n \ge 0
```

The last `n` is the finite component of §2: exact up to 127, then a rounded bit capacity.
The exponent in $\omega^n$ is not that `n`: it marks the one tier of every finite power of
$\omega$ above one. Two countable families read $2\omega$, one countable family beside three
values reads $\omega + 3$, a pair of countable families reads $\omega^n$, and comparison is
lexicographic — the $\varepsilon_0$ coefficient first, then $\omega^n$, then $\omega$,
then the finite part. $2\varepsilon_0 + \omega$ is larger than $\varepsilon_0 + \omega$, which is larger than
$\omega^n$, which is larger than $3\omega + 100$.

The article's predicate/powerset shortcut is safe for finite element types. For
infinite types the same exponentiation applies, with the rules above.

## 5. Negation and inhabitance

Let `Not[A] = A => Nothing`. With the eager empty-domain rule of §3, negation
is uninhabited for every `A`:

| Condition | Cardinality of `Not[A]` | Cardinality of `Not[Not[A]]` |
| --- | --- | --- |
| `a = 0` | `0` (empty domain) | `0` (empty domain) |
| `a > 0` | `0` (no result) | `0` (empty domain) |

So negation does not detect inhabitance here: `Not[Not[Boolean]]` has no
inhabitants, and neither does `Not[Not[Nothing]]`. The set-theoretic reading,
where $0^{0} = 1$ makes double negation $1$ exactly for nonempty `A`, is
deliberately not the model: under the constructivist approach of §3, a
negation would have to be applied to a constructed `A` to be exhibited, and it
has no result to give back. Decide whether a recursive constructor can produce a
finite value with the fixed-point rule of §8 instead.

## 6. Universal quantification and Yoneda

$\forall A.\, T[A]$ denotes one implementation working uniformly for every type `A`
(Scala 3 polymorphic function syntax includes `[A] => A => A`).
Do not assign a guessed cardinality to `A` and then apply ordinary exponentiation.

Under totality, purity, and parametricity:

```math
\begin{aligned}
\forall X.\, (F[X],\, G[X])           &\cong (\forall X.\, F[X],\, \forall X.\, G[X]) \\
\forall X.\, \mathit{Either}[F[X],\, G[X]] &\cong \mathit{Either}[\forall X.\, F[X],\, \forall X.\, G[X]] \\
\forall X.\, A \Rightarrow F[X]        &\cong A \Rightarrow (\forall X.\, F[X])  & &\text{if } X \text{ does not occur in } A
\end{aligned}
```

The sum rule relies on a uniform choice of constructor, not a choice that varies
with the runtime type argument.

**Yoneda rules** eliminate a quantified variable:

```math
\begin{aligned}
\forall X.\, (A \Rightarrow X) \Rightarrow F[X] &\cong F[A]  & &\text{if } F \text{ is a covariant functor} \\
\forall X.\, (X \Rightarrow A) \Rightarrow F[X] &\cong F[A]  & &\text{if } F \text{ is a contravariant functor}
\end{aligned}
```

Variance is a precondition. Function arguments reverse variance; results preserve
it. An arbitrary expression using `X` is not automatically covariant.
Useful corollaries:

```math
\begin{aligned}
\forall X.\, F[X] &\cong F[\mathit{Nothing}]  & &\text{if } F \text{ is covariant} \\
\forall X.\, F[X] &\cong F[\mathit{Unit}]     & &\text{if } F \text{ is contravariant} \\
\forall X.\, C    &\cong C                    & &\text{if } X \text{ does not occur in } C \text{ (phantom)}
\end{aligned}
```

### Polymorphic regression targets

Arrows below associate to the right and quantifiers cover the whole following type. The table
uses the article's $\forall$ notation; the Scala 3 spelling of $\forall A.\, A \Rightarrow A$ is `[A] => A => A`.

| Type | Count | Interpretation |
| --- | --- | --- |
| $\forall A.\, A \Rightarrow A$ | `1` | Identity only |
| $\forall A\, B.\, ((A, B)) \Rightarrow A$ | `1` | First projection only |
| $\forall A.\, ((A, A)) \Rightarrow A$ | `2` | Select either input |
| $\forall A.\, ((A, A)) \Rightarrow (A, A)$ | `4` | Independently select each output |
| $\forall A\, B\, C.\, (A \Rightarrow C) \Rightarrow B \Rightarrow A \Rightarrow C$ | `1` | Apply the function, ignore `B` |
| $\forall A\, B\, C.\, (A \Rightarrow B) \Rightarrow (B \Rightarrow C) \Rightarrow A \Rightarrow C$ | `1` | Composition |
| $\forall A\, B.\, (A \Rightarrow B) \Rightarrow B \Rightarrow A \Rightarrow B$ | `2` | Apply the function or return the supplied `B` |
| $\forall A\, B\, C.\, (A \Rightarrow B) \Rightarrow B \Rightarrow A \Rightarrow C$ | `0` | Cannot manufacture `C` |
| $\forall A.\, (\mathit{Nothing} \Rightarrow A) \Rightarrow A \Rightarrow \mathit{Nothing}$ | `0` | Cannot manufacture `Nothing` |
| $\forall A\, B.\, ((A \Rightarrow \mathit{Nothing},\, B)) \Rightarrow (\mathit{Boolean},\, B)$ | `0` | `A => Nothing` is empty for every `A` (§5) |
| $\forall A.\, (A \Rightarrow \mathit{Nothing}) \Rightarrow \mathit{Nothing}$ | `0` | No universally available `A` |
| $\forall A.\, (A \Rightarrow \mathit{Nothing}) \Rightarrow A \Rightarrow \mathit{Nothing}$ | `0` | No contradiction can be supplied (§5) |
| $\forall A.\, ((A \Rightarrow \mathit{Nothing},\, A \Rightarrow \mathit{Nothing})) \Rightarrow (A \Rightarrow \mathit{Nothing})$ | `0` | Neither can a pair of them |
| $\forall A.\, \mathit{Option}[A] \Rightarrow \mathit{Option}[A]$ | `2` | Identity or always `None` |
| $\forall A\, B.\, (A \Rightarrow B) \Rightarrow \mathit{Option}[A] \Rightarrow \mathit{Option}[B]$ | `2` | Ordinary map or always `None` |

Instantiation is **not** a general bound on a polymorphic count: identity has
one polymorphic inhabitant but `Boolean => Boolean` has four; the two polymorphic
projections collapse to one at `A = Unit` or `A = Nothing`.

## 7. Representable functors, containers, and laws

A representable functor has $F[X] \cong R \Rightarrow X$. For example, `Unit`, `X`, and
`(X, X, X)` have position types `R = 0`, `1`, and `3`. Yoneda gives:

```math
\forall X.\, F[X] \Rightarrow G[X] \cong G[R]  \qquad \text{for covariant } G
```

A container is a sum over shapes, with a position type for each shape:
$F[X] \cong \sum_i (R_i \Rightarrow X)$. Generalizing:

```math
\forall X.\, F[X] \Rightarrow G[X] \cong \prod_i G[R_i]  \qquad \text{for covariant } G
```

For `Option`, the shapes have zero or one positions, so
$\forall X.\, \mathit{Option}[X] \Rightarrow \mathit{Option}[X] \cong \mathit{Option}[0] \cdot \mathit{Option}[1]$, with $1\cdot 2 = 2$ inhabitants.
For `List`, shapes are lengths `n` with `n` positions.

The article's list-map signature becomes $\prod_n \mathit{List}[\mathit{Fin}\, n]$: for each input length,
choose a finite list of input indices, allowing reordering, duplication, or
discarding. Its filter signature becomes
$\prod_n (\mathit{Set}[\mathit{Fin}\, n] \Rightarrow \mathit{List}[\mathit{Fin}\, n])$: predicate answers can also guide that choice.
The signatures alone do not require ordinary `map` or `filter` behavior.

Additional **laws** reduce the space of implementations. For example,
`map(identity) = identity` rules out the always-`None` implementation of Option
map. A count of lawful functors is a different question from a signature-only count;
this calculator does not impose such laws on what it counts. The article does not give a general algorithm
for counting implementations subject to arbitrary laws.

## 8. Recursive types are fixed points: least when eager, greatest when lazy

The evaluation strategy of the recursive position decides which fixed point a
recursive type denotes. Do not merely solve the numeric equation $x = F(x)$;
that can have multiple solutions, and the least and greatest ones differ exactly
by the infinite values.

- **Eager recursion** (a strict field, the default): constructing a value
  evaluates its fields first, so construction must bottom out. Only finite values
  exist, and the type is the least fixed point $\mu X.\, F[X]$.
- **Lazy recursion** (a by-name `=> A`, a `lazy val`, a `LazyList`, a thunk
  `() => A`, an `Option[A]` field, or a function field `D => A`): a field is
  evaluated only when observed, so a value can unfold forever. Infinite values
  exist too, and the type is the greatest fixed point $\nu X.\, F[X]$.

A recursive type is coinductive only through its lazy positions: a cycle through
at least one lazy occurrence admits infinite values, while recursion through
strict positions alone stays inductive. `case class Rose(label: Int, kids:
LazyList[Rose])` has trees of infinite depth and width; `case class Tree(l: Tree,
r: Tree)` has no values at all.

### Eager recursion: least fixed points

Write $\mu X.\, F[X]$ for the least fixed point: values built by finitely many
constructor applications.

For the covariant inductive constructions considered in the article:

```math
\begin{aligned}
\mu X.\, F[X] &\cong \forall X.\, (F[X] \Rightarrow X) \Rightarrow X \\
\mu X.\, F[X] &\text{ is inhabited iff } F[\mathit{Nothing}] \text{ is inhabited}
\end{aligned}
```

Examples:

| Construction | Equation / encoding | Count |
| --- | --- | --- |
| Wrapper that requires another wrapper | $\mu X.\, X$ | $0$ |
| Peano naturals (`Zero` or `Succ`) | $\mu X.\, (1 + X)$ | $\omega$ |
| Finite lists of `A` | $\mu X.\, (1 + A\cdot X)$ | $1$ if $a=0$; $\omega$ if $a$ is nonempty and finite; $\varepsilon_0$ if $a$ is infinite |
| A cycle that adds $\omega$ per lap | $\mu X.\, (1 + \omega + X)$ | $\omega^n$ |
| Binary trees of `Unit` | $\mu X.\, (1 + X\cdot X)$ | $\omega$ |
| Church numerals | $\forall A.\, (A \Rightarrow A) \Rightarrow A \Rightarrow A$ | $\omega$ |
| Endofunction without a seed | $\forall A.\, (A \Rightarrow A) \Rightarrow A$ | $0$ |
| Iteration with an extra argument | $\forall A\, B.\, (A \Rightarrow B \Rightarrow A) \Rightarrow A \Rightarrow B \Rightarrow A$ | $\omega$ |

Church numerals include zero iterations (`identity`), then one application, two,
and so on. Without a seed or base constructor, recursion alone cannot make a
total finite value.

A productive recursive constructor plus a base constructor gives arbitrarily
large values. Concluding **countably** infinite additionally needs countably many
constructor/label choices and finite arity. Do not generalize the article's
informal infinity argument to infinitely branching trees or uncountable labels.
An impossible recursive branch, such as `Nothing * X`, adds no values.

**Kleene sup with degree.** The analysis iterates each equation system from $0$,
one strongly connected group at a time once everything the group reads from
outside has settled. It reads the group's growth over a window of $2(\lvert g\rvert + 1)$
rounds. If every growing coordinate keeps its tier, the limit is one unit of the
tier above the highest growing coordinate: a growing finite part gives $\omega$
(Peano, trees of `Unit`), a growing $\omega$ coefficient gives $\omega^n$
($\mu X.\, 1 + \omega + X$), with the higher coordinates kept. If the degree (the most
factors of $\omega$ in a term) rises in more rounds than the window, it has no bound
and the members that moved are $\varepsilon_0$: `List[String]` multiplies by $\omega$ each lap.
The threshold counts the rises, not the degree itself, because a power such as
`String => Int` has a large degree without growing. The group is read as a
whole, so evaluation order does not change the result.

### Lazy recursion: greatest fixed points

Write $\nu X.\, F[X]$ for the greatest fixed point: every value that can be observed
one constructor at a time, including values that never bottom out. Laziness does
not change the count of a non-recursive use: `=> A` behaves as `Unit => A`, whose
cardinality is $a^{1} = a$ (§3). It changes only what recursion can build.

For the covariant coinductive constructions:

```math
\begin{aligned}
\nu X.\, F[X] &\cong \exists X.\, (X,\, X \Rightarrow F[X])  & &\text{a seed and a step that unfolds it} \\
\nu X.\, F[X] &\text{ is inhabited iff } F[\mathit{Unit}] \text{ is inhabited}
\end{aligned}
```

The inhabitance rule is the dual of the eager one: a constructor whose
non-recursive fields are all inhabited can be repeated forever, so the recursive
fields no longer need a base case.

| Construction | Equation | Count |
| --- | --- | --- |
| Lazy wrapper that requires another (`next: => Loop`) | $\nu X.\, X$ | $1$: the value `lazy val l: Loop = Loop(l)` |
| Conaturals (`pred: => Option[CoNat]`) | $\nu X.\, (1 + X)$ | $\omega$: finite depths and the single infinite one, normalized at completion |
| `LazyList[A]` | $\nu X.\, (1 + A\cdot X)$ | $1$ if $a=0$; $\omega$ if $a$ is nonempty and finite; $\varepsilon_0$ if $a=\omega$ |
| Stream without an end (`head: A`, `tail: => Stream[A]`) | $\nu X.\, (A\cdot X)$ | $0$ if $a=0$; $1$ if $a=1$; $\omega$ if $a$ is finite and $\ge 2$; $\varepsilon_0$ if $a=\omega$ |
| Unfolding that branches per argument (`One(e: => E)`, `Two(i: Int => E)`) | $\nu X.\, (X + (\mathit{Int} \to X))$ | $\varepsilon_0$ — a function field is also never demanded while constructing, so `lazy val e = One(Two(_ => e))` and per-`int` choices all unfold further; a `Two` lap continues through one input and holds any `E` ($\omega$ of them) at the others, a label like any other. An empty per-lap label space stays $0$ |
| Holes without a label (`R(l: => R, r: => R)`, `F(f: Int => F)`) | $\nu X.\, X\cdot X$, $\nu X.\, X^{\mathit{Int}}$ | $1$: every value is the one knot `lazy val r: R = R(r, r)`; holes alone choose nothing |

Compare the eager rows: $\mu X.\, X$ is $0$ but $\nu X.\, X$ is $1$, and a stream without
an end has no finite values at all. With $a \ge 2$ an infinite stream is a function
$\mathbb{N} \Rightarrow A$, so it follows §4 exactly: $\omega$ for a finite `A` (only the streams a
finite program can produce), $\varepsilon_0$ for a countably infinite `A` ($\omega^{\omega}$).

**Lazy-type completion policy (B).** The counts in this table are approximations,
not exact cardinal or ordinal arithmetic. On completing each lazy/coinductive type,
combine its finite-value $\mu$ estimate with its infinite contribution. If the total
contains an infinite term, return one unit of its highest tier ($\varepsilon_0$, $\omega^n$ or
$\omega$: `EffectiveEpsilon0`, `EffectivePower` or `EffectiveOmega`). Purely finite totals,
including $0$
and $1$, are unchanged. Here “finite-value” describes finite unfoldings, whose
$\mu$ estimate can itself be infinite.

The finite and infinite families still exist; their breakdown is deliberately
discarded at this boundary. Conaturals therefore report $\omega$, not $\omega + 1$;
`LazyList[Unit]`, `LazyList[Boolean]`, and Scala's `Stream[Boolean]` report $\omega$.
`LazyList[String]` and Scala's `Stream[String]` report $\varepsilon_0$, not $\varepsilon_0 + \omega$.
`LazyList[Nothing]` is still $1$, a pure lazy self-wrapper $\nu X.\, X$ is still $1$,
and blocked or empty cycles whose total is $0$ stay $0$.

This normalization is **only** for completion of each lazy/coinductive type.
It is not a rule of `Size.+`, enclosing sums or source totals: `Either[String, String]`
remains $2\omega$, and `Either[LazyList[String], LazyList[String]]` is $2\varepsilon_0$, not
$\varepsilon_0$. Source aggregates add the completed contributions normally.

A recursive equation whose estimate keeps growing never reaches a fixed point
under coefficient-preserving addition: the estimate for $\mu X.\, (1 + X)$ climbs
$1, 2, 3, \ldots$ for ever. The calculator settles it by **widening** the component to
the tier it has grown into, once the growth is recognized as productive, so
$\mu X.\, (1 + X)$ is $\omega$; $\nu X.\, (1 + X)$ also reports $\omega$ after lazy-type
completion normalizes the finite depths plus the infinite tower. Only a name that can reach
itself through the equations is widened, so however long a chain of forward
references is, it settles exactly, and a widening never turns an $\varepsilon_0$ estimate
back into $\omega$. Widening and lazy-type completion are separate approximations,
not rules of general addition: `+` keeps the infinite-tier coefficients.

## 9. Higher kinds and rank-N types

The article only sketches this area. One target, for arbitrary type constructors
`F` with no covariance or other operations assumed, is:

```math
\forall F.\, F[A] \Rightarrow F[B] \cong (A = B)
```

This requires type-equality evidence: for fixed equal types there is the identity;
for distinct types there is no general conversion. The method side reads a plain
higher-kinded binder exactly so (a rigid constructor over nominal argument keys — see
[higher-kinded binders](https://github.com/Constructive-Programming/scala-cardinality/blob/main/docs/research/higher-kinded-binders.md)); variance-annotated or
bounded constructor binders and nested quantifiers still require their own
binding/variance-aware analysis.
Neither sampling instantiations nor treating an unknown constructor as infinite
implements these rules.

## 10. Implementation status and test contract

The current API and representation have important limits:

- The stored-value side, [`Stored`](https://github.com/constructive-programming/scala-cardinality/blob/main/core/src/main/scala/cardinality/compiled/Stored.scala),
  reads each definition from the compiler's typed trees and reports one row per definition. A
  type has no row of its own: a reference to it holds what the row of an alias of it reads. A
  definition's row is its **solved** value rather than a fresh evaluation of the same tree, so a
  recursive definition and a reference to it always agree.
- [`Size`](https://github.com/constructive-programming/scala-cardinality/blob/main/core/src/main/scala/cardinality/capacity/Size.scala)
  is $a\cdot\varepsilon_0 + b\cdot\omega^n + c\cdot\omega + n$: contributions counted per tier and added componentwise, so
  `Either[String, String]` is $2\omega$. Counts up to 127 are exact in the finite part, and
  `FiniteSize(bits)` records only the binary width above that — a count of at most $2^{\mathit{bits}}$, so
  $2^{32} + 3$ becomes `FiniteSize(33)` instead of an exact count, and algebraically equal
  expressions can round differently. A width read from one count (`Int`) also has more than
  $2^{(\mathit{bits}-1)}$ values, but sums and products round up, so a computed width keeps only the upper
  bound: `Option[Option[Byte]]` holds 258 values and reads `FiniteSize(10)`. A report therefore
  prints a capacity as the bound it is, $\le 2^{10}$, never as the power itself. The finite coordinate
  is an estimate rather than a natural number: its addition is not associative. `FloatSize` and
  `DoubleSize` are lossy stand-ins for the real types, not consequences of the integral-width
  rules; their widths round the same way (`Option[Option[Double]]`, at most $2^{64} + 2$ values,
  reads width 66), so a report prints them as bounds too, marked: $\le 2^{66}$ `(lossy)`.
- Multiplication is bilinear over the tiers, after the zero and one identities
  ($p \cdot 0 = 0$, $p \cdot 1 = p$): coefficients multiply, and each pair of terms adds into the tier
  of its product. A finite term keeps the other term's tier, two infinite terms below
  $\varepsilon_0$ make $\omega^n$, and $\varepsilon_0$ absorbs every infinite tier. So
  $2 \cdot \omega = 2\omega$, $2\omega \cdot 3\omega = 6\omega^n$ and $(\omega^n + \omega) \cdot \omega = 2\omega^n$.
- Powers follow §3 after their identities ($p^{0} = 1$, $p^{1} = p$): an infinite base over a
  finite exponent multiplies out (as a bound when the exponent is a capacity), a finite base
  over an infinite exponent $c\omega + n$ is $\omega^{c}\cdot b^{n}$, and an infinite base over an infinite
  exponent is $\varepsilon_0$. A power that reaches $\varepsilon_0$ is one $\varepsilon_0$.
- The $\omega^n$ tier is coarse: it reports no exponent, so `(String, String)` and
  `(String, String, String)` both read `ωⁿ`.
- A definition over its own type parameters has no single size. Where the algebra builds its
  size from sums, products and powers of their sizes (fields, tuples, functions, `Option`,
  `Either`, `Set`, `Map`, sealed families), the row prints that formula, $\lvert A\rvert$ standing for the
  size of the type the row is instantiated at: `Holder[A](value: A, count: Int)` is
  `≤2^32·|A|`, `Getter[S, A](read: S => A)` is `|A|^|S|`. An alias's and an opaque type's
  own parameters, and an enclosing class's, are variables too. An applied higher-kinded
  parameter (`|F[A]|`), a match type stuck on a parameter (`|Fst[A]|`) and an abstract type
  member of the row's class or of a class around it (`|M|`) are variables of their own, since
  their size depends on the parameters' types and not only on their sizes; a member reached
  through a path (`h.M`) stays open. A sequence, a recursion or a restricted constructor's
  builders leave the row `?`, and so does a match type alias's own row, which would be its
  variable alone (its reason names the unreduced match type).
- A reference to an open class or trait (neither sealed nor an enum) holds any tuple of the
  members a subclass supplies, as the method side reads a capability record (v1.md §2, closed
  world): each abstract member, and each concrete one a supplied template overrides, is worth its
  result raised to the product of its parameters; a concrete member nothing overrides is final
  code computed from the others and adds nothing. `trait Flag { def on: Boolean }` holds 2, a
  trait with no member one value, and `CanModifyP[S, S, A, A]` with an abstract `modify` and an
  overridden `replace` prints `(|S|^|S|)^(|A|^|A|)·(|S|^|S|)^|A|`. A parent the reading does not
  take, a self type, constructor parameters, an abstract type member no refinement sets to a type
  (each value picks its own; `Carrier { type X = Boolean }` reads its members at `Boolean`),
  a member hidden at a use site, an inline or polymorphic member and overriders it cannot settle
  are each the row's reason. An open class of the JDK (`Exception`) stays open to implementations.
  A library trait whose every member gives `Unit`, or the trait again, is one value
  (`ExecutionContext`, `Runnable`): what its members do is an effect.
- `EffectiveOmega` conflates unresolved and unsupported types and countable infinity;
  `EffectiveEpsilon0` ($\varepsilon_0$) is the tier marker above it and is coarse in the same way. A
  count too wide to materialize is never one of them unmarked (owner rulings 2026-12-21): a finite
  power whose exponent is too wide to raise (`(Int => Int) => Boolean`, $2^{2^{2^{37}}}$) reads
  $\omega$, and a tier coefficient too wide reads one unit of a tier above it, each marked as an
  upper bound (`Size.bounds`), so the row is an estimate (`~ω`) or, with estimates off, `?`. One
  unit of the tier above (`ω·t`) bounds every multiple of a finite or $\omega$ coefficient; at
  $\omega^n$, where `ω·ωⁿ` is $\omega^n$ again, the bound is $\varepsilon_0$. A power of a
  base at $\varepsilon_0$ is $\varepsilon_0$, exactly. A result that equals either marker is not by itself a mathematical result, and the
  $\varepsilon_0$ tier is countable, not uncountable.
- The traversal adds the alternatives of a union that lie below no other one, by the compiler's
  subtyping (`S | A.type` is `S` for a case `A` of `S`), and counts a case that two sealed families
  of it share once (§2). An intersection is not a minimum: it is its narrowest part, by the
  compiler's subtyping, or the closed world's meet of its parts (`World.meet`). That meet is the
  sum of the program's classes below every part, none where two parts share no instance, or, where
  every part is an open template (a trait or abstract class, not sealed), any tuple of the members
  of all the parts, a shared member counted once (owner ruling 2026-12-21: `A & B`, with one
  Boolean member each, is 4). It does not resolve generic definitions. An
  opaque alias is its representation's size where that is visible — inside the template that
  declares it, or, for a top-level one, inside its file's synthetic package object (the block's
  top-level definitions, its implicit classes and objects, and the companion objects of its
  top-level types — not its other classes, traits, enums or objects) — and a reference anywhere else
  is one value (v1.md §2, opaque types): `U(id: p.Ids.Id)` is 1. So is an abstract type member of
  an object that no code defines (`object Nec { type Type[+A] }`), wherever it is named. Forward
  references and recursion within a single compilation unit are resolved: the stored side solves
  the definitions as a system of equations by Kleene iteration from the empty type (§8), and
  abstract traits and sealed classes are folded from their concrete subtypes in the same unit, a
  subtype under two of a family's sealed levels counted once.
  Cycles through recognized continuations — holes (`=> X`, `=> Option[X]`, `() => X`), strict
  `Option[X]` fields, and function fields `D => X` with inhabited `D` — also take the greatest fixed
  point: a cycle adds its per-lap label space raised to $\omega$ under the §4 finite-program reading
  (finite labels $\omega$, infinite ones $\varepsilon_0$, one label $1$); `LazyList` and `Stream` follow the same
  rule. The label space is what each lap may choose: an arm's fields, which of several continuing
  arms or of a sealed parent's children in the cycle. Holes alone are no choice: `R(l: => R, r: =>
  R)` and `F(f: Int => F)` are the one knot, $\nu X.\, X\cdot X = 1$. An arm with one hole ends the unfolding
  where it takes a value outside the cycle (the finite part counts it); an arm with two holes or
  more continues through one while the others hold any value of their node, the cycle's own type
  included, so that is a label like any other (owner's ruling: `Bq2(t: => Bq2, b: Bq)` beside the
  stream `Bq1 extends Bq` is $\varepsilon_0$, and so is `Rb(b: Boolean, l: => Rb, r: => Rb)`, whose `r` holds
  any of $\omega$ trees). Each lap re-reads the
  definitions outside the cycle at the other cycles' completed values, so a sum's arm that holds
  only lazy values ($\mu = 0$) counts (`Pt` = `Pa(t: => Pt)` | the Boolean stream `Pb`: $n$ `Pa`
  then a `Pb`, $\mu X.\, \omega + X = \omega^n$). An arm's
  holes are read from how its fields' width grows with the cycle's, once per hole. A name under a
  by-name type or a function's result at any depth of a field (`p: (Boolean, () => X)`,
  `Option[() => X]`) continues the cycle too; a strict field may lie on it (`Cell(s: S)` beside
  `S(h: Boolean, t: => Cell)`), and a sealed parent passes through its children. A cycle is a
  strongly-connected group of the definitions that hold a value (each built in finitely many strict
  steps around lazy knots: `Kx(Nil, () => k)` for `Kx(kids: List[Kx], f: () => Kx)`), read without
  the arms that hold none and the names under an empty factor. Each lap reads a field with the
  cycle as one value (its label space), and an arm's degree in the cycle at one, two and three. A
  definition that holds no value keeps $\mu = 0$ (`K9(k: K9, m: => K9)`); a field naming the cycle both
  strictly and lazily (`Ks(p: (Ks, () => Ks))`) cannot be read, and a row on or reading such a
  cycle is `?` (`lazy cycle not completed`), because a lazy knot may build values $\mu$ omits (see
  [stored-value names](https://github.com/Constructive-Programming/scala-cardinality/blob/main/docs/research/stored-value-names.md)).
- A growing recursive component is widened to its tier, as §8 describes: a name that can reach
  itself and keeps growing is replaced by the tier it has grown into, so the iteration terminates.
  Separately, completion of each lazy/coinductive type combines its $\mu$ estimate and infinite
  contribution, then returns one unit of the total's highest tier ($\varepsilon_0$, $\omega^n$ or
  $\omega$) if it has an infinite term, otherwise the unchanged finite total. General addition
  retains infinite-tier coefficients; enclosing sums and source totals are not normalized this way.

[`ArticleCardinalitySpec`](https://github.com/constructive-programming/scala-cardinality/blob/main/core/src/test/scala/cardinality/capacity/ArticleCardinalitySpec.scala)
is the article-focused regression suite. Together with
[`SizeSpec`](https://github.com/constructive-programming/scala-cardinality/blob/main/core/src/test/scala/cardinality/capacity/SizeSpec.scala)
and [`CardinalitySpec`](https://github.com/constructive-programming/scala-cardinality/blob/main/core/src/test/scala/cardinality/capacity/CardinalitySpec.scala),
it separates implemented rules from executable **targets**:

| Area | Test contract |
| --- | --- |
| Base types, sums, products, and ADT normal forms | Asserted counts (or explicitly identified bit capacities) |
| Exponentials, currying, distributivity, the `0`/`1` rules, double negation | Asserted against independently known results |
| Finite powersets and finite-list boundary cases | Asserted for empty, singleton, and nontrivial element types |
| Polynomial sums across the four tiers | Asserted: $\omega + \omega = 2\omega$, lexicographic comparison, bilinear products, powers, and the zero/one identities |
| Parametric identity, projections, composition, contradiction, Option transformations | Pending: needs parametricity; the stored side does not count a polymorphic function value through the method solver |
| Recursive types (eager) with no base constructor | Asserted: least fixed points of the equation system; $\mu X.\, X$ counts $0$ |
| Recursive types (eager) with a base constructor | Asserted: the Kleene sup with degree tracked (§8) — $\omega$, $\omega^n$ or $\varepsilon_0$ — and an $\varepsilon_0$ payload never demoted |
| Lazy (coinductive) recursion through recognized continuations — holes, strict `Option[X]` fields, inhabited function fields `D => X`, sealed-parent pass-throughs | Asserted: each cycle adds its per-lap label space raised to $\omega$, then lazy-type completion normalizes the combined total ($\nu X.\, X = 1$, conaturals $= \omega$, endless $\nu X.\, (2\cdot X) = \omega$, `LazyList[String]` $= \varepsilon_0$); a cycle's label space counts its choices, not its holes ($\nu X.\, X\cdot X = 1$; a second hole holds any value of its node, so Boolean-labelled binary trees are $\varepsilon_0$), an empty label space stays $0$, and a chain of consumers sees the settled value |
| Coiteration blocked by a strict self argument (`x: X`) or a mention nested past the recognized forms (tuples, `Set[X]`, function domains, `Either`) | Totals keep the least-fixed-point value; rows on a blocked cycle a by-name or function field closes are `?` (`lazy cycle not completed`), never the under-count |
| Unions of open templates | Asserted as the plain sum, by convention (`OpenTemplatesSpec`) |
| A union alternative below another | Asserted: adds nothing (`OpenTemplatesSpec`) |
| A union of sealed families that share a case | Asserted: the case counts once (`DiamondFamiliesSpec`); at other type arguments, or between standard-library types, the sum is an upper bound |
| Intersections: narrowest part, the classes below every part, the tuple of open templates' members | Asserted (`StoredValueSoundnessSpec`, `OpenTemplatesSpec`); a meet it cannot decide is `?` with its reason |
| Functions from countably infinite domains | Asserted at $\omega^{c}$ into a finite codomain over a domain $c\omega + n$, and $\varepsilon_0$ into an infinite one (§3, §4) |
| Containers, rank-N and higher-kinded types, counts under extra laws | Targets with nothing behind them yet |

A pending example is a keyed expectation: it fails today, so specs2 reports it as pending and
prints the count the article derives next to the count the calculator returned. When the rule
is implemented the example starts holding, which specs2 turns into a failure, so support
cannot land behind a stale marker. A test that merely gets an infinity marker back for a
polymorphic or recursive type is not evidence that the rule is implemented: the same marker
also means "unresolved".

Implementation priorities are: keep exact, approximate, and unknown results distinct; apply
the finite algebra and the empty-type identities; resolve names and constructor structure
across compilation units; carry the greatest-fixed-point analysis through `Either`
and deeper-nested lazy continuations, and let a cycle's label space depend on its
own unfolding; then add binding- and variance-aware polymorphic reductions.

Run the focused regressions or the full suite with:

```sh
sbt 'testOnly ArticleCardinalitySpec SizeSpec'
sbt test
```
