# Counting Methods

The second number a report gives is the count of canonical **pure, total, parametric
implementations** a method or constructor admits with everything in scope — what it can
access, capture or call. `def choose[A](x: A, y: A): A` has 2 (`x` or `y`). A constructor
is counted as the product of its parameters' value spaces: `Pair[A](x: A, y: A)` has 4
ways to build its product, `IntArrBuilder(initialCapacity: Int)` is $2^{32}$, and
`Slice(arr: Array[Any], offset: Int, length: Int)` is $\omega$.

This is a different question from the stored-value estimate on the data type: `Pair[Int]`
still holds $2^{64}$ values. A parameter whose space the estimate cannot read whole — a type
parameter nobody supplied, a name outside the sources — stays with the shape model, which
names it.

The rules below follow Alex Knvl's
[Counting type inhabitants](https://web.archive.org/web/20181221193229/https://alexknvl.com/posts/counting-type-inhabitants.html)
(24 November 2018). `ReferenceInhabitantsSpec` is the executable form of the examples.

## The rules

- Inhabitants are counted up to **observational equivalence**: renaming, beta/eta
  expansion and a redundant `case` analysis do not make two expressions different
  inhabitants.
- $\mathit{Void} \sim 0$, $() \sim 1$, $\mathit{Bool} \sim 2$, $\mathit{Int} \sim 2^{32}$. On the method side a ground type is a
  supplied one case-split into $\lvert G\rvert$ identical branches (one goal raised to $\lvert G\rvert$), so
  $\mathit{Int} \to \mathit{Int} \sim 2^{(2^{37})}$ exactly. `String` is $\omega$ and its split raises the goal to $\omega$: $0$ or $1$ stay, a finite goal $b \ge 2$ gives $\omega$, an infinite one $\varepsilon_0$
  ([ground scalar types](https://github.com/Constructive-Programming/scala-cardinality/blob/main/docs/research/ground-scalar-types.md)).
- A coproduct adds: $\mathit{Either}\ a\ b \sim \lvert a\rvert + \lvert b\rvert$, and $\mathit{Option}\ a \sim 1 + \lvert a\rvert$.
- A product multiplies: $(a, b) \sim \lvert a\rvert \cdot \lvert b\rvert$; the empty product is $1$ and an empty
  alternative is $0$.
- A function is an exponential: $a \to b \sim \lvert b\rvert^{\lvert a\rvert}$, with $1 \to a \sim a$, $0 \to a \sim 1$ and
  $a \to 0 \sim 0$ for inhabited `a`. The cases of a sum multiply, and a function space that reaches
  $\varepsilon_0$ is one $\varepsilon_0$: `Option[List[String]] => Boolean` is $\varepsilon_0$.
- Universal quantification counts a **free** type parameter as one atom, never as a type of
  unknown finite size. $\forall a.\, a \to a \sim 1$, $\forall a.\, (a, a) \to a \sim 2$,
  $\forall a.\, (a, a) \to (a, a) \sim 4$, $\forall a.\, (a, b) \to a \sim 1$.
- A polymorphic value's arguments are consumed as a product: $(a, b) \to c \sim a \to b \to c$
  and $a \to (b, c) \sim (a \to b)\cdot(a \to c)$.
- A recursive type is a least fixed point:
  $\forall a.\, (a \to a) \to a \to a \sim \mu x.\, 1 + x \sim \aleph_0$, and
  only when a starting inhabitant exists: $\forall a.\, (a \to a) \to a \sim 0$,
  $\forall a.\, (a, a) \to a \sim 2$. Declared data over no type parameter is its fixed point as a
  value space: $\mathit{Nat} = \mu x.\, 1 + x \sim \omega$, so $\mathit{Nat} \to \mathit{Bool} \sim 2^\omega = \omega$
  (register D51). Over a type parameter it is a list of its nodes before a leaf:
  $\mathit{Tree}\ a = \mu x.\, a + x^2$ is an $a$ after a list of $a$, so
  $\forall a.\, \mathit{Tree}\ a \to a \sim \omega$ (register D52).
- Method counts are not capped at $\omega$. They use the four tiers of the stored side,
  $a\cdot\varepsilon_0 + b\cdot\omega^n + c\cdot\omega + n$ with exact coefficients:
  $1 \to (\mathit{Nat}, \mathit{Nat})$ counts $\omega^n$ and
  $\mathit{Nat} \to \mathit{Nat}$ counts $\varepsilon_0$. A recursion settles at its Kleene sup with its degree tracked ([counting data](counting-data.md) §8); one whose coefficients
  outgrow the exact budget is read in the stored side's capacity arithmetic and reported
  as a bound. A cycle reached through a rule that carries a reason is `?`.
- Negation: $x \to 0$ has at most one inhabitant, and $\mathit{Set}\ a$ is a predicate $a \to \mathit{Bool}$, so
  $\lvert\mathit{Set}\ a\rvert = 2^{\lvert a\rvert}$.

$\omega$ is a productive cycle: `def use[A](x: A, step: A => A): A` can return `x`, `step(x)`,
`step(step(x))`, … — countably many. A cycle with no starting inhabitant is $0$, not $\omega$.
An enclosing value, a callable producer and a product projection all count as captures,
and a type parameter's identity is per binder, so a shadowed `A` is not an outer `A`.

What the analysis cannot read is `?`, with the reason. The section header sums the reasons
into a triage list:

```
Generic method / constructor implementation cardinalities
  53 signatures: 41 finite · 3 ω · 9 unresolved
  8 unresolved on: unresolved type
  1 unresolved on: given environment not resolved

4  example.Pair.<init>  Pair[A](left: A, right: A)  Light.scala:11  [constructor]
1  example.Accessor.get  get[X, A](fa: (X, A)): A  Accessor.scala:18  [method]
    captures: tupleAccessor
```

## Repeated arguments

`Type.Repeated(T)` in a method or constructor parameter is a finite, possibly empty
sequence of `T`, not one supplied `T`: $\sum_{n=0}^{\infty} X^{n}$. Parameter clauses keep their ordering
and binder identities. This is a pure, total implementation count, not a stored-value
estimate for Scala's `Seq` representation.

- A sequence whose element shape is structurally empty has just the empty sequence, so it
  normalizes to `Unit`. Structural emptiness includes `Nothing`, sums of empty
  alternatives, and products with an empty field.
- A structurally singleton result (`Unit`, products of singleton results, one-alternative
  singleton sums, or functions returning singleton results) has one implementation even
  when repeated arguments are supplied.
- Sequence introduction has the canonical constructors `Nil` and `Cons`. Without a way to
  produce an element, only `Nil` is available. With a productive element construction, the
  productive-cycle proof gives `ω`: sequences of length 0, 1, 2, … are distinguishable.

| Signature or shape goal | Count | Reason |
|---|---|---|
| `def ignore[A](xs: A*): Unit` | `1` | Only the `Unit` result is observable |
| `def pick[A](x: A)(xs: Nothing*): A` | `1` | `xs` is necessarily empty |
| `case class Empty(xs: Nothing*)` constructor | `1` | The only field sequence is empty |
| Sequence-of-`A` shape goal with no `A` producer | `1` | Only `Nil` |
| Sequence-of-`A` shape goal with `x: A` | $\omega$ | Productive `Cons` cycle, distinct lengths |
| `def use[A](x: A)(fs: (A => A)*): A` | $\varepsilon_0$ | `x` alone for no function; `x`, `f(x)`, `f(f(x))`, … at every other length |
| `def last[A](xs: A*): A` | `0` | The empty sequence has no `A` |
| `def head[A](xs: A*): Option[A]` | $\omega$ | `None` for the empty one, two answers at every other length |
| `def first[A, B](xs: List[A], b: B): B` | `1` | The elements give no `B`, at any length |

A supplied sequence is read by its length, as a sum is by its cases: the count is the product of the
counts at every length, with that many elements supplied. Two answers at a nonempty length stay two at
every longer one, which gives $\omega$ ($\varepsilon_0$ where they are infinitely many); one answer at a length whose elements give every type they
can is the only one from there on. It holds wherever the sequence sits: a parameter, a field, a case of
a sum, what a function returns. Where the elements give more than three types, and the lengths read do
not settle the count, it is `?`, or a lower bound:

> sequence elimination: a longer sequence than those counted may have more answers

Element types still use the ordinary resolver and environment checks. General `Seq[T]`
names, aliases and collection methods are not resolved by this feature.

## What the reference supports that the solver does not

- Rank-N quantification and Yoneda-style reasoning: a plain higher-kinded binder is read as
  a rigid, uninterpreted constructor (`F[A]` and `F[B]` are distinct base types; see
  [higher-kinded binders](https://github.com/Constructive-Programming/scala-cardinality/blob/main/docs/research/higher-kinded-binders.md)),
  so $\forall f.\, f\ A \to f\ B$ counts 0 without evidence and 1 with `A =:= B`, but variant or bounded constructor binders are refused rather than guessed.
- Laws, but for a short list: a law is an extra condition on inhabitant counts. The first assumed is that a
  supplied member with the type of `map` (`contramap`, `dimap`, `bimap`, …) maps by the identity to
  the same value, an `imap` beside a `map` being that map and a `void`
  the map to the unit. So `f: A => B` and an `fa: F[A]` beside a
  `Functor[F]` give one `F[B]`, not infinitely many. The others are the monad laws of a `flatMap`
  and the applicative laws of an `ap` or a `product`: `pure` and `flatMap` beside an `a: A` give one
  `F[A]`, and beside an `fa: F[A]` ω, since `fa` may run any number of times. They are assumed of
  what the code is given: an implementation of `Functor` is counted whether or not it is lawful.
- Non-regular types such as `Set` beyond the $2^{\lvert a\rvert}$ identity, and types whose inhabitants
  depend on instance methods the model cannot see.

## Where the solver is deliberately narrower

- It counts **canonical pure, total parametric constructions**: no divergence, effects,
  casts or unsafe equality.
- `Any`, `AnyRef`, `Matchable` and `AnyVal` are read by their place in their own arrow: $1$
  in an input, $\omega$ in an output. A union is a sum only where a class test is its eliminator
  ([top types and unions](https://github.com/Constructive-Programming/scala-cardinality/blob/main/docs/research/top-types-unions.md)).
- An opaque callable is unconstrained, so applying it repeatedly is countable
  ($\forall a.\, (a \to a) \to a \to a \sim \aleph_0$); a callable the source set defines is a specific
  inhabitant of its type, whose values a total parametric body can only draw from the
  environment.
- What the fragment cannot decide is `?` with a reason, never a finite guess and never an
  invented infinity.
