# Reading a report

A report answers two different questions. Keep them apart; the same type has a number in
each.

- **Stored-value estimate** — how many values an instance of a definition can hold. A
  `case class Pixel(shade: Byte, on: Boolean)` holds $2^9$ values.
- **Implementation cardinality** — how many pure, total implementations a method or
  constructor signature admits with everything in scope. `def choose[A](x: A, y: A): A`
  has 2.

A module is one value: the declared types of its members are not part of its stored-value
estimate, so a module with two `String => String` methods and one `String` field holds one
value. Each of those methods has an implementation-cardinality row of its own.

## A row

```
≤2^32·|A|  example.Holder[A]  class     Light.scala:11  depends on its instantiation (A)
ε₀         example.Reducer    class     Light.scala:20
2ω         example.Cursor     class     Light.scala:16
ω          example.Succ       class     Natural.scala:7
3          example.Light      abstract  Light.scala:3
2          example.Custom     class     Light.scala:5
```

The columns are the number, the definition, its kind, its source position, and the reason
when the number is not exact.

| Mark | Meaning |
| --- | --- |
| `0` | No total value: `Nothing`, or a recursive type with no base case. |
| `1` | Exactly one value: `Unit`, a singleton, a pure lazy self-wrapper. |
| `n` | A finite count, exact up to 127. Above that, a bit capacity: $\le 2^{32}$. |
| `ω` | Countably infinite: `String`, a productive recursive type such as `Nat`, a list of a finite type, `Boolean` from an infinite domain. |
| `ωⁿ` | A finite power of $\omega$ above one: a product of two infinite types, e.g. `(String, String)` or `(Nat, Nat)`. |
| `ε₀` | A power of $\omega$ without bound: a list of an infinite type (`List[String]`) or a function space with infinite domain and codomain (`String => String`). |
| `\|A\|`, `≤2^32·\|A\|`, `\|A\|^\|S\|` | A formula: the row's size as a function of the sizes of the types its parameters are instantiated at. It is exact: put the sizes in and you get the row's size at that instantiation (`Holder[Boolean]` is $2^{32}\cdot 2$). See [Formulas](#formulas). |
| `~n`, `~ω` | An estimate: the exact reading refused, and a fallback reading gave a number. The `estimated:` lines under the row say how, each labelled a lower bound, an upper bound or a guess (`a recursive occurrence read as one value`). Where a reading offers bounds both ways, the upper bound is shown. A count too wide to materialize is an upper bound at a tier above its own (`~ω` for a finite power, `~ε₀` for a coefficient at `ωⁿ`): read the tier as a ceiling, not as the count's. Estimates count in the totals like exact rows; read one as a refactoring signal, not a proof. `~` may stand before a formula too. |
| `?` | The calculator could not bound it, even as an estimate. The reason names what stopped it ([Reasons](#reasons)). `?` is not a proof of infinity. |
| `—` | No cardinality of its own, such as an abstract type. |

## Formulas

A definition over its own type parameters has no single size, but its size is often a formula
in theirs. Where it is, the row prints that formula, and the report adds a legend line,
`|A|: the size of the type A a row is instantiated at`.

| Definition | Row |
| --- | --- |
| `Holder[A](value: A, count: Int)` | `≤2^32·\|A\|` |
| `Getter[S, A](read: S => A)` | `\|A\|^\|S\|` |
| `Lens[S, A](get: S => A, set: (S, A) => S)` | `\|A\|^\|S\|·\|S\|^(\|A\|·\|S\|)` |
| `Box[A](o: Option[A])`, `Pair[A, B](e: Either[A, B])` | `\|A\| + 1`, `\|A\| + \|B\|` |
| `Bag[A](s: Set[A])`, `Table[K, V](m: Map[K, V])` | `2^\|A\|`, `(\|V\| + 1)^\|K\|` |
| `type Pred[X] = X => Boolean` | `2^\|X\|` |

Besides a type parameter, three things become a variable of their own, because their size is a
function of the parameters' types and not of their sizes alone:

- a higher-kinded parameter applied, `|F[A]|`: `Wrap[F[_], A](fa: F[A], a: A)` is `|A|·|F[A]|`;
- a match type stuck on a parameter, `|Fst[A]|`;
- an abstract type member of the definition's class, `|M|`.

A row whose size the algebra does not build as a formula (a sequence, a recursion over a
parameter, a member reached through a path) stays `?` with its reason. A match type alias's own
row (`type Fst[T] = T match …`) would be its variable alone, which says nothing, so it is `?`
with the reason `unreduced match type Fst[T]`.

## Traits and abstract classes

A trait or abstract class has no row number of its own (`—`), but a field of one does. A value
of an unsealed trait is any tuple of what its members return: the closed world says no
implementation exists outside the sources, and a value is observed through its members. Each
abstract member, and each concrete member a class in the sources overrides, counts as its
result raised to its parameters; a concrete member nothing overrides is fixed code.

| Trait | A field of it holds |
| --- | --- |
| `trait Marker` | 1 |
| `trait Flag { def on: Boolean }` | 2 |
| `trait Pick { def pick(a: Boolean): Boolean }` | $2^2$ = 4 |
| `trait CanModifyP[S, T, A, B] { def modify(f: A => B): S => T }` at `[S, S, A, A]` | `(\|S\|^\|S\|)^(\|A\|^\|A\|)` |
| `Carrier { type X = Boolean }`, with `to(b: Boolean): X` and `from(x: X): Boolean` | $2^2 \cdot 2^2$ = 16 |

A sealed trait is the sum of its cases instead. A JDK class anyone may extend (`Exception`) stays
open to implementations.

## Reasons

A row that is not a plain number names why, grouped in this order (the first group present
decides how the summary counts the row):

| Group | Summary | Examples |
| --- | --- | --- |
| `unresolved: …` | unresolved | a name the sources do not supply (on a method or constructor row, `unresolved: unresolved type: X`); `not read from compiled classes yet: …`, a form the calculator does not read yet, a trait among them (`not read from compiled classes yet: open class with a polymorphic member: Traverse.zipWithIndex`, `… an abstract type member: Optic.X`, `… a member hidden at a use site`, `… constructor parameters`, `… a self type`) and an intersection the model counts (`… an intersection with a part that is no class: …`); `estimates contradict: …`, two readings of an estimate that disagree (a bug to report) |
| `open to implementations (…)` | unbounded by an open abstraction | on a definitions row, an `Exception` or other JDK class outside the closed world (D44), which a method or constructor row reads as data, ω; listed here too, though no implementation is missing, a type a value chooses: a sealed case hiding a type of its own (`Fused.M0`), an abstract type member through a path (`x.Z`) |
| `depends on its instantiation (…)` | instantiation-dependent | a type parameter (`A`, `F[_]`), a class's abstract type member (`member M`), an unreduced match type; a formula row is counted here |

Sizes are polynomials $a\cdot\varepsilon_0 + b\cdot\omega^n + c\cdot\omega + m$, compared
lexicographically by tier, highest first. `ωⁿ` stands for every finite power of $\omega$ above
one: the calculator tracks the power but reports the tier.

Addition is componentwise, so two countable alternatives stay $2\omega$
(`Either[String, String]`) instead of collapsing into one $\omega$. Products multiply:
`(Boolean, String)` is $2\omega$, `(Int, String)` is $\le 2^{32}\cdot\omega$, and
`(String, String)` is $\omega^2$, printed `ωⁿ`. So `Cursor(at: Nat, open: Boolean)` above
is $2\omega$, and every narrowing shows: a finite factor beside an infinite one shrinks the
coefficient, and removing one of two infinite factors drops the row a tier.

A recursive type settles at the limit of its unfoldings: `Nat` is $\omega$, a pair of `Nat`s
$\omega^n$, and a list of `String`s $\varepsilon_0$, since each element multiplies by $\omega$
and the length has no bound.

The same tiers count method implementations, which are not capped at $\omega$:
`def f(b: Byte): String` admits $\omega^{256}$, printed `ωⁿ`, `def f(b: Boolean): Option[Any]`
admits $(\omega + 1)^2$, printed `ωⁿ + 2ω + 1`, and `def f(s: String): String` admits
$\varepsilon_0$.

## Shrinking a number

The report is only useful if the next change lowers it. Four moves cover most code:

1. **Replace `String` with an `enum`.** A free-text field admits $\omega$ values; the cases the
   domain actually has are a handful. Validation at the boundary becomes the type. A
   `List[String]` of such values drops from $\varepsilon_0$ to $\omega$.
2. **Replace boolean flags with a sum.** Three independent `Boolean`s hold 8 states, most
   illegal. One `enum` with the legal combinations holds exactly those.
3. **Replace a sentinel with `Option` or a case.** `-1`, `""` and `null` each add a value
   the type cannot distinguish from a real one. `Option[A]` names the absence.
4. **Replace a record with a capability.** A function that needs `CanModify[T, String]`
   does not need to know `T`'s fields. Fewer fields in scope means fewer states to
   consider, and the contract is the signature.

Apply one move, re-run `cardinalityReport`, and keep the diff. A count that falls is a
reviewable improvement; a count that rises is a question for the author.

## In CI

`target/cardinality/report.txt` is a plain text file. Keep it as a build artifact, or
commit a baseline and diff it on each change. A PR that widens a type shows the new number
next to the old one; a PR that narrows one shows the improvement. The
[bibliography](references/bibliography.md) page links the baselines this repository keeps.
