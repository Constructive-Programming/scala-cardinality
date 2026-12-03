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
?   example.Holder[A]  class     Light.scala:11  depends on its instantiation (A)
ε₀  example.Reducer    class     Light.scala:20
2ω  example.Cursor     class     Light.scala:16
ω   example.Succ       class     Natural.scala:7
3   example.Light      abstract  Light.scala:3
2   example.Custom     class     Light.scala:5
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
| `~n`, `~ω` | An estimate: the exact reading refused, and a fallback reading gave a number. The `estimated:` lines under the row say how, each labelled a lower bound, an upper bound or a guess (`a recursive occurrence read as one value`). Estimates count in the totals like exact rows; read one as a refactoring signal, not a proof. |
| `?` | The calculator could not bound it, even as an estimate. The row names the type that stopped it. `?` is not a proof of infinity. |
| `—` | No cardinality of its own, such as an abstract type. |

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
