# Overview

The calculator answers two different questions. Keep them apart; the same type has a
number in each.

- [Counting data](counting-data.md) — the stored-value side: how many values a type can
  hold. Sums add, products multiply, functions are exponentials.
- [Counting methods](counting-methods.md) — the implementation side: how many pure, total
  implementations a method or constructor signature admits.

Both sides share the same algebra: sizes are polynomials
$a\cdot\varepsilon_0 + b\cdot\omega^n + c\cdot\omega + n$, added componentwise, so two countable
alternatives stay $2\omega$, and multiplied tier by tier, so a pair of them is $\omega^n$. The reference pages
state the rules and the limits; the [evidence register](https://github.com/Constructive-Programming/scala-cardinality/blob/main/docs/research/code-cardinality-foundations.md)
carries the derivation.
