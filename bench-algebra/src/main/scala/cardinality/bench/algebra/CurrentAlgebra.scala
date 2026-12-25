package cardinality.bench.algebra

import cardinality.capacity.*

/** The analyzer's own carrier, `Size`: the four tiers of `ModelAlgebra`, with coefficients exact up
  * to 127 and rounded bit capacities above. `Verify` holds it to the same projections and
  * comparison signs as the other backends; `project` is the renderer reports use.
  */
final class CurrentAlgebra extends Algebra {
  type Value = Size
  def number(n: Int): Size = Tiers.finite(FinitePart.exact(BigInt(n)))
  def omega: Size = EffectiveOmega
  def add(a: Size, b: Size): Size = a + b
  def multiply(a: Size, b: Size): Size = a * b
  def power(a: Size, exponent: Size): Size = a.pow(exponent)
  override def compare(a: Size, b: Size): Int = Size.order.compare(a, b)
  override def project(a: Size): String = a.render
  override def render(a: Size): String = a.render
}
