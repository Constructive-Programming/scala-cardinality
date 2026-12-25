package cardinality.capacity

/** A size by its ε₀ and ω coefficients and its finite part, with no ωⁿ term. */
def tiers(epsilon: Int, omega: Int, finite: FinitePart): Size =
  Tiered(FinitePart.exact(epsilon), FinitePart.Zero, FinitePart.exact(omega), finite)()
