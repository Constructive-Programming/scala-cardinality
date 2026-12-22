package tastyquery

import tastyquery.Symbols.Symbol

/** Native stand-in for core's `DeclaredVariance`, which reads the flags by reflection: Scala Native
  * has none. `tastyQueryNative` widens tasty-query's protected `flags` to its package.
  */
private[tastyquery] object DeclaredVariance {

  def apply(symbol: Symbol): Boolean = symbol.flags.isAnyOf(Flags.Covariant | Flags.Contravariant)

}
