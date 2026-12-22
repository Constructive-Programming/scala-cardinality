package tastyquery

import tastyquery.Symbols.Symbol

/** Whether a symbol's flags declare a variance (`+`, `-`). tasty-query keeps the flags protected:
  * declared in its package, and read through the method the bytecode keeps public. The native build
  * (core-native) has its own, without reflection.
  */
private[tastyquery] object DeclaredVariance {

  private val flagsOf = classOf[Symbol].getMethod("flags")

  def apply(symbol: Symbol): Boolean = {
    val flags = flagsOf.invoke(symbol).asInstanceOf[java.lang.Long].longValue
    flags.asInstanceOf[Flags.FlagSet].isAnyOf(Flags.Covariant | Flags.Contravariant)
  }

}
