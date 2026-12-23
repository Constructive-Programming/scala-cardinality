package cardinality.compiled

import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.Inhabitation.Shape

/** Why a type is not read: a form not covered yet, a refusal of the model, or a type parameter an
  * estimate reads as `shape`, logged as `guess` where something names it (`Unread.settled`).
  */
private[compiled] enum Unread {
  case Uncovered(what: String)
  case Refused(reason: String)
  case Guessed(reason: String, guess: String, shape: Shape)
}

private[compiled] object Unread {

  /** A type parameter's reading where a type names it: its guess where a row is collecting. */
  def settled(read: Either[Unread, Shape]): Either[Unread, Shape] = read.left.flatMap {
    case Guessed(reason, guess, shape) => Estimates.fallback(guess)(shape).toRight(Refused(reason))
    case why                           => Left(why)
  }

}
