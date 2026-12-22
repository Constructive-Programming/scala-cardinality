package cardinality

import org.specs2.execute.PendingUntilFixed.*
import org.specs2.execute.{AsResult, Result}

/** An example the TASTy front end does not meet yet, by its class in the plan
  * (docs/plans/compiled-own-types.md: (c) and the rejected fixtures in "Switch-over: spec
  * inventory", uncompiled support in "Switch-over: done (S8)"). It still runs, reads as pending
  * while it fails, and fails once it passes, so no marker outlives what it waits for.
  * docs/plans/compiled-own-types/pending.txt lists every one (`PendingInventorySpec`).
  */
object Pending {

  /** Each class's reason, by the method that marks it: pending.txt's first column. */
  val reasons: Map[String, String] = Map(
    "knownLoss" -> "(c) known loss",
    "rejectedFixture" -> "rejected fixture, uncompiled support",
    "uncompiled" -> "uncompiled support: reads sources with no compiled classes"
  )

  /** (c) The TASTy front end refuses where the old one counted: not at parity yet. */
  def knownLoss[R: AsResult](body: => R): Result = waiting("knownLoss")(body)

  /** Its fixture is one scalac rejects: it comes back with uncompiled support. */
  def rejectedFixture[R: AsResult](body: => R): Result = waiting("rejectedFixture")(body)

  /** It reads sources with no compiled classes: it comes back with uncompiled support. */
  def uncompiled[R: AsResult](body: => R): Result = waiting("uncompiled")(body)

  private def waiting[R: AsResult](kind: String)(body: => R): Result =
    body.pendingUntilFixed(reasons(kind))

}
