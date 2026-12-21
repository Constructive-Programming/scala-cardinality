package cardinality.capacity

import cardinality.Pending
import cardinality.analysis.inhabitation.Inhabitation.Count
import org.specs2.Specification

// A throwable on the stored side (register D26): a JDK class outside the closed world (register
// D44), whose values may be of subclasses the program does not hold, so the estimate leaves it to
// its implementations rather than invent a size. Fixtures checked with scalac 3.9.0
// (`scala.IllegalStateException` excepted: the `scala` package does not alias it, which is the
// point).
class ThrowableSlotsSpec extends Specification {

  import Rows.*
  import Definition.Kind.*

  def is = s2"""
    A throwable slot is open to implementations, never a size     $openSlots
    every root-import spelling of a throwable is the open class    $spellings
    a constructor reads a throwable slot as the method side does    $constructorSlot
    a source class named Throwable is that class                   $shadowed
    a throwable the scala package does not alias is not one there  ${Pending.rejectedFixture(
      unaliased
    )}
  """

  private val failing: String =
    "package f\nenum Failure { case Missing(at: Int); case Failed(cause: Throwable) }\n" +
      "final class FailureException(val failure: Failure) extends RuntimeException(\"f\")"

  // Each read `unresolved[…]` before.
  def openSlots = {
    val found = rowsOf(
      "a/A.scala" -> ("package a\nfinal case class K1(e: Throwable)\n" +
        "final case class K2(e: Exception, i: IllegalArgumentException)\n" +
        "type K4 = Either[Throwable, Int]"),
      "f/F.scala" -> failing
    )
    (found(("a.K1", Class)) === "open[Throwable]")
      .and(found(("a.K2", Class)) === "open[Exception, IllegalArgumentException]")
      .and(found(("a.K4", Alias)) === "open[Throwable]")
      .and(found(("f.Failure", Enum)) === "open[Throwable]")
      .and(found(("f.FailureException", Class)) === "open[Throwable]")
  }

  // Each spelling is the class the compiler resolved, named as `openSlots` names it.
  def spellings =
    rowsOf(
      "a/A.scala" -> ("package a\nfinal case class K3(e: java.lang.Throwable, " +
        "f: scala.RuntimeException, g: java.util.NoSuchElementException)")
    )(("a.K3", Class)) ===
      "open[Throwable, RuntimeException, NoSuchElementException]"

  // A constructor is a method (v1.md §2): its row takes the method side's reading where the two
  // sides differ on purpose (owner ruling 2026-12-21), and a throwable is one such difference, an ω
  // transparent value there (register D26 (3)), open only on the stored side (D44), whose type rows
  // above stay open. Each was `?`, "open to implementations (Throwable)".
  //   - `K1(e: Throwable)`: one throwable, ω.
  //   - `FailureException(val failure: Failure)`: `Missing(at: Int) + Failed(cause: Throwable)`,
  //     2^32 + ω (the parent's argument is a constant, no position), an infinite space, so printed
  //     as the estimate's tier with the Int's capacity, `ω + ≤2^32`, as `Name(n: String, k: Int)`
  //     prints `≤2^32·ω` (GroundTypesSpec).
  //   - `K7(e: Throwable, b: Boolean)`: ω × 2, printed 2ω.
  def constructorSlot = {
    val files = List(
      "F.scala" -> failing,
      "A.scala" -> ("package a\nfinal case class K1(e: Throwable)\nfinal class K7(e: Throwable, b: Boolean)\n" +
        "final class Chain(e: Throwable, next: Option[Chain])")
    )
    (constructor("a.K1.<init>", files*).render === "ω")
      // A recursive position the method side refuses stays refused, with its own reason: the
      // estimate's size stands for it only where it gave no reason, and the open one is not shown.
      .and(constructor("a.Chain.<init>", files*) must beLike {
        case Count.Unresolved(reasons) =>
          reasons must contain(beMatching("recursive type not read: .*"))
      })
      .and(constructor("f.FailureException.<init>", files*).render === "ω + ≤2^32")
      .and(constructor("a.K7.<init>", files*).render === "2ω")
  }

  // One Boolean field: 2.
  def shadowed =
    rowsOf(
      "a/A.scala" -> "package a\nfinal class Throwable(val b: Boolean)\nfinal case class K5(t: Throwable)"
    )(("a.K5", Class)) === "2"

  def unaliased =
    rowsOf("a/A.scala" -> "package a\nfinal case class K6(e: scala.IllegalStateException)")(
      ("a.K6", Class)
    ) === "unresolved[scala.IllegalStateException]"

}
