package cardinality.analysis.resolution

import cardinality.Pending
import cardinality.analysis.InventoryFixtures
import cardinality.analysis.inhabitation.*
import org.specs2.Specification

class MethodTypePlaceholderSpec extends Specification with InventoryFixtures {
  import Inhabitation.Count

  def is = s2"""
    Placeholder syntax
      beta applies a partially applied function constructor       $partial
      resolves applied holes nested inside a product              $nested
      normalizes holes in named constructor aliases               $alias
      analyzes constructor inputs through the same hole rule      $constructor
      preserves free binders even with generated-name collisions  $hygiene
      keeps existential result construction separate from capture $existential
      retains upper and lower existential bounds in diagnostics   ${Pending.knownLoss(bounds)}
      applies a placeholder constructor argument                  $higherKinded
      rejects placeholder application with the wrong arity        ${Pending.rejectedFixture(arity)}
  """

  override protected def path = "Placeholder.scala"

  private def count(code: String): Count = count(code, "pick")

  def partial =
    count("def pick[A](x: A): (Function1[A, *])[A] = a => a") === Count.Finite(2)

  def nested =
    count(
      "case class MultiFocus[A](value: A)\n" +
        "def pick[A](x: A): MultiFocus[(Function1[A, *])[A]] = ???"
    ) === Count.Finite(2)

  def alias =
    count(
      "type FromUnit = Function1[Unit, *]\n" +
        "def pick[A](x: A): FromUnit[A] = ???"
    ) === Count.Finite(1)

  def constructor =
    // The supplied endomorphism is opaque, unlike the closed polymorphic identity: a field
    // can be identity, f, f composed with f, and so on.
    count("case class Holder[A](f: (Function1[A, *])[A])", "Holder.<init>") === Count.Countable

  def hygiene =
    count(
      "def pick[cardinalityHole0, B](x: cardinalityHole0): " +
        "(Function1[cardinalityHole0, *])[B] = ???"
    ) === Count.Finite(0)

  def existential =
    refused(count("def pick(x: Option[?]): Option[?] = x"), "existential wildcard")

  def bounds =
    bySource(count)(
      "? <: A" -> "def pick[A](x: Option[? <: A]): A = ???",
      "? >: A" -> "def pick[A](x: Option[? >: A]): A = ???"
    )

  // F = [h] =>> A => h makes the field `A => A`: `a => a` or `_ => x`.
  def higherKinded =
    count(
      "case class MultiFocus[F[_], A](value: F[A])\n" +
        "def pick[A](x: A): MultiFocus[Function1[A, *], A] = ???"
    ) === Count.Finite(2)

  def arity =
    refused(count("def pick[A](x: A): (Either[*, *])[A] = ???"), "arity")

}
