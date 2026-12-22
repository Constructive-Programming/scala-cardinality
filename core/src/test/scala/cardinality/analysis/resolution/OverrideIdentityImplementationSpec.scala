package cardinality.analysis.resolution

import cardinality.Pending
import cardinality.analysis.inhabitation.*
import cardinality.reporting.Report
import org.specs2.Specification

class OverrideIdentityImplementationSpec extends Specification {
  import Inhabitation.Count

  def is = s2"""
    Direct inherited declaration identity
      substitutes tuple constructors and alpha-renames method binders $tuple
      retains qualified parent and constructor identities             $qualified
      substitutes sum constructors without supplying reverseGet       $sum
      keeps unrelated inherited capabilities                         $capability
      does not identify nominal products with tuples                  $nominal
      settles the identity in an object that implements the member    $nominalObject
      keys an imported constructor by the path its import binds        ${Pending.knownLoss(
      imported
    )}
      keeps a foreign method binder distinct from a class binder       $foreignBinder
      does not drop declarations at matching offsets in other files    ${Pending.rejectedFixture(
      fileIdentity
    )}
      preserves a same-name overload with different arity              $overload
      recognizes transparent alias equivalence                          $alias
      reads a covariant return as the override it is                  $covariance
      ignores parameter annotations when identifying the target slot     $annotated
  """

  private def analyze(files: (String, String)*): List[Report.Entry] =
    cardinality.Compiled.analyze(cardinality.Compiled.inputs(files*))

  private def count(source: String): Count =
    analyze("Identity.scala" -> source).find(_.name == "Instance.get").get.count

  def tuple =
    count("""
      trait Base[F[_,_]] { def get[X,A](fa:F[X,A]):A }
      object Instance extends Base[Tuple2] {
        def get[Y,B](fa:(Y,B)):B = fa._2
      }
    """) === Count.Finite(1)

  def sum =
    count("""
      trait Base[F[_,_]] { def get[X,A](a:A):F[X,A] }
      object Instance extends Base[Either] {
        def get[X,A](a:A):Either[X,A] = Right(a)
      }
    """) === Count.Finite(1)

  def qualified =
    count("""
      object Parent { trait Base[F[_,_]] { def get[X,A](fa:F[X,A]):A } }
      object Instance extends Parent.Base[scala.Tuple2] {
        def get[X,A](fa:(X,A)):A = fa._2
      }
    """) === Count.Finite(1)

  def capability =
    count("""
      trait Base[A] { def get(a:A):A; def seed:A }
      abstract class Instance[A] extends Base[A] {
        def get(a:A):A = a
      }
    """) === Count.Finite(2)

  def annotated =
    count("""
      trait Base[A] { def get(a:A):A }
      abstract class Instance[A] extends Base[A] {
        def get(@scala.annotation.unused a:A):A = a
      }
    """) === Count.Finite(1)

  // An open template: in a final one (an object) a same-shaped member implements or overloads the
  // declaration, which is then never a capability, and the identity is not asked. Whether or not
  // the tuple member overrides `Base.get`, an inherited `get[X, A](fa: Pair[X, A]): A` is
  // `∀X A. X → A → A ≅ 1` (capabilities PB1: the known projection), so it adds nothing: `fa._2` — 1.
  def nominal =
    count("""
      case class Pair[X,A](x:X,a:A)
      trait Base[F[_,_]] { def get[X,A](fa:F[X,A]):A }
      abstract class Instance extends Base[Pair] {
        def get[X,A](fa:(X,A)):A = fa._2
      }
    """) === Count.Finite(1)

  // In an object (a final template) the member implemented with `Pair[X,A]` is that body, not a
  // capability: `fa.a` is the only `A` — 1. (`(X,A)` there would leave `Base.get` unimplemented,
  // which 3.9.0 rejects, so the open twin above carries the tuple question.)
  def nominalObject =
    count("""
      case class Pair[X,A](x:X,a:A)
      trait Base[F[_,_]] { def get[X,A](fa:F[X,A]):A }
      object Instance extends Base[Pair] {
        def get[X,A](fa:Pair[X,A]):A = fa.a
      }
    """) === Count.Finite(1)

  // `Foreign` is withheld: an unsupplied declaration whose members may yield the A, `?` (v1.md §2).
  // Today the front end refuses Instance.get first for inherited members it does not read.
  def imported =
    count("""
      import external.Foreign
      trait Base[F[_,_]] { def get[X,A](fa:F[X,A]):A }
      abstract class Instance extends Base[Foreign] {
        def get[X,A](fa:Foreign[X,A]):A = ???
      }
    """ + cardinality.Compiled.withheld("package external\nclass Foreign[X, A]")) must beLike {
      case Count.Unresolved(reasons) =>
        reasons === List(
          "not read from compiled classes yet: a member the classpath does not hold: external"
        )
    }

  // The method binder `A` of `other` is its own, not the class's: `other: ∀A. A` is the empty type
  // (capabilities PB1), so the environment is vacuous — 1.
  def foreignBinder =
    count("""
      trait Base[A] { def other[A]():A }
      abstract class Instance[A] extends Base[A] { def get(a:A):A = a }
    """) === Count.Finite(1)

  def overload =
    count("""
      trait Base[A] { def get(a:A,b:A):A }
      abstract class Instance[A] extends Base[A] { def get(a:A):A = a }
    """) === Count.Countable

  def alias =
    count("""
      type Alias[A] = A
      trait Base[A] { def get(a:Alias[A]):A }
      abstract class Instance[A] extends Base[A] { def get(a:A):A = a }
    """) === Count.Finite(1)

  // Members match by parameters (SLS 5.1.3): a same-parameter member with a non-conforming result
  // is a type error, so `get(a: A): A` overrides `get(a: A): Any` — the only A is a: 1.
  def covariance =
    count("""
      trait Base[A] { def get(a:A):Any }
      abstract class Instance[A] extends Base[A] { def get(a:A):A = a }
    """) === Count.Finite(1)

  def fileIdentity = {
    // `seed` is a closed value of `get`'s environment: kept, it raises the four Boolean
    // endomorphisms to one per value of `seed` (4^2); dropped, it would leave 4.
    val entries = analyze(
      "One.scala" -> "def get(a:Boolean):Boolean = a",
      "Two.scala" -> "def seed: Boolean"
    )
    entries.find(_.name == "get").get.count === Count.Finite(16)
  }

}
