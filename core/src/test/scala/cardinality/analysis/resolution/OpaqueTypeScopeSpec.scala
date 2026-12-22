package cardinality.analysis.resolution

import scala.compiletime.testing.typeChecks

import cardinality.analysis.*
import cardinality.analysis.inhabitation.*
import org.specs2.Specification

class OpaqueTypeScopeSpec extends Specification {
  import Inhabitation.Count

  def is = s2"""
    Opaque representation visibility
      resolve generic wraps in the defining object              $objectScope
      retain visibility in nested defining-object scopes        $nestedScope
      resolve top-level definitions in the same source           $topLevelScope
      resolve the named top-level companion scope                $companionScope
      count the six Direct-like wrapper signatures               $directLikeSignatures
      read an opaque type outside its scope as one value         $oneValue
      read an object's type no code defines as one value         $undefinedType
      keep an object's undefined types apart as arguments        $undefinedKeys
      keep unrelated same-file objects opaque                   $unrelatedObject
      keep same-package definitions in other files opaque        $otherFile
      keep public aliases from leaking representations           $exportedAlias
      keep alias chains from changing the observing scope         $aliasChain
      allow external aliases when used from the defining scope   $externalAliasInside
      preserve declaring binders under method shadowing           $shadowing
      count both constructor capture and input without shadowing $nonShadowing
      count just the input when no constructor capture exists     $inputOnly
      keep representations hidden through constructor fields     $productBoundary
      keep inherited declarations hidden from an external caller $inheritedBoundary
      preserve failed inherited opaque argument substitutions    $inheritedArgumentBoundary
      keep type-lambda aliases hidden outside their scope         $lambdaBoundary
      read a higher-kinded opaque type inside its scope           $higherKindedBoundary
      compile the visibility rules with Scala, not just parsing  $compiledVisibility
  """

  private def inputs(files: (String, String)*): List[cardinality.Compiled.Input] =
    files.toList.map { (path, code) =>
      cardinality.Compiled.Input(path, code)
    }

  private def count(name: String, files: (String, String)*): Count =
    cardinality.Compiled.analyze(inputs(files*)).find(_.name == name).get.count

  // Outside its scope an opaque type is one value (rule F): its representation stays hidden, so
  // nothing yields an `A` from it.
  private def hidden(value: Count) = value === Count.Finite(0)

  // Owner ruling 2026-12-23: only a cast builds a `Nec.Type`, so it is one value wherever it is read,
  // inside `Nec` too, as an opaque type is outside its scope. `one` and `pick` 1; `from` chooses
  // `None` or `Some` for each of an `Option`'s two forms, 2^2 = 4; `get` finds no `A`, 0; `unwrap`
  // has `None` alone, 1. `Heir.X`, inherited and defined by nothing, is one value too. A member that
  // is fixed is its type (`Set`, `Pinned`: a Boolean of two, 2^4 = 16), and one an instance chooses
  // is that instance's own type (`Inst.pick`, `path`: either argument, 2).
  def undefinedType = {
    def of(name: String) = count(name, "Nec.scala" -> undefinedTypes)
    (List("one", "pick", "from", "get", "heir").map(of) === List(1, 1, 4, 0, 1).map(
      Count.Finite(_)
    )).and(
      List("Nec.create", "Nec.unwrap").map(of) === List(1, 1).map(Count.Finite(_))
    ).and(
      List("fixed", "pinned", "Inst.pick", "path").map(of) === List(16, 16, 2, 2).map(
        Count.Finite(_)
      )
    )
  }

  // As an argument of a rigid `F` each is its own type: two of one type, 2; one of each, 1.
  def undefinedKeys =
    (count("same", "Nec.scala" -> undefinedTypes) === Count.Finite(2))
      .and(count("other", "Nec.scala" -> undefinedTypes) === Count.Finite(1))
      .and(count("Nec.within", "Nec.scala" -> undefinedTypes) === Count.Finite(2))

  private val undefinedTypes =
    """|object Nec {
       |  type Base
       |  trait Tag extends Any
       |  type Type[+A] <: Base & Tag
       |  def create[A](s: Option[A]): Type[A] = ???
       |  def unwrap[A](s: Type[A]): Option[A] = ???
       |  def within[F[_]](x: F[Type[Int]], y: F[Nec.Type[Int]]): F[Type[Int]] = ???
       |}
       |type NecOf[+A] = Nec.Type[A]
       |trait Has { type X }
       |object Heir extends Has
       |object Heir2 extends Has
       |object Set extends Has { type X = Boolean }
       |object Pinned { type X >: Boolean <: Boolean }
       |trait Inst { type X; def pick(x: X, y: X): X = ??? }
       |def one[A](a: A): NecOf[A] = ???
       |def pick[A](x: NecOf[A], y: NecOf[A]): NecOf[A] = ???
       |def from[A](o: Option[A]): Option[NecOf[A]] = ???
       |def get[A](t: NecOf[A]): A = ???
       |def heir(x: Heir.X, y: Heir.X): Heir.X = ???
       |def fixed(x: Set.X, y: Set.X): Set.X = ???
       |def pinned(x: Pinned.X, y: Pinned.X): Pinned.X = ???
       |def path(p: Has)(x: p.X, y: p.X): p.X = ???
       |def same[F[_]](x: F[Heir.X], y: F[Heir.X]): F[Heir.X] = ???
       |def other[F[_]](x: F[Heir.X], y: F[Heir2.X]): F[Heir.X] = ???
       |""".stripMargin

  def objectScope =
    count(
      "Owner.wrap",
      "Owner.scala" ->
        "object Owner { opaque type T[X, A] = A; def wrap[X, A](a: A): T[X, A] = ??? }"
    ) === Count.Finite(1)

  def nestedScope =
    count(
      "Owner.Nested.get",
      "Owner.scala" ->
        "object Owner { opaque type T[A] = A; object Nested { def get[A](a: T[A]): A = ??? } }"
    ) === Count.Finite(1)

  def topLevelScope =
    count(
      "wrap",
      "Top.scala" ->
        "opaque type T[A] = A; def wrap[A](a: A): T[A] = ???"
    ) === Count.Finite(1)

  def companionScope =
    count(
      "T.get",
      "Top.scala" ->
        "opaque type T[A] = A; object T { def get[A](a: T[A]): A = ??? }"
    ) === Count.Finite(1)

  def directLikeSignatures = {
    val source = inputs(
      "Carrier.scala" ->
        """opaque type Carrier[X, A] = A
        |object Carrier {
        |  def wrap[X, A](a: A): Carrier[X, A] = ???
        |  extension [X, A](d: Carrier[X, A]) def value: A = ???
        |  def get[X, A](fa: Carrier[X, A]): A = ???
        |  def reverseGet[X, A](a: A): Carrier[X, A] = ???
        |  def map[X, A, B](fa: Carrier[X, A], f: A => B): Carrier[X, B] = ???
        |  def pure[X, A](a: A): Carrier[X, A] = ???
        |}
        |""".stripMargin
    )
    val methods = cardinality.Compiled.analyze(source)
    (methods.size === 6).and(methods.map(_.count) === List.fill(6)(Count.Finite(1)))
  }

  // Outside `Ids`, `Id` is one value (rule F): `f` has 1 implementation (the two arguments are the
  // same value), `g` 2^1 = 2, and `make` 1 though nothing outside builds an `Id`.
  def oneValue = {
    val code = "object Ids { opaque type Id = Int }\n" +
      "object Op { def f(a: Ids.Id, b: Ids.Id): Ids.Id = a; def g(a: Ids.Id): Boolean = true; " +
      "def make(i: Int): Ids.Id = ??? }"
    (count("Op.f", "Op.scala" -> code) === Count.Finite(1))
      .and(count("Op.g", "Op.scala" -> code) === Count.Finite(2))
      .and(count("Op.make", "Op.scala" -> code) === Count.Finite(1))
  }

  def unrelatedObject =
    hidden(
      count(
        "Other.get",
        "Top.scala" ->
          "opaque type T[A] = A; object Other { def get[A](a: T[A]): A = ??? }"
      )
    )

  def otherFile =
    hidden(
      count(
        "sample.get",
        "Type.scala" -> "package sample; opaque type T[A] = A",
        "Use.scala" -> "package sample; def get[A](a: T[A]): A = ???"
      )
    )

  def exportedAlias =
    hidden(
      count(
        "get",
        "Owner.scala" ->
          ("object Owner { opaque type T[A] = A; type Public[A] = T[A] }; " +
            "def get[A](a: Owner.Public[A]): A = ???")
      )
    )

  def aliasChain =
    hidden(
      count(
        "get",
        "Owner.scala" ->
          ("object Owner { opaque type T[A] = A; type Public[A] = T[A] }; " +
            "type Again[A] = Owner.Public[A]; def get[A](a: Again[A]): A = ???")
      )
    )

  def externalAliasInside =
    count(
      "Owner.get",
      "Owner.scala" ->
        ("object Owner { opaque type T[A] = A; def get[A](a: External[A]): A = ??? }; " +
          "type External[A] = Owner.T[A]")
    ) === Count.Finite(1)

  def shadowing =
    (count(
      "Owner.get",
      "Owner.scala" ->
        "class Owner[A](outer: A) { opaque type T = A; def get[A](a: T): A = ??? }"
    ) === Count.Finite(0)).and(
      typeChecks(
        "class Owner[A](outer: A) { opaque type T = A; def get[A](a: T): A = a }"
      ) must beFalse
    )

  def nonShadowing =
    count(
      "Owner.get",
      "Owner.scala" ->
        "class Owner[A](outer: A) { opaque type T = A; def get(a: T): A = a }"
    ) === Count.Finite(2)

  def inputOnly =
    count(
      "Owner.get",
      "Owner.scala" ->
        "class Owner[A] { opaque type T = A; def get(a: T): A = a }"
    ) === Count.Finite(1)

  def productBoundary =
    hidden(
      count(
        "get",
        "Owner.scala" ->
          ("object Owner { opaque type T[A] = A }; case class Box[A](value: Owner.T[A]); " +
            "def get[A](box: Box[A]): A = ???")
      )
    )

  def inheritedBoundary =
    hidden(
      count(
        "sample.Child.get",
        "Type.scala" ->
          "package sample; opaque type T[A] = A; trait Parent[A] { val value: T[A] }",
        "Use.scala" ->
          "package sample; abstract class Child[A] extends Parent[A] { def get: A = ??? }"
      )
    )

  def inheritedArgumentBoundary =
    hidden(
      count(
        "Child.get",
        "Types.scala" ->
          """opaque type T[A] <: A = A
        |trait Parent[X] { val value: X }
        |abstract class Child[A] extends Parent[T[A]] { def get: A = value }
        |""".stripMargin
      )
    )

  def lambdaBoundary =
    hidden(
      count(
        "get",
        "Owner.scala" ->
          ("object Owner { opaque type T = [A] =>> (A, A) }; " +
            "def get[A](pair: Owner.T[A]): A = ???")
      )
    )

  // Inside Owner the alias is visible: `a: F[A]` with F rigid, and nothing yields an A.
  def higherKindedBoundary =
    count(
      "Owner.get",
      "Owner.scala" ->
        "object Owner { opaque type T[F[_], A] = F[A]; def get[F[_], A](a: T[F, A]): A = ??? }"
    ) === Count.Finite(0)

  def compiledVisibility = {
    import opaquefixture.*
    val wrapped = OpaqueTop[Unit, Int](3)
    (OpaqueTop.value(wrapped) === 3)
      .and(
        OpaqueTop.value(OpaqueTop.Nested.wrap(4)) === 4
      )
      .and(OpaqueUnrelated.representationVisible must beFalse)
      .and(
        typeChecks(
          "val value: Int = cardinality.analysis.resolution.opaquefixture.OpaqueTop[Unit, Int](1)"
        ) must beFalse
      )
      .and(
        typeChecks(
          "val value: Int = cardinality.analysis.resolution.opaquefixture.OpaqueOwner.wrap(1): " +
            "cardinality.analysis.resolution.opaquefixture.OpaqueOwner.Exported[Int]"
        ) must beFalse
      )
  }

}
