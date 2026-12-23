package cardinality.analysis.inhabitation

import cardinality.Pending
import cardinality.analysis.*
import org.specs2.Specification

class ExistentialInputSpec extends Specification {
  import Inhabitation.{Binding, Count, Shape}
  import Shape.*

  def is = s2"""
    Scoped existential inputs
      open a package and use its own hidden witness             $ownWitness
      keep two input packages independent                       $independentPackages
      keep two wildcard slots in one package independent         $independentSlots
      share one witness across fields of a package              $sharedFields
      do not mix independent producer and consumer witnesses    $independentRoles
      keep inputs of the same existential alias independent     $aliasPackages
      capture one wildcard before substituting an alias         ${Pending.rejectedFixture(
      aliasArgument
    )}
      open packages supplied by arrow introduction              $introducedInput
      preserve a stable singleton's package identity            $singletonIdentity
      preserve enclosing package capture identity               $enclosingCapture
      do not equate a hidden type with a universal method binder $rigidWitness
      do not choose Unit to feed an existential callable         $noInstantiation
      keep result construction separate from input opening      $resultBoundary
      open a bounded wildcard with its bound's proof             $bounds
      judge a proof about a wildcard by its bound                $boundProofs
      reject fresh packages returned by opaque callables         $callableBoundary
      shield nested witness binders during substitution          $nestedScopes
      avoid collisions with free atom identities                $atomCollisions
      avoid capture by nested existential binder names            $nestedBinderCollision
      alpha-rename binders deterministically during rewriting     $captureAvoidingRewrite
      retain singleton provenance after capture-avoiding rewriting $rewrittenSingleton
      preserve productive hidden-type cycles after opening        $productiveCycle
      reject unseeded hidden-type cycles                           $unseededCycle
      compile and execute uniform input opening in real Scala     $compiledOpening
  """

  private val packed =
    "case class Packed[A, R](value: A, consume: A => R)\n"

  private def count(code: String, name: String = "run"): Count = {
    cardinality.Compiled
      .analyze(List(cardinality.Compiled.Input("Existentials.scala", code)))
      .find(_.name == name)
      .get
      .count
  }

  private def unresolved(value: Count, reason: String) =
    value must beLike {
      case Count.Unresolved(reasons) => reasons.exists(_.contains(reason)) must beTrue
    }

  def ownWitness =
    count(packed + "def run[R](p: Packed[?, R]): R = ???") === Count.Finite(1)

  def independentPackages =
    count(packed + "def run[R](p: Packed[?, R], q: Packed[?, R]): R = ???") === Count.Finite(2)

  def independentSlots =
    count(
      "case class Mixed[A, B, R](value: A, consume: B => R)\n" +
        "def run[R](p: Mixed[?, ?, R]): R = ???"
    ) === Count.Finite(0)

  def sharedFields =
    count(
      "case class Packed[A, R](left: A, right: A, consume: A => R)\n" +
        "def run[R](p: Packed[?, R]): R = ???"
    ) === Count.Finite(2)

  def independentRoles =
    count(
      "case class Source[A](value: A)\ncase class Sink[A, R](consume: A => R)\n" +
        "def run[R](source: Source[?], sink: Sink[?, R]): R = ???"
    ) === Count.Finite(0)

  def aliasPackages =
    count(
      packed + "type Hidden[R] = Packed[?, R]\n" +
        "def run[R](p: Hidden[R], q: Hidden[R]): R = ???"
    ) === Count.Finite(2)

  def aliasArgument =
    count(
      "type Shared[A, R] = (A, A, A => R)\n" +
        "def run[R](p: Shared[?, R]): R = ???"
    ) === Count.Finite(2)

  def introducedInput =
    count(packed + "def run[R]: Packed[?, R] => R = ???") === Count.Finite(1)

  def singletonIdentity =
    count(packed + "def run[R](p: Packed[?, R])(q: p.type): R = ???") === Count.Finite(1)

  def enclosingCapture =
    count(packed + "class Env[R](p: Packed[?, R]) { def run: R = ??? }", "Env.run") === Count
      .Finite(1)

  def rigidWitness =
    count("case class Box[A](value: A)\ndef run[A](box: Box[?]): A = ???") === Count.Finite(0)

  def noInstantiation =
    count("def run[R](consume: Function1[?, R]): R = ???") === Count.Finite(0)

  def resultBoundary =
    unresolved(count("def run(p: Option[?]): Option[?] = p"), "result construction and repackaging")

  // An Option is None or Some of a value nothing consumes: 2^2 Booleans. Above A, the consumer
  // takes `p.value` and `a`: a Boolean of two, 2^4 = 16. Below A, `a` and `p.value` are As and
  // `consume(p.value)` picks one, 2^2 = 4. Between D and E, `d` and `p.value` are Es, each consumed:
  // 2^4 = 16. An `Option[A]` is consumed where it holds an A: 2^(1 + 2) = 8. Nothing above A is
  // an A: 0.
  def bounds = {
    val counts = List(
      "[A](p: Option[? <: A]): Boolean" -> 4,
      "[A](p: Option[? >: A]): Boolean" -> 4,
      "[A](a: A, p: Packed[? >: A, Boolean]): Boolean" -> 16,
      "[A](a: A, p: Packed[? <: A, Boolean]): A" -> 4,
      "[D, E](d: D, p: Packed[? >: D <: E, Boolean]): E" -> 16,
      "[A](a: Option[A], consume: Sink[? >: A]): Boolean" -> 8,
      "[A](p: Packed[? >: A, Boolean]): A" -> 0
    )
    val sink = "trait Sink[A] { def put(a: A): Boolean }\n"
    counts.map((signature, _) => count(s"$packed${sink}def run$signature = ???")) ===
      counts.map((_, expected) => Count.Finite(expected))
  }

  // `conv` needs a `String <:< W`: nothing below the witness W is known but A, and nothing where it
  // is unbounded. `put(a)` is one Boolean, 2^2 = 4; without the bound it takes no value, 2. A
  // String bound is the values a String has, not the type `conv` names: not read.
  def boundProofs = {
    def needs(signature: String) = count(
      "trait Needs[A] { def put(a: A): Boolean; def conv(implicit ev: String <:< A): Boolean }\n" +
        s"def run$signature: Boolean = ???"
    )
    (needs("[A](a: A, n: Needs[? >: A])") === Count.Finite(4))
      .and(needs("[A](a: A, n: Needs[?])") === Count.Finite(2))
      .and(unresolved(needs("(n: Needs[? >: String])"), "unsupported evidence relationship"))
  }

  def callableBoundary =
    unresolved(
      count(packed + "def run[R](make: Unit => Packed[?, R]): R = ???"),
      "scoped witness-generation"
    )

  def nestedScopes = {
    val nested = Existential(List("W"), Product(List(Atom("W"), Atom("Outer"))))
    ExistentialInputs.mapAtoms(nested)(atom =>
      if (atom.id == "W") Atom("Wrong") else Atom("Changed")
    ) === Existential(List("W"), Product(List(Atom("W"), Atom("Changed"))))
  }

  def atomCollisions =
    Inhabitation.count(
      List(Binding("package", Existential(List("W"), Atom("W")))),
      Atom("existential:1")
    ) === Count.Finite(0)

  def nestedBinderCollision = {
    val nested = Existential(
      List("W"),
      Existential(
        List("existential:1"),
        Product(List(Atom("W"), Function(List(Atom("existential:1")), Atom("R"))))
      )
    )
    Inhabitation.count(List(Binding("package", nested)), Atom("R")) === Count.Finite(0)
  }

  def captureAvoidingRewrite = {
    val nested = Existential(List("W"), Product(List(Atom("W"), Atom("Outer"))))
    def rewrite() =
      ExistentialInputs.mapAtoms(nested)(atom => if (atom.id == "Outer") Atom("W") else atom)
    (rewrite() === rewrite()).and(rewrite() must beLike {
      case Existential(List(bound), Product(List(Atom(inner), Atom(outer)))) =>
        (bound !== "W").and(inner === bound).and(outer === "W")
    })
  }

  def rewrittenSingleton = {
    val packed =
      Existential(List("W"), Product(List(Atom("W"), Function(List(Atom("W")), Atom("Outer")))))
    val rewritten =
      ExistentialInputs.mapAtoms(packed)(atom => if (atom.id == "Outer") Atom("W") else atom)
    Inhabitation.count(
      List(Binding("p", rewritten), Binding("alias", Singleton("p", Some(rewritten)))),
      Atom("W")
    ) === Count.Finite(1)
  }

  def productiveCycle =
    count(
      "case class Steps[A, R](seed: A, step: A => A, consume: A => R)\n" +
        "def run[R](p: Steps[?, R]): R = ???"
    ) === Count.Countable

  def unseededCycle =
    count(
      "case class Steps[A, R](step: A => A, consume: A => R)\n" +
        "def run[R](p: Steps[?, R]): R = ???"
    ) === Count.Finite(0)

  def compiledOpening = {
    val packed = ExistentialInputExamples.Packed(3, (value: Int) => value + 1)
    (ExistentialInputExamples.run(packed) === 4).and(
      ExistentialInputExamples.same(packed)(packed) === 4
    )
  }

}

private object ExistentialInputExamples {
  case class Packed[A, R](value: A, consume: A => R)

  def run[R](packed: Packed[?, R]): R = {
    def opened[A](value: Packed[A, R]): R = value.consume(value.value)
    opened(packed)
  }

  def same[R](packed: Packed[?, R])(alias: packed.type): R = run(alias)
}
