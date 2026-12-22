package cardinality.analysis.resolution

import cardinality.Compiled.withheld
import cardinality.Pending
import cardinality.analysis.inhabitation.*
import org.specs2.Specification

/** First-order beta reduction and the closed parametric identity fragment, not general rank-n. */
class PolyLambdaCardinalitySpec extends Specification {
  import Inhabitation.Count

  def is = s2"""
    Type lambda beta reduction
      applies a direct lambda to caller arguments                 $direct
      applies an alias lambda to a structural constructor         $alias
      does not capture a caller binder of the same spelling       $capture
      keeps nested lambda shadowing lexical                      $shadowing
      measures constructor fields through beta reduction          $constructor
      refuses an external constructor inside the lambda           $external
      reduces a constrained lambda the compiler applied           $bounds
      refuses unapplied lambdas and wrong arity                    ${Pending.rejectedFixture(arity)}
      resolves an alias body in its declaration's scope            $aliasScope
    Closed polymorphic identity
      introduces the unique total parametric identity             $identity
      application adds no choices or opaque iteration             $application
      does not supply an arbitrary missing result                  $missing
      keeps poly binder shadowing separate from outer binders      $polyShadowing
      a rank-n function over one value returns that value          $rankN
      reads a nested context function as a function               $evidence
      retains unknown external dependencies                       $dependency
      refuses incomplete environments beside an identity result    $environment
  """

  private def count(code: String, name: String = "use"): Count =
    cardinality.Compiled
      .analyze(cardinality.Compiled.inputs("Poly.scala" -> code))
      .find(_.name == name)
      .get
      .count

  // `External`, a class the fixtures name and no source declares: they are compiled against it and
  // the analysis is not given it (`Compiled.withheld`).
  private val externalClass = withheld("class External")

  private def unresolved(code: String, reason: String) =
    count(code) must beLike {
      case Count.Unresolved(reasons) => reasons.mkString(" ") must contain(reason)
    }

  def direct =
    count("def use[A](x: A, y: A): ([x] =>> (x, x))[A] = ???") === Count.Finite(4)

  def alias =
    count("type F = [x] =>> Option[x]; def use[A](x: A): F[A] = ???") === Count.Finite(2)

  def capture =
    count("def use[A, B](x: A, y: B): ([B] =>> B)[A] = ???") === Count.Finite(1)

  def shadowing =
    count("def use[A, B](x: A, y: B): ([x] =>> ([x] =>> x)[B])[A] = ???") ===
      Count.Finite(1)

  def constructor =
    count("case class C[A](x: ([x] =>> x)[A], y: A)", "C.<init>") === Count.Finite(4)

  def external =
    unresolved(
      "def use[A](x: A): ([x] =>> ZIO[Unit, Unit, x])[A] = ???" + withheld("class ZIO[R, E, A]"),
      "ZIO"
    )

  // `([x <: A] =>> x)[A]` is A, its bound met: use is A => A — 1.
  def bounds =
    count("def use[A](x: A): ([x <: A] =>> x)[A] = ???") === Count.Finite(1)

  def arity =
    unresolved("def use: [x] =>> x = ???", "unapplied type lambda").and(
      unresolved("def use[A](x: A): ([x] =>> x)[A, A] = ???", "type lambda argument arity")
    )

  def aliasScope =
    count(
      "class Env[A](seed: A) { type F = [x] =>> (A, x); " +
        "def use[A](x: A): F[A] = ??? }",
      "Env.use"
    ) === Count.Finite(1)

  def identity =
    count("def use: [a] => a => a = ???") === Count.Finite(1)

  def application =
    count("def use[A](id: [a] => a => a, x: A, y: A): A = id[A](x)") === Count.Finite(2)

  def missing =
    count("def use[A](id: [a] => a => a): A = ???") === Count.Finite(0)

  def polyShadowing =
    count("def use[A](id: [A] => A => A, x: A): A = id[A](x)") === Count.Finite(1)

  // By parametricity `f` returns one of its two arguments, and the only A to give it is x, so
  // `f[A](x, x)` is x: one implementation.
  def rankN =
    count("def use[A](f: [a] => (a, a) => a, x: A): A = ???") === Count.Finite(1)

  // The context function reads as a function: no reason is about it, and the withheld names still
  // refuse (an unsupplied declaration, v1.md §2). With nothing withheld, `[b] => b => b ?=> b`
  // returns its argument or the contextual b: 2, not a context function the reading stops at.
  def evidence = {
    val quoted = "def use: [b] => b => Type[b] ?=> Expr[Any] = ???" +
      withheld("class Type[A]\nclass Expr[A]")
    val unnamed = count(quoted)
    val declared = count("def use: [b] => b => b ?=> b = ???")
    unresolved(
      quoted,
      "not read from compiled classes yet: a member the classpath does not hold: Type"
    )
      .and(
        List(unnamed, declared)
          .flatMap(reasons)
          .exists(_.contains("context function")) must beFalse
      )
      .and(declared === Count.Finite(2))
  }

  private def reasons(count: Count): List[String] = count match {
    case Count.Unresolved(found) => found
    case _                       => Nil
  }

  def dependency =
    unresolved(
      "def use: [a] => a => External[a] = ???" + withheld("class External[A]"),
      "External"
    )

  // The identity alone has one implementation in every environment, the unresolved one included;
  // beside a Boolean the environment decides again.
  def environment =
    (count("def use(x: External): [a] => a => a = ???" + externalClass) === Count.Finite(1))
      .and(
        unresolved(
          "def use(x: External): ([a] => a => a, Boolean) = ???" + externalClass,
          "External"
        )
      )

}
