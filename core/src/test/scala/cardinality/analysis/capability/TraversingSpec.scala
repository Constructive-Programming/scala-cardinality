package cardinality.analysis.capability

import cardinality.analysis.inhabitation.*
import cardinality.{Compiled, EstimatesSpec}
import org.specs2.Specification
import org.specs2.execute.Result

// PB8 (register D61): a member with the type of `traverse` is assumed to obey the traversal laws, so
// a value of its constructor is its n elements in order and what puts n others in their places. A
// count is the product over n of the counts at n. Each is derived above its check.
class TraversingSpec extends Specification {
  import Inhabitation.Count

  def is = s2"""
    A member with the type of traverse, assumed lawful (PB8)
      its constructor's values are rebuilt from their elements       $rebuilt
      and read by them                                               $read
      inside another applicative                                     $sequenced
      by one with no pure, they have an element                      $filled
      a callable gives such values too                               $made
      without end                                                    $endless
      its fields that map or fold say nothing more                   $told
      a member with a body agrees with it, where it reads them       $agreed
      in an intersection too                                         $met
    No traversal
      where the evidence is no applicative's, or says more           $refused
      beside a monad's laws                                          $beside
      nor is one built                                               $unbuilt
  """

  private val traits = """package walks
    |trait Sem[F[_]] {
    |  def ap[A, B](ff: F[A => B])(fa: F[A]): F[B]
    |  def map[A, B](fa: F[A])(f: A => B): F[B]
    |}
    |trait Ap[F[_]] extends Sem[F] { def pure[A](a: A): F[A] }
    |trait Un[F[_]] extends Ap[F] { def unit: F[Unit] }
    |trait Mon[F[_]] extends Ap[F] { def flatMap[A, B](fa: F[A])(f: A => F[B]): F[B] }
    |trait Fail[F[_]] extends Ap[F] { def fail[A](b: Boolean): F[A] }
    |trait Comm[F[_]] extends Ap[F]
    |trait Fold[F[_]] {
    |  def foldLeft[A, B](fa: F[A], b: B)(f: (B, A) => B): B
    |  def size[A](fa: F[A]): Int = foldLeft(fa, 0)((n, _) => n + 1)
    |}
    |trait Trav[F[_]] extends Fold[F] {
    |  def traverse[G[_], A, B](fa: F[A])(f: A => G[B])(implicit G: Un[G]): G[F[B]]
    |  def map[A, B](fa: F[A])(f: A => B): F[B]
    |  def void[A](fa: F[A]): F[Unit]
    |}
    |trait Trav1[F[_]] {
    |  def traverse1[G[_], A, B](fa: F[A])(f: A => G[B])(implicit G: Sem[G]): G[F[B]]
    |}
    |trait TravC[F[_]] {
    |  def traverse[G[_], A, B](fa: F[A])(f: A => G[B])(implicit G: Comm[G]): G[F[B]]
    |}
    |trait TravM[F[_]] {
    |  def traverse[G[_], A, B](fa: F[A])(f: A => G[B])(implicit G: Mon[G]): G[F[B]]
    |}
    |trait TravF[F[_]] {
    |  def traverse[G[_], A, B](fa: F[A])(f: A => G[B])(implicit G: Fail[G]): G[F[B]]
    |}
    |trait Loud[F[_]] extends Fold[F] { override def size[A](fa: F[A]): Int = 1 }
    |abstract class Louder extends Loud[List] { override def size[A](fa: List[A]): Int = 2 }
    |""".stripMargin

  private val code = traits + """object T {
    |  def same[F[_], A](fa: F[A])(using F: Trav[F]): F[A] = ???
    |  def mapped[F[_], A, B](fa: F[A], f: A => B)(using F: Trav[F]): F[B] = ???
    |  def unit[F[_], A](fa: F[A])(using F: Trav[F]): F[Unit] = ???
    |  def none[F[_], A, B](fa: F[A])(using F: Trav[F]): F[B] = ???
    |  def index[F[_], A](fa: F[A])(using F: Trav[F]): F[(A, Boolean)] = ???
    |  def some[F[_], A](fa: F[A])(using F: Trav[F]): A = ???
    |  def head[F[_], A](fa: F[A])(using F: Trav[F]): Option[A] = ???
    |  def flag[F[_], A](fa: F[A])(using F: Trav[F]): Boolean = ???
    |  def list[F[_], A](fa: F[A])(using F: Trav[F]): List[A] = ???
    |  def clean[F[_], A](fa: F[Option[A]])(using F: Trav[F]): F[A] = ???
    |  def seq[F[_], G[_], A](fga: F[G[A]])(using F: Trav[F], G: Ap[G]): G[F[A]] = ???
    |  def lift[F[_], G[_], A](fa: F[A])(using F: Trav[F], G: Ap[G]): G[F[Unit]] = ???
    |  def first[F[_], A](fa: F[A])(using F: Trav1[F]): A = ???
    |  def firstOf[F[_], A](fa: F[A])(using F: Trav[F], T: Trav1[F]): A = ???
    |  def none1[F[_], A, B](fa: F[A])(using F: Trav1[F]): F[B] = ???
    |  def call[F[_], A, B](k: A => F[B], a: A)(using F: Trav[F]): F[B] = ???
    |  def callUnit[F[_], A](k: A => F[Unit], a: A)(using F: Trav[F]): F[Unit] = ???
    |  def many[F[_], A, B](k: String => F[A])(using F: Trav[F]): F[B] = ???
    |  def manySame[F[_], A](k: String => F[A])(using F: Trav[F]): F[A] = ???
    |  def comm[F[_], A](fa: F[A])(using F: TravC[F]): List[A] = ???
    |  def bind[F[_], A](fa: F[A])(using F: TravM[F]): List[A] = ???
    |  def fail[F[_], A](fa: F[A])(using F: TravF[F]): List[A] = ???
    |  def monad[F[_], A](fa: F[A])(using F: Trav[F], M: Mon[F]): F[A] = ???
    |  def give[F[_]](using F: Trav[F]): Trav[F] = ???
    |  def both[F[_], A](fa: F[A])(using F: Trav[F] & Loud[F]): Option[A] = ???
    |}
    |""".stripMargin

  private lazy val found: Map[String, Count] =
    Compiled.counts(List(Compiled.Input("Walks.scala", code)))

  private def all(expected: (String, String)*): Result = expected
    .map((name, count) => (found(s"walks.T.$name").render.aka(name) must beEqualTo(count)): Result)
    .reduce(_ and _)

  private def reasons(name: String): List[String] = found(s"walks.T.$name") match {
    case Count.Unresolved(reasons) => reasons
    case count                     => List(count.render)
  }

  // `same` puts one of n elements in each of n places, nⁿ: ω in all, where `map` alone gives 1.
  // `mapped` the same after f. `unit` has one value for each place: 1. `none` has nothing to put in one
  // place: 0. `index` has 2n values for each: ω.
  def rebuilt = all("same" -> "ω", "mapped" -> "ω", "unit" -> "1", "none" -> "0", "index" -> "ω")

  // `some` finds no element in an empty value: 0. `head` has n + 1 answers, `flag` 2: ω. `list` is any
  // list of the n: ω at n = 1, ε₀ in all. `clean` has nothing for one place that holds `None`: 0.
  def read = all("some" -> "0", "head" -> "ω", "flag" -> "ω", "list" -> "ε₀", "clean" -> "0")

  // `seq` runs the n values of G any number of times: ω at n = 1, ε₀ in all. `lift` has none to run:
  // `pure` of the one `F[Unit]`, 1.
  def sequenced = all("seq" -> "ε₀", "lift" -> "1")

  // From n = 1: `first` is one of n, ω, whatever other traversal there is. `none1` is `none`: 0.
  def filled = all("first" -> "ω", "firstOf" -> "ω", "none1" -> "0")

  // `k(a)` is one value of n elements: `call` nⁿ, `callUnit` 1ⁿ.
  def made = all("call" -> "ω", "callUnit" -> "1")

  // Where every `k(s)` has an element, `many` has nothing to put in a place: 0. `manySame` chooses in each
  // of the infinitely many ways they are empty or not, among infinitely many values: ε₀.
  def endless = all("many" -> "0", "manySame" -> "ε₀")

  // `Trav` has `map`, `void`, and `foldLeft` too: that no count above has a reason says that they, and
  // `unit` in the evidence, add nothing.
  def told = found.collect {
    case (name, Count.Unresolved(_)) if name.startsWith("walks.T.") => name.drop(8)
  }.toSet === Set("comm", "bind", "fail", "monad", "give", "both")

  // `size` is overridden (`Loud`), and beside `foldLeft` alone it reads an `F[A]` in a way of its own.
  // Beside `traverse` it is what its body says.
  def agreed = {
    val alone = Compiled.counts(
      List(
        Compiled.Input(
          "Alone.scala",
          traits + """object U {
        |  def fold[F[_], A](fa: F[A])(using F: Fold[F]): Int = ???
        |  def trav[F[_], A](fa: F[A])(using F: Trav[F]): Int = ???
        |}
        |""".stripMargin
        )
      )
    )
    (alone("walks.U.fold").render === "?").and(alone("walks.U.trav").render === "ω")
  }

  // The parts no longer declare `size` apart: a value of both has the traversal.
  def met = reasons("both").exists(_.contains("apart")) must beFalse

  // A `Comm` declares nothing of its own: its law says that no order is observed. A monad's evidence
  // or a failure gives a traversal more than an applicative's laws say.
  def refused =
    (reasons("comm") must contain(contain("observes no order")))
      .and(reasons("bind") must contain(contain("instantiates the binder")))
      .and(reasons("fail") must contain(contain("instantiates the binder")))

  // The traversal is left out where a row estimates: `fa` run any number of times.
  def beside =
    (reasons("monad") === List(Traversing.Met))
      .and(estimated("monad") must contain(contain("absent from its record: traverse")))

  // The member is left out of the record built, as before.
  def unbuilt = (reasons("give") === List(Traversing.Unbuilt))
    .and(estimated("give") must contain(contain("absent from its record: traverse")))

  private def estimated(name: String): List[String] =
    EstimatesSpec.counts(code)(s"walks.T.$name") match {
      case Count.Estimate(_, reasons) => reasons
      case count                      => List(count.render)
    }

}
