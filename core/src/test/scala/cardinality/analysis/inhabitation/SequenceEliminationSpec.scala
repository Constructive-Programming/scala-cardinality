package cardinality.analysis.inhabitation

import cardinality.analysis.InventoryFixtures
import org.specs2.Specification

/** Supplied sequences eliminated by length (`Sequences`): the product of the counts at every
  * length, wherever the sequence sits. Every expected number is derived in its comment; the
  * fixtures are valid Scala 3.9.0.
  */
class SequenceEliminationSpec extends Specification with InventoryFixtures {
  import Inhabitation.{Binding, Count, Shape}
  import Shape.*

  def is = s2"""
    Counted by length
      the empty sequence decides 0                                  $empty
      two answers at a nonempty length decide ω                     $omega
      a one-valued goal is 1                                        $unit
      an empty element type leaves only Nil                         $emptyElements
      a field of a product is a sequence of its own                 $field
      a sequence of sequences is eliminated level by level          $nested
      a goal's own sequence parameter is its body's input           $goalParameter
      a callable taking a sequence is applied to built ones         $consumer
      closed sequences stay transparent data                        $closed
      singleton references share one sequence                       $sharedReference
      a singleton alias of a product is the product itself          $singletonAlias
      three sequences are within the budget                         $threeSequences
      sequences of one element type each have a length              $alike
      an absurd element type beside a branch keeps the other's choice $absurdBranch
      a rigid constructor's application is no element of a sequence $rigidGoal
      two answers only at length 0 are the count                    $absurdLonger
      an element type with no instance makes longer lengths absurd  $absurdElement
      one answer at every length counted                            $unique
      a longer length read only by the capacity algebra            $boundedLonger
      functions of a sequence iterate                               $endomaps
      a callable's sequence result                                  $callableResult
      a closed sequence a callable returns                          $closedCallableResult
      a sequence inside a supplied sum                              $insideSum
      a sequence parameter of a built function                      $builtFunction
      four sequences of four element types                          $four
      a private constructor is callable in its own class             $constrainedReceiver
      a non-public or local class is built by its constructors      $scopedReceivers
      a sequence under an existential or a proof                    $hiddenSequence
    Refused with a reason
      a package the method builds, whatever sequence it holds        $builtPackage
  """

  override protected def path = "Seq.scala"
  private val a = Atom("A")
  private val b = Atom("B")

  // eo's `MultiFocusFromList`: with `F` rigid (hkt R1) nothing builds an `F[A]` from the empty list,
  // so no total implementation exists: 0. The concrete sibling delegates to the target and is not
  // read as a second producer of it (the owner-reviewed reading of `CanPlace.place`). In the twin,
  // the polymorphic sibling `seed[A]: F[A]` is instantiated at the goal (capabilities PB2): `seed`
  // is the one implementation at every length, 1.
  def rigidGoal = counted(rows("""trait FromList[F[_]]:
      |  def fromList[A](xs: List[A]): F[A]
      |  def fromSlice[A](arr: Array[Any], from: Int, size: Int): F[A] =
      |    fromList(List.tabulate(size)(i => arr(from + i).asInstanceOf[A]))
      |trait Seeded[F[_]]:
      |  def fromList[A](xs: List[A]): F[A]
      |  def seed[A]: F[A]
      |""".stripMargin))(
    0 -> "FromList.fromList",
    1 -> "Seeded.fromList"
  )

  // No A at length 0, so no total implementation: from a List, from varargs, from a Seq that may
  // be infinite (its empty case is still an input).
  def empty = counted(rows("""object E {
      |  def total[A](xs: List[A]): A = ???
      |  def varargTotal[A](xs: A*): A = ???
      |  def seqTotal[A](xs: Seq[A]): A = ???
      |}""".stripMargin))(0 -> "E.total E.varargTotal E.seqTotal")

  // headOption: None at 0; None or Some(e₁) at 1. isEmpty: true/false at every length. A lazy Seq
  // is read by the same total observations: finitely many answers per length, ω. tail: Nil at 0;
  // every list of e₁ at 1, infinitely many, so a product of infinitely many infinite factors, ε₀.
  def omega = counted(rows("""object E {
      |  def headOption[A](xs: List[A]): Option[A] = ???
      |  def isEmpty[A](xs: List[A]): Boolean = ???
      |  def tail[A](xs: List[A]): List[A] = ???
      |  def lazyHead[A](xs: Seq[A]): Option[A] = ???
      |  def varargHead[A](xs: A*): Option[A] = ???
      |  def fromVector[A](xs: Vector[A]): Option[A] = ???
      |}""".stripMargin))(
    Count.Countable -> "E.headOption E.isEmpty E.lazyHead E.varargHead E.fromVector",
    Count.Epsilon -> "E.tail"
  )

  def unit = count("object E { def unit[A](xs: List[A]): Unit = () }", "E.unit") === Count.Finite(1)

  // `List[Nothing]` is only Nil: Boolean => Boolean, 4 (identity, negation, two constants).
  def emptyElements =
    count("object E { def f(xs: List[Nothing], b: Boolean): Boolean = ??? }", "E.f") ===
      Count.Finite(4)

  // `p._2` at length 0; `p._2` or e₁ at length 1.
  def field =
    count("object E { def pair[A](p: (List[A], A)): A = ??? }", "E.pair") === Count.Countable

  // An empty outer list leaves no A (0). At outer length 1 the inner list is eliminated in turn:
  // None or Some(e₁) at inner length 1, ω inner families; ω at every outer length is a product of
  // infinitely many infinite factors, ε₀.
  def nested = counted(rows("""object E {
      |  def total[A](xs: List[List[A]]): A = ???
      |  def first[A](xs: List[List[A]]): Option[A] = ???
      |}""".stripMargin))(0 -> "E.total", Count.Epsilon -> "E.first")

  // `List[A] => Option[A]` is its body under `xs`: ω as headOption. `(A*, A) => A` likewise: y at
  // length 0, y or e₁ at 1.
  def goalParameter =
    (count("object E { def f[A]: List[A] => Option[A] = ??? }", "E.f") === Count.Countable)
      .and(Inhabitation.count(Nil, Function(List(Repeated(a), a), a)) === Count.Countable)

  // g(Nil), g(List(a)), g(List(a, a)), …: the list is built, not eliminated.
  def consumer =
    count("object E { def c[A, B](g: List[A] => B, a: A): B = ??? }", "E.c") === Count.Countable

  // A List[Int] is split like any closed value: ω inputs, 2^32 answers each.
  def closed =
    count("object E { def ints(xs: List[Int]): Int = ??? }", "E.ints") === Count.Countable

  // Two references to one sequence are one input: elements bound once, so a reference beside its
  // own binding is still 0 for an A goal.
  def sharedReference = {
    val xs = Repeated(a)
    Inhabitation.count(
      List(Binding("xs", xs), Binding("ys", Singleton("xs", Some(xs)))),
      a
    ) === Count.Finite(0)
  }

  // `q: p.type` is `p` (two aliases are one value): the only A is `p._2` and the list's elements
  // are Bs, so every length has one answer: 1, never ω (two copies of the A field would give
  // c(0) = c(1) = 2).
  def singletonAlias = {
    val code = """final case class Box[A, B](xs: List[B], a: A)
      |object T {
      |  def pairAlias[A, B](p: (List[B], A), q: p.type): A = p._2
      |  def boxAlias[A, B](p: Box[A, B], q: p.type): A = p.a
      |  def noSeq[A](p: (Int, A), q: p.type): A = p._2
      |}""".stripMargin
    counted(rows(code))(1 -> "T.pairAlias T.boxAlias T.noSeq")
  }

  // `f[A](xs: List[A], s: A => A, n: Int): Option[A]`. Length 0: no A exists (s needs one), so
  // the only answer is None at every Int: c(0) = 1. Length 1 (x): the As are x, s(x), s(s(x)), …
  // (ω), an Option[A] ω + 1, one per Int: c(1) = (ω + 1)^(2^32), infinite, so the count is ε₀.
  // Length 0: `s` iterated on nothing builds no A, so Option[A] is None alone. Length 1, `x: A`:
  // `s^k(x)` gives ω As, and an `Option[A]` per Int, (ω + 1)^(2^32), past `Natural`; the capacity
  // algebra reads it at the ωⁿ tier (every finite power of ω; its coefficient 2^(2^32) still
  // materializes), unmarked, so it is an infinite count. Each longer length adds an A the result
  // may pick, so the lengths together are ε₀, the sequence's count as for an infinite one. It was
  // refused (`?`): an unmarked infinite tier was not yet proof (Size.bounds, ruling 2026-12-21).
  def boundedLonger = {
    val code = "object E { def f[A](xs: List[A], s: A => A, n: Int): Option[A] = ??? }"
    count(code, "E.f") === Count.Epsilon
  }

  // None at length 0 of all three; None or Some(e) once any one holds an element. The three lengths
  // are ω³ inputs, so `2^(ω³)`: ε₀, as for three closed lists (docs/plans/omega-polynomials.md).
  def threeSequences =
    count(
      "object E { def three[A](a: List[A], b: List[A], c: List[A]): Option[A] = ??? }",
      "E.three"
    ) === Count.Epsilon

  // Lists of one type are told apart by the length of each. `four`: None where all are empty, None or
  // Some(a) for every other four lengths: ε₀. `none`: no A where all are empty: 0. `zip` (cats'
  // `zwRev`): Nil where all are empty, and one A beside one B give `f(a, b)`, so lists of every
  // length: ε₀.
  def alike = counted(rows("""object E {
      |  def four[A](a: List[A], b: List[A], c: List[A], d: List[A]): Option[A] = ???
      |  def none[A](a: List[A], b: List[A], c: List[A], d: List[A]): A = ???
      |  def zip[A, B, C](p: List[A], q: List[B], f: (A, B) => C, as: List[A], bs: List[B], acc: List[C]): List[C] = ???
      |}""".stripMargin))(0 -> "E.none", Count.Epsilon -> "E.four E.zip")

  // `A => Nothing` elements beside an A make every nonempty length absurd (one answer), so only
  // length 0 has a choice: 2 (a or b), not ω.
  def absurdLonger =
    count(
      "object E { def f[A](a: A, b: A, xs: List[A => Nothing]): A = ??? }",
      "E.f"
    ) === Count.Finite(2)

  // Cross-check X2 (`xprobe/se`). `n: A => Nothing` makes every nonempty length absurd: c(0) = 2,
  // c(1) = 1, and only the empty sequence can be passed: 2, never ω.
  // With `Int` elements the sequence is closed data and `n(0)` already proves the context absurd: 1.
  def absurdElement = counted(rows("""object T {
      |  def varAbsurd[A](n: A => Nothing, xs: A*): Boolean = true
      |  def listAbsurd[A](xs: List[A], n: A => Nothing): Boolean = true
      |  def intsAbsurd(n: Int => Nothing, xs: Int*): Boolean = true
      |}""".stripMargin))(
    2 -> "T.varAbsurd T.listAbsurd",
    1 -> "T.intsAbsurd"
  )

  // Cross-check X2: the Left branch is absurd once an element exists, so it has the 2 of the empty
  // sequence; the Right branch keeps true/false at every length, ω: 2ω. Without the absurd element:
  // the length alone (c(0) = c(1) = 2) and headOption (c(0) = 1, c(1) = 2) are ω.
  def absurdBranch = counted(rows("""object T {
      |  def varBranch[A](y: Either[A => Nothing, Unit], xs: A*): Boolean = true
      |  def varPlain[A](xs: A*): Boolean = true
      |  def varHead[A](xs: A*): Option[A] = None
      |}""".stripMargin))(
    Count.Infinite(Card.Omega * Card.exact(2)) -> "T.varBranch",
    Count.Countable -> "T.varPlain T.varHead"
  )

  // b at every length: the elements reach no B.
  def unique =
    count("object E { def f[A, B](xs: List[A], b: B): B = ??? }", "E.f") === Count.Finite(1)

  // `f(a)` is a list of Bs: headOption's ω.
  def callableResult =
    count("object E { def f[A, B](f: A => List[B], a: A): Option[B] = ??? }", "E.f") ===
      Count.Countable

  // An Int for each of the ω lists `f(a)` may be.
  def closedCallableResult =
    count("object E { def f[A](f: A => List[Int], a: A): Int = ??? }", "E.f") === Count.Countable

  // x with no function; x, f(x), f(f(x)), … with one, ω at every other length: ε₀.
  def endomaps =
    count("object E { def use[A](x: A)(fs: (A => A)*): A = ??? }", "E.use") === Count.Epsilon

  // None for None, times headOption's ω.
  def insideSum =
    count("object E { def f[A](o: Option[List[A]]): Option[A] = ??? }", "E.f") === Count.Countable

  // The returned function has no B for an empty list.
  def builtFunction =
    Inhabitation.count(List(Binding("x", a)), Product(List(a, Function(List(Repeated(b)), b)))) ===
      Count.Finite(0)

  // Two answers wherever the first list has an element, for each three lengths of the others: ε₀.
  def four =
    count(
      "object E { def f[A, B, C, D](a: List[A], b: List[B], c: List[C], d: List[D]): Option[A] = ??? }",
      "E.f"
    ) === Count.Epsilon

  // Inside `NonEmpty` its private constructor is callable (rule B), and it admits Nil, where no A
  // exists: 0, as for `Open`'s public one. (`NonEmpty.of` never builds Nil; factories are not read.)
  def constrainedReceiver = counted(
    rows("""final class NonEmpty[A] private (val xs: List[A]) { def head: A = xs.head }
      |object NonEmpty { def of[A](a: A, rest: A*): NonEmpty[A] = new NonEmpty(a :: rest.toList) }
      |final class Open[A](val xs: List[A]) { def head: A = ??? }""".stripMargin)
  )(0 -> "NonEmpty.head Open.head")

  // Review fixture c6 (valid Scala 3.9.0): a private class, a package-private one, a class local
  // to a method, one nested in a private object and a protected class have no use site outside
  // their scope, so their restriction is disregarded (rule B): their public constructors take any
  // `xs`, `Nil` included, where no A exists — 0, as for a public class nested in a public object.
  // `Local` also captures `run`'s `a`: `a` or an element of a non-empty `xs` — ω.
  def scopedReceivers = {
    val code = """package c6
      |object Factory {
      |  private final class NonEmpty[A](val xs: List[A]) { def head: A = xs.head }
      |  def first[A](a: A, rest: List[A]): A = new NonEmpty(a :: rest).head
      |}
      |private[c6] final class Pkg[A](val xs: List[A]) { def head: A = xs.head }
      |object Outer {
      |  def run[A](a: A): A = {
      |    final class Local(val xs: List[A]) { def head: A = xs.head }
      |    new Local(List(a)).head
      |  }
      |}
      |private object Hidden { final class Inner[A](val xs: List[A]) { def head: A = xs.head } }
      |object Open {
      |  final class Public[A](val xs: List[A]) { def head: A = xs.head }
      |  protected final class Prot[A](val xs: List[A]) { def head: A = xs.head }
      |}""".stripMargin
    def head(name: String) = count(code, s"c6.$name.head") === Count.Finite(0)
    head("Factory.NonEmpty")
      .and(head("Pkg"))
      .and(counted(rows(code))(Count.Countable -> "c6.Outer.run.Local.head", 1 -> "c6.Outer.run"))
      .and(head("Hidden.Inner"))
      .and(head("Open.Prot"))
      .and(head("Open.Public"))
  }

  // `List[?]` supplied opens to a list of a witness of its own (`∃X. List[X]` is `List[x]` for a
  // fresh rigid `x`), so `f` counts as `g[A](xs: List[A])` does.
  def hiddenSequence = {
    val code =
      "object H { def f(xs: List[?]): Boolean = ???; def g[A](xs: List[A]): Boolean = ??? }"
    (count(code, "H.f") === count(code, "H.g")).and(count(code, "H.f") must not(beLike {
      case Count.Unresolved(_) => ok
    }))
  }

  // A package the method builds holds a sequence it builds (`Nil`, `Cons`): what refuses is the
  // package's witness choice, not the sequence.
  def builtPackage =
    refused(
      count(
        "trait Bag { type X; def xs: List[X] }\nobject B { def make[A](a: A): Bag = ??? }",
        "B.make"
      ),
      ExistentialInputs.resultBoundary
    )

}
