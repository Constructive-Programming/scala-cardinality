package cardinality.compiled

import cardinality.Compiled
import cardinality.capacity.Definition
import org.specs2.Specification

/** Slice 8 of docs/plans/estimates.md: a stored-value row whose only reasons are type parameters it
  * is written under prints the formula the size algebra builds over their sizes, `|A|` the size of
  * the type the row is instantiated at. Every expected formula is derived in its comment.
  */
class StoredFormulasSpec extends Specification {

  def is = s2"""
  A row over its type parameters is a formula in their sizes
    sums, products, powers and the modelled classes        $algebra
    an applied higher-kinded parameter is a variable        $kinded
    a stuck match type is a variable, its alias a reason    $matchTypes
    aliases and enclosing classes bind variables            $scopes
  """

  private val text =
    """package formulas
      |
      |trait Open
      |final case class Gen[A](a: A)
      |enum Box[+T] { case Full(t: T); case Empty }
      |sealed abstract class Ior[+A, +B]
      |object Ior {
      |  final case class Left[+A](a: A) extends (A Ior Nothing)
      |  final case class Right[+B](b: B) extends (Nothing Ior B)
      |  final case class Both[+A, +B](a: A, b: B) extends (A Ior B)
      |}
      |final class FHold[A](x: Int, a: A)
      |final class FGet[S, A](get: S => A)
      |final class FOpt[A](o: Option[A])
      |final class FPair[A](x: A, y: A)
      |final class FEi[A, B](e: Either[A, B], b: Boolean)
      |final class FSet[A](s: Set[A])
      |final class FMap[K, V](m: Map[K, V])
      |final class FInts[A](f: A => Int, g: Option[Int] => A)
      |final class FOpen[A](a: A, o: Open)
      |final class FHk[F[_], A](f: F[A], a: A)
      |final class FUnit[F[_]](g: () => F[Unit], h: F[Unit])
      |final class FWrap[G[_]](g: G[Int])
      |final class FWrapped[F[_]](w: FWrap[F])
      |final class FNest[F[_]](x: F[F[Int]])
      |type FFst[T] = T match { case (f, s) => f }
      |final class FStuck[A](f: FFst[A])
      |final class FStuckFn[A, B](f: FFst[A] => B)
      |final class FReduced[A](f: FFst[(A, Boolean)], b: Boolean)
      |type Fn[X] = X => Boolean
      |type FAl[S, A] = FGet[S, A]
      |type FTup[X] = (X, Boolean)
      |opaque type FOp[X] = Option[X]
      |class FMem[S] { type X = (S, Int) }
      |class FOut[A] { final class In[B](a: A, b: B) }
      |trait FHasM { type M; final case class In(m: M, b: Boolean) }
      |sealed abstract class FOpt2[S] { type M; type X = (S, M) }
      |object FPath { val h: FHasM = ??? }
      |final class FViaPath(x: FPath.h.M)
      |""".stripMargin

  private lazy val rows = Compiled.report("Formulas.scala" -> text).definitions

  private def found(name: String): Definition = rows.filter(_.name == s"formulas.$name").head

  private def formulas(expected: (String, Option[String])*) =
    expected.toList.map((name, _) => name -> found(name).formula) must_== expected.toList

  // - `FHold` stores an Int and an A: 2^32 × |A| (the Int printed as the stored side prints it,
  //   `≤2^32`). `FGet` a function S => A: |A|^|S|. `FOpt` an optional A: |A| + 1. `FPair` two
  //   A's: |A| × |A| = |A|^2. `FEi` an Either and a Boolean: 2 × (|A| + |B|). `FSet` a subset of
  //   A: 2^|A|. `FMap` a finite partial function K to V: (|V| + 1)^|K|.
  // - `Gen` is its A; `Box` is a `Full(t)` or `Empty`, |T| + 1; `Ior[A, B]` is A + B + A × B, its
  //   terms in printed order.
  // - A literal size inside a power is bracketed: `FInts` stores an A => Int, (2^32)^|A|, and an
  //   Option[Int] => A, |A|^(2^32 + 1); its sizes print as the stored side's bit bounds, `≤2^32`
  //   and `≤2^33`.
  // - An open trait's field is its members' tuple (`OpenRecords`); `Open` has none, one value:
  //   `FOpen` is |A| × 1 = |A|.
  private def algebra = formulas(
    "FHold" -> Some("≤2^32·|A|"),
    "FGet" -> Some("|A|^|S|"),
    "FOpt" -> Some("|A| + 1"),
    "FPair" -> Some("|A|^2"),
    "FEi" -> Some("2·(|A| + |B|)"),
    "FSet" -> Some("2^|A|"),
    "FMap" -> Some("(|V| + 1)^|K|"),
    "Gen" -> Some("|A|"),
    "Box" -> Some("|T| + 1"),
    "Ior" -> Some("|A| + |A|·|B| + |B|"),
    "FInts" -> Some("(≤2^32)^|A|·|A|^(≤2^33)"),
    "FOpen" -> Some("|A|")
  )

  // A higher-kinded parameter applied (`F[A]`) is a variable of its own, `|F[A]|`: its size is a
  // function of F and of A as a type, not of |A| alone. `FHk` stores an F[A] and an A, |A| ×
  // |F[A]|, its reasons F and the A it is applied to; `FUnit` an F[Unit] twice (a `() => F[Unit]`
  // is its result), |F[Unit]|^2. `FWrapped` stores an `FWrap[F]`, whose `G[Int]` is then F's:
  // |F[Int]|. `FNest` applies F to its own application: |F[F[Int]]|.
  private def kinded =
    formulas(
      "FHk" -> Some("|A|·|F[A]|"),
      "FUnit" -> Some("|F[Unit]|^2"),
      "FWrapped" -> Some("|F[Int]|"),
      "FNest" -> Some("|F[F[Int]]|")
    ).and(found("FHk").unbound.map(_.render) must_== List("F[_]", "A"))

  // A match type stuck on a parameter (`FStuck`'s `FFst[A]`) is a function of |A|, not |A|: a
  // variable of its own, |FFst[A]| (`FStuckFn` stores an FFst[A] => B, |B|^|FFst[A]|). The alias's
  // own row (`FFst`) is that variable alone: no formula, its reasons T and the unreduced match
  // type. One the compiler reduces (`FFst[(A, Boolean)]` is A) is what it reduces to: `FReduced`
  // is |A| × 2.
  private def matchTypes =
    formulas(
      "FStuck" -> Some("|FFst[A]|"),
      "FStuckFn" -> Some("|B|^|FFst[A]|"),
      "FFst" -> None,
      "FReduced" -> Some("2·|A|")
    ).and(found("FFst").unbound.map(_.render) must_== List("T", "unreduced match type FFst[T]"))

  // An alias's or an opaque type's own parameters are variables too: `Fn[X]` is X => Boolean,
  // 2^|X|; `FAl[S, A]` is `FGet[S, A]`, |A|^|S|; `FTup[X]` 2 × |X|; `FOp[X]`, read in its own
  // scope, |X| + 1. So are an enclosing class's: `FMem#X` is (S, Int), 2^32 × |S|, and `FOut#In`
  // stores its own B and the outer A, |A| × |B|. An abstract member of the row's class or one
  // around it (`this.M`) is what each instance chooses, a variable as a parameter is:
  // `FHasM#In` stores an M and a Boolean, 2 × |M|; `FOpt2#X` is (S, M), |M| × |S|. One named
  // through a path (`FPath.h.M` in `FViaPath`) no instantiation of the row fixes: open, no
  // formula.
  private def scopes = formulas(
    "Fn" -> Some("2^|X|"),
    "FAl" -> Some("|A|^|S|"),
    "FTup" -> Some("2·|X|"),
    "FOp" -> Some("|X| + 1"),
    "FMem#X" -> Some("≤2^32·|S|"),
    "FOut#In" -> Some("|A|·|B|"),
    "FHasM#In" -> Some("2·|M|"),
    "FOpt2#X" -> Some("|M|·|S|"),
    "FViaPath" -> None
  )

}
