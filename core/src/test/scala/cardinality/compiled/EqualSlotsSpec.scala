package cardinality.compiled

import cardinality.analysis.inhabitation.Inhabitation.Count
import cardinality.{Compiled, EstimatesSpec}
import org.specs2.Specification

/** A sealed case that passes one of its type parameters to two slots of the family (`Refl[X]
  * extends Same[X, X]`): in the family at two arguments, a case of its own where they are one type,
  * which its values prove (register D49).
  */
class EqualSlotsSpec extends Specification {

  def is = s2"""
  A case that passes one type parameter to two slots
    proves the two arguments one type where it is read             $read
    is built only where they are one type                          $built
    is told by the types written, where they are closed            $closed
    gives a lens over its own source ω compositions                $lens
    is met once in what a callable gives                           $called
    beside a pinned, a variant or a bounded slot is not read       $refused
  A package's witness is chosen once among the types proved equal  $witness
  """

  private lazy val report = Compiled.report("Eq.scala" -> """package q
    |enum Same[A, B] { case Refl[X]() extends Same[X, X] }
    |enum Sub[A, B] { case Up[X, Y](of: X <:< Y) extends Sub[X, Y] }
    |sealed trait Held[A, B]
    |final case class One[X](x: X) extends Held[X, X]
    |final case class Two[A, B](a: A, b: B) extends Held[A, B]
    |sealed trait Mid[A, B]
    |sealed trait Low[X] extends Mid[X, X]
    |final case class Low1[X](x: X) extends Low[X]
    |sealed trait Var[+A, +B]
    |final case class Var1[X](x: X) extends Var[X, X]
    |sealed trait Lim[A <: Option[Any], B <: Option[Any]]
    |final case class Lim1[X <: Option[Any]](x: X) extends Lim[X, X]
    |enum Flag[A, B] { case Set[X](b: Boolean) extends Flag[X, X] }
    |enum Color { case Red, Blue }
    |enum Shade { case Dark, Light }
    |object U {
    |  def cast[A, B](e: Same[A, B], a: A): B = ???
    |  def both[A, B](e: Same[A, B], a: A, b: B): B = ???
    |  def sym[A, B](e: Same[A, B]): Same[B, A] = ???
    |  def trans[A, B, C](p: Same[A, B], q: Same[B, C]): Same[A, C] = ???
    |  def perhaps[A, B](e: Option[Same[A, B]], a: A, b: B): B = ???
    |  def later[A, B](e: Unit => Same[A, B], a: A): B = ???
    |  def lifted[A, B, F[_]](e: Same[A, B], a: F[A]): F[B] = ???
    |  def held[A, B](e: Held[A, B], a: A): B = ???
    |  def mid[A, B](m: Mid[A, B]): B = ???
    |  def up[A, B](s: Sub[A, B], a: A, b: B): B = ???
    |  def refl[A]: Same[A, A] = ???
    |  def none[A, B]: Same[A, B] = ???
    |  def hold[A, B](a: A, b: B): Held[A, B] = ???
    |  def holds[A](a: A, b: A): Held[A, A] = ???
    |  def give[A, B](f: Same[A, B] => Boolean): Boolean = ???
    |  def one(e: Same[Boolean, Boolean], b: Boolean): Boolean = ???
    |  def apart(e: Same[Color, Shade], b: Color): Shade = ???
    |  def make: Same[Color, Color] = ???
    |  def no: Same[Color, Shade] = ???
    |  def called[A, B](e: Unit => Flag[A, B]): Boolean = ???
    |  def beside[A, B](e: Unit => Flag[A, B], o: Unit => Option[A], a: A): B = ???
    |  def fixed[A](e: Same[A, Boolean], a: A): Boolean = ???
    |  def boxed[A, B](e: Same[Option[A], Option[B]], a: Option[A]): Option[B] = ???
    |  def variant[A, B](e: Var[A, B]): B = ???
    |  def bounded[A <: Option[Any], B <: Option[Any]](e: Lim[A, B]): B = ???
    |}
    |sealed abstract class Lens[S, T, A, B] {
    |  def read(s: S): A = ???
    |  def replace(b: B): S => T = ???
    |  def compose[C, D](inner: Lens[A, B, C, D]): Whole[S, T, C, D] = ???
    |}
    |final class Whole[S, T, A, B](val get: S => A, val put: (S, B) => T) extends Lens[S, T, A, B]
    |final class Split[S, T, A, B, X](val at: S => (X, A), val join: (X, B) => T) extends Lens[S, T, A, B]
    |final class Simple[S, A, X](val split: S => (X, A), val back: (X, A) => S) extends Lens[S, S, A, A]
    |""".stripMargin)

  private def counts(names: String*): List[String] =
    names.toList.map(n => report.methods.filter(_.name == s"q.$n").head.count.render)

  // A `Same[A, B]` makes A and B one type: `cast` is `a`, `both` `a` or `b`; `trans` is `Refl` of the
  // one type all three are. `perhaps` answers `b` where there is no proof, `a` or `b` where there is:
  // 1 × 2. `later`'s proof is there once its function is called. `held`: `One`'s field or `a`, 2,
  // times `Two`'s `b`, 1; `mid` the field of the case two levels below. `up`'s `X <:< Y`, held by the
  // case, reads `a` as a B beside `b`: 2.
  def read = counts(
    List("cast", "both", "sym", "trans", "perhaps", "later", "lifted", "held", "mid", "up")
      .map("U." + _)*
  ) === List("1", "2", "1", "1", "2", "1", "1", "2", "1", "2")

  // Nothing makes two type parameters one: `none` has no value, and `hold` only `Two(a, b)`. `holds`
  // at one type: `One` of a or b, and `Two` of each pair, 2 + 4. `give`'s function takes a proof
  // nobody has: its two Booleans are all.
  def built = counts("U.refl", "U.none", "U.hold", "U.holds", "U.give") ===
    List("1", "0", "1", "6", "2")

  // `Color` and `Shade` have two values each and are two types: `Same[Color, Shade]` is empty, so
  // `apart` is the one function from it. `one` is `Boolean => Boolean`, 2^2.
  def closed = counts("U.one", "U.apart", "U.make", "U.no") === List("4", "1", "1", "0")

  // eo's `PLens`: `Simple` is a lens where S is T and A is B. There `back(x, a)` is an S to split
  // again: ω reads and writes, beside 1 of `Whole` and 1 of `Split` each. `compose` is a read and a
  // write for each of the nine pairs: 1 for the four without a `Simple`, ω^2 for the other five.
  def lens = counts("Lens.read", "Lens.replace", "Lens.compose") === List("ω", "ω", "ωⁿ")

  // `e(())` is split into its two flags. `e` itself, a function into two values once its proof is
  // there, is that one call: 2^2, not 2^(2 × 2). `beside` is `a` or what `o(())` holds, 1 × 2, for
  // each flag.
  def called = counts("U.called", "U.beside") === List("4", "4")

  // A proof that fixes A to a declared type, or one between two applications, is no value the solver
  // reads; in a covariant slot X is only below A; and a bound says more of A than the equality.
  def refused = {
    val why =
      s"${TastyFrontEnd.Uncovered}: a sealed subtype that does not pass its own parameters " +
        "to its parent"
    List("fixed", "boxed", "variant", "bounded")
      .map(n => report.methods.filter(_.name == s"q.U.$n").head.count) ===
      List("Same.Refl", "Same.Refl", "Var1", "Lim1")
        .map(c => Count.Unresolved(List(s"$why: q.$c")))
  }

  // `Hold`'s X is A or B, one type under the proof: x and y are each a or b, 2^2, not once for A and
  // once for B.
  def witness = EstimatesSpec.counts("""package e
    |enum Same[A, B] { case Refl[X]() extends Same[X, X] }
    |sealed trait Pair
    |final case class Hold[X](x: X, y: X) extends Pair
    |object U { def pack[A, B](e: Same[A, B], a: A, b: B): Pair = ??? }
    |""".stripMargin)("e.U.pack") === Count.Estimate(
    Count.Finite(4),
    List("a guess, a result package's witness chosen among the types its inputs name")
  )

}
