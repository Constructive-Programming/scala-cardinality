package cardinality.compiled

import cardinality.Compiled
import cardinality.analysis.inhabitation.Inhabitation.Count
import org.specs2.Specification

/** A sealed case that pins a slot of the family to a type (`Lit extends Expr[Int]`): a member of
  * the family at that type alone, which its values prove of a type parameter (register D50).
  */
class PinnedSlotsSpec extends Specification {

  def is = s2"""
  A case that pins a slot of its family to a type
    fixes the type parameter where it is read                  $read
    is built only at that type                                 $built
    is told apart by the types written, where they are closed  $closed
    fixes a type parameter inside an application               $inside
    makes two cases at two types one contradiction             $twice
    is met in what a callable gives                            $called
    is stored at that type alone                               $stored
    beside a bound, a top or an open pin is not read           $refused
  """

  private lazy val report = Compiled.report("Pin.scala" -> """package q
    |enum Three { case X, Y, Z }
    |enum Tag[A] { case T extends Tag[Three]; case B extends Tag[Boolean] }
    |enum Mix[A] { case P[X](x: X) extends Mix[X]; case K(t: Three) extends Mix[Three] }
    |enum Conv[A, B] { case C(f: Three => Boolean) extends Conv[Three, Boolean] }
    |enum Opt[A] { case L(b: Boolean) extends Opt[Option[Boolean]] }
    |enum Same[A, B] { case Refl[X]() extends Same[X, X] }
    |enum Co[+A] { case T extends Co[Three]; case B extends Co[Boolean] }
    |enum Top[A] { case T extends Top[Any] }
    |enum Wrap[A] { case L[X](x: X) extends Wrap[Option[X]] }
    |enum Bot[A] { case T extends Bot[Nothing]; case B extends Bot[Boolean] }
    |sealed trait Fam[A]
    |final class Of3(val t: Three) extends Fam[Three]
    |case object OfB extends Fam[Boolean]
    |sealed trait Mid extends Fam[Boolean]
    |final case class Mid1(b: Boolean) extends Mid
    |final case class Holds[A](t: Tag[A])
    |final case class Tags(t: Tag[Three], h: Holds[Boolean], m: Mix[Three])
    |final case class NoTag(t: Tag[Option[Three]])
    |final case class Fams(t: Fam[Three], u: Fam[Boolean])
    |final case class Cos(t: Co[Three], u: Co[Any])
    |final case class Sames(t: Same[Boolean, Boolean])
    |final case class Apart(t: Same[Boolean, Unit])
    |object U {
    |  def choose[A](t: Tag[A]): A = ???
    |  def same[A](t: Tag[A], a: A): A = ???
    |  def option[A](t: Tag[A], o: Option[A]): A = ???
    |  def pred[A](t: Tag[A], g: A => Boolean): Boolean = ???
    |  def key[F[_], A](t: Tag[A], fa: F[A], g: F[Three] => Boolean): Boolean = ???
    |  def cross[A, B](t: Tag[A], u: Tag[B], a: A): B = ???
    |  def link[A, B](e: Same[A, B], t: Tag[A], b: B): A = ???
    |  def get[A](m: Mix[A]): A = ???
    |  def run[A, B](c: Conv[A, B], a: A): B = ???
    |  def bot[A](t: Bot[A], a: A): A = ???
    |  def fam[A](s: Fam[A], a: A): A = ???
    |  def again[A](t: Tag[A]): Tag[A] = ???
    |  def none[A]: Tag[A] = ???
    |  def mix[A](a: A): Mix[A] = ???
    |  def mix3(t: Three): Mix[Three] = ???
    |  def give[A](f: Tag[A] => Boolean): Boolean = ???
    |  def three: Tag[Three] = ???
    |  def other: Tag[Option[Three]] = ???
    |  def famB(s: Fam[Boolean]): Boolean = ???
    |  def co3(t: Co[Three]): Three = ???
    |  def coAny: Co[Any] = ???
    |  def inner[A](q: Opt[Option[A]], a: A): A = ???
    |  def outer[A](q: Opt[A]): A = ???
    |  def apart[A](t: Tag[Option[A]], a: A): Boolean = ???
    |  def fixed[A](e: Same[A, Boolean], a: A): Boolean = ???
    |  def boxed[A, B](e: Same[Option[A], Option[B]], a: Option[A]): Option[B] = ???
    |  def two[A](t: Tag[A], u: Tag[A]): A = ???
    |  def later[A](t: Unit => Tag[A], a: A): A = ???
    |  def mixed[A](m: Unit => Mix[A]): A = ???
    |  def both[A](o: Unit => Option[A], t: Unit => Tag[A]): A = ???
    |  def ask[A](a: A, f: A => Tag[A]): Boolean = ???
    |  def bounded[A <: Three](t: Tag[A]): A = ???
    |  def any[A](t: Top[A]): A = ???
    |  def wrap[A](t: Wrap[A]): A = ???
    |  def lower[A](t: Co[A]): A = ???
    |  def meet[A, B](t: Tag[A], x: A & B): Boolean = ???
    |}
    |""".stripMargin)

  private def count(name: String) = report.methods.filter(_.name == s"q.U.$name").head.count

  private def counts(names: String*): List[String] = names.toList.map(count(_).render)

  // `Three` has 3 values. In `T`'s branch A is `Three`, in `B`'s Boolean: `choose` is 3 × 2, `same`
  // 3^3 × 2^2, `option` 3^4 × 2^3, `pred` 2^(2^3) × 2^(2^2). `key`'s `g` takes `fa` where A is
  // `Three` alone: 2^2 × 2. `cross` is 3^3 × 2^3 × 3^2 × 2^2, `link` `same` through `A =:= B`. `get`
  // is `P`'s own x, 1, times 3^3. `run` is 2^(2^3 × 3). `fam`: 3^(3 × 3), 2^2 and 2^(2 × 2).
  def read = counts(
    "choose",
    "same",
    "option",
    "pred",
    "key",
    "cross",
    "link",
    "get",
    "run",
    "fam"
  ) === List("6", "108", "648", "2^12", "8", "7776", "108", "27", "2^24", "1259712")

  // No case is a `Tag` of a type parameter, but the one `again` was given is: 1. `mix` is `P(a)`;
  // `mix3` a `P` or a `K` of each `Three`, (3 + 3)^3. `give`'s function takes a tag nobody has: 2.
  def built = counts("again", "none", "mix", "mix3", "give") === List("1", "0", "1", "216", "2")

  // `Fam[Boolean]` is `OfB` and `Mid1`'s 2: 2^3. A covariant slot takes a pin below its argument:
  // `Co[Three]` is `T`, `Co[Any]` both.
  def closed = counts("three", "other", "famB", "co3", "coAny") === List("1", "0", "8", "3", "2")

  // `Option[A]` is `Option[Boolean]` where A is Boolean: 2^(2 × 2) for `inner`; `outer`'s A is
  // `Option[Boolean]`, 3^2. No `Tag` is one of an `Option`: `apart` is the function from the empty
  // type. `boxed`, A being B, maps None to None, and Some(a) to None or itself: 2.
  def inside =
    counts("inner", "outer", "apart", "fixed", "boxed") === List("16", "9", "1", "4", "2")

  // `T` beside `B` would make `Three` Boolean: 3 and 2 where the two are one case, 1 where not.
  def twice = counts("two") === List("6")

  // `t(())` is split as `t` would be: `later` is `same`, `mixed` `get`, `both` `option`. What `ask`'s
  // f gives fixes what f takes: its calls at each `Three` are not told from the one already split.
  def called = (counts("later", "mixed", "both") === List("108", "27", "648"))
    .and(
      count("ask") === Count.Unresolved(
        List(
          "unsupported evidence constraint: a proof a call gives, beside a callable already called"
        )
      )
    )

  // `Tags` is 1 × 1 × (3 + 3), `Fams` 3 × 3, `Cos` 1 × 2. No `Tag` of an `Option` is stored, and no
  // proof that Boolean is Unit.
  def stored = {
    val rows = report.definitions.map(d => d.name -> d.size.map(_.render)).toMap
    List("Tags", "NoTag", "Fams", "Cos", "Sames", "Apart").map(n => rows(s"q.$n")) ===
      List("6", "0", "9", "2", "1", "0").map(Some(_))
  }

  // A bound says more of A than the pin; an `Any` is read by its place, and
  // a `Nothing` is no type an argument names; `Option[X]` is a pin for
  // each X; a covariant pin is only below A; and what A & B holds where A is `Three` is not read.
  def refused = {
    val clause = "a sealed subtype that does not pass its own parameters to its parent"
    val clauses = List("Tag.T", "Top.T", "Bot.T", "Wrap.L", "Co.T")
      .map(c => s"${TastyFrontEnd.Uncovered}: $clause: q.$c")
    val meet =
      "unsupported evidence constraint: a type parameter fixed to a type not read there"
    List("bounded", "any", "bot", "wrap", "lower", "meet").map(count) ===
      (clauses :+ meet).map(why => Count.Unresolved(List(why)))
  }

}
