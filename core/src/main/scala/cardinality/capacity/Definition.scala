package cardinality.capacity

/** One named definition a source introduces, as the report sees it: a name qualified by package and
  * enclosing definitions (`data.Affine.Miss`), the cardinality a reference to it holds (no size of
  * its own for abstractions), and the reasons the calculator could not bound it.
  */
final case class Definition(
    name: String,
    kind: Definition.Kind,
    params: List[String],
    size: Option[Size],
    unbound: List[Definition.Unbound],
    line: Int,
    // The estimates the size rests on (docs/plans/estimates.md): none, an exact size.
    estimated: List[String] = Nil,
    // A row that depends only on its type parameters: its size as a formula in their sizes
    // (`≤2^32·|A|`), printed in place of `?` (docs/plans/estimates.md, slice 8).
    formula: Option[String] = None,
)

object Definition {

  /** Why a row has no number. */
  enum Unbound {

    /** The size is a function of the instantiation; no single number exists. */
    case Parameter(name: String)

    /** As above, for a parameter that takes parameters of its own (`F[_]`). */
    case HigherKinded(name: String, arity: Int)

    /** A match type stuck on the parameters a row is written under (`Fst[T]`): its size is a
      * function of theirs that the calculator does not spell.
      */
    case Unreduced(name: String)

    /** An abstract type member of an enclosing class or trait: inside the template it is `this.M`,
      * which each instance chooses, so the size is a function of that choice as of a parameter.
      * Reached through a path (`through`: an object's own member, or a value's, `x.Z`), it is
      * chosen by that value, an existential the reading does not take: no instantiation of the row
      * gives it, and `name` is the path as written. It is listed with `Open` (no heading of its
      * own).
      */
    case Member(name: String, through: Boolean = false)

    /** A JDK class outside the closed world (register D44): its subclasses are not the program's,
      * so the reference has no bound at all.
      */
    case Open(name: String)

    case Unknown(name: String)

    /** A form the calculator does not model: a type constructor where a type is expected. */
    case Syntax(what: String)

    /** A declaration of the sources the estimate read but refuses to count whole (a family it does
      * not sum, a recursion it does not solve): the method side refuses the positions it reads.
      */
    case Refusal(what: String)

    /** How the kind reads in a row: a name, or what kind of syntax it is. */
    def render: String = this match {
      case Parameter(name)           => name
      case Unreduced(name)           => s"unreduced match type $name"
      case HigherKinded(name, arity) => s"$name[${List.fill(arity)("_").mkString(", ")}]"
      case Member(name, through)     => if (through) name else s"member $name"
      case Open(name)                => name
      case Unknown(name)             => name
      case Syntax(what)              => what
      case Refusal(what)             => what
    }

    /** Which class of gap the reason is. */
    def group: Gap = this match {
      case Member(_, true) | _: Open                          => Gap.Open
      case _: (Parameter | HigherKinded | Member | Unreduced) => Gap.Instantiation
      case _: (Unknown | Syntax | Refusal)                    => Gap.Unresolved
    }

  }

  /** The classes of reasons, in the order they decide a row: unresolved hides nothing behind a
    * class outside the closed world or a type a path chooses, which in turn leaves no number for an
    * instantiation to give.
    */
  enum Gap(val heading: String => String) {
    case Unresolved extends Gap(names => s"unresolved: $names")
    case Open extends Gap(names => s"open to implementations ($names)")
    case Instantiation extends Gap(names => s"depends on its instantiation ($names)")
  }

  /** The class that decides a row with reasons: the first `Gap` any of them belongs to. */
  def gap(definition: Definition): Option[Gap] =
    definition.unbound.map(_.group).minByOption(_.ordinal)

  /** Every class of the row's reasons, in `Gap` order, each heading the reasons of its class. */
  def reasons(definition: Definition): String =
    Gap.values.toList
      .flatMap { gap =>
        val names = definition.unbound.filter(_.group == gap).map(_.render)
        Option.when(names.nonEmpty)(gap.heading(names.mkString(", ")))
      }
      .mkString("; ")

  /** What kind of definition this is; the kind decides how its size reads. */
  enum Kind {

    case Class

    /** An abstract class or trait: no inhabitants of its own. */
    case Abstract

    case Enum

    case Object

    /** A top-level value: `min(1, |T|)` of its declared type, 1 with none; never its initializer.
      */
    case Value

    case Alias

    /** An alias whose body is a type lambda: applying it is where a size would come from, so a row
      * of this kind has no size to report — a shape, not a gap.
      */
    case Constructor

    /** An opaque type: its row reads the representation, which only its own scope sees. */
    case Opaque
  }

  /** The mark between a class and its instances' members in a name's segments: no name can be it.
    */
  private[cardinality] val Instance = ""

  /** A name from its path's segments, joined by `.`; the instance mark reads `#` and joins its
    * owner to its member (`Outer#Inner`).
    */
  private[cardinality] def qualified(segments: List[String]): String =
    segments
      .zip(None :: segments.map(Some(_)))
      .map {
        case (Instance, _)             => "#"
        case (segment, None)           => segment
        case (segment, Some(Instance)) => segment
        case (segment, _)              => s".$segment"
      }
      .mkString

  /** How a definition reads in a report: `Getter[S, A]`, or `data.Affine` for a companion. */
  def signature(definition: Definition): String =
    definition.name + (definition.params match {
      case Nil  => ""
      case list => list.mkString("[", ", ", "]")
    })

}
