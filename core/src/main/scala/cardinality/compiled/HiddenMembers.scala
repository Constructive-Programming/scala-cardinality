package cardinality.compiled

import cats.syntax.all.*
import tastyquery.Contexts.*
import tastyquery.Modifiers.Visibility
import tastyquery.Names.*
import tastyquery.Symbols.*
import tastyquery.Trees.*

/** Whether a member of an open class that code outside the class's line may not select tells two of
  * its values apart (v1.md §2, rule B: what nothing at the site reads is one value).
  *
  * A `protected` or `protected[this]` member is named by the class's line alone, its companions
  * aside. So a value shows it only through a member that is the same code in every value: one a
  * subclass supplies is any function of its type already, whatever its code here reads. Where no
  * such code reads the member it is one value, and it has one: the code the class gives it, so an
  * abstract member is not asked about. A member private or protected to a package may be read by
  * any code of the package, and is never quiet.
  */
final private[compiled] class HiddenMembers(using Context) {

  /** Whether nothing shows `m`, the member `c` has, where `varies` says which of the members of `c`
    * a subclass supplies.
    */
  def quiet(c: ClassSymbol, m: TermSymbol)(varies: TermSymbol => Boolean): Boolean = {
    val line = c :: World.ancestors(c)
    @annotation.tailrec
    def unread(pending: List[TermSymbol], seen: Set[TermSymbol]): Boolean = pending match {
      case Nil       => true
      case d :: rest =>
        readers(d, c, line).map(_.filterNot(r => own(r, c) && varies(r))) match {
          case Some(code) if !code.exists(r => own(r, c) && r.isPublic) =>
            unread(rest ++ code.filterNot(seen), seen ++ code)
          case _ => false
        }
    }
    asked(m, line) && unread(List(m), Set(m))
  }

  // A hidden member with a body, all the code that may name it read.
  private def asked(m: TermSymbol, line: List[ClassSymbol]) =
    !m.isPublic && !Receivers.abstractLike(m) && line.forall(known(_, m))

  // The members of the line that read `d`; none where other code does, or may.
  private def readers(d: TermSymbol, c: ClassSymbol, line: List[ClassSymbol]) = {
    val reads = named(d.name.toString, onSuper = !own(d, c))
    def outside = !d.isPublic && (!HiddenMembers.confined(d) || companions(line).exists(reads))
    Option
      .unless(outside)(line.flatMap(statements(_)).collect { case (by, read) if reads(read) => by })
      .flatMap(_.sequence)
  }

  // Whether code names a member, by its simple name whatever it is selected on; one `c` replaces
  // runs only where `super` names it.
  private def named(name: String, onSuper: Boolean)(read: Set[(String, Boolean)]) =
    read((name, true)) || !onSuper && read((name, false))

  // Whether `c` has the member as declared, not one that replaces it.
  private def own(member: TermSymbol, c: ClassSymbol) = Receivers.resolved(member, c) == member

  // Whether the code of `k` that may name `m` is read: a class above every declaration of `m`
  // names none.
  private def known(k: ClassSymbol, m: TermSymbol) =
    k.tree.nonEmpty ||
      !(m :: m.allOverriddenSymbols.toList).exists(d => k.isSubClass(d.owner.asClass))

  private def companions(line: List[ClassSymbol]) =
    line.flatMap(_.companionClass).flatMap(statements(_)).map(_._2)

  // Each statement of a class's body: the member it is, if one, and the names it reads, each with
  // whether on `super`.
  private val statements =
    new Memo[ClassSymbol, List[(Option[TermSymbol], Set[(String, Boolean)])]](
      _.tree.toList.flatMap(_.rhs.body).map { statement =>
        val by = Some(statement).collect {
          case d: ValOrDefDef if !World.isConstructor(d.symbol) => d.symbol
        }
        by -> World
          .collected(statement) {
            case Select(on, name) => read(name, on.isInstanceOf[Super])
            case Ident(name)      => read(name, false)
          }
          .toSet
      }
    )

  // The name a reference reads. A trait's `super.m` is `superT$$m`, an accessor the compiler adds
  // (`Receivers.accessor`).
  private def read(name: TermName, onSuper: Boolean): (String, Boolean) = {
    val simple = name match {
      case signed: SignedName => signed.underlying.toString
      case other              => other.toString
    }
    val member = simple.substring(simple.lastIndexOf("$$") + 2)
    if (simple.startsWith("super") && simple.contains("$$")) (member, true) else (simple, onSuper)
  }

}

private[compiled] object HiddenMembers {

  /** Whether code at `site` may not select `m` on a value it is given. */
  def from(site: Symbol, m: TermSymbol)(using Context): Boolean = {
    def inside = World.owners(site).exists {
      case k: ClassSymbol => (k :: k.companionClass.toList).exists(_.isSubClass(m.owner.asClass))
      case _              => false
    }
    confined(m) && (m.visibility == Visibility.ProtectedThis || !inside)
  }

  // Whether the class's line and its companions alone may name a member.
  private def confined(m: TermSymbol) = m.visibility match {
    case Visibility.Public | Visibility.ScopedPrivate(_) | Visibility.ScopedProtected(_) => false
    case _                                                                               => true
  }

}
