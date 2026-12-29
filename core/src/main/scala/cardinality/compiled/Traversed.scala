package cardinality.compiled

import tastyquery.Contexts.*
import tastyquery.Symbols.*
import tastyquery.Trees.DefDef
import tastyquery.Types.*

/** What the laws of a traversal, or of a fold, decide of the members beside it (registers D61,
  * D62).
  */
private[compiled] object Traversed {

  /** Whether the evidence a member takes offers members, not laws alone: one that adds none to what
    * it extends (cats' `CommutativeApplicative`) says that some order is not observed, so what
    * takes it is no traversal.
    */
  def ordered(method: TermSymbol)(using Context): Boolean =
    method.tree.forall {
      case d: DefDef =>
        Shapes.parameters(d).map(_.tpt.toType.dealias).forall {
          case evidence @ World.Named(_, List(only)) if own(d, only) =>
            World.classNamed(evidence).forall(_.declarations.exists(isMember))
          case _ => true
        }
      case _ => true
    }

  private def isMember(symbol: Symbol) = symbol match {
    case term: TermSymbol => !World.isConstructor(term)
    case _                => false
  }

  /** Whether a class traverses its constructor by a member it declares, `∀G B. … ⇒ G[F[B]]`, or
    * folds it, `F[A] => B => ((B, A) => B) => B`.
    */
  def declares(c: ClassSymbol)(using Context): Boolean = c.declarations.exists {
    case term: TermSymbol if term.isMethod =>
      term.tree.exists { case d: DefDef => gives(d) && ordered(term); case _ => false }
    case _ => false
  }

  private def gives(d: DefDef)(using Context): Boolean = d.resultTpt.toType.dealias match {
    case World.Named(g, List(World.Named(f, List(b)))) => own(d, g) && held(d, f) && own(d, b)
    case b: TypeRef if own(d, b)                       => folds(d, b)
    case _                                             => false
  }

  private def folds(d: DefDef, b: TypeRef)(using Context): Boolean = {
    val taken = Shapes.parameters(d).map(_.tpt.toType.dealias)
    taken.exists {
      case World.Named(f, List(a: Type)) =>
        held(d, f) && own(d, a) && taken.exists {
          case World.Named(function, List(x: Type, y: Type, z: Type)) =>
            function.optSymbol.contains(defn.FunctionNClass(2)) && z.isSameType(b) &&
            (x.isSameType(b) && y.isSameType(a) || x.isSameType(a) && y.isSameType(b))
          case _ => false
        }
      case _ => false
    }
  }

  /** Whether a member with a body takes a value of its class's constructor at a type of its own, as
    * `size[A](fa: F[A])` and `zipWithIndex` do. One that implements a parent's (`map`) is left as
    * that one is.
    */
  def reads(member: TermSymbol)(using Context): Boolean =
    (member :: member.allOverriddenSymbols.toList).forall(!_.isAbstractMember) &&
      member.tree.exists {
        case d: DefDef =>
          Shapes.parameters(d).map(_.tpt.toType.dealias).exists {
            case World.Named(f, args) =>
              held(d, f) && args.exists(own(d, _))
            case _ => false
          }
        case _ => false
      }

  // Whether a type is a parameter of a method's class.
  private def held(d: DefDef, tpe: TypeRef)(using Context): Boolean =
    tpe.optSymbol.exists(_.owner == d.symbol.owner)

  // Whether a type is one of a method's own parameters.
  private def own(d: DefDef, tpe: TypeOrWildcard)(using Context): Boolean = tpe match {
    case ref: TypeRef => ref.optSymbol.exists(Shapes.typeParameters(d).contains)
    case _            => false
  }

}
