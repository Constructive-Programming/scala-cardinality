package cardinality.analysis.inhabitation

import cardinality.analysis.*

import Inhabitation.Shape
import Inhabitation.Shape.*

/** Existentials are packages with locally bound witness names, not caller-instantiable types.
  * Opening an input replaces those names with rigid atoms owned by that value's provenance.
  */
private[cardinality] object ExistentialInputs {

  val resultBoundary =
    "existential wildcard result construction and repackaging requires witness-choice analysis"

  val callableBoundary =
    "existential callable result elimination requires scoped witness-generation analysis"

  /** Capture-avoiding rewriting of free atoms. Renaming is deterministic and scoped. */
  def mapAtoms(shape: Shape)(rewrite: Atom => Shape): Shape = {
    val replacements = shape.free.map(id => id -> rewrite(Atom(id))).toMap
    val inserted = replacements.values.flatMap(_.free).toSet
    val reserved = scala.collection.mutable.Set.from(
      shape.names ++ replacements.values.flatMap(_.names)
    )
    var alphaNumber = 0
    def freshName(): String = {
      val (name, next) = Shape.freshName("$existentialAlpha", alphaNumber)(reserved)
      alphaNumber = next
      reserved += name
      name
    }
    Shape
      .cata[Map[String, String] => Shape] { (node, kids) => bound =>
        node match {
          case atom @ Atom(id) =>
            bound.get(id).map(Atom(_)).getOrElse(replacements.getOrElse(id, atom))
          case Existential(witnesses, _) =>
            val renamings = witnesses.map(id => id -> (if (inserted(id)) freshName() else id))
            Existential(renamings.map(_._2), kids.head(bound ++ renamings))
          // A member's binders are unique to it, so they are bound without renaming.
          case Poly(binders, _) =>
            Poly(binders, kids.head(bound ++ binders.map(b => b.id -> b.id)))
          case _ => Shape.rebuild(node, kids)(_(bound))
        }
      }
      .get(shape)(Map.empty)
  }

}
