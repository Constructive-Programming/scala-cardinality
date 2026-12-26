package cardinality.analysis.inhabitation

import cats.syntax.all.*

import Inhabitation.Shape
import Shape.{Atom, Existential}

/** Estimate for a result package `∃X. B(X)` (docs/plans/estimates.md): the exact reading refuses it
  * (existential-inputs boundary 1), since the body picks the witness. Here each witness is one of
  * the types the inputs and the result already name (a type parameter, an opened input's witness),
  * and the package is counted as the sum of its body over those choices. A guess: a witness the
  * inputs do not name (a concrete type) is left out, and two choices the package's users cannot
  * tell apart are counted twice.
  */
private[inhabitation] object Packages {

  val Reason = "a guess, a result package's witness chosen among the types its inputs name"

  /** The body of the package `target`, once per choice of its witnesses among the free atoms of
    * `env` and of `target` itself; `rewrite` gives those the proofs make one type the same key, one
    * choice.
    */
  def choices(env: List[Shape], target: Existential)(rewrite: Shape => Shape): List[Shape] = {
    val named = (target :: env)
      .flatMap(_.free)
      .distinct
      .sorted
      .map(Atom(_))
      .distinctBy(atom => rewrite(Shape.rigid("", List(atom))))
    target.witnesses
      .traverse(witness => named.map(witness -> _))
      .map(_.toMap)
      .map(chosen =>
        ExistentialInputs.mapAtoms(target.body)(atom => chosen.getOrElse(atom.id, atom))
      )
  }

}
