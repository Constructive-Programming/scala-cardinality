package cardinality.analysis.inhabitation

import Inhabitation.Shape
import Shape.Atom

/** Estimate for a result package `∃X. B(X)` (docs/plans/estimates.md): the exact reading refuses it
  * (existential-inputs boundary 1), since the body picks the witness. Here each witness is one of
  * the types the inputs and the result already name (a type parameter, an opened input's witness),
  * and the package is counted as the sum of its body over those choices. A guess: a witness the
  * inputs do not name (a concrete type) is left out, and two choices the package's users cannot
  * tell apart are counted twice.
  */
private[inhabitation] object Packages {

  val Reason = "a guess, a result package's witness chosen among the types its inputs name"

  /** The package's body, once per choice of its witnesses among the free atoms of `env` and of
    * `target` itself.
    */
  def choices(env: List[Shape], target: Shape, bound: List[String], body: Shape): List[Shape] = {
    val named = (env.flatMap(ExistentialInputs.freeAtoms) ++ ExistentialInputs.freeAtoms(
      target
    )).distinct.sorted
    bound
      .foldLeft(List(Map.empty[String, Shape])) { (picked, witness) =>
        for {
          chosen <- picked
          atom <- named
        } yield chosen + (witness -> Atom(atom))
      }
      .map(chosen => ExistentialInputs.mapAtoms(body)(atom => chosen.getOrElse(atom.id, atom)))
  }

}
