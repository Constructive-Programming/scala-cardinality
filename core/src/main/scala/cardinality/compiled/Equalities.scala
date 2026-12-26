package cardinality.compiled

import cardinality.analysis.inhabitation.EvidenceAnalysis
import cardinality.analysis.inhabitation.Inhabitation.Shape
import cardinality.analysis.resolution.TopTypes
import cardinality.types.Traversals
import tastyquery.Contexts.*
import tastyquery.Modifiers.Variance
import tastyquery.Symbols.*
import tastyquery.Types.*

/** What a case of a sealed family proves of the family's arguments, as the solver reads it: that
  * two are one type (register D49), or that one is the type its slot is pinned to (D50).
  */
final private[compiled] class Equalities(shapes: Shapes)(using Context) {
  import Shapes.Env
  import shapes.{free, key, naming, standing}

  /** The proofs that what a parameter of a class stands for is what another does, or a type of
    * classes alone, where the solver reads them as values: none of them where it is, and the empty
    * type where it never is. The types written for them are read where they are written: there `A`
    * may be a class's own parameter, which `env` binds to another argument (`inner: Lens[A, B, C,
    * D]` in `Lens`).
    */
  def of(
      a: ClassTypeParamSymbol,
      b: ClassTypeParamSymbol | Type,
      env: Env
  ): Option[List[Shape]] = {
    def named(p: ClassTypeParamSymbol) = env.written.getOrElse(p, p.localRef -> env)
    val (left, at) = named(a)
    b match {
      case tpe: Type               => equal(left, tpe, at, a.declaredVariance)
      case p: ClassTypeParamSymbol =>
        val (right, other) = named(p)
        if (at == other) equal(left, right, at) else equal(a.localRef, p.localRef, env)
    }
  }

  private def equal(
      left: Type,
      right: Type,
      env: Env,
      variance: Variance = Variance.Invariant
  ): Option[List[Shape]] =
    Shapes
      .admits(variance, standing(left, env), standing(right, env))
      .map(holds => if (holds) Nil else List(Shape.Sum(Nil)))
      .orElse(for {
        one <- key(left, env).toOption.filter(_ => variance == Variance.Invariant)
        other <- key(right, env).toOption
        proofs <- unified(one, other, env)
      } yield proofs)

  // Two applications of one class are one type where their arguments are, two classes never.
  private def unified(left: Shape, right: Shape, env: Env): Option[List[Shape]] =
    (left, right) match {
      case _ if left == right => Some(Nil)
      case (Shape.Applied(one, mine), Shape.Applied(other, theirs))
          if List(left, right).forall(ofClass(_, env)) =>
        if (one != other) Some(List(Shape.Sum(Nil)))
        else Traversals.defined(mine.zip(theirs).map(unified(_, _, env))).map(_.flatten)
      case (_: Shape.Atom, key) if Shape.declared(key) => fixing(left, key, env)
      case (key, _: Shape.Atom) if Shape.declared(key) => fixing(right, key, env)
      case _                                           => related(List(left, right), env)
    }

  // The proof that two type parameters, or applications of one, are one type.
  private def related(sides: List[Shape], env: Env): Option[List[Shape]] =
    Option.when(
      sides.forall(side => EvidenceAnalysis.endpoint(side) && !Shape.declared(side)) &&
        sides.exists(free(_, env))
    )(List(Shape.Evidence(sides.head, sides.last, true)))

  // The proof that an unbounded type parameter is a type of classes alone whose values are read.
  private def fixing(atom: Shape, key: Shape, env: Env): Option[List[Shape]] =
    naming(env.site, key)
      .filter((tpe, _) => free(atom, env) && Shapes.ground(tpe))
      .filter((tpe, _) => shapes.of(tpe, env).exists(!TopTypes.holds(_)))
      .map(_ => List(Shape.Evidence(atom, key, true)))

  private def ofClass(key: Shape, env: Env): Boolean =
    naming(env.site, key).exists((tpe, _) => World.classNamed(tpe).nonEmpty)

}
