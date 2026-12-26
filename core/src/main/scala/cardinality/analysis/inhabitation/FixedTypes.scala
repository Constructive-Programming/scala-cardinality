package cardinality.analysis.inhabitation

import scala.PartialFunction.cond

import cardinality.analysis.resolution.TopTypes

import Inhabitation.{Head, Shape}
import Shape.*

/** The type parameters a goal's proofs fix to a type of declared ones (`A =:= Int`), each by its
  * name with the type's key (register D50). What is typed with one is read with the type in its
  * place: its `values` where a value stands, its key where a type argument does.
  */
final private[inhabitation] class FixedTypes(
    keys: Map[String, Set[Shape]],
    values: Shape => Option[Shape]
) {

  /** Whether two proofs fix one parameter to two types: no call gives them both. */
  val contradictory: Boolean = keys.values.exists(_.sizeIs > 1)

  private val fixed = keys.view.mapValues(_.head).toMap

  def mentions(shape: Shape): Boolean = shape.free.exists(fixed.contains)

  /** A shape with every fixed parameter read as its type. */
  def read(shape: Shape): Either[String, Shape] = shape match {
    case _ if !mentions(shape)          => Right(shape)
    case Evidence(left, right, true)    => Right(FixedTypes.compared(keyed(left), keyed(right)))
    case Applied(_: Head.Rigid, _)      => Right(keyed(shape))
    case _: Evidence | Applied(Meet, _) => Left(FixedTypes.Unread)
    case _: Atom | _: Applied           =>
      values(keyed(shape)).filterNot(TopTypes.holds).toRight(FixedTypes.Unread)
    case other => Shape.tryRebuild(other, Shape.children(other).map(read))
  }

  private def keyed(shape: Shape): Shape =
    ExistentialInputs.mapAtoms(shape)(atom => fixed.getOrElse(atom.id, atom))

}

private[inhabitation] object FixedTypes {

  val Unread = "unsupported evidence constraint: a type parameter fixed to a type not read there"

  /** The parameter an equality proof fixes, and the key of its type. */
  def pin(proof: Evidence): Option[(Atom, Shape)] = proof match {
    case Evidence(atom: Atom, key, true) if ground(key) => Some(atom -> key)
    case Evidence(key, atom: Atom, true) if ground(key) => Some(atom -> key)
    case _                                              => None
  }

  // Whether a key names declared types alone.
  private def ground(key: Shape): Boolean = cond(key) {
    case Applied(_, arguments) => Shape.declared(key) && arguments.forall(ground)
  }

  // A key is its type's identity.
  private def compared(left: Shape, right: Shape): Shape =
    if (left == right) Product(Nil)
    else if (ground(left) && ground(right)) Sum(Nil)
    else Evidence(left, right, true)

}
