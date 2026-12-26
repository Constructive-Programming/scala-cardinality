package cardinality.compiled

import scala.annotation.tailrec
import scala.collection.mutable

import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.*
import cardinality.analysis.resolution.TopTypes
import cardinality.capacity.Fixpoint
import cardinality.types.Traversals
import tastyquery.Contexts.Context
import tastyquery.Symbols.*

import Inhabitation.Shape

/** Recursive data. Over no type parameter (`enum Nat { case Z; case S(n: Nat) }`) it is one value
  * space (register D51). A closed value yields closed values alone, so what a body does with one is
  * a choice for each value, whatever its cases hold (`ClosedSpaces`); how many there are is the
  * least fixed point of the classes' equations (`Fixpoint`). Over one (`enum Tree[A]`) it is a
  * sequence before an end (`RegularData`, register D52).
  *
  * An equation is the class read as any class is, from the site, with every class it names a
  * variable (`ShapeEnv.tied`). Not read: a cycle a value may tie lazily, through a by-name or
  * function type or a member of an open template, whose space is a greatest fixed point; one
  * through a set or a map, which tabulates a function; and one that holds a top type, which counts
  * by its place.
  */
final private[compiled] class RecursiveData(
    key: Shapes.Reading,
    byKind: (ClassSymbol, List[Shape], ShapeEnv) => Either[Unread, Shape]
)(using Context) {
  import RecursiveData.*

  private val names = mutable.Map.empty[Instance, String]
  private val variables = mutable.Map.empty[String, (Instance, ShapeEnv)]
  // By the site and the variable: a class's equation, and its space where it is recursive data.
  private val equations = mutable.Map.empty[(Symbol, String), Option[Shape]]
  private val spaces = mutable.Map.empty[(Symbol, String), Option[Shape]]

  /** What a class is inside the equation of another: its variable. */
  def variable(c: ClassSymbol, arguments: List[Shape], env: ShapeEnv): Either[Unread, Shape] =
    named(c, arguments, env)
      .map(Shape.Ground(_, Card.one))
      .toRight(Unread.Uncovered(s"a class over an open argument: ${c.displayFullName}"))

  /** The value space of a class that reaches itself, where it is recursive data. */
  def space(c: ClassSymbol, arguments: List[Shape], env: ShapeEnv): Option[Shape] =
    named(c, arguments, env).flatMap(root =>
      spaces.getOrElseUpdate((env.site, root), solved(root, env.site))
    )

  // A class over closed arguments. Two types of one shape are two types, which a case pinned to one
  // tells apart: the types written are part of what names it.
  private def named(c: ClassSymbol, arguments: List[Shape], env: ShapeEnv): Option[String] =
    for {
      written <- Traversals.defined(c.typeParams.map(env.written.get))
      if World.inObjects(c) && !c.typeParams.exists(env.unread.contains)
      types <- Traversals.sequence(written.map(key(_, _))).toOption
    } yield names.getOrElseUpdate(
      Instance(c, arguments, types), {
        val name = s"$Prefix${names.size}"
        val at = ShapeEnv(Map.empty, env.site, written = c.typeParams.zip(written).toMap)
        variables(name) = Instance(c, arguments, types) -> at
        name
      }
    )

  private def equation(site: Symbol)(name: String): Option[Shape] =
    equations.getOrElseUpdate(
      (site, name), {
        val (Instance(c, arguments, _), env) = variables(name)
        Estimates
          .exact(byKind(c, arguments, env.copy(site = site, visiting = Set(c), tied = true)))
          .toOption
          .filter(shape => {
            val alone = ClosedSpaces.alone(shape)
            ClosedSpaces.closed(alone) && !ClosedSpaces.divergent(alone) && !TopTypes.holds(shape)
          })
      }
    )

  private def solved(root: String, site: Symbol): Option[Shape] =
    for {
      system <- discovered(site, List(root), Map.empty)
      reaches = Fixpoint.reaches(system.view.mapValues(held).toMap)
      cyclic = system.keySet.filter(k => reaches(k)(k))
      if cyclic(root) && cyclic.forall(k =>
        built(variables(k)._1.c) && !tabulates(system(k), cyclic)
      )
      values = Fixpoint.solve[String](
        system.toList.map((k, shape) =>
          k -> (values => ClosedSpaces.sized(ClosedSpaces.alone(shape), values.sizes.get))
        ),
        Fixpoint.Lazy(Map.empty, Map.empty),
        reaches
      )
      // An empty class is read as one that holds a value where nothing at the site reads a field of
      // it (`DeclaredClasses.unread`).
      if values.blocked.isEmpty && !system.keySet.exists(values.value(_).isZero)
      space <- settled(root, system)(name =>
        Card.ofSize(values.value(name)).map(Shape.Ground(variables(name)._1.c.displayFullName, _))
      )
    } yield space

  // A class over closed arguments is its value space; one over type parameters, the least solution
  // of the equations of all such, each other class in them its space.
  private def settled(root: String, system: Map[String, Shape])(
      space: String => Option[Shape]
  ): Option[Shape] = {
    val (ground, open) =
      system.keys.toList.partition(k => variables(k)._1.arguments.forall(ClosedSpaces.closed))
    if (ground.contains(root)) space(root)
    else
      Traversals.defined(ground.map(space)).flatMap { spaces =>
        val known = ground.zip(spaces)
        def read(k: String) = known.foldLeft(system(k))((s, g) => RegularData.at(g._1, g._2)(s))
        RegularData.least(root, open.map(k => k -> read(k)).toMap)
      }
  }

  // Every class those of `next` lead to, each with its equation; none where one is not read, or
  // where they are more than `Limit`: a class named with ever new arguments has no end.
  @tailrec
  private def discovered(
      site: Symbol,
      next: List[String],
      found: Map[String, Shape]
  ): Option[Map[String, Shape]] = next.filterNot(found.contains) match {
    case Nil          => Some(found)
    case name :: rest =>
      equation(site)(name).filter(_ => found.sizeIs < Limit) match {
        case None        => None
        case Some(shape) => discovered(site, held(shape).toList ++ rest, found.updated(name, shape))
      }
  }

}

private object RecursiveData {

  // A class with its type parameters bound, and the types that bind them.
  final private case class Instance(c: ClassSymbol, arguments: List[Shape], types: List[Shape])

  private val Prefix = "μ"

  // How many classes one class's equations take.
  private val Limit = 1000

  // The variables a shape holds.
  private def held(shape: Shape): Set[String] = shape match {
    case Shape.Ground(name, _) if name.startsWith(Prefix) => Set(name)
    case _ => Shape.children(shape).flatMap(held).toSet
  }

  // Whether a shape holds one of `names` inside a function.
  private def tabulates(shape: Shape, names: Set[String]): Boolean = Shape.exists(shape) {
    case f: Shape.Function => held(f).exists(names)
  }

  // Whether each value of a class is built from the values of its fields, one after another: its
  // concrete classes are known, and none has a by-name or function field.
  private def built(c: ClassSymbol)(using Context): Boolean =
    if (World.isEnumClass(c) || Shapes.isFamily(c))
      c.sealedChildren.forall {
        case child: ClassSymbol => child != c && built(child)
        case _                  => true
      }
    else !c.isAbstractClass && !c.isTrait && World.strict(c)

}
