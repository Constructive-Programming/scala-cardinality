package cardinality.compiled

import scala.collection.mutable

import tastyquery.Contexts.*
import tastyquery.Symbols.*
import tastyquery.Types.*

/** Whether a class surely has a value, whatever its type arguments: its constructor's parameters
  * have one each, or one of its cases has. A proof, not a decision: a class it does not follow (one
  * open to subclasses, a standard class not listed) has none here.
  *
  * A type with a value has the one-valued type as a retract, so reading it as one value never
  * raises a count, wherever the type stands (`Expansions`). An empty type has no such reading:
  * there is one function from it to any type, and none from one value to an empty type.
  */
final private[compiled] class Inhabited(world: World)(using Context) {

  private val known = mutable.Map.empty[ClassSymbol, Boolean]

  def apply(c: ClassSymbol): Boolean =
    known.getOrElse(c, { val proved = new Proof().of(c); known(c) = proved; proved })

  // A class met before in one proof and not proved is no support: a value needs a finite
  // construction.
  final private class Proof {
    private val met = mutable.Set.empty[ClassSymbol]
    private val proved = mutable.Set.empty[ClassSymbol]

    def of(c: ClassSymbol): Boolean = proved(c) || {
      val holds = World.inObjects(c) && met.add(c) && !world.unbuilt(c) && constructed(c)
      if (holds) proved += c
      holds
    }

    private def constructed(c: ClassSymbol) =
      if (World.isEnumClass(c) || Shapes.isFamily(c)) {
        val values = Sums.singletons(c).forall(t => !world.unbuilt(t.symbol))
        // A case of a generic family may be of some of its arguments alone.
        c.typeParams.isEmpty && c.sealedChildren.exists {
          case value: TermSymbol  => value.moduleClass.fold(values)(!world.unbuilt(_))
          case below: ClassSymbol => below != c && of(below)
        }
      } else
        !c.isAbstractClass && !c.isTrait &&
        Shapes.tree(c).exists(t => Shapes.parameters(t.rhs.constr).forall(p => of(p.tpt.toType)))

    private def of(tpe: TypeOrWildcard): Boolean = tpe match {
      case by: ByNameType  => of(by.resultType)
      case _: ConstantType => true
      case t: Type         =>
        t.dealias match {
          case World.Named(ref, arguments) =>
            ref.optSymbol.exists {
              case c: ClassSymbol =>
                val name = c.displayFullName
                if (Inhabited.Standard(name)) true
                else if (name.startsWith("scala.Tuple")) arguments.forall(of)
                else if (name.startsWith("scala.Function")) arguments.lastOption.exists(of)
                else of(c)
              case _ => false
            }
          case _ => false
        }
      case _ => false
    }

  }

}

private object Inhabited {

  // Standard classes with a value whatever their arguments: the empty collection, a constant.
  private val Standard: Set[String] =
    (List("Boolean", "Byte", "Short", "Char", "Int", "Long", "Float", "Double", "Unit", "Option")
      .map("scala." + _) ++
      List("List", "Seq", "Vector", "Set", "Map").map("scala.collection.immutable." + _) :+
      "java.lang.String").toSet

}
