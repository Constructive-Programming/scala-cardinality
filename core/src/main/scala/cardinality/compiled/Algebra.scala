package cardinality.compiled

import cardinality.analysis.StdlibModel
import cardinality.analysis.StdlibModel.Reading
import cardinality.analysis.inhabitation.Inhabitation.Shape
import cardinality.analysis.inhabitation.{Card, ClosedSpaces}
import cardinality.capacity.Definition.Unbound
import cardinality.capacity.{BaseTypes, EffectiveOmega, Formula, NothingSize, Size, UnitSize}

/** The size algebra of the stored side (docs/site/arithmetic/counting-data.md): products, sums and
  * arrows of what types hold, and the standard library's types it models (`standard`).
  */
private[compiled] object Algebra {

  // The standard library's types the algebra models, by the class the compiler bound: the base
  // types, tuples and functions, and every declaration the standard model reads (`read`).
  def standard(name: String, sizes: List[Held], input: Boolean): Either[String, Held] =
    nullary(name, sizes, input)
      .orElse(applied(name, sizes))
      .orElse(StdlibModel.entry(name).flatMap(read(_, sizes)))
      .toRight(s"a class the algebra does not model: $name")

  // The modelled classes without type arguments.
  private def nullary(name: String, sizes: List[Held], input: Boolean): Option[Held] =
    (name, sizes) match {
      // As the method side reads an input: a top type is one value, and `Null` is empty, since
      // the method side counts no `null` (v1.md §2).
      case (_, Nil) if input && Tops(name) => Some(Held(UnitSize))
      case ("scala.Null", Nil) if input    => Some(Held(NothingSize))
      case (Based(size), Nil)              => Some(Held(size))
      // A throwable of the root imports is an open class: any subclass's values are its own.
      case (Throwables(simple), Nil) => Some(Held(EffectiveOmega, List(Unbound.Open(simple))))
      case ("scala.AnyVal", Nil)     => Some(Held(EffectiveOmega, List(Unbound.Unknown("AnyVal"))))
      case _                         => None
    }

  private def applied(name: String, sizes: List[Held]): Option[Held] =
    sizes match {
      case _ if name.matches("""scala\.(Tuple\d+|\*:)""") => Some(product(sizes))
      case parameters :+ result if name.matches("""scala\.(Context)?Function\d+""") =>
        Some(arrow(result, product(parameters).domain))
      case _ => None
    }

  // What a declaration of the standard model holds: the shape the model gives its values, the
  // method side's own (registers D36 and D37), over leaves that stand for its arguments' sizes.
  private def read(entry: StdlibModel.Entry, sizes: List[Held]): Option[Held] = {
    val names = sizes.indices.toList.map(i => s"argument $i")
    val held = names.zip(sizes).toMap
    val shape = entry.reading match {
      case _: Reading.Excluded => None
      case _ => StdlibModel.read(entry, names.map(Shape.Ground(_, Card.Omega))).toOption
    }
    // A finite map or set, and a partial function, have the empty one over an empty key.
    def function(domain: Held, codomain: Held) = entry.reading match {
      case _: Reading.Tabulated                      => power(codomain, domain)
      case _ if entry.fqn == "scala.PartialFunction" => power(codomain, domain.domain)
      case _                                         => arrow(codomain, domain.domain)
    }
    shape.map(
      Shape
        .cata[Held] { (node, kids) =>
          node match {
            case leaf: Shape.Ground => held.getOrElse(leaf.name, ground(leaf))
            case _: Shape.Product   => product(kids.toList)
            case _: Shape.Sum       => sum(kids.toList)
            case _: Shape.Function  => function(product(kids.init.toList), kids.last)
            case _: Shape.Entries   =>
              less(power(plus(Held(UnitSize), kids.last), kids.head))
            case _ => kids.head.zip(kids.last)(sequences)
          }
        }
        .get
    )
  }

  private def ground(leaf: Shape.Ground): Held =
    nullary(leaf.name, Nil, input = false).getOrElse(
      Held(BaseTypes.get(leaf.name).getOrElse(Card.size(leaf.size)))
    )

  def product(sizes: List[Held]): Held =
    sizes.foldLeft(Held(UnitSize))(_.combine(_)(_ * _, Formula.prod))

  def sum(sizes: List[Held]): Held = sizes.foldLeft(Held(NothingSize))(plus)

  private def plus(left: Held, right: Held): Held = left.combine(right)(_ + _, Formula.sum)

  // `base ^ exponent`: a function space, its codomain the base.
  private def power(base: Held, exponent: Held): Held =
    base.combine(exponent)(_.pow(_), Formula.pow)

  private def less(whole: Held): Held =
    whole.copy(size = whole.size.less, formula = whole.formulaOf.map(Formula.less))

  // A function type is codomain ^ domain; from an empty domain the algebra says 0, though the
  // absurd function is a value.
  def arrow(codomain: Held, domain: Held): Held =
    if (domain.size == NothingSize)
      domain.zip(codomain)((_, _) => NothingSize).copy(undecided = true)
    else power(codomain, domain)

  // A linear collection is the list equation `μX. 1 + E·X` (omega-polynomials.md, "Decided
  // rules"): over an empty element type the empty one; over a finite one its lengths, ω; over an
  // infinite one each lap multiplies by ω, a degree without bound, ε₀ (`List[String]`). A set or
  // a map is a function into Boolean or an option, read by `Size.pow`: `Set[String]` is `2^ω`, ω.
  // An element marked as an upper bound (`Size.bounds`) marks the list: its infinite tier may
  // stand for a finite element type.
  def linear(element: Size): Size = sequences(element, UnitSize)

  private def sequences(element: Size, end: Size): Size =
    ClosedSpaces.sequences(element, end).marked(element)

  // The base types of `BaseTypes` that are classes, by fully qualified name.
  private val Based: Map[String, Size] =
    (List("Unit", "Boolean", "Byte", "Short", "Char", "Int", "Long", "Float", "Double", "Any")
      .++(List("Matchable", "Null"))
      .map(name => s"scala.$name" -> name) ++ List(
      "java.lang.String" -> "String",
      "java.lang.Object" -> "Object"
    )).flatMap((qualified, name) => BaseTypes.get(name).map(qualified -> _)).toMap

  val Tops =
    Set("scala.Any", "scala.AnyVal", "java.lang.Object", "scala.Matchable")

  // The throwables the root imports bind, by fully qualified name: the name a row gives each.
  private val Throwables: Map[String, String] =
    BaseTypes.throwables.map((simple, fqn) => fqn -> simple)

}
