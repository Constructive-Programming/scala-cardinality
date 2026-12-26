package cardinality.compiled

import cardinality.analysis.StdlibModel
import cardinality.capacity.Definition.Unbound
import cardinality.capacity.{
  BaseTypes,
  BooleanSize,
  ByteSize,
  EffectiveEpsilon0,
  EffectiveOmega,
  Formula,
  NothingSize,
  Size,
  UnitSize
}

/** The size algebra of the stored side (docs/site/arithmetic/counting-data.md): products, sums and
  * arrows of what types hold, and the standard library's types it models (`standard`).
  */
private[compiled] object Algebra {

  // The standard library's types the algebra models, by the class the compiler bound: a name whose
  // values are a modelled type's counts as that type, as the method side reads it
  // (`StdlibModel.counted`, registers D36 and D37).
  def standard(name: String, sizes: List[Held], input: Boolean): Either[String, Held] = {
    val modelled = StdlibModel.counted.getOrElse(name, name)
    nullary(modelled, sizes, input).map(Right(_)).getOrElse(applied(modelled, sizes))
  }

  // The modelled classes without type arguments.
  private def nullary(name: String, sizes: List[Held], input: Boolean): Option[Held] =
    (name, sizes) match {
      // As the method side reads an input: a top type is one value, and `Null` is empty, since
      // the method side counts no `null` (v1.md §2).
      case (_, Nil) if input && Tops(name) => Some(Held(UnitSize))
      case ("scala.Null", Nil) if input    => Some(Held(NothingSize))
      case (Based(size), Nil)              => Some(Held(size))
      // A single-pass byte source is the bytes it yields, as the method side reads it (v1.md §2).
      case (_, Nil) if Bytes(name) => Some(Held(linear(ByteSize)))
      // A throwable of the root imports is an open class: any subclass's values are its own.
      case (Throwables(simple), Nil) => Some(Held(EffectiveOmega, List(Unbound.Open(simple))))
      case ("scala.AnyVal", Nil)     => Some(Held(EffectiveOmega, List(Unbound.Unknown("AnyVal"))))
      case _                         => None
    }

  // The modelled classes applied to type arguments, and the tuples.
  private def applied(name: String, sizes: List[Held]): Either[String, Held] =
    (name, sizes) match {
      case _ if name.matches("""scala\.(Tuple\d+|\*:)""") => Right(product(sizes))
      case (_, parameters :+ result) if name.matches("""scala\.(Context)?Function\d+""") =>
        Right(arrow(result, product(parameters).domain))
      case ("scala.Option", List(element))                   => Right(plus(Held(UnitSize), element))
      case ("scala.util.Either", List(left, right))          => Right(plus(left, right))
      case ("scala.collection.immutable.Set", List(element)) =>
        Right(power(Held(BooleanSize), element))
      case ("scala.collection.immutable.Map", List(key, value)) =>
        Right(power(plus(Held(UnitSize), value), key))
      case (StdlibModel.Observed(arity, scalar), List(element)) =>
        Right(arrow(Held(Based(s"scala.$scalar")), product(List.fill(arity)(element)).domain))
      case ("scala.PartialFunction", List(key, value)) =>
        Right(key.domain.zip(value)(partial))
      case ("scala.collection.immutable.List", List(element)) =>
        Right(element.map(linear))
      // The finite lists and the infinite streams together, collapsed to the highest tier.
      case (_, List(element)) if Lazy(name) =>
        Right(element.map { e =>
          if (e == NothingSize) UnitSize else (EffectiveOmega + e.pow(EffectiveOmega)).widen
        })
      case _ => Left(s"a class the algebra does not model: $name")
    }

  // A partial function from K to V, a map's abstract value: `(1 + V)^K`.
  private def partial(key: Size, value: Size): Size = (value + UnitSize).pow(key)

  def product(sizes: List[Held]): Held =
    sizes.foldLeft(Held(UnitSize))(_.combine(_)(_ * _, Formula.prod))

  def sum(sizes: List[Held]): Held = sizes.foldLeft(Held(NothingSize))(plus)

  private def plus(left: Held, right: Held): Held = left.combine(right)(_ + _, Formula.sum)

  // `base ^ exponent`: a function space, its codomain the base.
  private def power(base: Held, exponent: Held): Held =
    base.combine(exponent)(_.pow(_), Formula.pow)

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
  def linear(element: Size): Size =
    (if (element == NothingSize) UnitSize
     else if (element.hasInfinite) EffectiveEpsilon0
     else EffectiveOmega).marked(element)

  // The base types of `BaseTypes` that are classes, by fully qualified name.
  private val Based: Map[String, Size] =
    (List("Unit", "Boolean", "Byte", "Short", "Char", "Int", "Long", "Float", "Double", "Any")
      .++(List("Matchable", "Null"))
      .map(name => s"scala.$name" -> name) ++ List(
      "java.lang.String" -> "String",
      "java.lang.Object" -> "Object",
      "scala.math.BigInt" -> "BigInt",
      "scala.math.BigDecimal" -> "BigDecimal"
    )).flatMap((qualified, name) => BaseTypes.get(name).map(qualified -> _)).toMap

  val Tops =
    Set("scala.Any", "scala.AnyVal", "java.lang.Object", "scala.Matchable")

  // The throwables the root imports bind, by fully qualified name: the name a row gives each.
  private val Throwables: Map[String, String] =
    BaseTypes.throwables.map((simple, fqn) => fqn -> simple)

  private val Bytes: Set[String] = Set("java.nio.ByteBuffer", "java.io.InputStream")

  private val Lazy: Set[String] = Set("LazyList", "Stream").map("scala.collection.immutable." + _)

}
