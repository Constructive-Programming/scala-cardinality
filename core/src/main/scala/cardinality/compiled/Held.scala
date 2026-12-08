package cardinality.compiled

import cardinality.capacity.Definition.Unbound
import cardinality.capacity.{EffectiveOmega, Formula, Size}
import tastyquery.Symbols.*
import tastyquery.Types.*

// What a type stores: a size, the reasons it is no number, whether the size does not say that a
// value exists (an empty domain, an intersection, a refinement, a singleton), and inside a system
// the classes it reads, and those of them it reads in a function's domain.
final private[compiled] case class Held(
    size: Size,
    reasons: List[Unbound] = Nil,
    undecided: Boolean = false,
    refs: Set[Equations.Instance] = Set.empty,
    domains: Set[Equations.Instance] = Set.empty,
    // The size as a formula in the type parameters' sizes, where the algebra built it (slice 8).
    formula: Option[Formula] = None
) {
  def map(f: Size => Size): Held = copy(size = f(size), formula = None)

  // The formula: the one built, else, with no reason, the literal size.
  def formulaOf: Option[Formula] =
    formula.orElse(Option.when(reasons.isEmpty)(Formula.Lit(size)))

  // `zip`, keeping the formula where both sides have one.
  def combine(other: Held)(f: (Size, Size) => Size, g: (Formula, Formula) => Formula): Held =
    zip(other)(f).copy(formula = formulaOf.zip(other.formulaOf).map(g.tupled))

  def zip(other: Held)(f: (Size, Size) => Size): Held =
    Held(
      f(size, other.size),
      reasons ++ other.reasons,
      undecided || other.undecided,
      refs ++ other.refs,
      domains ++ other.domains
    )

  // The same, read in a function's domain.
  def domain: Held = copy(domains = refs)

  // Its size, with the reasons and flags of `others` too.
  def joined(others: List[Held]): Held = others.foldLeft(this)(_.zip(_)((kept, _) => kept))

  def row: Stored.Row =
    Stored.Row(Some(size), reasons.distinct, undecided, formula.filter(_.symbolic))

}

private[compiled] object Held {

  // A type parameter no instantiation bound: the size is a function of it.
  def parameter(symbol: ClassTypeParamSymbol | LocalTypeParamSymbol): Held = {
    val name = symbol.name.toString
    val reason = symbol.declaredBounds.high match {
      case lambda: TypeLambda => Unbound.HigherKinded(name, lambda.paramNames.size)
      case _                  => Unbound.Parameter(name)
    }
    Held(
      EffectiveOmega,
      List(reason),
      // A proper parameter is a variable of the row's formula, which keeps it only where the row
      // is written under it (`scoped`).
      formula = Some(reason match {
        case _: Unbound.Parameter => Formula.Var(name, symbol)
        // A constructor has no size of its own: a marker a row never keeps, which an application
        // of it reads its parameter from (`applied`).
        case _ => Formula.Var(name, Kinded(symbol))
      })
    )
  }

  // A row's formula where every variable is a parameter the row is written under, its own
  // (`own`) or an enclosing class's, and no two of them share a name; otherwise none.
  def scoped(row: Stored.Row, definition: Symbol, own: List[Symbol]): Stored.Row = {
    val classes = World.owners(definition).collect { case c: ClassSymbol => c }
    val enclosing = World.owners(definition.owner).collect { case c: ClassSymbol => c.typeParams }
    // An abstract member of the row's class or of one around it, which each instance chooses.
    def member(symbol: Any): Boolean = symbol match {
      case m: TypeMemberSymbol => classes.contains(m.owner)
      case _                   => false
    }
    val allowed: Set[Any] = (own ++ enclosing.flatten).toSet
    def named(key: Any): Boolean = key match {
      case Unreduced(_, arguments)        => arguments.forall(named)
      case Constructed(binder, _, inside) => allowed(binder) && inside.forall(named)
      case _: Kinded                      => false
      case parameter                      => allowed(parameter) || member(parameter)
    }
    row.copy(formula = row.formula.filter { f =>
      val variables = f.variables.toList
      variables
        .forall(v => named(v.key)) && variables.map(_.name).distinct.sizeIs == variables.size
    })
  }

  // A match type stuck on a parameter: its size is a function of the parameter's, a variable of its
  // own (keyed by the match type) until the alias naming it spells it (`unreduced`).
  def stuck(parameter: Held, matched: MatchType): Held =
    parameter.copy(formula = Some(Formula.Var(matched.showBasic, matched)))

  // A match type alias applied to parameters (`Fst[A]`) that stays stuck: the variable `|Fst[A]|`,
  // keyed by the alias and the parameters, which a row keeps where it keeps theirs (`scoped`).
  // Applied to anything else, no formula.
  def unreduced(alias: Symbol, held: Held, arguments: List[Held]): Held =
    if (!isStuck(held)) held
    else {
      val parameters = arguments.map(_.formula).collect { case Some(v: Formula.Var) => v }
      val spelled = parameters.sizeIs == arguments.size &&
        !parameters.exists(_.key.isInstanceOf[Unreduced])
      held.copy(formula =
        Option.when(spelled)(
          Formula.Var(
            applied(alias, parameters.map(_.name)),
            Unreduced(alias, parameters.map(_.key))
          )
        )
      )
    }

  // A match type alias's own row, stuck on its parameters (`Fst[T]`): no formula, the reason
  // naming the match type.
  def named(held: Held, alias: Symbol, parameters: List[Symbol]): Held =
    if (!isStuck(held)) held
    else
      held.copy(
        reasons =
          held.reasons :+ Unbound.Unreduced(applied(alias, parameters.map(_.name.toString))),
        formula = None
      )

  private def isStuck(held: Held): Boolean =
    held.formula.exists { case Formula.Var(_, _: MatchType) => true; case _ => false }

  private def applied(alias: Symbol, names: List[String]): String =
    s"${alias.name}[${names.mkString(", ")}]"

  final case class Unreduced(alias: Symbol, arguments: List[Any])

  // A higher-kinded parameter applied to types (`F[A]`): its size is a function of the constructor
  // and of the arguments as types, not their sizes alone, so the variable `|F[A]|` is keyed by the
  // parameter, the arguments as written, and the parameters they name; a row keeps it where it
  // keeps those (`scoped`). An argument with no formula leaves none.
  def applied(constructor: Held, types: List[Type], arguments: List[Held]): Held = {
    val inside = arguments.map(_.formulaOf)
    val kinded = constructor.formula.collect { case Formula.Var(_, Kinded(binder)) => binder }
    kinded.filter(_ => inside.forall(_.nonEmpty)).fold(constructor) { binder =>
      constructor.copy(
        // Every argument has a formula: its reasons are parameters, which the row names too.
        reasons = constructor.reasons ++ arguments.flatMap(_.reasons),
        formula = Some(
          Formula.Var(
            s"${binder.name}[${types.map(spelled).mkString(", ")}]",
            Constructed(
              binder,
              types.map(_.showBasic),
              inside.flatten.flatMap(_.variables).map(_.key).toSet
            )
          )
        )
      )
    }
  }

  // An abstract member of a class around the site (`this.M`): what each instance chooses, a
  // variable of the row's formula as a type parameter is, where named alone (`scoped`).
  def member(symbol: TypeMemberSymbol, alone: Boolean): Held = {
    val name = symbol.name.toString
    Held(
      EffectiveOmega,
      List(Unbound.Member(name)),
      formula = Option.when(alone)(Formula.Var(name, symbol))
    )
  }

  final case class Kinded(binder: Symbol)

  final case class Constructed(binder: Symbol, arguments: List[String], inside: Set[Any])

  // A type as a formula names it: its simple names, without their qualifiers.
  private def spelled(tpe: Type): String = tpe.showBasic.replaceAll("""\b(?:[\w$]+\.)+""", "")
}
