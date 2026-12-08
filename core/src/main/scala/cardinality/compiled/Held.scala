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
      formula = Option.when(reason.isInstanceOf[Unbound.Parameter])(Formula.Var(name, symbol))
    )
  }

  // A row's formula where every variable is a parameter the row is written under, its own
  // (`own`) or an enclosing class's, and no two of them share a name; otherwise none.
  def scoped(row: Stored.Row, definition: Symbol, own: List[Symbol]): Stored.Row = {
    val enclosing = World.owners(definition.owner).collect { case c: ClassSymbol => c.typeParams }
    val allowed: Set[Any] = (own ++ enclosing.flatten).toSet
    def named(key: Any): Boolean = key match {
      case Unreduced(_, arguments) => arguments.forall(allowed)
      case parameter               => allowed(parameter)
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
}
