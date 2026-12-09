package cardinality.compiled

import scala.util.Try

import tastyquery.Contexts.Context
import tastyquery.Symbols.Symbol
import tastyquery.Trees.ValDef
import tastyquery.Types.*

/** Equality proofs a definition takes on its own type parameters: `ev: S =:= List[A]` with `S` a
  * parameter of the definition or of a method around it and `List[A]` not naming `S`. A caller
  * passes one only where `S` is `List[A]`, so `S` is read as `List[A]` throughout, and the proof is
  * then `List[A] =:= List[A]`, which carries nothing: one value. Two proofs giving one parameter
  * two types are not read.
  */
private[compiled] object Reflexive {

  /** The types the proofs among `parameters` give the parameters `rigid` holds, and the proofs. */
  final case class Proofs(equal: Map[Symbol, Type], proofs: Set[Symbol])

  def of(parameters: List[ValDef], rigid: Symbol => Boolean)(using Context): Proofs = {
    val found = parameters.flatMap { p =>
      Try(p.tpt.toType.dealias).toOption.toList
        .collect {
          case proof: AppliedType
              if World.classNamed(proof).exists(_.displayFullName == "scala.=:=") =>
            proof.args
        }
        .collect { case List(l: Type, r: Type) => side(l, r, rigid).orElse(side(r, l, rigid)) }
        .flatten
        .map(p.symbol -> _)
    }
    val typed = found.groupMap(_._2._1)(_._2._2)
    // A type naming a parameter another proof fixes is read in one step: not here.
    val clean = typed.collect { case (s, List(one)) => s -> one }.filter { (_, tpe) =>
      !typed.keys.exists(names(tpe, _))
    }
    Proofs(clean, found.collect { case (proof, (s, _)) if clean.contains(s) => proof }.toSet)
  }

  // `l` a rigid parameter that `r` does not name: the parameter and its type. Where `r` is a rigid
  // parameter or one applied, the solver reads the proof by identity (`EvidenceAnalysis`).
  private def side(l: Type, r: Type, rigid: Symbol => Boolean)(using
      Context
  ): Option[(Symbol, Type)] =
    Readings
      .rigid(l)
      .filter(s => rigid(s) && !names(r, s) && !endpoint(r, rigid))
      .map(_ -> r)

  private def endpoint(tpe: Type, rigid: Symbol => Boolean)(using Context): Boolean =
    tpe.dealias match {
      case applied: AppliedType => Readings.rigid(applied.tycon).exists(rigid)
      case other                => Readings.rigid(other).exists(rigid)
    }

  // Whether a type may name a symbol: where its form is not one read here, it may.
  private def names(tpe: Type, symbol: Symbol)(using Context): Boolean = tpe match {
    case ref: TypeRef         => ref.optSymbol.contains(symbol) || prefixed(ref.prefix, symbol)
    case applied: AppliedType =>
      names(applied.tycon, symbol) || applied.args.exists {
        case t: Type => names(t, symbol)
        case _       => true
      }
    case _ => true
  }

  // A package or an object in one names no type parameter; a local value's type may.
  private def prefixed(prefix: Prefix, symbol: Symbol)(using Context): Boolean = prefix match {
    case term: TermRef =>
      term.prefix match {
        case NoPrefix => true
        case outer    => prefixed(outer, symbol)
      }
    case tpe: Type => names(tpe, symbol)
    case _         => false
  }

}
