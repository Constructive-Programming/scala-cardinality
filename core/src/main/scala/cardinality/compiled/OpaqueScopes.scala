package cardinality.compiled

import tastyquery.Contexts.Context
import tastyquery.Symbols.{ClassSymbol, Symbol, TypeMemberDefinition, TypeMemberSymbol}
import tastyquery.Types.Type

/** Where an alias a class declares may read apart at the site it is written at and the site it is
  * used at: an opaque type's representation is seen inside its scope only.
  */
private[compiled] object OpaqueScopes {

  /** Whether either site is inside an opaque type's scope and the alias's body names an opaque
    * type, directly or through the aliases it names: only then may the two sites differ.
    */
  def apart(member: TypeMemberSymbol, site: Symbol, body: Type)(using Context): Boolean =
    (scoped(member) || scoped(site)) && namesOpaque(body)

  // Whether a symbol is inside the scope of some opaque type: a template around it declares one.
  private def scoped(symbol: Symbol)(using Context): Boolean =
    World.owners(symbol).collect { case c: ClassSymbol => c.declarations }.flatten.exists {
      case alias: TypeMemberSymbol => alias.isOpaqueTypeAlias
      case _                       => false
    }

  // Past `depth` aliases, it is taken to name one.
  private def namesOpaque(tpe: Type, depth: Int = 8)(using Context): Boolean =
    depth == 0 || World.mentioned(tpe, opaque(_, depth)).nonEmpty

  private def opaque(symbol: Symbol, depth: Int)(using Context): Boolean = symbol match {
    case alias: TypeMemberSymbol =>
      alias.isOpaqueTypeAlias || (alias.typeDef match {
        case TypeMemberDefinition.TypeAlias(body) => namesOpaque(body, depth - 1)
        case _                                    => false
      })
    case _ => false
  }

}
