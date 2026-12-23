# Polymorphic functions and type lambdas: the supported fragment

This is implementation-cardinality support, not a stored-value estimate. The pure,
total, parametric assumptions and observational equivalence in the
[v1 counting contract](../plans/v1.md#_2-agreed-counting-contract) apply.

## First-order beta application

The method resolver supports applying an unbounded type lambda to first-order,
resolvable arguments, for example `([x] =>> (x, x))[A]`. Transparent named aliases
whose body is a lambda and which have no outer alias parameters can also be applied:
`type F = [x] =>> Option[x]`, followed by `F[A]`.

The argument is resolved in its caller's environment before extending the lambda's
lexical environment. This is substitution of resolved shapes, not textual identifier
replacement. Consequently a caller's `A` cannot be captured by a lambda binder spelled
`A`; nested binders shadow only their own lexical name. Alias bodies are resolved in
the alias declaration's scope, not the application's scope.

Higher-kinded substitution — a lambda or constructor passed where a constructor is
expected, and aliases with both outer parameters and a lambda body applied in two steps —
is the operator-closure reading of [higher-kinded binders](higher-kinded-binders.md).
Unapplied lambdas in a type position and bounded lambda parameters remain unresolved.
Unknown external constructors such as `ZIO[R,E,x]` are not assumed to be structural
containers. A reducible lambda cannot make unknown constructor semantics known.

## Closed polymorphic identity

The syntactically closed, unbounded `[a] => a => a`, modulo binder renaming, is read as one
value. Under the stated assumptions its
unique observational inhabitant is identity, as defended by D3 in the
[evidence register](code-cardinality-foundations.md#d3-parametricity-constrains-generic-implementations).
The resolver represents this particular type by the terminal shape.

That representation is a proven canonicalization, not quantifier erasure:
instantiating and applying identity returns its argument, so it adds neither another
choice nor a seeded iteration family. For example, a method receiving this identity
and two `A` inputs still has exactly two ways to return `A`; receiving identity alone
does not supply any arbitrary `A`. A result of the identity type has one choice.

## Other polymorphic function types

Any other polymorphic function type whose parameters take types and are unbounded, and whose
method takes values, is its `apply`: a polymorphic capability, closed as a record's member is
(`PathTypes.polyFunction`). Each reading of the type binds parameters of its own, so a captured
`f: [a] => (a, a) => a`, or two values that hold one each, keep their choices apart
(`PathTypesSpec.polyAgain`: it read 2 for the 16 functions of two such values). A constructor
applied to the type's own parameter is keyed by it: `[b] => F[b] => G[b]` is a natural
transformation (`PathTypesSpec.polyApplied`). A bounded or higher-kinded parameter, or a contextual
method, stays unresolved.

The polymorphic body is still resolved before rejecting unsupported shapes. A nested
context function reads as a function ([syntax-features.md](syntax-features.md)), and an unknown
external dependency retains its resolution diagnostic. In particular,
`[b] => b => Type[b] ?=> Expr[Any]` is not counted (`Type` and `Expr` are compile-time
reflection) and no macro/evidence code is run.
Incomplete accessible environments continue to block numeric answers even when the
result itself is the closed identity type.

## Executable evidence

`core/src/test/scala/cardinality/analysis/resolution/PolyLambdaCardinalitySpec.scala` pins beta substitution, capture
avoidance, nested binder shadowing, method and constructor use, identity introduction
and observationally inert application, and unresolved evidence/dependency boundaries.
These tests establish this fragment, not general rank-n or higher-kinded support.
