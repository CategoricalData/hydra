<!-- NOTE: hand-authored spec chapter (not a generated module page). Early rough draft under #579.
     Written as a dense collection of falsifiable requirements about the core data model: each should
     be something a conforming implementation can be tested against and fail. Pure exposition is left
     to the informative wiki Concepts page and cross-linked, not repeated. The exhaustive per-variant
     catalogs of hydra.core.model / hydra.core.graph are GENERATED module pages (#723) this chapter closes over.
     Part A (formal grammars and well-formedness judgments) added under #886; inference realignment #377.
     Requirement names + wording need human review. -->

# The data model

**Status: Draft** · Part of the [Hydra specification](index.md)

> ⚠️ **Rough draft.** Part A (the formal grammar) is a first draft derived from `hydra.core.model`; Part B is an early draft. The requirement names and the exact wording of
> individual requirements need close human review — some are known to be imprecise or provisional, and
> both the identifiers and the claims they carry may change. Do not treat any requirement here as
> settled.

This chapter states the normative structure of Hydra's core data model: the closed sets of term and
type constructs, their well-formedness conditions, and the graph view of a term. It is the conformance
surface for the *core representation* — the requirements a conforming implementation is measured
against. For an informative, first-principles introduction to the same model, see the
[Concepts](https://github.com/CategoricalData/hydra/wiki/Concepts) wiki page; this chapter does not
repeat that exposition. An exhaustive per-variant reference generated from `hydra.core.model` and
`hydra.core.graph` is planned (#723) but does not yet exist; this chapter closes over their variant sets
in the meantime.

**Provisions.** Non-derivable conditions — behavioral or semantic claims that cannot simply be read off
a definition's signature or variant set — are stated as named **provisions**, shown in bold at the head
of the claim (e.g. **[HYDRA-DM-VOID-BOTTOM-ONLY]**). Each is a **requirement** (MUST) or a
**recommendation** (SHOULD); see the provisions convention in [index.md](index.md#provisions) for the
naming and rendering scheme. Chapter provisions here use the `HYDRA-DM-…` namespace. Facts that *are*
mechanically derivable from the source (a signature, an arity, the members of a union) are stated
without a provision name.

## Part A — The formal data model

This part defines the abstract syntax of Hydra's types and terms as grammars (A.2),
and the well-formedness judgments over them (A.3, A.4).
It is the formal core of the chapter; Part B (§§1–11) is the catalog of constructs and their named provisions,
and refers back to the grammars here.
The type system proper — which terms are *typeable* and what elaborated form they take —
is the [next chapter](type-system.md); the meaning of terms is in [reduction.md](reduction.md).

### A.1 Parameters

The calculus is parameterized by:

- a set `𝒩` of **names** (`hydra.core.model.Name`): dot-separated qualified identifiers. Names are used,
  interchangeably, for term variables, type variables, field names, and nominal type names (§2);
- a set `LT` of **literal types** and a set `LV` of **literal values**, with a function `litType : LV → LT`
  (`hydra.core.model.LiteralType`, `hydra.core.model.Literal`; §5);
- a set `𝒫` of **primitives**, each with a type scheme and an implementation
  (`hydra.core.graph.Primitive`; the standard library is the [primitive catalog](primitives/index.md)).
  A primitive is referenced by name through the `variable` form; there is no separate primitive term.

### A.2 Abstract syntax

Metavariables: `α` type variables, `x` term variables, `v` nominal type names, `f` field names
(all in `𝒩`); `τ` types; `σ` type schemes; `e` terms; `l ∈ LV`; `lt ∈ LT`.
An overbar denotes a possibly empty, comma-separated sequence.

**Types** (`hydra.core.model.Type`):

```
τ ::= α                              type variable (also: a nominal type name v)
    | τ τ                            type application
    | ∀α. τ                          universal quantification
    | τ → τ                          function
    | lt                             literal type
    | list τ | set τ | optional τ    collections of one element type
    | map τ τ                        map (key type, value type)
    | pair τ τ                       binary product
    | either τ τ                     binary sum
    | unit                           nullary product
    | void                           nullary sum
    | effect τ                       effectful computation producing a τ
    | record{ f : τ, … }             named product (anonymous in the grammar; named by a schema binding)
    | union{ f : τ, … }              named sum
    | wrap τ                         newtype body
    | τ^{@e}                         annotated type (the annotation e is a term)

σ ::= ∀ᾱ. τ  [ α ⇒ cls̄ , … ]        type scheme: quantified variables, a body, and class constraints
cls ::= equality | ordering | numeric | integral | fractional
```

A **nominal type** is introduced by binding a name `v` to a type scheme in the graph's schema;
a type refers to it by writing the name as a type variable, applied to type arguments by type application
(`v τ₁ … τₙ`).
The `record`, `union` and `wrap` constructors appear in the grammar only as the *bodies* of such bindings
(and, for `record` and `union`, as the types that inference records for nominal terms; see
[type-system.md](type-system.md#52-nominal-types)).
So `LatLon := ∀a. record{lat: a, lon: a}` is a schema binding and `LatLon float64` is a type.
Type application on a `∀` is reduced by substitution ([reduction.md](reduction.md#6-types)).

**Terms** (`hydra.core.model.Term`):

```
e ::= x                              variable (a lambda, let or graph binding, or a primitive)
    | λx. e  |  λx:τ. e             function abstraction, with optional domain type
    | e e                            application
    | let b̄ in e                     mutually recursive let
    | Λα. e                          type abstraction
    | e⟨τ⟩                           type application
    | l                              literal
    | [e, …] | {e, …}                list; set
    | {e ↦ e, …}                     map
    | nothing | just e               optional
    | (e, e)                         pair
    | left e | right e               either
    | unit                           unit value
    | record_v{ f = e, … }           record of nominal type v
    | project_v{ f }                 projection (record elimination)
    | inject_v{ f = e }              injection into union v
    | cases_v{ f = e, … ; default = e? }   case statement (union elimination), with optional default
    | wrap_v{ e }                    wrapper introduction
    | unwrap_v                       wrapper elimination
    | e^{@e}                         annotated term

b ::= x = e  |  x : σ = e            let binding, with optional type scheme
```

The **untyped** terms are those in which the optional domain types and binding schemes are absent
and `Λ` and `⟨·⟩` do not occur; the **elaborated** terms are those in which they are present everywhere
inference would place them.
Both are the same grammar ([HYDRA-DM-ONE-GRAMMAR](#9-functions-and-polymorphism)).
`unit` appears as both a term and a type, `void` only as a type.

### A.3 Well-formedness of types

Judgment `Γ ⊢ τ wf`: in the graph `Γ` (§3), the type `τ` is well-formed.
Let `Δ` be the set of type variables bound by enclosing `∀` (and `Λ`) binders.

```
         α ∈ Δ  or  α ∈ dom(Γ.schema)
(T-Var)  ──────────────────────────────         (T-Lit)  Γ ⊢ lt wf        (T-Unit)  Γ ⊢ unit wf
         Γ ⊢ α wf

         Γ ⊢ τ wf   (for each component τ of a list, set, optional, effect, wrap, or function, pair, either, map, application)
(T-Con)  ─────────────────────────────────────────────────────────────────────────────────────────────────────────────
         Γ ⊢ C τ̄ wf

         Γ, α ⊢ τ wf                              f̄ pairwise distinct     Γ ⊢ τᵢ wf
(T-All)  ──────────────────────          (T-Row)  ──────────────────────────────────────
         Γ ⊢ ∀α. τ wf                              Γ ⊢ record{ f̄ : τ̄ } wf    (likewise union, and a union is non-empty)

         Γ ⊢ τ wf     Γ ⊢ e wf (in the environment enclosing the type)
(T-Ann)  ──────────────────────────────────────────────────────────────
         Γ ⊢ τ^{@e} wf
```

with the following side conditions, each a provision of Part B:

- the element type of a `set` and the key type of a `map` are comparable
  ([§6](#6-collections), [classes.md](classes.md#comparable-types));
- `void` does not occur in a non-bottom position ([HYDRA-DM-VOID-BOTTOM-ONLY](#7-products-and-sums));
- each `variable` is bound, by an enclosing `∀` or by the schema ([§9](#9-functions-and-polymorphism));
- a type's annotation term is well-formed in the environment of the term in which the type occurs
  ([HYDRA-DM-ANNOTATION-ENV-TYPE](#10-annotations)).

### A.4 Well-formedness of terms

Judgment `Γ; Θ ⊢ e wf` (written `Γ ⊢ e wf` when `Θ` is empty or clear from context): in `Γ`, with the term
variables `Θ` bound by enclosing lambdas and lets, the term `e` is **well-formed**, independent of whether
it can be given a type.
The rules are a straightforward structural recursion; the interesting conditions are:

```
         x ∈ Θ ∪ dom(Γ) ∪ dom(Γ.prim)                  l ∈ LV
(E-Var)  ─────────────────────────────         (E-Lit)  ──────────────────────  (l inhabits litType(l))
         Γ ⊢ x wf                                       Γ ⊢ l wf

         Γ; Θ, x ⊢ e wf                               Γ; Θ, x̄ ⊢ eᵢ wf    Γ; Θ, x̄ ⊢ e wf
(E-Lam)  ─────────────────                   (E-Let)  ──────────────────────────────────  (n ≥ 1, x̄ distinct)
         Γ; Θ ⊢ λx. e wf                               Γ; Θ ⊢ let x₁ = e₁, …, xₙ = eₙ in e wf

         Γ.schema(v) = ∀ᾱ. record{ f̄ : τ̄ }     Γ; Θ ⊢ eᵢ wf
(E-Rec)  ────────────────────────────────────────────────────  (the term's fields are exactly f̄)
         Γ; Θ ⊢ record_v{ f̄ = ē } wf

         Γ.schema(v) = ∀ᾱ. union{ f̄ : τ̄ }     f ∈ f̄     Γ; Θ ⊢ e wf
(E-Inj)  ───────────────────────────────────────────────────────────
         Γ; Θ ⊢ inject_v{ f = e } wf

         Γ.schema(v) = ∀ᾱ. union{ f̄ : τ̄ }     handlers well-formed, each named in f̄
(E-Case) ───────────────────────────────────────────────────────────────────────────  (covers f̄, or has a default)
         Γ; Θ ⊢ cases_v{ … } wf
```

The rules for `project`, `wrap` and `unwrap` are analogous: the named type must resolve, to a record
(for `project`, with the named field declared) or a wrapper.

Every other form is well-formed iff its immediate subterms and annotated types are.
The conditions summarized — every variable bound; every nominal name resolved at the right kind;
record fields exactly the declared fields; every `cases` exhaustive or defaulted;
`let` non-empty with distinct names; literal values inhabiting their type — are the MUST-class
term rules of [validation.md](validation.md#41-must-class-define-conformance), and the provisions of
§§4 and 8 of Part B.
Well-formedness is a *syntactic-and-name-resolution* condition; **typeability**
(`Γ ⊢ e ⇝ e′ : τ`, [type-system.md](type-system.md)) is a further condition that additionally requires the component types to agree.

**[HYDRA-DM-WF-BEFORE-TYPING]** A term that is not well-formed has no typing derivation;
an implementation MUST reject it before, or as part of, inference.

### A.5 Types as terms

Every type is representable as a term of type `hydra.core.model.Type`, and every term as a term of
`hydra.core.model.Term` ([HYDRA-DM-TERM-UNIVERSAL](#1-terms-and-types)).
The **serialization encoding** maps the constructors of A.2 to injections into those unions: for example `list τ` is
`inject_Type{ list = ε(τ) }`, and `∀α. τ` is `inject_Type{ forall = record_ForallType{ parameter = α, body = ε(τ) } }`.
It treats a type as an ordinary value of the `Type` union, it is constructor-for-constructor and inverse to decoding,
and it is the encoding the kernel implements (`hydra.core.encode.model`).

#### A.5.1 The topology-preserving encoding

> ⚠️ **Draft; not implemented.** This subsection specifies an encoding that the kernel does not yet provide.
> The provisions were checked with an experimental harness that built the encoding out of the kernel's own functions
> and ran the kernel's own variable, rewriting, dependency, reduction and inference functions on the hydra-kernel type
> definitions. That evidence is recorded with each provision. No kernel implementation and no kernel test exist yet.
> Every provision below is meant to become a test case, and the *Test* line says what the case checks.
> Implementing the encoding is OPTIONAL in this release; the implementation and its tests are tracked in [#928](https://github.com/CategoricalData/hydra/issues/928).

The **topology-preserving encoding** `ε` maps the type-level variable, quantifier and application constructors to
their term-level counterparts, and every other constructor as in the serialization encoding:

```
ε(α)          = α                              type variable        →  term variable
ε(∀α. τ)      = λα. ε(τ)                       quantification       →  lambda
ε(τ ρ)        = ε(τ) ε(ρ)                      type application     →  application
ε(τ^{@a})     = (ε τ)^{@a}                     annotation           →  annotation
ε(C τ₁…τₙ)    = inject_Type{ C = … ε(τᵢ) … }   all other constructors (as in the serialization encoding)
```

A type definition `v = ∀ᾱ. τ` is encoded as the binding `v = λᾱ. ε(τ)`, and a set of type definitions as a
mutually recursive `let`.
The encoding is defined on the **prenex** fragment: a `forall` below the top of a type would put a lambda where a
value of type `Type` is expected, and validation rejects such types ([type-system.md](type-system.md#43-where-quantifiers-may-appear)).
The inverse `δ` maps a variable, lambda or application back to the corresponding type constructor.

Typing: with every type variable, definition and application argument of type `Type`, the encoding of a definition
with `n` parameters has type `Type → … → Type` (`n` arguments), so inferring the type of an encoded schema is
kind inference.

The following provisions relate the encoding to existing kernel functions.
Names use the `HYDRA-DM-TOPO-…` namespace.
*Evidence* states what was checked, and *Test* states the case to add to the hydra-kernel suite.
All were checked on the hydra-kernel type definitions (358 of them) unless noted.

| Provision | Statement | Evidence | Test |
|---|---|---|---|
| **HYDRA-DM-TOPO-ROUND-TRIP** | `δ(ε τ) = τ` for every prenex type `τ` | 358/358 | encode then decode every kernel type definition; compare |
| **HYDRA-DM-TOPO-SCHEME-FORM** | the quantifiers of a definition may be given as a type scheme's variables or as a leading `forall` chain, equivalently: `typeSchemeToFType(typeToTypeScheme τ) = τ` | 358/358 | the same round trip on a type given in each form. (58 definitions in the repository, 34 in the kernel, carry the chain form; the canonical form is [#932](https://github.com/CategoricalData/hydra/issues/932).) |
| **HYDRA-DM-TOPO-FREE-VARIABLES** | `freeVariablesInTerm(ε τ) = freeVariablesInType τ` | 358/358 | compare the two kernel functions on every kernel type |
| **HYDRA-DM-TOPO-DEPENDENCIES** | the schema names among the free variables of `ε τ` equal `typeDependencyNames τ` restricted to schema names | 358/358 | compare on every kernel type definition |
| **HYDRA-DM-TOPO-SUBSTITUTION** | `ε(replaceFreeTypeVariable α ρ τ) = replaceFreeTermVariable α (ε ρ) (ε τ)` | 358/358 | substitute a fixed type for the first free variable of every kernel type, and compare |
| **HYDRA-DM-TOPO-COMPONENTS** | the strongly connected components of a set of type definitions, from `topologicalSortTypeDefinitions`, equal those of their encodings, from `topologicalSortBindingMap`, in the same order | 312 components in both | compare on the kernel's type definitions |
| **HYDRA-DM-TOPO-FOLDS** | `foldOverType` and `foldOverTerm` visit the same variable, quantifier and application nodes of `τ` and `ε τ` | 358/358 | count the three node kinds with each fold |
| **HYDRA-DM-TOPO-INSTANTIATION** | the body of `instantiateTypeScheme σ` equals the beta-reduction of `ε σ` applied to the fresh variables | 34/34 polymorphic kernel definitions | instantiate each polymorphic kernel scheme and compare |
| **HYDRA-DM-TOPO-BETA** | `betaReduceType τ = δ(normalize(ε τ))`, where `normalize` is beta-reduction that also unfolds a named type at the head of an application | 10 of 12 non-recursive applications agree; the remaining two exceeded a recursion limit in the harness | reduce each application of a named type in the kernel, both ways, and compare |
| **HYDRA-DM-TOPO-ANNOTATIONS** | `ε(τ^{@a}) = (ε τ)^{@a}`, and removing annotations commutes with `ε` | 60 of 358 definitions sampled | encode annotated kernel types; compare with `removeTermAnnotations` |
| **HYDRA-DM-TOPO-KINDS** | kernel inference assigns `ε(v)` a type that is an instance of `Type → … → Type`, with one argument per parameter of `v`, and equal to it when every parameter occurs in the body; a parameter that does not occur (a *phantom* parameter) is kind-polymorphic | 358/358, with the kinds of referenced names supplied: 355 equal, and 3 more general because of a phantom parameter (`TypedName`, `TypedTerm`, `InvalidFillError`) | infer each encoded definition against the kinds of the names it references |
| **HYDRA-DM-TOPO-REFERENCES** | each reference link of `schemaToTypeGraph` for a definition corresponds to one variable occurrence in its encoding, where a definition whose body is a bare reference counts that reference as its root node | 357/358; the exception is a bare alias (`Regex = Alternation`), which has no link but one variable occurrence ([#934](https://github.com/CategoricalData/hydra/issues/934)) | count reference links and variable occurrences for every kernel definition, with the alias clause |

#### A.5.2 What is not claimed

These are open, and each is a reminder to return to them:

- **Evaluation by `reduceTerm`.** `reduceTerm` unfolds every name bound in the graph, so on an encoded schema it unfolds
  every referenced type and diverges on recursive ones. Type-level beta needs names to stay neutral except at the head
  of an application, which is what `betaReduceType` does. A reduction mode that does not unfold bound names is needed
  before type reduction can be delegated to the term reducer ([#930](https://github.com/CategoricalData/hydra/issues/930)).
- **Equality of types.** The natural definition is alpha-equality of the normal forms of the encodings. The kernel's
  `typesEffectivelyEqual` is not that: it treats an in-scope type variable as equal to any type, so `int32` and `a`
  are "effectively equal" when `a` is in scope, and it is incomplete with respect to beta (in the experiment, two of
  eight types were judged unequal to their own beta-reductions, one of them an application of the parameterized alias `SymmetricAdapter`); see [#931](https://github.com/CategoricalData/hydra/issues/931).
- **Alpha-equivalence.** The kernel has no term alpha-equivalence function, so the invariant that `τ ≡α τ′` iff
  `ε τ ≡α ε τ′` cannot be checked yet ([#929](https://github.com/CategoricalData/hydra/issues/929)).
- **Capture.** `replaceFreeTypeVariable` and `replaceFreeTermVariable` are not capture-avoiding. They treat binders
  identically, so HYDRA-DM-TOPO-SUBSTITUTION holds, but substituting a type with free variables under a quantifier that
  binds one of them is unsound in both ([#935](https://github.com/CategoricalData/hydra/issues/935)).
- **Dependency functions.** `topologicalSortBindings` (module imports) ignores variables and counts nominal names, so on
  an encoded schema every definition appears to depend on `hydra.core.model.Type`; the components of a schema must be
  computed with `topologicalSortBindingMap` ([#933](https://github.com/CategoricalData/hydra/issues/933)).
- **Recursion.** Every recursive type definition in the repository recurses through a constructor, with no cycle of bare
  aliases. That guardedness is a property of the current definitions, not yet a requirement; it interacts with the
  totality rule ([reduction.md](reduction.md#81-termination), [#907](https://github.com/CategoricalData/hydra/issues/907)).
- **Type-level `let`.** The encoding of a set of type definitions is a `let`, but a `let` constructor on `Type` is not
  part of the language ([#937](https://github.com/CategoricalData/hydra/issues/937)).
- **Inference of a whole encoded schema.** Inference was checked one definition at a time, against the kinds of the
  definitions it references. Inferring a group of definitions as one mutually recursive `let`, without supplying kinds,
  was attempted and could not be checked: the generated Python kernel available to the harness returned no result
  for any `let` term, so this remains open ([#936](https://github.com/CategoricalData/hydra/issues/936)).
- **Specialization.** Instantiating every polymorphic definition at every application reachable in the repository gives
  a finite set (17 instances, closing under instantiation), so beta-reduction on types could be used to eliminate
  polymorphism for targets that cannot express it. No coder does this, and finiteness is a property of the current
  types, not a requirement.

---

## Part B — Catalog and provisions

The sections below enumerate each construct family and state the named provisions of the data model.
They were written before Part A and remain the reference for individual constructs;
where Part A and a section of Part B overlap, they state the same condition.

## 1. Terms and types

Hydra's core model is two constructs defined in `hydra.core.model`, the **term** (`hydra.core.model.Term`) and the
**type** (`hydra.core.model.Type`).

- The `Term` union is **closed**: its variants are exactly those enumerated in §§4–10 (`variable`,
  `lambda`, `application`, `let`, `typeLambda`, `typeApplication`, `literal`, `list`, `set`, `map`,
  `optional`, `pair`, `either`, `unit`, `record`, `project`, `inject`, `cases`, `wrap`, `unwrap`,
  `annotated`), and no others.
- The `Type` union is **closed**: its variants are exactly those enumerated in §§5–10 (`literal`,
  `list`, `set`, `map`, `optional`, `pair`, `either`, `unit`, `void`, `record`, `union`, `wrap`,
  `function`, `forall`, `variable`, `application`, `effect`, `annotated`), and no others.
- A conforming implementation represents every variant of each union and no others; an encoding that
  cannot round-trip any one variant does not conform.

A term is not intrinsically paired with a type. The relationship is established by the type system in
a graph context in two directions: a term is **checked** against a type, and a type is **inferred** for
a term. Inference is total up to well-typedness: for every well-typed term in a graph, inference yields
a type scheme and elaborates the term into a fully-typed System-F term (§9); a term for which no type
can be inferred is ill-typed and non-conforming.

**[HYDRA-DM-TERM-UNIVERSAL] Every type has a term encoding, including `Type` and `Term` themselves.**
Consequently any Hydra artifact — term, type, schema, or graph — is representable as a term, hence
serializable by the term wire format ([json-format.md](json-format.md)) with no residue. An
implementation that cannot encode its own types and terms as terms does not conform.

## 2. Names

A **name** (`hydra.core.model.Name`) is a dot-separated qualified identifier. Its namespace is every segment
but the last; the final segment is the local name. A name resolves to at most one definition in a
graph. The lexical grammar of names is in [syntax.md](syntax.md); the packaging rules that constrain
them (uniqueness, the module-prefix rule, resolution) are in [validation.md](validation.md). A
`variable` term (§4) and a nominal term's type name (§8) are both names resolved against the graph;
an unresolved name is non-conforming.

## 3. Graphs: `hydra.core.model` in combination with `hydra.core.graph`

A **graph** (`hydra.core.graph.Graph`) is the environment in which terms are given meaning. It records:
`boundTerms` (the named term definitions — the elements), `boundTypes` / `schemaTypes` (named type
definitions and the schema), `primitives` (built-in functions, `hydra.core.graph.Primitive`),
`typeVariables` / `lambdaVariables` / `classConstraints` (the typing environment in scope), and
`metadata`. Every free `variable` in a bound term resolves to another `boundTerm`, a `lambdaVariable`,
or a `primitive`; a graph with a dangling reference is non-conforming.

**[HYDRA-DM-GRAPH-FROM-TERM] A term determines a graph.** Each binding is a node; a reference from one
binding's body to another binding's name is a link between nodes; a term's other constituents are the
node's remaining structure. The graph does **not** preserve the original `let` nesting: building it
flattens nested bindings into a single namespace, so two terms that differ only in how their bindings
are nested yield the same graph. What the graph does preserve is the reference structure and each
binding's term content; the term is recoverable only up to that flattening (equivalently, up to
lambda-lifting the bindings into one scope).

Hydra also maps a `Graph` to a **term graph** (nodes are subterms, sharing explicit, corresponding to
`letrec`) and a schema to a type graph (#716). These are the canonical graph views the property-graph
(`hydra-pg`) and RDF encodings map out of. The formal development of the model is Part A of this chapter and the [type system](type-system.md).

## 4. The lambda calculus core

These term variants form the calculus:

- `variable` — a reference to a name bound by an enclosing `lambda`, an enclosing `let`, or a graph
  definition (§2). A `variable` not so bound is non-conforming.
- `lambda` — abstraction over exactly one parameter; its type is a `function` type (§9). The parameter
  is in scope in the body and nowhere else.
- `application` — application of a function term to one argument term. It is well-typed only if the
  function's type is a `function` type whose domain the argument's type satisfies.
- `let` — one or more **mutually recursive** bindings (each a name and a term) over a body. A binding
  may reference any binding of the same `let`, including itself. A `let` with zero bindings is
  non-conforming; two bindings with the same name are non-conforming.
- `typeLambda` / `typeApplication` — the System-F operators (§9): type abstraction binds a type
  variable over a term; type application supplies a type argument.

## 5. Literals

A `literal` term carries a value of one of the primitive types (`hydra.core.model.Literal` /
`hydra.core.model.LiteralType`): `boolean`, `string`, `binary`, and the numeric families. The numeric types
are exactly: the integer types (`int8`, `int16`, `int32`, `int64`, `uint8`, `uint16`, `uint32`,
`uint64`, `bigint`), the floating-point types (`float32`, `float64`), and arbitrary-scale
`decimal`. A literal's value MUST inhabit its stated literal type (e.g. an `int8` literal outside
[-128, 127] is non-conforming). Integer types other than `bigint` wrap in two's complement; `bigint`
and `decimal` are unbounded. **[HYDRA-DM-DECIMAL-SCALE-DISTINCT]** Two `decimal` values with equal numeric
value but different scale are distinct and unequal
([ordering-and-equality.md](ordering-and-equality.md)). The literal grammar and the IEEE-754
special-value encoding are in [syntax.md](syntax.md) / [json-format.md](json-format.md).

## 6. Collections

The homogeneous containers, each with a matching type variant:

- `list t` — an ordered, possibly-repeating sequence; every element has type `t`.
- `set t` — an unordered collection of **distinct** elements of type `t`. `t` MUST be comparable
  ([classes.md](classes.md#comparable-types): no function, effect, or quantified type anywhere inside it,
  looking through named types); a `set` over a non-comparable element type is non-conforming
  ([validation.md](validation.md)).
- `map k v` — a finite association of keys of type `k` to values of type `v`; keys are distinct. `k`
  MUST be comparable in the same sense. `v` may be any type.
- `optional t` — zero or one element of type `t` (`none`, or one present value).

Distinctness of set elements and map keys is by structural equality.
**[HYDRA-DM-COLLECTION-CANONICAL-ORDER]** Sets and maps iterate in the canonical total order defined in
[ordering-and-equality.md](ordering-and-equality.md); an implementation that iterates in any other
order does not conform.

## 7. Products and sums

The anonymous (structural) products and sums — anonymous because, unlike §8, they carry no type name:

- `(t1, t2)` (pair) — the **binary product**: one term of type `t1` and one of type `t2`.
- `either t1 t2` — the **binary sum**: exactly one of a `t1` (left) or a `t2` (right), never both and
  never neither.
- `unit` — the **nullary product**: a single value with no components; its type has exactly one
  inhabitant.
- `void` — the **nullary sum**: the uninhabited bottom type. **[HYDRA-DM-VOID-UNINHABITED]** No term has
  type `void`; it has no term variant, since it cannot be constructed. **[HYDRA-DM-VOID-BOTTOM-ONLY]** `void`
  may appear only where an uninhabited type is meaningful: as an `either` side or a union variant (that
  alternative cannot be chosen), as a function domain or codomain, as an `effect` result (a computation that
  never returns), under a wrapper, or at the top level. It MUST NOT appear as a record field or `pair`
  component, which would make the whole product uninhabited, nor as a `list`, `set` or `optional` element or
  a `map` key or value, which would leave the container permanently empty ([validation.md](validation.md)).

The record generalizes `pair` to n **named** fields; the union generalizes `either` to n **named**
variants (§8).

## 8. Nominal types

Records, unions, and wrappers are **nominal**: the term itself carries the **name** of the type it
introduces or eliminates, and is well-formed only against the structure the graph binds to that name.
**[HYDRA-DM-NOMINAL-NAME-REQUIRED]** A `record`, `inject`, `project`, `cases`, `wrap`, or `unwrap` term
carries its type name as a *required* constituent: the grammar does not permit omitting it, and it is
present even in untyped terms. This is not the same as the *optional type annotations* any term may
carry (§9): annotations are syntactically omittable, whereas a nominal type name is never omittable. A
coder or serialization that drops a nominal term's type name does not conform.

- **Records** — type `record` (a named product of fields, each a name and a type); terms `record` and
  `project`. **[HYDRA-DM-RECORD-FIELDS-EXACT]** A `record` term names its type and supplies a term for
  exactly the type's fields — a missing or extra field is non-conforming.
  (This concerns the term itself. The textual syntax may leave out a field whose value is `none`;
  a reader with the record type fills it back in, so the parsed term still supplies every field —
  [syntax.md](syntax.md) §4, #877.)
  A `project` names the type and a field that must be declared in it.
- **Unions** — type `union` (a named sum of variants, each a name and a type); terms `inject` and
  `cases`. An `inject` names the type and one declared variant. **[HYDRA-DM-CASES-EXHAUSTIVE]** A `cases`
  term names the type and provides handlers; it must cover every variant of the named union unless it
  carries a default. A handler or injection naming an undeclared variant is non-conforming.
- **Wrappers** — type `wrap` (a name over a single underlying type, a distinct nominal identity);
  terms `wrap` and `unwrap`, which name the wrapper and add/remove the layer.

**[HYDRA-DM-NOMINAL-KIND-MATCH]** A nominal term whose named type resolves to the wrong kind (e.g. a `record`
term over a name bound to a `union`) is non-conforming ([validation.md](validation.md)).

## 9. Functions and polymorphism

- `function` (type) — the type of every `lambda`: a domain type and a codomain type.
- `forall` (type) — universal quantification binding a type variable over a type; the sole source of
  polymorphism. A type `variable` occurs conformingly only within the scope of a `forall` (or graph
  type binding) that binds it.
- type-level `application` — application of a type to a type argument.
- `effect t` (type) — the type of an effectful computation producing a `t`; the effect model is
  specified in its own chapter.

Inference is Hindley-Milner over System F: it computes a type scheme — a `forall` over the free type
variables together with their class constraints ([classes.md](classes.md)) — and inserts the
`typeLambda` / `typeApplication` operators (§4) so the elaborated term carries its full System-F
structure. **[HYDRA-DM-INFERENCE-DETERMINISTIC]** Two inferences of the same term in the same graph yield the
same type scheme, up to renaming of bound type variables.

**[HYDRA-DM-ONE-GRAMMAR]** Hydra's untyped and typed lambda calculi share a single term grammar; the only
difference is the presence of type annotations, which are syntactically optional. (Nominal type names
are not annotations and are never optional — DM-NOMINAL-NAME-REQUIRED.) **[HYDRA-DM-TYPED-WHERE-EXPECTED]**
Some operations expect fully-typed, post-inference terms. Because the operational pipeline does not by
itself guarantee that a term is fully typed, this expectation is a conformance condition enforced by
validation ([validation.md](validation.md)) in the contexts that require it — not by the grammar,
which permits annotations to be absent.

## 10. Annotations

An `annotated` term or type (`hydra.core.model.AnnotatedTerm`) pairs a value with a metadata map from names
to terms. The falsifiable content:

- **[HYDRA-DM-ANNOTATION-TRANSPARENT]** Annotations are transparent to meaning: a value and its annotated
  form have the same type, the same reduction behavior, and compare equal under structural equality
  and the total order, at every depth of a compared value. An implementation for which an annotation changes
  any of these does not conform. Map keys and set elements are therefore stored without annotations
  ([ordering-and-equality.md](ordering-and-equality.md#values-and-terms)).
- **[HYDRA-DM-ANNOTATION-ENV-TERM]** The annotation of an `annotated` term is a subterm of the annotated
  term and inherits its lexical environment: a variable in the annotation refers to whatever it would refer
  to in the annotated term.
- **[HYDRA-DM-ANNOTATION-ENV-TYPE]** The annotation of an `annotated` type is a term that inherits the lexical
  environment of the term in which the type occurs: a variable in the annotation refers to whatever it would refer
  to at that point in the enclosing term.
  The environment is the one enclosing the node that carries the type, as for a type in any typed lambda calculus:
  a lambda's domain type does not see the lambda's own parameter,
  a let binding's type scheme does not see the let's own bindings,
  and a type application's argument sees the environment of the application.
  A type in a schema definition has only the graph's global environment.
  Nothing in a type binds a term variable, so no environment is threaded through the type itself;
  within an annotation term, ordinary lexical scoping applies,
  so the rule holds at every nesting depth (an annotation inside a lambda inside an annotation, and so on).
  The environment is part of the graph that is already threaded through traversal.
  Consequently, tooling that flattens terms or computes paths treats a type's annotation as an opaque leaf,
  serialized whole.
  Enforced by validation: an unbound variable in a type annotation is an ordinary
  unbound-variable error ([validation.md](validation.md) §4.1).
  The location of an error found inside an annotation term is relative to the root of that annotation term,
  since the annotation is an opaque leaf of the enclosing term's path structure.
- **[HYDRA-DM-ANNOTATION-PRESERVED]** Annotations are preserved across the wire and across transformations
  that do not deliberately rewrite them: documentation and provenance survive code generation.
- **[HYDRA-DM-ANNOTATION-ROUNDTRIP]** Annotations round-trip through the textual syntax, including when
  stacked ([syntax.md](syntax.md)). Nested annotations are permitted; the kernel discourages an
  annotation directly wrapping another, but that is a SHOULD-class convention
  ([validation.md](validation.md) §4.2), not a well-formedness rule — an externally-authored nested
  annotation still conforms.

## 11. Relationship to the rest of the specification

- [Textual syntax](syntax.md) — how terms and types are written and printed.
- [Constraint classes](classes.md), [Ordering and equality](ordering-and-equality.md) — class-constraint
  and comparison semantics.
- [Validation](validation.md) — the conformance relation and the packaging rules (the well-formedness
  claims above are enforced there).
- [JSON format](json-format.md), [Serialization](serialization.md) — the wire representation.
- Generated `hydra.core.model` / `hydra.core.graph` module pages — the exhaustive per-variant catalog
  — *(planned; #723)*.
- [Type system](type-system.md) — inference, elaboration and checking; [reduction semantics](reduction.md).
