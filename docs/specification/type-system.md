<!-- NOTE: hand-authored spec chapter (not a generated module page). First draft under #886, aligned with the
     kernel under #377.
     Derived from hydra.core.inference, hydra.core.checking, hydra.core.unification and hydra.core.substitution.
     Provision names and some wording need human review. -->

# The type system

**Status: Draft** · Part of the [Hydra specification](index.md)

> ⚠️ **Draft.** The rules in this chapter are transcribed from the kernel's inference and checking modules,
> not independently derived, so they describe what the kernel does.
> Where a rule is marked *(as implemented)*, the kernel's behavior may be incidental rather than intended,
> and a future revision may tighten or relax it.
> Provision names are provisional.

This chapter defines Hydra's type system formally: the judgment forms (§1), the inference rules that
assign a type to a term while elaborating it into a fully typed System F term (§§3–5), class constraints (§6),
unification (§7), and the checking judgment that verifies an elaborated term (§8).
It builds on the grammars and well-formedness judgments of the [data model](data-model.md#part-a--the-formal-data-model).
For the design rationale, and a gentler account of the same material,
see the [Inference](https://github.com/CategoricalData/hydra/wiki/Inference) wiki page.

Hydra's calculus is a System F variant with Hindley–Milner inference (a polymorphic lambda calculus whose
quantifiers sit at the top of a type scheme, §4.3), extended with nominal records, unions and wrappers,
a family of built-in collection and product types, and class constraints.

**Provisions.** Named provisions use the `HYDRA-TS-…` namespace; see [index.md](index.md#provisions).

## 1. Judgment forms

Throughout, `α, β` range over type variables, `τ, ρ` over types, `σ` over type schemes
(`∀ᾱ. τ`, with optional class constraints), `x, f, v` over names, and `e` over terms.
A bar (`ᾱ`) denotes a possibly empty sequence.

### 1.1 The environment Γ

Inference and checking take place in a **graph** `Γ` (`hydra.core.graph.Graph`), whose components that matter here are:

| Component | Written | Meaning |
|---|---|---|
| `boundTypes` | `Γ(x) = σ` | the type scheme of each term variable in scope (lambda-, let-, and graph-bound) |
| `schemaTypes` | `Γ.schema(v) = σ` | the type scheme bound to each nominal type name `v` |
| `primitives` | `Γ.prim(p) = σ` | the type scheme of each primitive, from its signature |
| `classConstraints` | `Γ.classes` | the class constraints accumulated on type variables |
| `typeVariables`, `lambdaVariables` | | the variables introduced by enclosing `Λ` and `λ` binders |

The notation `Γ, x : σ` extends `Γ` with a binding for `x`, shadowing any earlier binding.
`ftv(τ)` is the set of free type variables of `τ`; `ftv(Γ)` is the set of free type variables of all
type schemes in `Γ.boundTypes`.
`[τ̄/ᾱ]` is simultaneous substitution of types for type variables.

### 1.2 Judgments

| Judgment | Reads | Defined in |
|---|---|---|
| `Γ ⊢ e ⇝ e′ : τ` | in `Γ`, the (possibly untyped) term `e` **elaborates** to the fully typed term `e′`, which has type `τ` | §§3–5 (inference) |
| `Γ ⊢ᶠ e : τ` | the fully typed term `e` has type `τ` | §8 (checking) |
| `Γ ⊢ τ wf` | the type `τ` is well-formed in `Γ` | [data model](data-model.md#a3-well-formedness-of-types) |
| `Γ ⊢ e wf` | the term `e` is well-formed in `Γ` | [data model](data-model.md#a4-well-formedness-of-terms) |
| `τ ≡ τ′` | `τ` and `τ′` are equal up to renaming of bound type variables and removal of annotations | §7.3 |

The first judgment is *declarative*: a derivation chooses types for the variables that inference would
instead solve for by unification.
§7 states how the kernel's algorithm computes a derivation, and **[HYDRA-TS-INFERENCE-SOUND]** (§9)
states that the algorithm produces only derivable judgments.

An *untyped* term is one in which lambda domains, let-binding type schemes, and the type-abstraction and
type-application operators may be absent; a *fully typed* (elaborated) term carries all of them.
Both are `hydra.core.model.Term`s: the grammar is shared ([HYDRA-DM-ONE-GRAMMAR](data-model.md)).

A rule's premises are written above a line and its conclusion below.
Side conditions follow a semicolon.

## 2. Types of literals, primitives and variables

```
                                             lit : LT = litType(l)
(Lit)    ────────────────────────────────  
         Γ ⊢ l ⇝ l : LT

         Γ(x) = ∀ᾱ. τ     β̄ any types
(Var)    ───────────────────────────────────
         Γ ⊢ x ⇝ x⟨β̄⟩ : τ[β̄/ᾱ]

         x ∉ dom(Γ)     Γ.prim(x) = ∀ᾱ. τ     β̄ any types
(Prim)   ──────────────────────────────────────────────────
         Γ ⊢ x ⇝ x⟨β̄⟩ : τ[β̄/ᾱ]
```

`litType` assigns each literal its literal type (`hydra.core.reflect.literalType`).
`e⟨τ⟩` is type application and `x⟨β̄⟩` abbreviates `x⟨β₁⟩⟨β₂⟩…`.
A variable that is neither bound in `Γ` nor a primitive is an inference error (`noSuchBinding`);
this is why lexical resolution of a name precedes its typing.
Note that an occurrence of a variable is *instantiated at the point of use*:
the elaborated term carries the explicit type application, so the elaborated term is closed under System F typing (§8).
The class constraints of `σ`, instantiated at `β̄`, become constraints on the chosen types (§6).

## 3. The lambda core

```
         Γ, x : τ₁ ⊢ e ⇝ e′ : τ₂
(Abs)    ───────────────────────────────────────────
         Γ ⊢ λx. e ⇝ λx:τ₁. e′ : τ₁ → τ₂

         Γ ⊢ e₀ ⇝ e₀′ : τ₁ → τ₂      Γ ⊢ e₁ ⇝ e₁′ : τ₁
(App)    ───────────────────────────────────────────────
         Γ ⊢ e₀ e₁ ⇝ e₀′ e₁′ : τ₂
```

In Abs the bound variable is monomorphic: `x : τ₁` abbreviates the trivial scheme `∀. τ₁`.
A domain annotation on the source lambda is the type of the bound variable: τ₁ is that declared domain, and a body
that uses the variable at a conflicting type is an error ([#905](https://github.com/CategoricalData/hydra/issues/905)).
The free type variables of a declared domain, other than schema type names, are replaced by fresh variables for each
lambda. Without an annotation, τ₁ is inferred. **[HYDRA-TS-LAMBDA-DOMAIN-INFERRED]** The elaborated form of every lambda
has a domain.

Type abstraction and application terms are not inferred but *produced* by the Var, Prim, Rec, Inj, Let (§4)
and collection rules.
When the input of inference already contains a `Λα. e` or `e⟨τ⟩`, inference descends into the body and
re-derives them: the existing annotation is not trusted *(as implemented)*.

```
         Γ ⊢ e ⇝ e′ : τ
(Ann)    ──────────────────────────────────
         Γ ⊢ e^{@a} ⇝ e′^{@a} : τ
```

Annotations are transparent to typing ([HYDRA-DM-ANNOTATION-TRANSPARENT](data-model.md)).
The annotation term `a` is **not** inferred and is carried through unchanged
(the annotation encoding uses name-keyed maps that would otherwise be read as unbound variables; see
[#229](https://github.com/CategoricalData/hydra/issues/229)).
Typing the annotation terms is left to the application, which must supply the schema they refer to.

## 4. Let, recursion and polymorphism

### 4.1 The rule

`let` is *mutually recursive* and n-ary.
Before typing, the bindings of a `let` are partitioned into strongly connected components of the
reference relation and the `let` is rewritten as a nest of lets, one per component, in dependency order
(*let normalization*).
Each component is then typed by (Let) below, and acyclic bindings are generalized individually.

```
         (x₁ … xₙ) one strongly connected component, with fresh β₁ … βₙ
         Γ, x₁ : β₁, …, xₙ : βₙ ⊢ eᵢ ⇝ eᵢ′ : τᵢ       βᵢ = τᵢ        (i = 1 … n)
         σᵢ = gen(Γ, τᵢ) = ∀ᾱᵢ. τᵢ        ᾱᵢ = ftv(τᵢ) ∖ ftv(Γ)
         Γ, x₁ : σ₁, …, xₙ : σₙ ⊢ e ⇝ e′ : τ
(Let)    ───────────────────────────────────────────────────────────────────
         Γ ⊢ let x₁ = e₁, …, xₙ = eₙ in e
             ⇝ let x₁ : σ₁ = Λᾱ₁. e₁′[x/x⟨ᾱ⟩], …, xₙ : σₙ = Λᾱₙ. eₙ′[x/x⟨ᾱ⟩] in e′  :  τ
```

The elaborated bindings carry their type scheme, and each is wrapped in a type abstraction over its
generalized variables; recursive occurrences inside the component, which were typed monomorphically,
are rewritten to apply the binding to its own generalized variables (`x ↦ x⟨ᾱ⟩`).
**[HYDRA-TS-LET-SCHEME-ANNOTATED]** In an elaborated term every let-binding has a type scheme.

Consequences:

- **Mutual recursion is monomorphic within a component.** Inside the bindings of one component, the
  component's own variables have monomorphic types; they are generalized only at the component's boundary.
  This is the standard Hindley–Milner treatment of mutual recursion, and it is why let normalization
  (partition into strongly connected components) precedes inference.
- **A binding's declared type scheme** (the `typeScheme` field of `Binding`), when present, is instantiated with
  fresh variables and unified with the inferred type of the binding's term; the declared constraints are merged
  with the inferred ones. It does not make the binding polymorphically recursive.
- **Phantom type variables.** A type variable that a typed binding's body mentions, but which neither the
  binding's declared type nor the environment mentions, is not generalized; it is replaced by `unit` in the body
  *(as implemented)*, so that targets with non-polymorphic value bindings never see a vacuous quantifier.

### 4.2 Generalization and instantiation

`gen(Γ, τ)` quantifies the free variables of `τ` that are not free in `Γ` and are not names of schema types
(a name with more than one dotted segment is never treated as a type variable).
The class constraints of the quantified variables are attached to the resulting scheme.

Instantiation (in Var and Prim) replaces the quantified variables with fresh type variables, which
unification then determines.

### 4.3 Where quantifiers may appear

Inference produces only prenex schemes: `∀` appears only at the top of a type scheme, never inside a
function type or a field.
The type grammar admits `forall` anywhere (it is System F's grammar), but inference is defined only for the
prenex fragment Higher-rank inference is not provided.
Validation is to reject types outside the fragment: the MUST-class rule `forallBelowTop` reports any `forall`
that is not in prenex position, i.e. not reached from the top of the type through only `forall` and annotation
wrappers. The rule is decided but not yet in the kernel ([#903](https://github.com/CategoricalData/hydra/issues/903));
until it lands, such a type is not rejected by validation.

## 5. Data constructors and eliminators

### 5.1 Collections, products and sums

Let `Cls(τ)` stand for the class constraint noted beside a rule (§6); rules without a note have none.

```
(List₀)   Γ ⊢ [] ⇝ []⟨α⟩ : list α                         α fresh
(List₊)   Γ ⊢ eᵢ ⇝ eᵢ′ : τ  (all i)   ⟹   Γ ⊢ [e₁,…,eₙ] ⇝ [e₁′,…,eₙ′] : list τ

(Set₀)    Γ ⊢ {} ⇝ {}⟨α⟩ : set α                          ordering(α)
(Set₊)    Γ ⊢ eᵢ ⇝ eᵢ′ : τ  (all i)   ⟹   Γ ⊢ {e₁,…,eₙ} ⇝ {e₁′,…,eₙ′} : set τ     ordering(τ)

(Map₀)    Γ ⊢ {} ⇝ {}⟨α⟩⟨β⟩ : map α β                     ordering(α)
(Map₊)    Γ ⊢ kᵢ ⇝ kᵢ′ : τₖ,  Γ ⊢ eᵢ ⇝ eᵢ′ : τᵥ   ⟹   Γ ⊢ {kᵢ ↦ eᵢ} ⇝ {kᵢ′ ↦ eᵢ′} : map τₖ τᵥ     ordering(τₖ)

(Opt₀)    Γ ⊢ nothing ⇝ nothing⟨α⟩ : optional α
(Opt₁)    Γ ⊢ e ⇝ e′ : τ   ⟹   Γ ⊢ just e ⇝ just e′ : optional τ

(Pair)    Γ ⊢ e₁ ⇝ e₁′ : τ₁,  Γ ⊢ e₂ ⇝ e₂′ : τ₂   ⟹   Γ ⊢ (e₁, e₂) ⇝ (e₁′, e₂′) : pair τ₁ τ₂

(Eith_L)  Γ ⊢ e ⇝ e′ : τ    ⟹   Γ ⊢ left e  ⇝ (left e′)⟨τ⟩⟨β⟩  : either τ β       β fresh
(Eith_R)  Γ ⊢ e ⇝ e′ : τ    ⟹   Γ ⊢ right e ⇝ (right e′)⟨α⟩⟨τ⟩ : either α τ       α fresh

(Unit)    Γ ⊢ unit ⇝ unit : unit
```

Set elements and map keys are required to be *comparable*: the `ordering` constraint on the element
(key) type, discharged per §6, is what makes `set` and `map` over function types ill-typed
([HYDRA-DM-COLLECTION-CANONICAL-ORDER](data-model.md), [classes.md](classes.md)).
The `void` type has no introduction rule, and `effect` has no term constructor: effectful terms are
built from primitives whose signatures mention `effect` ([HYDRA-DM-VOID-UNINHABITED](data-model.md)).

The rules for several elements are n-ary: **the premises for all elements share the one type `τ`**.
In the algorithm this is a chain of unifications (§7); as written, the rule is one rule per length.

### 5.2 Nominal types

A nominal term names a type `v`, whose definition is the scheme `Γ.schema(v)`.
An unresolvable name is the inference error `noSuchBinding`.
The type of a nominal introduction is the **named type** `v β̄`, i.e. the type variable `v` applied to type
arguments (`nominalApplication`), not the structural record or union type. The nominal type is *not unfolded* by unification (§7.2): two nominal types are equal only when
the names are equal and the arguments agree.

Let `Γ.schema(v) = ∀ᾱ. B` and let `β̄` be fresh.

```
         Γ.schema(v) = ∀ᾱ. record{f₁:ρ₁,…,fₙ:ρₙ}      Γ ⊢ eᵢ ⇝ eᵢ′ : ρᵢ[β̄/ᾱ]  (i = 1…n)
(Rec)    ─────────────────────────────────────────────────────────────────────────
         Γ ⊢ record_v{f₁=e₁,…,fₙ=eₙ} ⇝ (record_v{f₁=e₁′,…,fₙ=eₙ′})⟨β̄⟩ : v β̄

         Γ.schema(v) = ∀ᾱ. union{…, f:ρ, …}      Γ ⊢ e ⇝ e′ : ρ[β̄/ᾱ]
(Inj)    ───────────────────────────────────────────────────────────────
         Γ ⊢ inject_v{f=e} ⇝ (inject_v{f=e′})⟨β̄⟩ : v β̄

         Γ.schema(v) = ∀ᾱ. wrap ρ      Γ ⊢ e ⇝ e′ : ρ[β̄/ᾱ]
(Wrp)    ────────────────────────────────────────────────────
         Γ ⊢ wrap_v{e} ⇝ (wrap_v{e′})⟨β̄⟩ : v β̄

         Γ.schema(v) = ∀ᾱ. record{…, f:ρ, …}
(Proj)   ─────────────────────────────────────────────────────────
         Γ ⊢ project_v{f} ⇝ (project_v{f})⟨β̄⟩ : v β̄ → ρ[β̄/ᾱ]

         Γ.schema(v) = ∀ᾱ. union{f₁:ρ₁,…,fₙ:ρₙ}      Γ ⊢ hᵢ ⇝ hᵢ′ : ρᵢ[β̄/ᾱ] → τ   (i = 1…n)
(Case)   ─────────────────────────────────────────────────────────────────────────────────────
         Γ ⊢ cases_v{f₁=h₁,…,fₙ=hₙ} ⇝ (cases_v{f₁=h₁′,…,fₙ=hₙ′})⟨β̄⟩ : v β̄ → τ

         as Case, for any subset of the variants {fⱼ} together with a default d:
         Γ ⊢ d ⇝ d′ : τ ;  the handlers hⱼ have types ρⱼ[β̄/ᾱ] → τ.            (Case_d)

         Γ.schema(v) = ∀ᾱ. wrap ρ
(Unwr)   ───────────────────────────────────────────────────
         Γ ⊢ unwrap_v ⇝ (unwrap_v)⟨β̄⟩ : v β̄ → ρ[β̄/ᾱ]
```

Side conditions *(as implemented)*:

- **(Rec)** The set of field names of the term must equal the set of declared field names. Fields are matched by
  name, not by position, so the order in which a record term lists its fields is not significant to typing:
  the point of field names is to index a record's members by memorable names, and a record that arrives in
  another order (from JSON, say) is still valid. *(As implemented)* the kernel is stricter: row unification (§7.2)
  compares the name sequences positionally, so a term whose fields are not in declaration order is rejected
  ([#923](https://github.com/CategoricalData/hydra/issues/923)); a missing or extra field is likewise a
  unification error, not a separate check.
  ([HYDRA-DM-RECORD-FIELDS-EXACT](data-model.md) is the corresponding well-formedness statement.)
- **(Inj), (Proj), (Case)** A field or variant name not declared by `v` is an error.
- **(Case)** A `cases` without a default is *not* checked for exhaustiveness by inference:
  the handlers present are typed against their variants. Exhaustiveness
  ([HYDRA-DM-CASES-EXHAUSTIVE](data-model.md)) is a validation rule ([validation.md](validation.md)).
- **Kind match.** `Γ.schema(v)` must have the shape the rule requires (record, union, wrapper);
  otherwise inference fails with a type-shape error ([HYDRA-DM-NOMINAL-KIND-MATCH](data-model.md)).

Type abstraction over the schema's own parameters is made explicit: the elaborated nominal term is applied to
the instantiation `β̄` of the scheme's variables, which unification determines from the field types.

## 6. Class constraints

A type variable may carry a set of **class constraints** (`equality`, `ordering`, `numeric`, `integral`,
`fractional`; [classes.md](classes.md)),
written `C(α)`.
They are recorded in `Γ.classes`, keyed by the type variable.
The constraint-bearing rules are the collection rules of §5.1 and every instantiation of a primitive or let-bound
scheme whose type scheme has constraints (§2, §4).

Constraints are *propagated* with the substitution that unification produces: when `α` is replaced by
a type that is itself a variable `β`, the constraints of `α` are carried to `β`; when it is replaced by a
type with structure, the obligation is checked against the class's instances at discharge time (below)
rather than pushed down to component variables. (For `equality` and `ordering` the instances are the
*comparable* types of [classes.md](classes.md#comparable-types), which look through structure.)
They are *generalized* into the scheme of a let-binding (the `constraints` field of `TypeScheme`)
and *discharged* at the top level of an inference:

**[HYDRA-TS-CONSTRAINTS-DISCHARGED]** At the end of an inference, after the final substitution has been applied,
every constrained type variable that the substitution resolves MUST resolve to a type that
is an instance of each class it was constrained to; otherwise inference fails
(`Type … does not satisfy constraint …`).
A constrained variable that remains unresolved stays in the scheme as a constraint.

There is no dictionary passing: constraints carry no run-time evidence ([Type classes](https://github.com/CategoricalData/hydra/wiki/Type-classes)).

## 7. Unification and the algorithm

### 7.1 From judgments to an algorithm

The kernel computes derivations of `⇝` by Algorithm W with elaboration.
For a term `e`, in a context carrying a fresh-variable counter, inference returns an *inference result*:
the elaborated term `e′`, its type `τ`, a **type substitution** `S` (`hydra.core.typing.TypeSubst`,
a finite map from type variables to types), and a map of class constraints.
Every rule of §§2–5 corresponds to a function that infers its subterms in left-to-right order,
applying the substitution found so far to the environment before the next subterm, emits **type constraints**
`τ ≐ τ′` (`hydra.core.typing.TypeConstraint`) where the declarative rule repeats a type, solves them by
unification, and composes the substitutions.
For example (App): infer `e₀` to get `a : t₀, S₀`; infer `e₁` in `S₀Γ` to get `b : t₁, S₁`;
let `β` be fresh and `S₂ = unify(S₁t₀ ≐ t₁ → β)`; the result is `a′ b′ : S₂β` with `S₀ ∘ S₁ ∘ S₂` applied
(`a′ = (S₁ ∘ S₂)a`, `b′ = S₂b`).

The top-level entry point (`hydra.core.inference.inferTypeOf`) wraps the term in a single-binding `let`,
infers it, discharges the class constraints (§6), and finalizes the result:
**[HYDRA-TS-FINALIZED-CLOSED]** the elaborated term returned by inference has no unbound type variables,
and its type variables are renamed to a canonical sequence.
The same rule infers the type of a whole graph: the bindings of the graph are the bindings of one
(mutually recursive) `let`, subject to the let normalization of §4.1.

### 7.2 Unification

Unification is Robinson's algorithm over types:

```
unify(∅)                  = id
unify({α ≐ α} ∪ E)        = unify(E)
unify({α ≐ τ} ∪ E)        = [τ/α] ∘ unify(E[τ/α])      if α ∉ ftv(τ)   (occurs check)
unify({τ ≐ α} ∪ E)        = unify({α ≐ τ} ∪ E)
unify({C(τ₁…τₙ) ≐ C(ρ₁…ρₙ)} ∪ E) = unify({τᵢ ≐ ρᵢ} ∪ E)
```

where `C` is any type constructor of the grammar, with its components paired in order:
the two sides of `function`, `pair`, `either`, `map` and `application`; the element of `list`, `set`,
`optional`, `effect` and `wrap`; and, for `record` and `union`, the field types pairwise provided the two
field-name sequences are identical (§5.2).
`literal` types unify only when equal, `unit` with `unit` and `void` with `void`.
Annotations are stripped from both sides first.
Any other pair fails with a **unification error**, which names the two types.

Two points are specific to Hydra:

- **Schema names are not inference variables.** A type variable whose name is bound in `Γ.schema` denotes a
  nominal type, and a nominal type name is never bound to a type as if it were an inference variable.
  **[HYDRA-TS-SUBST-NO-SCHEMA-NAMES]** A substitution arising from unification MUST NOT bind a schema type name;
  inference checks this after every unification and fails if it is violated.
- **Nominal types are opaque.** Unification does not unfold a named type to its structural definition;
  `v β̄` unifies with `v β̄′` argument by argument, and with nothing else.

The same machinery, specialized to the *data fragment* of terms, unifies terms (`hydra.core.unification.unifyTerms`):
there, only a designated set of variables may be bound; sets, maps, literals and `unit` unify only when equal.
Term unification is the basis for unification-based query answering and is not part of type inference.

### 7.3 Equality of types

`τ ≡ τ′` is equality after removing annotations and normalizing the free type variables to canonical names
by order of first occurrence (`normalizeTypeFreeVars`); the checker's comparison of type lists
(`typeListsEffectivelyEqual`) additionally disregards type aliases. The exact treatment of aliases
is not yet specified here. **[HYDRA-TS-TYPE-EQUALITY]** `≡` is the relation under which the
checking judgment (§8) is compared with the inferred type.

## 8. Checking elaborated terms

The judgment `Γ ⊢ᶠ e : τ` is the executable System F typing relation implemented by
`hydra.core.checking.typeOf` (*type reconstruction*).
It takes an elaborated term, whose type abstractions, applications, lambda domains and let-binding schemes
are explicit, and determines its type without unification.
The rules are those of §§2–5 read as a function:

```
         Γ(x) = ∀ᾱ. τ     pending type arguments β̄ (from the enclosing applications ⟨·⟩)
(Var-F)  ───────────────────────────────────────────────────────────────────────────────
         Γ ⊢ᶠ x⟨β̄⟩ : τ[β̄/ᾱ]

         Γ, x : τ₁ ⊢ᶠ e : τ₂
(Abs-F)  ──────────────────────────────
         Γ ⊢ᶠ λx:τ₁. e : τ₁ → τ₂

         Γ ⊢ᶠ e₀ : τ₁ → τ₂      Γ ⊢ᶠ e₁ : τ₁′      τ₁ ≡ τ₁′
(App-F)  ──────────────────────────────────────────────────────
         Γ ⊢ᶠ e₀ e₁ : τ₂

         Γ, α ⊢ᶠ e : τ                              Γ ⊢ᶠ e : ∀α. τ     Γ ⊢ τ′ wf
(TAbs-F) ─────────────────────────      (TApp-F)  ───────────────────────────────
         Γ ⊢ᶠ Λα. e : ∀α. τ                         Γ ⊢ᶠ e⟨τ′⟩ : τ[τ′/α]
```

The remaining rules are the structural counterparts of §5, and `Let-F` checks each binding's term against
its declared scheme (a binding without a scheme is an error).
**[HYDRA-TS-CHECK-EXACT]** Checking never solves for types; where inference would unify, checking compares with `≡`,
so a mismatch is an error rather than a refinement.
Checking is also used to guide inference where partial type information is already present.

Two always-on invariants support the soundness statement:

- an elaborated term has no unbound type variables (the finalization of §7.1);
- a unification substitution does not bind schema type names (§7.2).

## 9. Metatheory

The following statements describe what the kernel is designed to guarantee; they are *claims to be tested*, not
theorems proved here. The hydra-kernel inference and checking test suites
(`hydra.core.test.inference.*`, `hydra.core.test.checking.*`) exercise them on concrete terms.

- **[HYDRA-TS-INFERENCE-SOUND]** If inference of `e` in `Γ` succeeds with elaborated term `e′` and type scheme `σ`,
  then `Γ ⊢ e ⇝ e′ : τ` is derivable, for `σ = ∀ᾱ. τ`.
- **[HYDRA-TS-ELABORATION-CHECKABLE]** If inference of `e` succeeds with `e′ : τ`, then `Γ ⊢ᶠ e′ : τ′` for some `τ′ ≡ τ`.
  This is what makes the result usable by code generators without re-running inference.
- **[HYDRA-TS-INFERENCE-DETERMINISTIC]** Inference is deterministic up to the choice of fresh variable names
  ([HYDRA-DM-INFERENCE-DETERMINISTIC](data-model.md)); idempotent: inferring an already elaborated term yields an
  elaboration `≡` to it (`hydra.core.test.inference.idempotence`).
- **Principal types** are expected for the fragment without declared binding schemes, as for Hindley–Milner;
  the extensions of §§4–6 are not claimed to preserve principality in general.
  No proof is provided in this specification.
- **Decidability.** Inference terminates: unification is Robinson's, and the fragment excludes higher-rank
  and polymorphic recursion.

## 10. Relationship to the rest of the specification

- [Data model](data-model.md) — the grammars and well-formedness judgments this chapter's judgments refer to.
- [Constraint classes](classes.md) — the class semantics used in §6.
- [Validation](validation.md) — the well-formedness conditions that inference does not enforce (exhaustiveness, uniqueness,
  comparability of keys, and so on).
- [Reduction semantics](reduction.md) — what elaborated terms mean.
- [Primitives](primitives/index.md) — the type schemes `Γ.prim` supplies.
