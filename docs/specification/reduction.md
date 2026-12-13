<!-- NOTE: hand-authored spec chapter (not a generated module page). First draft under #886, derived from
     hydra.core.reduction (reduceTerm, betaReduceType, termIsValue, termIsClosed) and the primitive catalog.
     The rules describe the reference reducer; behavior marked "(as implemented)" may be incidental.
     Provision names and wording need human review. -->

# Reduction semantics

**Status: Draft** · Part of the [Hydra specification](index.md)

> ⚠️ **Draft.** This chapter states the reference evaluation relation for elaborated Hydra terms, transcribed from
> `hydra.core.reduction`. It is less settled than the [data model](data-model.md) and the
> [type system](type-system.md): the evaluation-order and laziness provisions in particular need review,
> and the metatheory (§8) is stated as claims, not proved.

This chapter defines what Hydra terms *mean*, as a relation on terms.
The relation is the **reference semantics**: a conforming implementation computes, for every closed
well-typed term, a result consistent with it (§1).
The target-language coders translate terms to native code whose behavior MUST agree with the reference
semantics; the shared test suite ([index.md](index.md#3-conformance)) is the check.

The notation follows [type-system.md](type-system.md): metavariables `e, v, x, f`, the substitution `e[x := e′]`
(capture-avoiding), and `⟨·⟩` for type application.
Named provisions use the `HYDRA-RED-…` namespace ([index.md](index.md#provisions)).

## 1. Scope and the evaluation relation

Reduction is defined on **closed** terms (`termIsClosed`: no free variables), in a graph `Γ` that binds the
graph's elements (`boundTerms`) and the primitives.
Terms are assumed **well-formed and well-typed** ([HYDRA-DM-WF-BEFORE-TYPING](data-model.md);
[type system](type-system.md)); the reducer does not re-check types, and a term that is not well-typed may
fail to reduce, or reduce to a term of no type.

Two relations are used:

- `Γ ⊢ e → e′` — **one-step contraction** at the head of `e` (§3), and
- `Γ ⊢ e ⇓ᵐ v` — **evaluation** in mode `m ∈ {eager, lazy}` (§4), whose result `v` is a reduced term.

Evaluation is partial: it can fail (§5) or diverge. The language does not guarantee termination:
`let` admits unbounded recursion (`let f = f in f`), and programs that need it can be expressed.
Termination is instead a property that a definition can be *checked* to have (§8).
**[HYDRA-RED-CONFLUENT-ON-VALUES]** *(claim)* Because the language has no mutable state, and primitives are
functions of their arguments, if `e ⇓ v₁` and `e ⇓ v₂` in a given mode, then `v₁ = v₂`; the two modes agree
on every term for which both terminate (§4).

## 2. Values

A term is a **value** (`hydra.core.reduction.termIsValue`) when it is fully reduced:

```
v ::= l                                  literal
    | λx. v                              lambda whose body is a value (as implemented; see #904)
    | project_v{f} | unwrap_v            eliminations without an argument
    | cases_v{ f = v, … ; default = v? } case statement whose handlers are values
    | [v, …] | {v, …} | {v ↦ v, …}       collections of values
    | nothing | just v | (v, v) | left v | right v | unit
    | record_v{ f = v, … } | inject_v{ f = v } | wrap_v{ v }
```

Applications and variables are never values, and neither is a `let`. Annotations are transparent:
a term is a value iff its de-annotated form is.

*(As implemented)* `termIsValue` demands that a lambda's *body* be a value, whereas the evaluator of §4 does not
reduce under a lambda, so a closed lambda `λx. e` with an unreduced body is a value in the usual sense of
evaluation but not in the sense of `termIsValue`. The predicate is used to recognize terms that need no further
work, not to define the evaluator.

## 3. Contraction rules

Annotations are stripped before a rule is matched: `e^{@a}` contracts as `e` does
([HYDRA-DM-ANNOTATION-TRANSPARENT](data-model.md#10-annotations)).

```
(β)       (λx. e) v                       →  e[x := v]

(δ-elem)  x                               →  e                if the graph binds x = e (an element)

(δ-prim)  p v₁ … vₙ                       →  impl_p(v₁,…,vₙ)    if p is a primitive of arity n applied to n arguments

(proj)    (project_v{f}) (record_v{ …, f = e, … })        →  e

(case)    (cases_v{ …, f = h, … }) (inject_v{ f = e })    →  h e
(case_d)  (cases_v{ …; default = d }) (inject_v{ g = e }) →  d         if no handler is named g

(unwrap)  (unwrap_v) (wrap_v{ e })        →  e

(let)     let x̄ = ē in e                 →  e[ xᵢ := (let xᵢ = eᵢ in xᵢ) ]    (all i)
```

Notes on the rules:

- **(β)** In the kernel, the argument is reduced to a value of the evaluation mode first (§4) and then substituted.
- **(δ-prim)** A primitive is **saturated** when applied to at least `arity` arguments; the first `arity` arguments are
  de-annotated and passed to the primitive's implementation; surplus arguments are applied to the result.
  A primitive applied to fewer arguments is not contracted and is itself a value-like partial application.
  The implementation may fail (§5).
- **(case_d)** The default is *not* applied to the payload: it has the type of the whole `cases` result, not of a handler
  ([type-system.md](type-system.md#52-nominal-types), rule Case_d).
- **(let)** `let` is unfolded by substitution, with each recursive occurrence replaced by a `let` that rebinds it,
  so recursion unfolds on demand rather than all at once *(as implemented)*. Mutual recursion is handled the same way.
- **Type abstraction and application.** In System F, `(Λα. e)⟨τ⟩ → e[α := τ]`. The reference evaluator does not
  implement this rule: the semantics is that of the **type-erased** term, in which `Λα.` and `⟨τ⟩` are removed.
  **[HYDRA-RED-TYPE-ERASURE]** *(claim)* Erasing type abstractions and applications commutes with every rule
  above, so the behavior of a term is independent of its type arguments. (Hosts that dispatch on type use the
  elaborated types, never the evaluator.)

There is no rule for `effect`: evaluating a term of type `effect τ` yields an effect *value*; running the
effect is performed by the host application, and is outside the reduction semantics
([Effects](https://github.com/CategoricalData/hydra/wiki/Effects)).

## 4. Evaluation strategy

`hydra.core.reduction.reduceTerm` takes a flag selecting **eager** or **lazy** evaluation.

**Eager** evaluation is a bottom-up rewrite: every subterm other than the body of a `lambda` or `let` is reduced
first (arguments, collection elements, record fields, and so on), left to right, and the contraction rules of §3 are
applied wherever they apply to the result. In particular:

- arguments are reduced before an application is contracted (*call-by-value*);
- primitives receive fully reduced arguments;
- the body of a lambda is **not** reduced until the lambda is applied; and the body of a `let` is reduced only
  after unfolding (rule `let`).

**Lazy** evaluation reduces only the term at the root, to head form, and does not descend into subterms. Where a
rule needs an argument's value (β, primitives, eliminations), that argument is reduced to head form on demand, in
the same mode.

**[HYDRA-RED-LAZY-EAGER-AGREE]** *(claim)* On a closed, well-typed term whose evaluation terminates in both
modes, the results are equal up to the values reached under lambdas.
A primitive parameter may be flagged **lazy** (`hydra.core.typing.Parameter.isLazy`): hosts that distinguish
strict from lazy evaluation pass such an argument unevaluated (thunked), which is how a conditional can avoid
evaluating the branch not taken. The reference reducer does not consult the flag: it evaluates every primitive
argument according to its mode *(as implemented)*, so the two agree only on terminating, effect-free arguments.
The disagreement with `termIsValue` (§2) and with the lazy flags is tracked in
[#904](https://github.com/CategoricalData/hydra/issues/904).
Which primitives are lazy in which parameters is part of each [primitive's specification](primitives/index.md).

## 5. Failure

A reduction step fails, yielding an `Error` rather than a term, in these cases:

| Case | Error |
|---|---|
| `project` of a record with no field `f` | `noMatchingField` |
| `cases` applied to an injection whose variant has no handler and no default | `noMatchingField` |
| a primitive's implementation returns an error (e.g. an out-of-range argument it does not total-ize) | the primitive's error, wrapped as `other` |
| an eliminator applied to a term of the wrong shape (e.g. `unwrap` of a non-wrapper) | an extraction error |

In a well-typed term, the first, second and fourth cases cannot arise, and `cases` without a default over a
partial set of handlers is excluded by validation ([HYDRA-DM-CASES-EXHAUSTIVE](data-model.md)):
**[HYDRA-RED-PROGRESS]** *(claim)* a closed, well-typed, validated term either reduces, is a value, or fails only through a primitive.

## 6. Types

Types reduce too. The type-level analog of (β), applied to an application type, is performed by
`hydra.core.reduction.betaReduceType`:

```
(∀-β)     (∀α. τ) ρ                   →  τ[α := ρ]
(name-δ)  v ρ                          →  (Γ.schema(v) body) ρ    when v is a nominal type being applied
```

Annotations on the head are preserved. This is what makes the type of a polymorphic nominal value, `LatLon float64`,
a record type with the parameter instantiated, for the purposes of the coders. Nominal types are *not* unfolded
by inference ([type-system.md](type-system.md#72-unification)), only by explicit type reduction.

## 7. Transformations that preserve the semantics

The kernel also provides term transformations that must preserve the reference semantics, for use before code
generation:

- **Eta-expansion** (`etaExpandTerm`) replaces a partial application or an elimination used as a function by an
  explicit lambda (`add 42` becomes `λy. add 42 y`), so that targets with weaker support for currying can
  translate it. It requires an elaborated term, and the result must be re-inferred (the new lambdas carry no domains).
- **Eta-reduction** (`etaReduceTerm`) is its inverse where the lambda is redundant.
- **Alpha-conversion** (`alphaConvert`) renames a free variable.
- **Limited beta-reduction**: the special cases `(λx. e₁) e₂ → e₁` when `x` does not occur free in `e₁`, and
  `→ e₁[x := e₂]`, applied to clean up a term without fully evaluating it.

**[HYDRA-RED-TRANSFORM-SOUND]** *(claim)* Each of these maps a closed, well-typed term to a closed, well-typed term of the
same type that evaluates to the same value (when both terminate).

## 8. Metatheory

All of the following are claims about the reference implementation, not proved here; the
`hydra.core.test.reduction` suite and the primitive suites exercise the rules on concrete terms:

- **Subject reduction** (type preservation): if `Γ ⊢ᶠ e : τ` and `e → e′` then `Γ ⊢ᶠ e′ : τ`.
- **Progress**: §5 (HYDRA-RED-PROGRESS).
- **Determinism and confluence on values**: §1 (HYDRA-RED-CONFLUENT-ON-VALUES).
- **Type erasure**: §3 (HYDRA-RED-TYPE-ERASURE).

A formal proof of subject reduction and progress, and a precise statement of lazy–eager agreement, are open
items for this chapter.

### 8.1 Termination

Normalization is **not** a property of the language: a term can diverge. It is a property of *definitions*,
established by the totality rule of [validation.md](validation.md#6-open-items) ([#907](https://github.com/CategoricalData/hydra/issues/907)).
A definition is **total** when every `cases` in it is exhaustive and every recursive call is either
on a strict subterm of a parameter (structural recursion) or bounded by an explicit decreasing budget (fuel).

**[HYDRA-RED-KERNEL-TOTAL]** Every definition in the hydra-kernel package MUST be total, and so MUST every definition
in every package of the Hydra repository. This is the policy; the kernel does not yet meet it, because the recursion
check is not live and a list of transitional exemptions remains ([#907](https://github.com/CategoricalData/hydra/issues/907),
[#921](https://github.com/CategoricalData/hydra/issues/921)). A downstream project MAY disable the check in its own validation profile and
so write definitions without the guarantee.
A total definition applied to a total argument terminates, for every input, including malformed input,
on which it fails through the error channel instead of looping.

Consequences for this chapter:

- The reference reducer itself takes a budget: reduction that exhausts it fails with an error rather than diverging
  ([#914](https://github.com/CategoricalData/hydra/issues/914)). Reduction is therefore total as a function, though not
  every *term* it is applied to has a value.
- Recursion through a data constructor (a recursive type definition, or cyclic data) is productive but neither structural
  nor budgeted. The treatment of such guarded recursion by the totality rule is open.
- Totality of a *definition* is a different property from totality of a *term's evaluation*: the kernel's evaluator
  is a total function even though it can be applied to a divergent term.

## 9. Relationship to the rest of the specification

- [Type system](type-system.md) — the typing judgments that preserve under reduction.
- [Primitives](primitives/index.md) — the implementations `impl_p` of rule (δ-prim), by module.
- [Ordering and equality](ordering-and-equality.md) — the semantics of the `equal` and `compare` primitives.
- [Conformance](index.md#3-conformance) — the test suites by which the semantics is measured.
