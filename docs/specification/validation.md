<!-- NOTE: hand-authored spec chapter (not a generated module page). First draft under #579; the
     §4 rule catalog is derived from Validate/{Core,Packaging}.hs and will be reconciled against the
     live checks by a future generator run. The value-constraint scope (§5) will be adjusted on the
     basis of #712 (with #345). Related: #721 (no-prefix rule), #722 (dead rule ids / isValidName). -->

# Validation

**Status: Draft** · Part of the [Hydra specification](index.md)

Validation is Hydra's mechanism for checking that a value **conforms** to a type. It is a
representation-generic framework: the same machinery validates core terms against core types,
property-graph data against property-graph types, and — as Hydra grows target representations — the
data of any target against that target's types.
Named **provisions** (`HYDRA-VAL-…`, in bold at the head of a claim) follow the provisions convention
in [index.md](index.md#provisions); the per-check rules of §4 are properties of specific
`hydra.core.validate.*` definitions and carry their own provisions in the generated module pages, not here.

## 0. Conformance and its preservation

A value **conforms** to a type — written `a : t` — when it satisfies every rule that makes it a
well-formed inhabitant of that type: in the core representation, every variable is bound, every
nominal reference resolves to a type of the right kind, every record carries exactly its declared
fields, every case covers its union, and so on.

Conformance is not confined to `hydra.core.model`. Hydra maps paired representations of types and instances
across languages and models in a **semantics-preserving** way, and conformance is a relation that
exists in *each* representation:

- **Core**: core terms against core types.
- **Property graphs**: property-graph data (vertices, edges, properties) against property-graph types
  (vertex types, edge types).
- **Host languages and interchange formats** (Java classes and objects, RDF, JSON, Avro, …): each
  carries its own type-side and instance-side representation, hence its own conformance relation.

Hydra's central correctness law is that a transformation `F` from one representation to another
**preserves conformance**:

> **if `a : t` then `F(a) : F(t)`**

That is, a coder maps a type `t` and an instance `a` such that the mapped instance conforms to the
mapped type *under the target's own conformance relation*. "Semantics-preserving" means exactly this.

**[HYDRA-VAL-PRESERVATION] Validation is the checkable specification of conformance, and therefore the
instrument for verifying preservation.** A transformation `F` between representations preserves
conformance: if `a : t` then `F(a) : F(t)`. Because conformance is decidable in each representation, a
coder `F` can be checked by validating `a : t` on the source side and `F(a) : F(t)` on the target side;
a transformation that takes a conformant value to a non-conformant one has a bug, and validation is how
it is caught — in the kernel and in the hydra-kernel test suite.

## 1. The three roles of validation

Validation serves three purposes, all built on the same framework:

1. **Define conformance.** It is the decision procedure for `a : t` within a representation — the
   well-formedness rules that go beyond what type inference tracks (§4).
2. **Verify cross-representation preservation.** Validating both sides of a coder checks the law
   `if a:t then F(a):F(t)` (§0). Each representation supplies its own conformance rules; validating
   before and after a transformation is how preservation is established.
3. **Enforce constraints the type system does not express.** An optional, rule-based pass for
   declared constraints — length, cardinality, value range, and other refinements — that Hydra's
   decidable type system deliberately does not encode (§5). This is distinct from inference-enforced
   structural typing and the constraint classes ([classes.md](classes.md)).

## 2. The representation-generic framework

The framework lives in `hydra.core.validation` and is instantiated per representation:

- `hydra.core.validate.model` — conformance rules for the **core** representation (this page's §4 catalog).
- `hydra.pg.validate.model` — conformance rules for the **property-graph** representation: `validateVertex`,
  `validateEdge`, `validateProperties`, `validateGraph` check property-graph data against
  property-graph types, with their own profile and error types.
- Future `hydra.<package>.validate.*` modules — one instance per target representation.

Each instance is a set of *checks* selected and classified by a **validation profile**
(`hydra.core.validation.ValidationProfile`):

| Field | Meaning |
|---|---|
| `errorRules` | The set of fully-qualified rule names whose findings are **errors**. A rule name has the form `<error module>.<UnionType>.<variant>`, e.g. `hydra.core.error.model.InvalidTermError.duplicateBinding`. |
| `warningRules` | The set of rule names whose findings are **warnings** (informational; do not fail the pass). |
| `maxErrors` | Hard bound: the pass terminates once this many errors are collected. `1` reproduces "first error wins". |
| `maxWarnings` | Soft bound: further warnings are dropped once reached, but the pass continues. |

**[HYDRA-VAL-PROFILE-OPT-OUT]** A rule whose name is in **neither** the `errorRules` nor the
`warningRules` set is never evaluated — this is how a project opts out of a rule. A pass produces a
`hydra.core.validation.ValidationResult` (ordered error and warning findings); **[HYDRA-VAL-SUCCESS-NO-ERRORS]**
it **succeeds** iff the error list is empty. Hydra ships strict reference profiles
(`kernelDefaultCoreProfile`, `kernelDefaultPackagingProfile`, `defaultPgProfile`) that enable the
full rule set for the corresponding representation.

## 3. The two classes of rule

Within any representation, rules fall into two classes:

- **MUST-class.** Violating the rule breaks conformance: the value is not a well-formed inhabitant of
  its type, so no transformation could legitimately have produced it and no conforming implementation
  can process it. A conforming implementation **MUST NOT** accept a value that violates a MUST-class
  rule. Normative for *every* Hydra application.
- **SHOULD-class.** The rule expresses a consistency or quality convention that Hydra enforces
  strictly on its own kernel and codebase but which does not bear on conformance — violating it does
  not break anything. External code **SHOULD NOT** violate a SHOULD-class rule, but a downstream
  project MAY disable it (omit its name from the profile). The kernel default profiles enforce every
  SHOULD-class rule as an error; that strict profile is one selectable configuration, not a universal
  law.

This is the specification's own view: some rules are normative for any Hydra application (they *are*
conformance); others are normative only for Hydra itself and opt-in elsewhere.

## 4. Core-representation rules (`hydra.core.validate.model`)

The conformance rules for the core representation. MUST-class rules define conformance; SHOULD-class
rules are the kernel's house style.

### 4.1 MUST-class (define conformance)

**Terms.** undefinedTermVariable (every variable resolves to a binding, lambda parameter, or
primitive; this includes variables in the annotation terms of types, resolved in the environment of the
enclosing term — [data-model.md](data-model.md) §10) · unresolvedNominalType · nominalTypeKindMismatch (resolved type is record/union/wrapper as
the site requires) · missing/extraRecordFields (record fields exactly match the declared type) ·
undeclaredVariant · unknownProjectedField · unknownCaseAlternative · missingCaseBranches (a defaultless
case covers every variant) · duplicateBinding · duplicate record/case fields · literalTypeMismatch ·
emptyLetBindings · emptyCaseStatement · emptyTypeNameInTerm.

**Types.** emptyUnionType (an empty union is uninhabited) · duplicate record fields / union variants ·
undefinedTypeVariable (bound by an enclosing `∀`/`forall`) · voidInNonBottomPosition (no `void` record
field, pair component, or container element; see [data-model.md](data-model.md)) · nonComparableMapKeyType /
nonComparableSetElementType (key/element types are comparable — see
[ordering-and-equality.md](ordering-and-equality.md)).
The annotation terms of a type definition are terms, so they are validated as terms too: a variable in one must
resolve in the graph's global environment, and an error is reported against the type definition
([data-model.md](data-model.md) §10).

**Packages and modules.** duplicate module names · duplicate definition names · conflictingModuleNames
(no lowercased collision) · conflictingVariantNames · definition-name prefixing (every definition name
has its module name as a dotted prefix) · modulePartition (no module namespace is declared by more than
one package: the per-package declared module sets must partition the module universe; a doubly-declared
module would be silently routed to a single winner. Universe-level, evaluated over all manifests
together. Rule id `hydra.core.error.packaging.InvalidPackageError.moduleInMultiplePackages`.) (Dependency
resolution is transitive; the stricter "declare every referenced module directly" check is a
kernel-authoring convention — SHOULD-class, §4.2 — not a conformance rule.)

### 4.2 SHOULD-class (kernel-strict, opt-in elsewhere)

module no-prefix (no module name is a strict dotted-prefix of another within a package — `A` is a
strict dotted-prefix of `B` when `B` begins with `A` followed by a `.`, so `hydra.core.codegen` conflicts
with `hydra.core.codegen.docs` but `hydra.foo` does not conflict with `hydra.foobar`; a requirement for
Hydra's own packages, MAY be relaxed for external application packages; the check is landing via
[#721](https://github.com/CategoricalData/hydra/issues/721)) · undeclaredDependencies (a module directly
declares every module it references, even one also transitively reachable — stricter than the transitive
resolution the language uses, applied to Hydra's own kernel modules; akin to some target build systems)
· definition alphabetical ordering · definition documentation required · naming conventions
(camelCase / PascalCase / dotted-lowercase /
hyphenated; regexes in `hydra.core.constants`; see
[#722](https://github.com/CategoricalData/hydra/issues/722)) · the redundancy/suspicion lints
(constantCondition, redundantWrapUnwrap, selfApplication, unnecessaryIdentityApplication — all
well-typed) · variable shadowing · annotation nesting (**nested annotations are supported** — see
[syntax.md](syntax.md); avoiding them is a convention, not an error) · degenerate-type warnings
(emptyRecordType, singleVariantUnion).

## 5. Constraints beyond the type system (vocabulary landed, enforcement pending)

Hydra's type system enforces structural typing and the constraint classes; validation (§4) enforces
well-formedness. A third category — **value constraints** the type system cannot express (length,
cardinality, numeric range, patterns, uniqueness, refinements) — is validation's natural home (role 3, §1), and
is where Hydra approaches, without adopting, dependent types.

**Current state.**
- **Vocabulary (landed).** `hydra.core.constraints.model` is a typed vocabulary of author-supplied constraints that
  travel with a model: cardinality, length, range, pattern, membership, boolean combinations, uniqueness, and an
  arbitrary-predicate escape hatch ([#734](https://github.com/CategoricalData/hydra/issues/734)).
  Each variant's meaning is its translation to a boolean predicate term, and a variant is well-formed only where
  the focus type satisfies the variant's class gate (for example, `ordering` for a range).
- **Enforcement (not yet).** Nothing in `hydra.core.validate.model` reads the vocabulary yet, so declared constraints
  express intent only. The design is that `uniqueness` and `predicate` are reserved: encountering one when the rule
  is enabled must produce a "reserved constraint not yet enforced" finding, never a silent pass.
- **Older declarations.** The authoring DSL's annotation helpers (`nonemptyList`, `minLengthList n`, `boundedList`,
  `boundedMap`, `setMinLength`, and so on) attach `minLength` / `maxLength` annotations that no check reads either.
  How they relate to the typed vocabulary is for #734 and [#712](https://github.com/CategoricalData/hydra/issues/712)
  to settle.

**Local and graph-wide constraints.** The rules of §4 are mostly local: each looks at a term, a type or a module.
Many constraints are not. A uniqueness constraint, a referential constraint or a minimum inbound cardinality is a
condition on a whole graph, and enforcing it is a different group of validation rules from the local
well-formedness rules. The same framework applies as long as the graph is treated as what it is, a mutually recursive
`let` term whose bindings are the elements. The framework already has whole-set rules (for example, the universe-level
module-partition rule of §4.1), and graph-level constraints for property graphs are reserved for a later stage
of #734.

**Scope.** Which value-constraint varieties Hydra supports formally for 1.0, and for each whether it belongs to the
type system (the dependent-types route, [#345](https://github.com/CategoricalData/hydra/issues/345)) or to this
validation layer as data, is under investigation in #712. This section will be made normative once that scope is
decided; enforcing the declared constraints through validation checks is the concrete first step.

## 6. Open items

- **Totality.** A MUST-class rule requiring every definition in the Hydra repository to be total (exhaustive `cases`,
  and structural or fuel-bounded recursion), with a profile-level switch for other projects, is tracked in
  [#907](https://github.com/CategoricalData/hydra/issues/907). Exhaustive `cases` is already enforced (`missingCaseBranches`);
  the recursion check is not yet live. See [reduction.md](reduction.md#81-termination).
- Term-layer name validation is narrower than the naming-convention regexes imply: the introduced-name
  checks (lambda parameters, `let` bindings, type-lambda parameters, type-scheme variables) currently
  reject only the empty string, not the full camelCase/PascalCase convention. Whether to enforce the
  full convention at the term layer is [#722](https://github.com/CategoricalData/hydra/issues/722)'s
  Defect-B scope question (pending); this section will be made precise once that is decided.
- `unknownPrimitiveName` and `untypedTermVariable` appear in the kernel default profile's error-rule
  set but are not yet wired to checks that emit them; [#722](https://github.com/CategoricalData/hydra/issues/722)'s
  Defect-A wires them. Until it lands, these two rule ids are inert.

