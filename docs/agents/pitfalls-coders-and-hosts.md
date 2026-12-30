# Coder and host-specific pitfalls

Known traps when writing a coder or new target language, and host-specific gotchas (Java, Python, Scala, Lisp, TypeScript).

### Lazy primitives: detect head through TypeApplication erasure

When adding a new target-language coder, you'll need to wrap the lazy positions
of `ifElse`/`cases`/`maybe`/`fromMaybe`/`fromLeft`/`fromRight`/`findWithDefault`
in nullary thunks at call sites (see [Lazy evaluation and thunking](../recipes/new-implementation.md#lazy-evaluation-and-thunking)).
To do that, your coder needs to identify the primitive being called by walking
the application spine and asking "is the head a `Term_variable` with one of these names?"

The catch: polymorphic primitives are wrapped in `Term_typeApplication` (and
sometimes `Term_annotated`) layers in the kernel JSON. A naive `Term_variable`-only
matcher will skip nearly every kernel call to `ifElse` (which is `forall a. Bool ->
a -> a -> a`) because the head is actually `TypeApp(Var "ifElse", T)`, not
`Var "ifElse"`. Your head-finder must erase those wrappers. Symptom if you forget:
debug markers show `name=NONAME argc=3` for every ifElse call and zero LAZY wrappings
get emitted, even though detection "works" for monomorphic functions like
`hydra.core.inference.inferTypeOfTerm`.

### Porting `hydra.core.lib.math.range` to a new host: it's inclusive

Haskell's `[a..b]` is **inclusive on both ends** and Hydra's `math.range`
follows that: `range 1 3 = [1, 2, 3]`, `range 1 1 = [1]`, `range 2 1 = []`.
The natural JS/Python loop `for i in a..<b` produces the exclusive variant,
which silently breaks anything that depends on it. The biggest surprise: the
kernel's `etaExpandTypedTerm` uses `range(1)(needed)` to generate fresh
variable names — an exclusive impl makes eta expansion a no-op for partial
applications, which in turn fails ~25 eta-expansion tests and any downstream
reduction that depends on canonical forms. Always derive the loop bound from
`<= b`, not `< b`.

### Porting CanonMap/CanonSet: `toList` must sort by original key, not by canonical string

The CanonMap/CanonSet trick stores entries keyed by a string canonicalization
(JSON-stringified). When implementing `toList`/`keys`/`values`, the temptation
is to sort entries by their canonical string for stability. This is wrong for
numeric keys: lex-sorting `"n:10"` and `"n:2"` puts `10` before `2`. Sort by
the original key (numeric for numbers, lex for strings) and only fall back to
the canonical string for object/structural keys. Symptom: topological sort
output and any `Map<Int, _>` test fixture comes out in lex order instead of
numeric order; downstream algorithms (SCC, eta expansion) that consume `keys`
also produce subtly wrong output.

### `binary` is represented differently in every host — match the coder, not a uniform buffer

When porting a primitive that takes or returns the `binary` type, the native impl
must use the representation that *that host's coder* emits, or file/byte I/O
silently produces empty/wrong results (no compile error). Confirmed: Haskell
`ByteString`, Java `byte[]`, Scala base64-`String`, Python `bytes`, Clojure
vector-of-ints `[65 66]`, Scheme vector `#(65 66)` (not a bytevector), Common
Lisp `#(65 66)`, Emacs Lisp `[65 66]`. Verify against a generated test that
passes a `binary` literal, or the host's `hydra.core.lib.literals` runtime
(`binaryToBytes`/`base64ToBinary`). Full table + the new-type-constructor
checklist (coder `encodeType` case for transparent wrappers, all type-walkers,
the adapter, `--local-host`, coder cache-busting) live in
[docs/recipes/adding-primitives.md](../recipes/adding-primitives.md). This
is how `effect<t>` + `hydra.core.lib.{effects,files}` were added across all eight
hosts (#494).

### Primitive type schemes must carry class constraints

The kernel inference reads `typeScheme.constraints :: Maybe (Map TypeVariable
ConstraintSet)` for each primitive and threads those constraints through
unification. Built-in primitives like `hydra.core.lib.maps.lookup` carry
`(ordering k) =>`; `hydra.core.lib.lists.sort` carries `(ordering a) =>`;
`hydra.core.lib.equality.equal` carries `(equality a) =>`. Omit them (`constraints:
{tag: "nothing"}`) and inference still *runs*, but emits the wrong scheme
(no constraints) for downstream uses — tests like `(forall t0. (ordering t0)
=> ...)` fail because the actual scheme is missing the constraint clause. See
`overlay/java/hydra-kernel/src/main/java/hydra/core/overlay/java/dsl/Types.java` (`ORD`, `EQ`, `NONE`,
`constrained1..4`, `schemeOrd`, `schemeEq`) for the canonical per-primitive
constraint assignments to mirror.

### Kernel-loaded TypeSchemes encode polymorphism in the body, not the variables list

When loading TypeSchemes from `dist/json/hydra-kernel/`, polymorphic types
like `hydra.core.coders.Coder` arrive as `{variables: [], body: annotated(forall t0.
forall t1. record {...})}`. Inference reads `ts.variables` to know how many
type vars to instantiate, so a `variables: []` scheme is treated as
monomorphic and downstream nominal-type lookups fail with confusing errors.
At load time, walk `ts.body` through `annotated`/`forall` layers and promote
any forall-bound parameters up to `ts.variables`. Python does this via
`f_type_to_type_scheme`; TypeScript via `testEnv.collectForallVars`. Without
this step you'll see `<<inference error>>` for any term that case-matches on
a kernel union type (CoderDirection, etc.).

### Coder `encodeLiteral` must cover all six Literal arms

A `Literal` has six arms: `binary`, `boolean`, `decimal`, `float`, `integer`,
`string`. When writing a new target-language coder's `encodeLiteral`, you
must handle all of them (or at minimum, set the default to something that
crashes loudly rather than emitting a sentinel like `null` or `0`). The
binary and decimal arms are the easy ones to forget — most test fixtures use
strings/ints/floats. Symptom: source emission silently drops binary content
or decimal precision, and the runtime sees `value: null` (or `0`) instead of
the actual literal. Round-trip tests like `binaryToBase64 (binary "hello")`
fail with empty output. The TypeScript coder shipped this bug initially —
see commit `8a91da78e` for the fix template.

### Test runner should honor the `disabled` tag

The Hydra test fixtures include several inference tests intentionally tagged
`{value: "disabled"}` because they exercise unresolved upstream limitations
(let-polymorphism over-generalization, Y-combinator typing, etc.). A naive
test runner reports these as failures, masking real regressions. The Python
runner skips them via `is_disabled(tcase)`; new heads should mirror that
behavior.

### Adapter `cases` over a removed variant: keep remaining cases concrete

When removing a variant from a union (e.g., dropping `bigfloat` from
`FloatType`/`FloatValue`), an adapter like `prepareFloatType` that uses
`prepareSame` as a default needs explicit concrete cases for the
*remaining* variants — not `Nothing`. Without concrete arms, DSL
inference makes the rep function polymorphic (`forall t. t -> t`),
and Java codegen emits `Function<T0, T0>` which doesn't unify with
concrete `FloatValue` callsites. Symptom:
`incompatible types: Object cannot be converted to FloatValue` at the
adapter callsite. Fix: list each remaining variant with an explicit
`inject _Variant _variant_name` identity arm.

### Union-arm record names can collide with sum-ctor names after rename

Hydra generates two top-level Haskell names per union arm pointing at a record:
the sum-ctor `<Parent><ArmCamel>` (no underscore) and the arm's referenced
record type, named verbatim from the DSL source. If the DSL author chose a
record name like `Data_Apply` to keep it distinct from `DataApply` (the auto-generated
sum-ctor), stripping the underscore (`Data_Apply` → `DataApply`) causes GHC
"Multiple declarations" errors. Workaround: rename arm records using the
arm-then-parent convention (`Data_Apply` → `ApplyData`), matching the existing
Haskell/Java model style (`ApplicationExpression`, `RecordConstructor`).

### Hydra Core name collisions in target-language coder aliases

Target-language coder modules (e.g. `Hydra.Sources.Scala.Coder`) often re-export
arm constants via local aliases like `_FunctionType = Scala._FunctionType`. If a
local alias shadows a `Hydra.Kernel` export of the same name — and Hydra Core
exports many `_TypeFoo` / `_ExpressionBar` constants — GHC reports
"Ambiguous occurrence." Affected constants include `_FunctionType`,
`_LambdaType`, and (after renames in #297) `_Type_function`. Fix: drop the
local alias and qualify references with `Scala.` at use sites.

### Synthesized TermDefinitions must carry a TypeScheme

`moduleToSourceModule` and any other site that synthesizes a
`TermDefinition` wrapping a statically-typed term (e.g. `encoderFor _T @@ m`
of type `T`) must populate `termDefinitionTypeScheme` with that type, not
`Nothing`. If left as `Nothing`, downstream code that loads the module
(notably `bootstrap-from-json`'s synthesis pass) is forced to call
`inferModulesIO` to derive the type from a large encoded term, which on a
16 GB CI runner OOMs after Phase 3 ("Synthesized N encoder source modules")
with no log output before the watchdog kill.

Symptom: silent SIGKILL during the Haskell CI job's step 5 in the
post-synthesizer phase, ~15-25 min in. Fix: annotate at synthesis time
(see `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Generation.hs:583-591`
for the canonical pattern), and skip the downstream `inferModulesIO` call
since the type is already known. Bug #367 (#367's CI hang) was this.

## Host-specific (Java, Python, Scala, Lisp, TypeScript)

### Java rollup needs matching DSL exclude when target syntax is excluded

When `packages/hydra-java/build.gradle`'s `compileJava` block excludes a
generated subtree like `**/hydra/scala/**` because its types don't
type-check standalone, the matching `**/hydra/dsl/<lang>/**` must also
be excluded. After #297's `5032f8038` (regenerate
`Hydra/Dsl/<lang>/Syntax.hs` for every coder package), each coder package
emits a DSL wrapper at `dist/java/hydra-<lang>/src/main/java/hydra/dsl/<lang>/Syntax.java`
that imports `hydra.<lang>.syntax.*`. If the target syntax is excluded,
the DSL wrapper compile fails with "package hydra.<lang>.syntax does not
exist".

No language triggers this today: the `hydra/scala/**` exclude was removed in #409/#421 once the
Scala coder's Java emission type-checked standalone. Since #729 the DSL wrappers live under
`hydra/<lang>/dsl/` (namespace `hydra.<lang>.dsl.*`), so a future `hydra/<lang>/**` exclude
covers the wrapper as well.

### Stale per-dialect Lisp `struct-compat.lisp`

`heads/lisp/common-lisp/src/main/common-lisp/hydra/struct-compat.lisp` is
hand-generated by `gen-compat.sh` from the current `dist/common-lisp/...` tree.
After kernel-level renames (e.g., merging two Module fields into one),
re-run `heads/lisp/common-lisp/src/main/common-lisp/hydra/gen-compat.sh`,
or the loader's `hydra-defstruct` macro will short-circuit on the old constructor's
`fboundp` and skip defining the new accessor — leading to "function FOO undefined"
errors at test time.

`gen-compat.sh` is **not** run by `bin/sync.sh`, so a stale shim is invisible to a fully
green sync (which only runs Haskell `stack test`) — it surfaces only under the per-target
Lisp suites. When a field is *reshaped* (e.g. #402 collapsing `Module.description` into a
`metadata` record), the symptom is a runtime type error rather than "undefined": the
alist accessors still key the old field, so a `Maybe` value reaches list-typed code as
`EXCEPTION: The value :JUST is not of type LIST` in the `validate.packaging` tests.
Always run `bin/test.sh --no-sync clojure,common-lisp,scheme,emacs-lisp` after a
`PrimitiveDefinition`/`Module`/`Package` field-shape change. The same change must also
hand-update the per-dialect `prims.*` registries (now under
`overlay/<dialect>/hydra-kernel/`) and the `test_runner.*` registries (still under
`heads/lisp/`), which construct these records positionally and break the same way.

### Emacs Lisp regex needs `case-fold-search` bound to nil

Emacs' default `case-fold-search` is `t` in batch mode, which makes
character classes like `[a-z]` case-insensitive — `[a-z]` then matches `H`.
Hydra follows POSIX-ERE case-sensitive semantics. Every regex primitive
in `overlay/emacs-lisp/hydra-kernel/src/main/emacs-lisp/hydra/core/overlay/emacs_lisp/lib/regex.el` binds
`case-fold-search` to `nil` in its `let*`. New EL regex primitives must
do the same.

### Hand-written overlay runtime files clobber generated kernel
### modules with the same name

`heads/typescript/bin/copy-kernel-runtime.sh` copies the hand-written
overlay runtime `overlay/typescript/hydra-kernel/src/main/typescript/hydra/*.ts`
into `dist/typescript/hydra-kernel/src/main/typescript/hydra/`. If the
overlay tree contains a file whose name matches a generated kernel
module (e.g. `core.ts`), the copy SILENTLY OVERWRITES the generated
file. Symptoms: cascading TS2305 "Module 'X' has no exported member
'Term'/'Type'/…" at every site that imports kernel types from
`./core.js`, plus runtime "Cannot read .tag of undefined" because the
runtime's structural shape no longer matches what the kernel emits.

Fix: rename the hand-written file. In #126 the hand-written
`hydra/core.ts` was renamed to `runtime.ts`
(now `overlay/typescript/hydra-kernel/src/main/typescript/hydra/core/runtime.ts`);
the corresponding `copy-kernel-runtime.sh` loop was
updated. Any future head should pick a name that cannot collide with
the kernel's namespace (e.g. `hydra.<lang>.core`, `hydra.<lang>.context`,
etc.).

### dist trees need a `package.json` with `"type": "module"` for NodeNext

When a generated dist tree under `dist/typescript/hydra-kernel/` is
checked by `tsc --moduleResolution nodenext`, tsc walks up looking for
the nearest `package.json` to decide whether `.ts` files compile as
ESM or CommonJS. Without a `package.json` in the dist subtree, tsc
walks past the worktree root and lands on `/Users/<you>/package.json`
or fails entirely — at which point any `import.meta` reference fails
with TS1470 ("not allowed in files which will build into CommonJS
output"), and the runtime imports are treated as CJS.

`heads/typescript/bin/copy-kernel-runtime.sh` writes a minimal
`{"name":"hydra-kernel-dist","private":true,"type":"module"}` into
`dist/typescript/hydra-kernel/` for exactly this reason. Other heads
that grow a similar dist subtree need the same.

### TS coder: hand-edit the dist Syntax.hs to bootstrap a new AST node

Adding a new variant to a TS Syntax binding (e.g. `Expression_asExpression`
for #126) follows the standard Hydra bootstrap pattern but is non-obvious:

1. Add the variant to `packages/hydra-typescript/src/main/haskell/Hydra/Sources/TypeScript/Syntax.hs`.
2. Add the matching constructor + `_X` Name to
   `dist/haskell/hydra-typescript/src/main/haskell/Hydra/TypeScript/Syntax.hs`
   by hand (the dist file is generated, but stack-built coder/serde code
   that *uses* the new variant won't compile until the dist Haskell
   declares it).
3. `stack build hydra:lib` — compiles the coder/serde code.
4. `bin/sync-typescript.sh` — regenerates the dist Syntax.hs, overwriting
   the hand-edit. This step is required to keep the JSON canonical.

Step 2 will be reverted on every sync, so it's a per-edit ritual, not
a permanent patch. See [Extending Hydra core](../recipes/extending-hydra-core.md)
for the general bootstrap pattern; the TS-specific wrinkle is just
that the AST lives in `Syntax.hs`, not the kernel.

### TS coder: `TypeEffect` is stripped by adaptation — use `isPure` to detect effectful primitives

The TypeScript language adapter strips `TypeEffect` wrappers during type adaptation:
`effect<map<K,V>>` becomes `map<K,V>`. Any attempt inside the TS coder to detect
effectful primitives by pattern-matching on `TypeEffect` on the adapted type will always
return `False`. The reliable signal is `primitiveDefinitionIsPure prim == False` (preserved
through adaptation). This matters when deciding whether to emit `f()` vs `f` for zero-arity
primitives: zero-arity pure primitives like `maps.empty` are values; zero-arity impure ones
like `getEnvironment`/`getTime`/`getWorkingDirectory` are thunks and must be called. The
check in `encodeTerm`'s `TermVariable` case is:
`Logic.and (primitiveArity prim == 0) (not (primitiveDefinitionIsPure (primitiveDefinition prim)))`.

### TS overlay: numeric type encoding — `uint32`/`int64` map to `bigint`

In TypeScript, Hydra's integer types encode as: `int32` → `number`, but `uint32`, `int64`,
`uint64` → `bigint`. When writing hand-coded overlay runtime files (e.g. `system.ts`),
use BigInt arithmetic for fields typed as `uint32` or larger. The generated `Timespec` type
has `nanoseconds: bigint` (uint32 in Hydra), so `getTime()` must return
`nanoseconds = nanosTotal % 1_000_000_000n`, not `Number(nanosTotal % 1_000_000_000n)`.
Mixing produces a `TypeError: Do not know how to serialize a BigInt` at comparison time in
`equality.ts`'s `JSON.stringify` fallback.

### TS `standardPrimitives()` must enumerate every primitive family

`overlay/typescript/hydra-kernel/src/main/typescript/hydra/core/overlay/typescript/lib/libraries.ts`'s
`standardPrimitives()` must include all primitive category functions (e.g.
`effectsPrimitives()`, `filesPrimitives()`, `systemPrimitives()`). If a category is
missing, the inference engine fails with "INFERENCE ERROR: failed" for any term that
references one of those primitives, because `Lexical.lookupPrimitive` cannot find the
name in the graph's primitive map. Symptom: 15+ common-suite inference failures for a new
primitive family with no other code errors.

### TS overlay lib files: relative import depth after #501 namespace rename

After #501 moved the overlay TS lib files from `overlay/typescript/hydra-kernel/src/main/typescript/hydra/lib/`
to `overlay/typescript/hydra-kernel/src/main/typescript/hydra/overlay/typescript/lib/`, all relative
imports inside those files need 3 levels of `../` to reach `hydra/`, not 1:

- `"../runtime.js"` resolves from old `hydra/lib/` to `hydra/runtime.js` ✓
- `"../runtime.js"` resolves from new `hydra/overlay/typescript/lib/` to `hydra/overlay/typescript/runtime.js` ✗ (doesn't exist)
- `"../../../runtime.js"` resolves from new path to `hydra/runtime.js` ✓

Similarly, `libraries.ts` imports of generated kernel modules (`core.js`, `graph.js`, etc.) that used
`"../"` (relative to the old `hydra/lib/` location, reaching `hydra/`) now need `"../../../"`.

Path arithmetic from `hydra/overlay/typescript/lib/`: `../` = `typescript/`, `../../` = `overlay/`, `../../../` = `hydra/`.

Since #729 the lib files live at `hydra/core/overlay/typescript/lib/`, and `runtime.ts` plus the
generated kernel modules (`model.js`, `graph.js`, ...) live in `hydra/core/`, so `"../../../"` now
reaches `hydra/core/` and the depth is unchanged.

Also: `copy-kernel-runtime.sh` must include `overlay` in its subpackage copy loop so the
`hydra/overlay/` subtree lands in `dist/typescript/hydra-kernel/`. Without it, `bootstrap.ts`
fails to resolve `./overlay/typescript/lib/maps.js`. And `setup-typescript-target.sh` must
copy `$HYDRA_TS_DIST/hydra/overlay/` into the bootstrap output dir alongside `hydra/lib/`.

### TS effectful test runner is reverted on every `origin/main` merge

`heads/typescript/src/test/typescript/test-suite-runner.test.ts` was extended in commit
`c74fe91b81` (#503) to support the `"effectful"` test-case variant (file I/O tests). However,
commit `7a20149da2` (the #501 overlay namespace rename, which landed in origin/main) accidentally
reverted this file to the 91-line version without effectful support. Because `7a20149da2` is in
origin/main's ancestry, every `git merge origin/main` will auto-resolve this file to the old
91-line version (Git picks the "merged" result from origin/main's perspective).

After every merge from origin/main, verify the runner has effectful support:
```
wc -l heads/typescript/src/test/typescript/test-suite-runner.test.ts
```
It should be 122 lines. If it's 91, restore from `c74fe91b81`:
```
git show c74fe91b81:heads/typescript/src/test/typescript/test-suite-runner.test.ts \
  > heads/typescript/src/test/typescript/test-suite-runner.test.ts
```
Then commit the restore. Without it, all effectful (file I/O) test cases fail because the
runner doesn't handle `tc.tag === "effectful"`.
