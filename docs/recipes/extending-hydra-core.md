# Adding new type and term constructors to Hydra Core

This guide documents the process of adding native support for new type constructors
and corresponding term constructors to Hydra Core.
This was documented while adding `Either` type support
and serves as a reference for adding other constructs like pairs, sum types, etc.

---

## Table of Contents

- [Overview](#overview)
- [Prerequisites](#prerequisites)
- [The Bootstrap Problem](#the-bootstrap-problem)
- [Step-by-Step Guide](#step-by-step-guide)
  - [Step 1: Update Core Schema](#step-1-update-core-schema)
  - [Step 2: Verify DSL Constructors](#step-2-verify-dsl-constructors)
  - [Step 2.5: Update Variants and the variant DSL helpers](#step-25-update-variants-and-the-variant-dsl-helpers)
  - [Step 3: Add Type Inference](#step-3-add-type-inference)
  - [Step 3.5: Add Type Checking](#step-35-add-type-checking)
  - [Step 4: Update Rewriting Functions](#step-4-update-rewriting-functions)
  - [Step 5: Update Other Term Traversals](#step-5-update-other-term-traversals)
  - [Step 6: Register Library Functions](#step-6-register-library-functions)
  - [Step 7: Initial Build](#step-7-initial-build)
  - [Step 8: Solve Bootstrap Problem](#step-8-solve-bootstrap-problem)
  - [Step 9: Rebuild](#step-9-rebuild)
  - [Step 10: Run Code Generation](#step-10-run-code-generation)
  - [Step 11: Final Verification](#step-11-final-verification)
  - [Step 11.5: Update Language Support](#step-115-update-language-support-optional)
  - [Step 12: Add tests](#step-12-add-tests)
  - [Step 13: Ship a JSON migration](#step-13-ship-a-json-migration)
- [Common Pitfalls](#common-pitfalls)
- [Tips for Success](#tips-for-success)
- [File Modification Checklist](#file-modification-checklist)
- [Adding Fields to Existing Record Types](#adding-fields-to-existing-record-types)
- [Renaming a field in an existing record type](#renaming-a-field-in-an-existing-record-type)
- [Changing a field's type (delta from rename)](#changing-a-fields-type-delta-from-rename)
- [Reordering fields in an existing record type (delta from rename)](#reordering-fields-in-an-existing-record-type-delta-from-rename)
- [Introducing a new carrier type for an existing field (delta from rename)](#introducing-a-new-carrier-type-for-an-existing-field-delta-from-rename)

---

## Overview

This guide documents how the `Either` type was added to Hydra Core
and serves as a template for adding other constructors in the future.
While `Either` is now built-in (available as `hydra.core.model.EitherType` and `Term.either`),
the process described here can be followed for adding new type/term constructors
like pairs, sum types, or other constructs.

Start by identifying the shape of the change:

- **Type-only constructor**: add a `Type` union case, `TypeVariant` metadata,
  type traversals, display/reflection, core schema encode/decode support, and
  any value-serialization or language-support policy. Skip term inference and
  checking cases.
- **Term-only constructor**: add a `Term` union case, `TermVariant` metadata,
  term traversals, display/reflection, inference/checking, and target-language
  encoding if the term is meant to generate code.
- **Paired type/term constructor**: do both. `Either` is the example followed
  by this guide.

Most changes involve schema updates, traversal updates, generated-code support,
and bootstrap patching. Term constructors also require inference and checking.

The most challenging aspect is the **bootstrap problem**:
the code generator needs to understand the new constructors to generate itself.

---

## Prerequisites

- Understanding of Hydra's type system and DSL
  - See the [Concepts](https://github.com/CategoricalData/hydra/wiki/Concepts) wiki page for core concepts
- Familiarity with the Haskell DSL used in `Hydra.Sources` modules
- Access to the Hydra codebase with write permissions
- `stack` build tool installed

---

## The Bootstrap Problem

Hydra uses **self-generation**: the schema definitions in `Hydra.Sources` generate Haskell code
that includes the code generator itself. When adding new constructors:

```
New DSL Code → Needs Generator → Generator Needs New Code → ⚠️  Circular Dependency
```

**Solution:** Manually patch generated files as an intermediate step, then regenerate cleanly.

---

## Step-by-Step Guide

### Step 1: Update Core Schema

**File:** `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Types/Core.hs`

Add the new constructor to the appropriate union:

- `Type` for type-only or paired type/term constructors
- `Term` for term-only or paired type/term constructors

**Example (Either):**

```haskell
def "Term" $
  doc "A data term" $
  union [
    "annotated">:
      doc "A term annotated with metadata" $
      core "AnnotatedTerm",
    "application">:
      doc "A function application" $
      core "Application",
    "either">:                                    -- ← NEW
      doc "An either value" $
      Types.either_ (core "Term") (core "Term"),  -- ← NEW
    "function">:
      doc "A function abstraction (lambda)" $
      core "Function",
    -- ... rest of cases
  ]
```

**Key Points:**
- Maintain alphabetical order within the union *(a convention specific to the kernel core types
  `hydra.core.model.Term`/`Type` — it keeps these large unions easy to scan; it is **not** a general rule
  that all record/union fields must be alphabetical)*
- Use appropriate type combinators:
  - `Types.either_` for Either types
  - `optional` for optional types
  - `list` for list types
  - `Types.map` for map types
- Add supporting type definitions if needed (e.g., `EitherType`)
- Core encode/decode modules must serialize the schema representation of
  `hydra.core.model.Type`; this is separate from whether values of the new type are
  serializable.

---

### Step 2: Verify DSL Constructors

**File:** `overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Overlay/Haskell/Dsl/Phantoms.hs`

For term constructors, check that term-level constructors exist in the DSL:

```haskell
-- Example: Either constructors (already present)
left :: TypedTerm a -> TypedTerm (Either a b)
left (TypedTerm term) = TypedTerm $ Terms.left term

right :: TypedTerm b -> TypedTerm (Either a b)
right (TypedTerm term) = TypedTerm $ Terms.right term
```

Type-only changes can skip this step. If a term constructor is missing, add it
following existing patterns like `given` and `none` for `optional`.

---

### Step 2.5: Update Variants and the variant DSL helpers

#### 2.5.1: Update Hydra.Core.Reflect

**Source:** `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Reflect.hs` (module `hydra.core.reflect`)

**Generated:** `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Reflect.hs`

Add the new constructor to the source definitions.
During bootstrap you'll also need to manually patch the generated file.
Add two things:

1. **Add case to `termVariant` function:**
```haskell
termVariant :: Core.Term -> Variants.TermVariant
termVariant x = case x of
  Core.TermAnnotated _ -> Variants.TermVariantAnnotated
  Core.TermApplication _ -> Variants.TermVariantApplication
  Core.TermEither _ -> Variants.TermVariantEither  -- ← ADD THIS
  Core.TermFunction _ -> Variants.TermVariantFunction
  -- ...
```

2. **Add to `termVariants` list:**
```haskell
termVariants :: [Variants.TermVariant]
termVariants = [
  Variants.TermVariantAnnotated,
  Variants.TermVariantApplication,
  Variants.TermVariantEither,  -- ← ADD THIS (alphabetical order)
  Variants.TermVariantFunction,
  -- ...
]
```

Similarly, if adding a Type constructor, update `typeVariant` and `typeVariants`.

For a constructor added to the generated `hydra.core.variants.TypeVariant` enum,
bootstrap may also require temporary patches to these generated modules:

- `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Variants.hs`
- `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Dsl/Variants.hs`
- `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Encode/Variants.hs`
- `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Decode/Variants.hs`

These patches are only to break the circular dependency. A successful sync
should regenerate them from `Hydra.Sources.Kernel.Types.Variants`.

#### 2.5.2: Update the variant DSL helpers

**File:** `overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Overlay/Haskell/Dsl/Meta/Variants.hs`
(module `Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants`, a hand-written layer over the generated
`Hydra.Core.Dsl.Variants`)

Add the new case to the Haskell-enum-to-term converter:

```haskell
termVariant :: TermVariant -> TypedTerm TermVariant
termVariant v = injectUnit _TermVariant $ case v of
  TermVariantAnnotated -> _TermVariant_annotated
  TermVariantApplication -> _TermVariant_application
  TermVariantEither -> _TermVariant_either  -- ← ADD THIS
  TermVariantFunction -> _TermVariant_function
  -- ...
```

Per-constructor helpers such as `termVariantEither` are generated into `Hydra.Core.Dsl.Variants`
(re-exported by this module), so they need a bootstrap patch only, not a hand-written definition.

#### 2.5.3: Update Variant Enum Definitions (CRITICAL!)

**File:** `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Types/Variants.hs`

> **⚠️ CRITICAL:** You MUST add your new constructor to the TermVariant and TypeVariant enum definitions
> in the Variants module (module name `hydra.core.variants`).
> This is the source of the "No such field: X" error during code generation.

Add to the `TermVariant` enum (around line 70-91):
```haskell
def "TermVariant" $
  doc "The identifier of a term expression constructor" $
  enum [
    "annotated",
    "application",
    "either",      -- ← ADD THIS (alphabetical order)
    "function",
    -- ... rest of variants
  ]
```

Add to the `TypeVariant` enum (around line 99-118):
```haskell
def "TypeVariant" $
  doc "The identifier of a type constructor" $
  enum [
    "annotated",
    "application",
    "either",      -- ← ADD THIS (alphabetical order)
    "forall",
    "function",
    -- ... rest of variants
  ]
```

**Why this is necessary:** The `Variants` module uses these enums to map between Term/Type constructors
and their metadata. The enums are defined in the `hydra.core.variants` module
(in the source file
[`Hydra/Sources/Kernel/Types/Variants.hs`](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Types/Variants.hs)),
which provides metadata and reflection types that describe the structure of Hydra core types and terms.
Without adding your constructor here, code generation will fail with "No such field: X".

---

### Step 3: Add Type Inference

**File:** `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Inference.hs`

#### 3.1: Create Inference Function

> **⚠️ Variable Naming:** Avoid using variable names that clash with Prelude functions
> (`fst`, `snd`, `head`, `tail`, `map`, `filter`, etc.).
> The DSL code generates Haskell that imports Prelude, so these names will cause compilation errors.
> Use descriptive names like `pairFst`, `pairSnd`, `listHead`, etc.

```haskell
inferTypeOfEitherDef :: TypedTermDefinition (InferenceContext -> Prelude.Either Term Term -> Either Error InferenceResult)
inferTypeOfEitherDef = define "inferTypeOfEither" $
  doc "Infer the type of an either value" $
  "cx" ~> "e" ~>
  Eithers.either_
    ("l" ~>
      "r1" <<~ (ref inferTypeOfTermDef @@ var "cx" @@ var "l" @@ string "either left value") $
      "iterm" <~ Typing.inferenceResultTerm (var "r1") $
      "leftType" <~ Typing.inferenceResultType (var "r1") $
      "subst" <~ Typing.inferenceResultSubst (var "r1") $
      "rightType" <<~ ref freshVariableTypeDef $
      "eitherTerm" <~ (Core.termEither $ left $ var "iterm") $
      -- Add two type applications: left(x)⟨leftType⟩⟨rightType⟩
      "termWithLeftType" <~ (Core.termTypeApplication $ Core.typeApplicationTerm (var "eitherTerm") (var "leftType")) $
      "termWithBothTypes" <~ (Core.termTypeApplication $ Core.typeApplicationTerm (var "termWithLeftType") (var "rightType")) $
      "eitherType" <~ (Core.typeEither $ Core.eitherType (var "leftType") (var "rightType")) $
      ref yieldCheckedDef @@ var "termWithBothTypes" @@ var "eitherType" @@ var "subst")
    ("r" ~>
      -- Mirror logic for right values with type applications
      "r1" <<~ (ref inferTypeOfTermDef @@ var "cx" @@ var "r" @@ string "either right value") $
      "iterm" <~ Typing.inferenceResultTerm (var "r1") $
      "rightType" <~ Typing.inferenceResultType (var "r1") $
      "subst" <~ Typing.inferenceResultSubst (var "r1") $
      "leftType" <<~ ref freshVariableTypeDef $
      "eitherTerm" <~ (Core.termEither $ right $ var "iterm") $
      "termWithLeftType" <~ (Core.termTypeApplication $ Core.typeApplicationTerm (var "eitherTerm") (var "leftType")) $
      "termWithBothTypes" <~ (Core.termTypeApplication $ Core.typeApplicationTerm (var "termWithLeftType") (var "rightType")) $
      "eitherType" <~ (Core.typeEither $ Core.eitherType (var "leftType") (var "rightType")) $
      ref yieldCheckedDef @@ var "termWithBothTypes" @@ var "eitherType" @@ var "subst")
    (var "e")
```

#### 3.2: Add Case to Main Inference

In `inferTypeOfTermDef`, add:

```haskell
_Term_either>>: "e" ~> ref inferTypeOfEitherDef @@ var "cx" @@ var "e",
```

#### 3.3: Register in Module Exports

In the `definitions` list (around line 69), add:

```haskell
definitions = [
  el bindConstraintsDef,
  -- ...
  el inferTypeOfDef,
  el inferTypeOfEitherDef,        -- ← NEW (alphabetical order)
  el inferTypeOfEliminationDef,
  -- ...
]
```

#### 3.4: Add Imports

If using library functions:

```haskell
import qualified Hydra.Core.Dsl.Lib.Eithers as Eithers
```

---

### Step 3.5: Add Type Checking

**File:** `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Checking.hs`

Type checking reconstructs types from terms that already have type applications (added during inference).

```haskell
typeOfEitherDef :: TypedTermDefinition (TypeContext -> [Type] -> Prelude.Either Term Term -> Either Error Type)
typeOfEitherDef = define "typeOfEither" $
  doc "Reconstruct the type of an either value" $
  "tx" ~> "typeArgs" ~> "et" ~>
  -- Verify exactly 2 type arguments provided
  "checkLength" <~ (
    "n" <~ Lists.length (var "typeArgs") $
    Logic.ifElse (Equality.equal (var "n") (int32 2))
      (right unit)
      (Phantoms.left $ "either type requires 2 type arguments, got " ++ Literals.printInt32 (var "n"))) $
  Eithers.bind (var "checkLength") ("_" ~>
  Eithers.either_
    ("leftTerm" ~>
      Eithers.bind (ref typeOfDef @@ var "tx" @@ list [] @@ var "leftTerm") ("leftType" ~>
      Eithers.bind (ref checkTypeVariablesDef @@ var "tx" @@ var "leftType") ("_" ~>
      right $ Core.typeEither $ Core.eitherType (var "leftType")
        (Optionals.fromOptional (Core.typeVariable $ Core.name $ string "a") (Lists.at (int32 1) $ var "typeArgs")))))
    ("rightTerm" ~>
      Eithers.bind (ref typeOfDef @@ var "tx" @@ list [] @@ var "rightTerm") ("rightType" ~>
      Eithers.bind (ref checkTypeVariablesDef @@ var "tx" @@ var "rightType") ("_" ~>
      right $ Core.typeEither $ Core.eitherType
        (Optionals.fromOptional (Core.typeVariable $ Core.name $ string "a") (Lists.at (int32 0) $ var "typeArgs")) (var "rightType"))))
    (var "et"))
```

Add case to main checking function and register in `definitions` list, similar to inference.

---

### Step 4: Update Rewriting Functions

**File:** `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Rewriting.hs`

> **⚠️ Critical Distinction:** Use library elimination functions (`Eithers.either_`) for Haskell's
> **built-in** types like `Prelude.Either`, `Prelude.Maybe`, etc.
> The DSL `cases` construct only works on Hydra union types
> (union types defined with the `union` combinator in Core.hs),
> not Haskell's native algebraic data types.

> **⚠️ Important:** This file contains multiple rewriting functions with different characteristics
> (pure vs monadic, with/without context, with/without accumulator).
> Add your constructor case to **all of them**, following the existing patterns.

**Key functions to update:**
- `rewriteTermDef` - Pure rewriting
- `rewriteTermMDef` - Monadic rewriting
- `rewriteTermWithContextDef` / `rewriteTermWithContextMDef` - Context-passing variants
- `rewriteAndFoldTermDef` / `rewriteAndFoldTermMDef` - Accumulator variants
- `subtermsDef` - Subterm extraction

**Example (pure rewriting):**

```haskell
-- In rewriteTermDef
_Term_either>>: "e" ~> Core.termEither $ Eithers.either_
  ("l" ~> left $ var "recurse" @@ var "l")
  ("r" ~> right $ var "recurse" @@ var "r")
  (var "e"),
```

**Example (monadic with accumulator):**

```haskell
-- In rewriteAndFoldTermMDef
_Term_either>>: "e" ~> Eithers.either_
  ("l" ~>
    "rl" <<~ var "recurse" @@ var "val0" @@ var "l" $
    produce $ pair (first $ var "rl") (Core.termEither $ left $ second $ var "rl"))
  ("r" ~>
    "rr" <<~ var "recurse" @@ var "val0" @@ var "r" $
    produce $ pair (first $ var "rr") (Core.termEither $ right $ second $ var "rr"))
  (var "e"),
```

**Add import:**

```haskell
import qualified Hydra.Core.Dsl.Lib.Eithers as Eithers
```

**Verification:** Check your constructor appears in the file:
```bash
grep "_Term_either" packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Rewriting.hs
```

---

### Step 5: Update Other Term Traversals

Find other files that pattern match on Term constructors. Replace `Either` with your constructor name:

```bash
# Find files that might need updates
grep -l "TermApplication\|TermLet\|TermList" packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/*.hs

# After adding, verify your constructor is handled everywhere
grep -c "TermEither" packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/*.hs
```

Common files to update:

#### 5.1: `Hydra/Sources/Kernel/Terms/Extract/Core.hs`

```haskell
_Term_either>>: "et" ~> Eithers.either_
  ("l" ~> Eithers.map (unaryFunction left) (var "leftFun" @@ var "l"))
  ("r" ~> Eithers.map (unaryFunction right) (var "rightFun" @@ var "r"))
  (var "et")
```

Add import: `import qualified Hydra.Core.Dsl.Lib.Eithers as Eithers`

#### 5.2: Other traversal files

Check other term traversal files that may need updates:
- `Hydra/Sources/Kernel/Terms/Encoding.hs`
- `Hydra/Sources/Kernel/Terms/Decoding.hs`
- `Hydra/Sources/Kernel/Terms/Print/Core.hs`

Follow the same pattern: use library elimination functions for Haskell built-in types.

---

### Step 6: Register Library Functions

**File:** `overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Overlay/Haskell/Libraries.hs` (#473)

If using library functions, ensure they're registered:

```haskell
standardLibraries :: [Library]
standardLibraries = [
  hydraLibChars,
  hydraLibEithers,  -- ← Verify this is included
  hydraLibEquality,
  hydraLibEithers,
  -- ...
]
```

---

### Step 7: Initial Build

```bash
stack build
```

For the current Haskell distribution sync path, prefer running from the worktree root:

```bash
ulimit -n 4096; heads/haskell/bin/sync-haskell.sh --local-host --no-tests
```

The higher file-descriptor limit avoids `resource exhausted (Too many open files)`
failures during JSON export on systems with a low default limit.

**Expected Result:** Build succeeds (source files compile correctly)

**If build fails:** Fix syntax/type errors before proceeding

---

### Step 8: Solve Bootstrap Problem

This is the most involved step. You must manually patch generated files that reference the new constructors.

#### 8.1: Patch `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Inference.hs`

Add the inference function. Translate from the DSL source to plain Haskell:

```haskell
-- Around line 570
inferTypeOfEither :: (Typing_.InferenceContext -> Graph.Graph -> Either Core.Term Core.Term -> Either Errors.Error Typing_.InferenceResult)
inferTypeOfEither cx e = ((\x -> case x of
    Left l -> (Eithers.bind (inferTypeOfTerm cx l "either left value") (\r1 ->
      let leftType = (Typing_.inferenceResultType r1)
      in (Eithers.bind freshVariableType (\rightType -> Right (Typing_.InferenceResult {
        Typing_.inferenceResultTerm = (Core.TermEither (Left l)),
        Typing_.inferenceResultType = (Core.TypeEither (Core.EitherType {
          Core.eitherTypeLeft = leftType,
          Core.eitherTypeRight = rightType})),
        Typing_.inferenceResultSubst = (Typing_.inferenceResultSubst r1)})))))
    Right r -> (Eithers.bind (inferTypeOfTerm cx r "either right value") (\r1 ->
      let rightType = (Typing_.inferenceResultType r1)
      in (Eithers.bind freshVariableType (\leftType -> Right (Typing_.InferenceResult {
        Typing_.inferenceResultTerm = (Core.TermEither (Right r)),
        Typing_.inferenceResultType = (Core.TypeEither (Core.EitherType {
          Core.eitherTypeLeft = leftType,
          Core.eitherTypeRight = rightType})),
        Typing_.inferenceResultSubst = (Typing_.inferenceResultSubst r1)})))))) e)
```

Add case to `inferTypeOfTerm` (around line 734):

```haskell
Core.TermEither v1 -> (inferTypeOfEither cx v1)
```

> **Note:** The inference function shown above is simplified.
> The actual implementation should include type applications as shown in Step 3.

#### 8.2: Patch `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Checking.hs`

Similarly, add the type checking function. This requires exact type arguments:

```haskell
typeOfEither :: (Typing_.InferenceContext -> Graph.Graph -> [Core.Type] -> Either Core.Term Core.Term -> Either Errors.Error (Core.Type, Typing_.InferenceContext))
typeOfEither tx typeArgs et = -- Implementation similar to Checking.hs source
```

Add case to main type checking function and follow similar patterns to inference.

#### 8.3: Patch `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Haskell/Coder.hs`

Add type encoding in `encodeType` function (after `Core.TypeApplication`, before `Core.TypeFunction`):

```haskell
Core.TypeEither v1 ->
  let left = (Core.eitherTypeLeft v1)
      right = (Core.eitherTypeRight v1)
  in (Eithers.map Utils.toTypeApplication (Eithers.sequence [
    Right (Ast.TypeVariable (Utils.rawName "Either")),
    encode left,
    (encode right)]))
```

> **Note:** Term encoding (`encodeTerm`) may already be present if the constructor was partially implemented before.

#### 8.4: Verify `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Core.hs`

Check that the generated Core has your constructor:

```bash
grep "TermEither" dist/haskell/hydra-kernel/src/main/haskell/Hydra/Core.hs
```

Should see something like:
```haskell
data Term =
  TermAnnotated AnnotatedTerm |
  TermApplication Application |
  TermEither (Either Term Term) |  -- ← Should be present
  -- ...
```

#### 8.5: Record the seed stamp

`bin/sync.sh` checks each `dist/haskell/<pkg>` against a content hash of `dist/json/<pkg>` before it builds
the host (#672, #825).
If the hash differs, which it does once Step 7 has rewritten `dist/json`, the sync reseeds that package
through the published Java host.
The published host predates your change, so the reseed throws away every patch from this step and emits
the old shape again.
After patching, record the stamp so the sync builds the patched tree instead:

```bash
python3 bin/lib/check-haskell-seed.py record . hydra-kernel
python3 bin/lib/check-haskell-seed.py stale . $(python3 bin/lib/hydra-packages.py list)  # prints nothing
```

Record it again if you rerun anything that rewrites `dist/json/hydra-kernel` before the sync.
The sync's own regeneration refreshes the stamp afterwards.

---

### Step 9: Rebuild

```bash
stack build
```

**Expected Result:** Build succeeds with manually patched files

**If build fails:** Check error messages carefully --
they usually indicate which generated file needs additional patching

---

### Step 10: Run Code Generation

```bash
stack runghc tmp_write_haskell.hs
```

For the current generated JSON-to-Haskell pipeline, the sync command in Step 7
performs the JSON export, JSON kernel verification, and Haskell regeneration.

**Expected Result:**
- Process completes with only warnings (no errors)
- Outputs key/value pairs at the end
- All files in `dist/haskell/hydra-kernel/src/main/haskell/` are regenerated

**If code generation fails:**
- Error messages indicate which file/function needs patching
- Most common: missing encoder/decoder functions in Coder.hs

**Verification:**

```bash
# Check that generated files have your constructor
grep -c "TermEither" dist/haskell/hydra-kernel/src/main/haskell/Hydra/Inference.hs
# Should return a non-zero count
```

---

### Step 11: Final Verification

```bash
stack build
```

**Expected Result:** Clean build with all newly generated files

**Success Indicators:**
- No compilation errors
- Build completes successfully
- Generated files compile correctly

---

### Step 11.5: Update Language Support (Optional)

If you want target languages (Python, Java, Scala, etc.) to support the new constructor,
update their language definitions and regenerate code.
Fixed `termVariants` and `typeVariants` sets in language modules are also the
place to explicitly reject a new constructor by omission.

#### 11.5.1: Update Python Language Definition

**File:** `packages/hydra-python/src/main/python/hydra/sources/python/language.py`

This is host-native Python DSL source (authoritative; the former Haskell copy was
removed in #346). Add the new term variant to the supported features:

```python
# Around line 58-80
field("termVariants",
    Sets.from_list(list_([
        Variants.term_variant_annotated,
        Variants.term_variant_application,
        Variants.term_variant_either,  # <- ADD THIS
        Variants.term_variant_cases,
        Variants.term_variant_lambda,
        # ...
    ])),
),
```

Add the type variant if you added a new type constructor:

```python
field("typeVariants",
    Sets.from_list(list_([
        Variants.type_variant_annotated,
        Variants.type_variant_application,
        Variants.type_variant_either,  # <- ADD THIS
        Variants.type_variant_effect,
        # ...
    ])),
),
```

#### 11.5.2: Regenerate Python Code

From the worktree root:

```bash
bin/sync-python.sh
```

Or use the REPL:
```haskell
stack exec ghci
> :l debug/WritePython.hs
> writePython "../dist/python/hydra-kernel/src/main/python" kernelModules Nothing
```

This regenerates:
- `dist/python/hydra-kernel/src/main/python/hydra/core/model.py` (adds `TermEither` constructor)
- `dist/python/hydra-kernel/src/main/python/hydra/core/variants.py` (adds variant enums and type classes)
- `dist/python/hydra-kernel/src/main/python/hydra/core/util.py` (adds utility types)
- All other Hydra kernel modules in Python

#### 11.5.3: Update Other Languages

Follow similar patterns for Java, Scala, etc.:

- **Java:** Update `Hydra/Sources/Java/Language.hs`, regenerate with `WriteJava.hs`
- **Scala:** Update `Hydra/Sources/Scala/Language.hs`, regenerate with `WriteScala.hs`

Each language coder needs to know how to encode/decode the new types in the target language.

#### 11.5.4: Verify Generated Code

```bash
# Python (run from the worktree root, dist paths are relative)
python3 -m py_compile dist/python/hydra-kernel/src/main/python/hydra/core/model.py
python3 -m py_compile dist/python/hydra-kernel/src/main/python/hydra/core/variants.py
python3 -m py_compile dist/python/hydra-kernel/src/main/python/hydra/core/util.py

# Java (from heads/java)
(cd heads/java && ./gradlew :hydra-java:compileJava)

# Scala (if applicable)
cd packages/hydra-scala
sbt compile
```

**Note:** Target language support is optional but recommended if those languages are actively used in your project.

---

### Step 12: Add tests

After verifying that the build succeeds, add thorough test coverage for both type inference and type checking.

#### 12.1: Type Checking Tests

**Files:** `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Test/Checking/*.hs`, plus the matching
`.hydra` files under `packages/hydra-kernel/src/main/hydra/hydra/core/test/checking/`
(regenerate those with `heads/haskell/bin/print-hydra-sources.sh`; the checks run via `TestSuiteSpec.hs`).

Add test cases in the "Type checking" describe block. Use helper functions for cleaner syntax:

```haskell
-- Helper functions (already defined in the file)
tyapps :: TypedTerm a -> [Type] -> TypedTerm b          -- Multiple type applications
tylams :: [Name] -> TypedTerm a -> TypedTerm b          -- Multiple type abstractions
forAll :: Name -> Type -> Type                   -- Polymorphic type quantification
```

**Test Categories:**

1. **Basic values** (isolated Either terms are polymorphic):
```haskell
expectTermWithType "left int"
  (left $ int32 42)
  (tylam "t0" $ tyapps (left $ int32 42) [Types.int32, Types.var "t0"])
  (Types.forAll "t0" $ Types.either_ Types.int32 (Types.var "t0"))
```

2. **Polymorphic in lambdas**:
```haskell
expectTermWithType "lambda returning left"
  (lam "x" $ left $ var "x")
  (tylams ["t0", "t1"] $ lam "x" $ tyapps (left $ var "x") [Types.var "t0", Types.var "t1"])
  (Types.forAll "t0" $ Types.forAll "t1" $
    Types.fun (Types.var "t0") (Types.either_ (Types.var "t0") (Types.var "t1")))
```

3. **Concrete context** (type resolved by context):
```haskell
expectTermWithType "tuple with left"
  (tuple [Types.string, Types.either_ Types.int32 Types.boolean]
         [str "hello", left $ int32 42])
  (tuple [Types.string, Types.either_ Types.int32 Types.boolean]
         [str "hello", tyapps (left $ int32 42) [Types.int32, Types.boolean]])
  (Types.tuple [Types.string, Types.either_ Types.int32 Types.boolean])
```

4. **Nested and complex types**:
```haskell
expectTermWithType "nested eithers"
  (left $ right $ int32 42)
  (tylam "t0" $ tyapps (left $ tyapps (right $ int32 42) [Types.string, Types.int32])
    [Types.either_ Types.string Types.int32, Types.var "t0"])
  (Types.forAll "t0" $
    Types.either_ (Types.either_ Types.string Types.int32) (Types.var "t0"))
```

**Key Testing Principles:**

- **Type applications are required**: Either terms need TWO type applications: `left(x)⟨leftType⟩⟨rightType⟩`
- **Isolated values are polymorphic**: Like `nothing`, standalone Either values have polymorphic types
- **Use `tyapps` helper**: Cleaner than nested `tyapp (tyapp ...)`  calls
- **Context resolves types**: When used in typed contexts (tuples, records), polymorphism is resolved

#### 12.2: Type Inference Tests

**Files:** `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Test/Inference/*.hs`, plus the matching
`.hydra` files under `packages/hydra-kernel/src/main/hydra/hydra/core/test/inference/`.

Add inference test cases following the same patterns.
Inference tests verify that types are correctly inferred without explicit type annotations.

#### 12.3: Run Tests

```bash
# Run checking tests specifically
ulimit -n 4096; stack test --test-arguments "--match 'Type checking'"

# Run inference tests specifically
ulimit -n 4096; stack test --test-arguments "--match 'Type inference'"

# Run all tests
ulimit -n 4096; stack test
```

**Expected Result:** All tests pass (e.g., 2278 examples, 0 failures)

### Step 13: Ship a JSON migration

A change to a kernel type's representation that makes the previous release's module JSON decode differently
(or not at all) is a **breaking kernel change**.
Every breaking kernel change ships, in the same release, a JSON-to-JSON migration from the old representation to the new,
so that projects can move their `.hydra` sources and module JSON with
[`hydra-migrate`](../../overlay/python/hydra-build/src/main/python/hydra/build/overlay/python/migrate/README.md).

1. Add the migration to `migrations.py` in that directory, identified by (from-version, to-version, change).
   Migrations compose in order; keep each one small and named for the change.
2. Add a fixture under `fixtures/<from>-to-<to>/` that exercises the changed shape, and regenerate `fixtures/expected/`.
3. Run `check_fixtures.py`: each fixture's migrated module must equal the module the new version parses from the
   migrated text (print, reparse, compare).
4. List the migration in the release notes and the version's migration guide.

Migrations are Python for now; the target is Hydra code (JSON to JSON), so that every host gets them
and the build can migrate committed JSON before decoding it with an older published host.

---

## Common Pitfalls

| Error | Cause | Solution |
|-------|-------|----------|
| `No such field: pair` during code generation | Missing from TermVariant/TypeVariant enums in the Variants module | **CRITICAL:** Add to `TermVariant` and `TypeVariant` enum definitions in `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Types/Variants.hs` |
| `Variable not in scope: fst` compilation error | Variable name clashes with Prelude function | Use descriptive names: `pairFst`, `pairSnd`, not `fst`, `snd` |
| `No such field: either` | Term union missing the constructor in Core schema | Add to `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Types/Core.hs` |
| `Variable not bound to type: hydra.core.inference.inferTypeOfX` | Function not registered in module exports | Add `toDefinition inferTypeOfXDef` to `definitions` list |
| Using `cases _Either` on built-in types | Confusion between Hydra unions and Haskell types | Use library functions (`Eithers.either_`) for Haskell built-ins |
| `unexpected type: either<...>` in codegen | Coder doesn't know how to encode the type | Manually patch `Hydra/Haskell/Coder.hs` |
| Type signature mismatch | Using wrong bind operations | Use `Eithers.bind` for Either binds, `<~` for pure lets |
| Missing rewrite function cases | Forgot to add to all rewriting variants | Search for `_Term_maybe` in `Rewriting.hs` to find all functions needing updates |
| Variants not updated | Missing from `Hydra.Core.Reflect` or `Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants` | Add to `termVariant` function, `termVariants` list, and DSL helpers |
| Language support missing | Constructor not in language definition | Add to `termVariants` in `Hydra/Sources/Python/Language.hs` (or other language) and regenerate |
| `typeVariantX` not in scope during bootstrap | Generated variant enum/DSL files do not yet include the new `TypeVariant` case | Temporarily patch `Hydra/Core/Variants.hs`, `Hydra/Core/Dsl/Variants.hs`, `Hydra/Core/Encode/Variants.hs`, and `Hydra/Core/Decode/Variants.hs`, then rerun sync |
| `resource exhausted (Too many open files)` during JSON export or test source discovery | Process file descriptor limit is too low | Run sync/tests with `ulimit -n 4096` |
| Confusing core schema serialization with value serialization | Core encode/decode must handle the new `hydra.core.model.Type` case even if values of that type are not serializable | Update `Hydra.Core.Encode.Model`/`Hydra.Core.Decode.Model` through generation, and separately update serializability predicates to reject unsupported value types |

---

## Tips for Success

1. **Work incrementally** - Build after each major step to catch errors early

2. **Use existing patterns** - Study how `Maybe` is handled throughout the codebase

3. **Strategic grepping** - Find all places needing updates (replace with your constructor):
   ```bash
   # Find files handling term constructors
   grep -r "TermApplication\|TermLet" packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/

   # After adding, verify your constructor is everywhere it should be
   grep -r "TermEither" packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/
   ```

4. **Understand the distinction:**
   - **Hydra union types** (defined with `union` combinator in DSL) → use `cases`
   - **Haskell built-in types** (like `Prelude.Either`, `Prelude.Maybe`) →
     use library functions (`Eithers.either_`, `Optionals.cases`)

5. **Don't skip bootstrap patching** - Manual patching is necessary to break the circular dependency

6. **Check the right grammar branch** - Type-only changes do not need term
   inference/checking; term-only changes do not need type traversal cases.

7. **Follow alphabetical order** - Makes code easier to navigate and maintain

8. **Check all rewrite functions** - The `Rewriting.hs` file has multiple variants
   (pure/monadic, with/without context, with/without accumulator).
   Search the file for existing constructors like `_Term_maybe`
   to see all the places you need to add your constructor.

9. **Update variants metadata** - `hydra.core.variants`, `hydra.core.reflect`, and
   `Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants` need updates
   for language support and introspection

10. **Test target languages** - If you regenerate Python/Java/Scala, verify the generated code compiles

---

## File Modification Checklist

### Core Source Files

- [ ] `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Types/Core.hs`
  - [ ] Add to `Type` and/or `Term` union
  - [ ] Add supporting type definitions

- [ ] `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Types/Variants.hs` (**CRITICAL!**)
  - [ ] Add to `TermVariant` and/or `TypeVariant` enum definition

- [ ] `overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Overlay/Haskell/Dsl/Meta/Variants.hs`
  - [ ] Add variant pattern-match case and helper function

- [ ] `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Inference.hs`
  - [ ] For term constructors, create `inferTypeOfXDef`, add the case, and register it

- [ ] `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Checking.hs`
  - [ ] For term constructors, create `typeOfXDef`, add the case, and register it

- [ ] `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Rewriting.hs`
  - [ ] Add term traversal cases and `subtermsDef` for term constructors
  - [ ] Add type traversal cases and `subtypesDef` for type constructors

- [ ] `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Reflect.hs`
  - [ ] Map the new core constructor to its `TermVariant` or `TypeVariant`
  - [ ] Add the new variant to the complete variant list

- [ ] `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Print/Core.hs`
  - [ ] Add display logic for the new constructor

- [ ] `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Print/Variants.hs`
  - [ ] Add display logic for the new variant metadata

- [ ] `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Unification.hs`
  - [ ] Add unification and type-join behavior for type constructors

- [ ] `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Validate/Core.hs`
  - [ ] Traverse child types or terms
  - [ ] Add any constructor-specific validation rules

- [ ] `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Predicates.hs`
  - [ ] Update serializability predicates if the new type affects value serialization

- [ ] `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Encoding.hs`
  - [ ] Traverse or reject the new type in encoder helper functions

- [ ] `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Decoding.hs`
  - [ ] Traverse or reject the new type in decoder helper functions

### Source Files (Sometimes Modified)

- [ ] `overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Overlay/Haskell/Dsl/Phantoms.hs` - Add DSL constructors
      if missing (#473)
- [ ] `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Extract/Core.hs` - Add extraction logic
- [ ] `overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Overlay/Haskell/Libraries.hs` - Register library functions (#473)

### Generated Files (Bootstrap Patches)

- [ ] `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Variants.hs`
  - [ ] Add case to `termVariant` function
  - [ ] Add to `termVariants` list
  - [ ] Add case to `typeVariant` function (if applicable)
  - [ ] Add to `typeVariants` list (if applicable)

- [ ] `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Dsl/Variants.hs`
  - [ ] Add generated DSL injection for the new `TermVariant` or `TypeVariant`

- [ ] `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Encode/Variants.hs`
  - [ ] Add generated encoder case for the new variant enum

- [ ] `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Decode/Variants.hs`
  - [ ] Add generated decoder case for the new variant enum

- [ ] `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Inference.hs`
  - [ ] Add inference function implementation (with type applications)
  - [ ] Add case to main inference function

- [ ] `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Checking.hs`
  - [ ] Add type checking function implementation
  - [ ] Add case to main checking function

- [ ] `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Haskell/Coder.hs`
  - [ ] Add `encodeType` case for new Type constructor
  - [ ] Add `encodeTerm` case for new Term constructor (if needed)

- [ ] `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Core.hs` - Verify constructors present

### Language Support Files (Optional)

- [ ] `packages/hydra-python/src/main/python/hydra/sources/python/language.py`
  - [ ] Add to `termVariants` list
  - [ ] Add to `typeVariants` list (if applicable)

- [ ] Regenerate Python code
  - [ ] Run `bin/sync-python.sh` from the worktree root
  - [ ] Verify `dist/python/hydra-kernel/src/main/python/hydra/core/model.py`
  - [ ] Verify `dist/python/hydra-kernel/src/main/python/hydra/core/variants.py`
  - [ ] Verify `dist/python/hydra-kernel/src/main/python/hydra/core/util.py`
  - [ ] Compile Python modules

- [ ] Java (if needed)
  - [ ] Update `Hydra/Sources/Java/Language.hs`
  - [ ] Regenerate Java code

- [ ] Scala (if needed)
  - [ ] Update `Hydra/Sources/Scala/Language.hs`
  - [ ] Regenerate Scala code

### Test Files (Always Modified)

- [ ] `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Test/Checking/*.hs` (and the `.hydra` twin)
  - [ ] Add basic value tests (polymorphic cases)
  - [ ] Add lambda/function tests
  - [ ] Add concrete context tests (tuples, lists, records)
  - [ ] Add nested/complex type tests
  - [ ] Use `tyapps` helper for clean syntax

- [ ] `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Test/Inference/*.hs` (and the `.hydra` twin)
  - [ ] Add corresponding inference tests

### Build and Test Checkpoints

- [ ] Initial build succeeds (after source changes)
- [ ] Build succeeds with bootstrap patches
- [ ] Code generation completes successfully
- [ ] Final build succeeds with regenerated files
- [ ] All tests pass with coverage of the new behavior

---

## Example: Either Type Implementation

See commit history for the complete implementation of Either type support, which follows all steps in this guide.

**Key files modified:**
- Core schema: Added `either` to Term and Type unions
- Inference: Added `inferTypeOfEither` with type applications for polymorphic support
- Checking: Added `typeOfEither` requiring exactly 2 type arguments
- Rewriting: Used `Eithers.either_` for elimination
- Bootstrap patches: Manually updated Inference.hs and Coder.hs
- Tests: Added comprehensive test coverage (the checking and inference test modules)
- Result: Clean code generation, successful build, all 2278+ tests passing

---

---

## Adding Fields to Existing Record Types

This section documents the process of adding a new field to an existing record type in Hydra Core.
The walked-through example uses `InferenceContext`
(`packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Types/Typing.hs`), the state record
threaded through type inference. As of this writing it has two fields, `freshTypeVariableCount` and
`trace`; the walkthrough adds an illustrative third field, `letDepth : int32`, that does not really
exist — substitute the field and type you actually need.

`InferenceContext` is the successor to an earlier `TypeContext` record that carried `types`,
`metadata`, `typeVariables`, and `lambdaVariables` in addition to an inference context. Those four
fields were unified into `Graph` in the 0.14 rework (#192); `InferenceContext` is not a
reconstruction of the old six-field record, just a faithful current example of the same kind of change.

For renaming an existing field rather than adding one,
see [Renaming a field in an existing record type](#renaming-a-field-in-an-existing-record-type) below.

### Overview

Adding a field to an existing record type requires updates to:
1. **Type definition** - The schema definition of the record
2. **Generated DSL module** - Regenerate; do not hand-edit
3. **DSL source files** - All places that construct or access the record
4. **Full sync + tests** - Regenerate every downstream target and verify

**The constructor, accessors, and "with" helpers are auto-generated from the type definition** —
`Hydra.Core.Dsl.Typing` (like every `Hydra.Core.Dsl.*` module) carries a "Do not edit" header and is produced
by `sync-haskell.sh` from the type definition in `Types/Typing.hs`. There is no hand-written DSL
helper module to edit; adding a field to the type definition and regenerating is what produces the
new constructor parameter and the new `inferenceContext<Field>` / `inferenceContextWith<Field>`
functions. The only source-level work is fixing call sites whose arity or behavior the new field
changes.

### Step-by-Step Guide

#### Step 1: Update the Type Definition

**File:** `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Types/Typing.hs`

Add the new field to the record definition:

```haskell
inferenceContext :: TypeDefinition
inferenceContext = define "InferenceContext" $
  doc ("State threaded through type inference: the fresh type variable counter,"
    ++ " the current subterm-path trace, and the current let-nesting depth.") $
  T.record [
    "freshTypeVariableCount">:
      doc "Counter used to generate distinct fresh type variables during inference"
      T.int32,
    "trace">:
      doc ("The current subterm-path trace, accumulated backwards (head = most-recently-pushed step,"
        ++ " corresponding to the deepest point in the descent). At the moment an inference error is"
        ++ " constructed, the list is reversed and wrapped into a SubtermPath (root-to-leaf order)"
        ++ " and stamped onto the error.") $
      T.list Paths.subtermStep,
    "letDepth">:                                    -- <- NEW FIELD (illustrative)
      doc "The current let-binding nesting depth" $
      T.int32]
```

#### Step 2: Regenerate — do not hand-write the DSL module

Run the Haskell sync (Step 1 only needs the Haskell side to update `Hydra.Core.Dsl.Typing`; a full
cross-host sync comes in Step 4):

```bash
ulimit -n 4096; heads/haskell/bin/sync-haskell.sh --local-host --no-tests
```

This regenerates `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Dsl/Typing.hs`. The generated
`inferenceContext` constructor now takes an extra argument, and two new functions appear:
`inferenceContextLetDepth` (accessor) and `inferenceContextWithLetDepth` (with-helper) — following
the same naming pattern as the existing `inferenceContextFreshTypeVariableCount` /
`inferenceContextWithFreshTypeVariableCount` and `inferenceContextTrace` / `inferenceContextWithTrace`.
**Do not hand-edit `Hydra.Core.Dsl.Typing` (or any `Hydra.Core.Dsl.*` module)** — it carries a "Do not edit"
generated-file header, and any manual fix is overwritten (and silently diverges from source) on the
next sync.

#### Step 3: Fix the call sites the new arity breaks

The type checker finds every call site for you: rebuild and follow the arity/type errors.

```bash
grep -r "Typing.inferenceContext " packages/hydra-kernel/src/main/haskell/Hydra/Sources/
```

**Real call sites today** (both will need a value for the new field):
- `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Lexical.hs` (~L205-208) —
  `emptyInferenceContext`, the only direct construction site:
  ```haskell
  emptyInferenceContext :: TypedTermDefinition InferenceContext
  emptyInferenceContext = define "emptyInferenceContext" $
    doc "An empty inference context; fresh-variable counter at zero, empty trace, zero let depth." $
    Typing.inferenceContext (MetaLiterals.int32 0) (list ([] :: [TypedTerm SubtermStep]))
      (MetaLiterals.int32 0)  -- <- NEW (letDepth = 0)
  ```
- `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Names.hs` (~L200-207) —
  `freshName`, which reads and rewrites the fresh-variable counter via the generated accessor/with-
  helper (unaffected by an unrelated new field, but is the pattern to follow for any function that
  needs to read or update `letDepth`):
  ```haskell
  freshName :: TypedTermDefinition (InferenceContext -> (Name, InferenceContext))
  freshName = define "freshName" $
    doc "Generate a fresh type variable name, threading InferenceContext" $
    "cx" ~>
    "count" <~ Typing.inferenceContextFreshTypeVariableCount (var "cx") $
    pair
      (normalTypeVariable @@ var "count")
      (Typing.inferenceContextWithFreshTypeVariableCount (var "cx") (Math.add (var "count") (int32 1)))
  ```
  A function that needs to increment `letDepth` on entering a `let` would read it with
  `Typing.inferenceContextLetDepth` and update it with `Typing.inferenceContextWithLetDepth`, the
  same shape as the fresh-variable-counter threading above.

Any other function pattern-matching on `InferenceContext`'s record shape, or calling
`Typing.inferenceContext` positionally, needs the same treatment: add the new argument (construction
sites) or thread the new accessor/with-helper (sites that only touched existing fields don't need
to change unless they reconstruct the whole record).

#### Step 4: Full sync and test

```bash
# Full cross-host sync (regenerates every target from the updated type definition)
bin/sync.sh --hosts all --targets all

# Haskell kernel tests must pass first
ulimit -n 4096; stack test
```

Haskell must go green before syncing/testing downstream hosts — see
[Hard rule 2](../../CLAUDE.md#hard-rules) in the project root guide.

### Common Pitfalls

| Error | Cause | Solution |
|-------|-------|----------|
| Type/arity mismatch calling the constructor | A construction site wasn't updated | Fix every direct `Typing.inferenceContext` call (Step 3) |
| Hand edit to `Hydra.Core.Dsl.Typing` "disappears" | The file is generated | Add the field in Step 1 and regenerate (Step 2) instead |
| `No such field: xyz` at the type-definition level | Field missing from `T.record [...]` | Add the field in `Types/Typing.hs` |
| A function silently keeps stale field data | Record reconstructed positionally, not via a "with" helper | Prefer `inferenceContextWith<Field>` over reconstructing the record |

### Key Differences from Adding New Constructors

| Aspect | Adding New Constructor | Adding Record Field |
|--------|----------------------|---------------------|
| Bootstrap problem | Main challenge | Not a significant issue |
| DSL module | Usually not needed | Regenerated from the type def — never hand-edited |
| Generated file patches | Required before regeneration | Not needed; regeneration alone suffices |
| Number of files affected | Many (all traversals) | Fewer (just the record's construction/access sites) |

### File Modification Checklist for Record Fields

#### Source Files
- [ ] Type definition file (e.g., `Hydra/Sources/Kernel/Types/Typing.hs`)
  - [ ] Add field to the `T.record [...]` list

- [ ] DSL source files that construct or access the record
  - [ ] Find with: `grep -r "Typing.inferenceContext" packages/hydra-kernel/src/main/haskell/Hydra/Sources/`
  - [ ] Update each construction site (new positional argument)
  - [ ] Update any site that needs to read/write the new field via the generated accessor/with-helper

#### Generated Files
- [ ] Do NOT hand-edit `Hydra.Core.Dsl.Typing` (or any `Hydra.Core.Dsl.*` module) — regenerate instead (Step 2)
- [ ] Confirm the regenerated constructor/accessor/with-helper names match the pattern
  `<record><Field>` / `<record>With<Field>`

#### Build Checkpoints
- [ ] `sync-haskell.sh` regenerates `Hydra.Core.Dsl.Typing` with the new field
- [ ] `stack build` / `stack test` pass with all call sites updated
- [ ] Full `bin/sync.sh --hosts all --targets all` succeeds
- [ ] All tests pass

---

## Further Reading

- [Concepts](https://github.com/CategoricalData/hydra/wiki/Concepts) - Core Hydra concepts and type system
- [Testing](https://github.com/CategoricalData/hydra/wiki/Testing) - Hydra-kernel test suite architecture
- [Hydra Developers](https://github.com/CategoricalData/hydra/wiki/Developers) - Source code organization
- [Main README](https://github.com/CategoricalData/hydra) - Project overview

---

## Renaming a field in an existing record type

Renaming a record field is mechanically similar to adding one,
but the cascade reaches further: every site that *names* the field has to flip
in lock-step, including auto-generated artifacts that won't compile until they
also flip. Working examples in this repo:

- **`TypeScheme.type` → `TypeScheme.body`** — small record, ~50 callsites,
  landed in one pass (commit `8d5ee350a`).
- **`Binding.type`, `TermDefinition.type`, `TypeDefinition.type`, `Primitive.type` →
  `*.typeScheme`** — four deeply-used records, ~550 files touched. Landed in
  commits `fca9924ee` (lisp+scala bootstrap fixes for the prior rename) and
  `a247a8087` (the four-field rename itself).

The procedure below is what the four-field rename actually required.
For a smaller-scope rename, several of the bootstrap-patch steps can be
elided — but the order is the same.

### The references that need to flip

Every reference is one of these categories. Inventory before starting; finding
one mid-build is much harder than finding it up front.

1. **Schema definition.** The DSL field name string in
   `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Types/<Module>.hs`.
   Together with the corresponding `.hydra` file under `packages/hydra-kernel/src/main/hydra/`, which is what Phase 1
   actually reads, this is the source of truth and should change first. Until the DSL copies are deleted, edit both
   and keep them equal (see [Textual sources](../build-system.md#textual-hydra-sources)).
   Regenerate the `.hydra` text from the DSL with `heads/haskell/bin/print-hydra-sources.sh <module-name>`
   rather than hand-editing it.

2. **Generated accessors and field-name constants.** Per-record helpers in
   `dist/haskell/hydra-kernel/src/main/haskell/Hydra/Dsl/<Module>.hs`:
   - `<record><Field>` (accessor), `_<Record>_<field>` (Hydra Name constant),
     `<record>With<Field>` (setter).
   These read from / project the renamed field. They will be regenerated by
   sync, but they have to compile first to get there. Patch the function names
   in the host `.hs` files **and the `Core.Name "..."` literal inside each
   function body**: an accessor named `bindingTypeScheme` whose body still
   says `Core.Name "type"` is a half-rename that produces a deterministic
   unification error during the next sync's inference pass.

3. **Generated data definitions in dist.** The host `data` declaration of the
   record (`dist/haskell/hydra-kernel/src/main/haskell/Hydra/{Core,Packaging,Graph}.hs`)
   has the field label that source-side accessors compile against. Patch the
   field labels and any default-derived `Show`/`Eq` references.

4. **Generated wire-format encoders/decoders.** `dist/haskell/.../Hydra/{Encode,Decode}/<Module>.hs`
   construct or consume Hydra `TermRecord`s with field-name string literals
   (`Core.Name "<old>"`). The decoder also calls
   `requireField "<old>"` which uses the wire-format key directly. Both must
   flip — these are the literal strings on the JSON wire, not Haskell-level
   field names.

5. **Bootstrap-tier DSL Term snippets.** The encode/decode modules (`hydra.core.encode.*`,
   `hydra.core.decode.*`) are synthesized in-memory at runtime (#448) and no longer exist as
   `dist/haskell/.../Hydra/Sources/Encode/<Module>.hs` / `Sources/Decode/<Module>.hs` files.
   Their content — DSL Term values that, when
   interpreted, *produce* the encoders/decoders described in (4). Inside those
   Term values, the wire-format keys appear as `LiteralString "<old>"` payloads.
   Missing one here produces the unification error described below.

6. **DSL source files in `packages/`.** Every kernel/coder DSL source that
   reads or writes the field via `Module.fieldType` accessor or
   `_Record_field` projection constant. Tens to hundreds of files.

7. **Hand-written heads.** Java `Generation.java`, Python `generation.py`,
   Scala `Generation.scala`, the Haskell `Hydra.Generation` (which provides
   `moduleAsBindings` / `definitionAsBinding` for the `Definition → Binding`
   conversion) / `Hydra.Core.Overlay.Haskell.Bootstrap` / `verify-json-kernel/Main.hs`,
   the auto-generated `Hydra.Sources.Kernel.Terms.Bootstrap` source. Each language
   uses its native field-name convention (`type_scheme` in Python,
   `typeScheme` in Java/Scala, `:typeScheme` keyword in Common Lisp).
   Cross-host coders fanned out through `dist/<lang>/hydra-<other>/...`
   also need to be regenerated by Phase 4 of sync — see step 9.

### Step-by-step

1. **Save a backup.** `git branch -f <branch>-pre-rename`. The cascade is wide
   enough that a clean revert is the only sane recovery from a misstep.

2. **Update the schema.** Change the field name string in the kernel type
   definition. Update the `doc` line if helpful.

3. **Sweep DSL source files.** Build a file list with `grep -rln` for the four
   forms — `Module.fieldType` (qualified accessor), `_Record_field` (constant),
   `recordWithFieldType` (setter), and any test references to those names.
   Apply `sed` with explicit `[^a-zA-Z0-9_]` boundary classes — BSD `sed` on
   macOS does not honor `\b`, and a careless replacement corrupts unrelated
   identifiers (a notable trap is a Java AST `_CastExpression_Primitive_type`
   when renaming a Hydra `_Primitive_type`; the prefix `_CastExpression_` saves
   us *if* the regex's left boundary is right).

4. **Sweep hand-written record-syntax sites.** Patch record-construction
   `field = value` syntax in:
   - `overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Overlay/Haskell/Bootstrap.hs`
   - `heads/haskell/src/main/haskell/Hydra/Generation.hs` (where the
     `definitionAsBinding` / `moduleAsBindings` helpers live; previously
     `Hydra.Module.Compat`, retired in 0.16)
   - `heads/haskell/src/exec/verify-json-kernel/Main.hs`
   - `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Bootstrap.hs`
   - `demos/src/main/haskell/Hydra/Demos/<Demo>/Modules.hs`

5. **Sweep non-Haskell heads.** Each language has its own field-naming
   convention; the field name on the wire is the same but the host-language
   identifier differs. For the `*.type → *.typeScheme` rename:
   - Python: `td.type` → `td.type_scheme`, `Primitive(type=...)` →
     `Primitive(type_scheme=...)`. Sites in `heads/python/src/test/...`,
     `heads/python/src/main/.../dsl/prims.py`.
   - Java: `value.type` → `value.typeScheme`. Sites in `heads/java/src/main/.../Generation.java`.
   - Scala: `b.\`type\`` → `b.typeScheme`, `td.\`type\`` → `td.typeScheme`. Sites in
     `heads/scala/src/main/scala/hydra/Generation.scala`. (Scala backticks
     because `type` is a reserved word; the new identifier `typeScheme` does
     not need them.)
   - Lisp dialects: most accessor references (`hydra_core_binding-type`)
     are in auto-generated `struct-compat.lisp` and similar — those will
     regenerate from sync. Hand-written bootstraps (`bootstrap.scm`,
     `bootstrap.lisp`, `bootstrap.el`) and `test_runner` files do need patching.

6. **Patch `dist/haskell` to make the source compile.** Three sub-passes,
   in order:
   - **Function names and constants.** `sed` for `bindingType`,
     `bindingWithType`, `_Binding_type`, etc. → renamed forms. This handles
     accessor function names and field-name constants, but the constants'
     *values* are separate.
   - **Field-name constants' values.** Lines of the form
     `_Binding_typeScheme = Core.Name "type"` (or `_Binding_typeScheme = Name "type"`
     in `Hydra/Core.hs` which doesn't qualify) need `"type"` → `"typeScheme"`.
     Each of the four target records has one such line; missing them produces
     a unification error during inference (the constant name says `typeScheme`
     but its value still resolves to wire-format key `"type"`).
   - **Embedded DSL Term literals.** Inside generated `Dsl/<Module>.hs`,
     `Encode/<Module>.hs`, `Decode/<Module>.hs`, find every `Core.Name "type"` or
     `Core.LiteralString "type"` whose enclosing scope (most-recent
     `recordTypeName`/`projectionTypeName`) is one of the four target records,
     and flip to `"typeScheme"`. **Do not flip** literals whose scope is a
     non-target record (e.g., `FieldType.type`, `TypeApplicationTerm.type`)
     or whose role is a union variant tag (`hydra.core.packaging.Definition`'s
     `term`/`type` variants — those are not record fields, they are
     constructor names of a sum type and are separately in scope).
     A scope-aware Python script is the right tool here; a flat `sed` will
     mistakenly rewrite the variant tags and break decoding.
   - **`requireField` and `decodeOptionalField` lookup keys.** The decoder
     functions in `dist/haskell/.../Hydra/Decode/<Module>.hs` call
     `requireField "type" ...` to look up the wire-format field by name. These
     are direct string literals, not inside DSL Term scopes, so the
     scope-aware script may miss them. Patch them explicitly: each of the four
     target records has one `requireField` call.

7. **Build.** `stack build` should succeed. Errors at this point are missed
   callsites in source or dist; fix and rebuild.

8. **Phase 1 sync (haskell → haskell).** `bin/sync.sh --hosts haskell --targets haskell`.
   Three failure modes to know:
   - **"Type inference failed: unification error: cannot unify
     record{name, term, typeScheme:maybe<...>} with record{name, term,
     type:maybe<...>}".** A literal `Core.Name "type"` or
     `LiteralString "type"` is still in scope of one of the four target
     records' DSL Term construction. The metavariable numbers in the error
     are deterministic on the universe order, so re-running with the same
     defect produces the same numbers — useful for confirming you've actually
     fixed something.
   - **"missing field type in record"** during verify-json-kernel. A
     `requireField "type"` call still has the old wire-format key. Find it
     in `dist/haskell/.../Hydra/Decode/<Module>.hs` (NOT `Sources/Decode/...`,
     which is the DSL Term form — both need to flip but they're distinct
     files).
   - **"Type inference failed: no matching field: type".** The schema has
     `typeScheme` but a DSL term constructs a record with field `"type"`.
     Same root cause as the first failure mode but a different code path; the
     fix location is the same.

9. **Cross-host sync.** `bin/sync.sh --hosts <H> --targets <T>` for every
   pair where `H ≠ haskell` (Phase 4 of sync only fires under those
   conditions). Concretely, for python+java targets you need:
   - `--hosts python --targets python` — regenerates `dist/python/...`.
   - `--hosts java --targets java` — regenerates `dist/java/...`.
   - `--hosts python --targets java` — regenerates `dist/python/hydra-java/...`
     (the Java coder generated **into Python**).
   - `--hosts java --targets python` — regenerates `dist/java/hydra-python/...`
     (the Python coder generated **into Java**).
   These `(host=X, target=Y)` pairs with X ≠ haskell are what Phase 4 of
   `bin/sync.sh` covers. Skipping any one of them leaves a stale cross-host
   coder that fails compilation when later used. The all-at-once invocation
   is `bin/sync.sh --hosts all --targets all`.

10. **Verify with the bootstrap demo.** `bin/run-bootstrapping-demo.sh
    --hosts <list> --targets <list>` runs each host's coder regenerating each
    target language and then runs the kernel test suite there. A green
    matrix is the strongest end-to-end check that all callsites flipped
    consistently.

### Why splitting into a "two-phase" rename is harder than it sounds

The temptation is to introduce the new field name as an alias first, run a
sync, then drop the old name in a second commit. This sounds safer but is not,
because the *schema* (in `Sources/Kernel/Types/<Module>.hs`) defines exactly
one wire-format name per record field. There is no room for an alias at that
layer. Implementing one would require either:
- a fork in the encode/decode logic that emits both old and new keys and
  accepts either on read, or
- a wholesale schema-versioning mechanism (bumping `moduleFormatVersion` from
  `docs/specification/json-format.md` and producing both wire formats during a transition).

Both are larger changes than the rename itself. For an in-place schema rename,
land it as a single transition.

### Merging two fields into one (delta from rename)

Working example in this repo: **`Module.termDependencies` + `Module.typeDependencies`
→ `Module.dependencies`** (#354, ~750 files touched). Mechanically a
delete-plus-rename; the dist-tier and source-tier playbooks above still apply.
The deltas worth knowing:

1. **The DSL constructor's arity drops.** A 5-arg `Packaging.module_` becomes
   4-arg. Every callsite in `packages/**/Sources/**` and `demos/**` that uses
   positional args (not record syntax) needs an arg removed. Easy to miss; GHC
   reports them with the unhelpful "function applied to N visible arguments"
   error pointing at the open paren rather than the missing position.

2. **List-concat surfaces in source files that hide Prelude `(++)`.** When
   collapsing two list fields into one, callsites that previously read both
   lists separately (e.g. `[X.ns] ++ kernelTypesModuleNames` on the
   non-empty side, or `Lists.concat2 listA listB` semantics from the dist
   side) now produce host-level Haskell `++`. Many DSL source files import
   `Prelude hiding ((++))` so the DSL's own polymorphic `(++)` (defined for
   `TypedTerm String`) takes precedence. Use `L.++` from `Data.List` (and add the
   `import qualified Data.List as L` if missing). Some files import Phantoms
   *unqualified* and don't hide Prelude `(++)`, in which case the operator is
   ambiguous — qualify as `Prelude.++`. Both cases produce deterministic GHC
   errors at the merged call sites.

3. **Local function-name clashes with the merged kernel field.** A package
   may already define a top-level helper using one of the names you're
   collapsing into. Concrete case: `Hydra.Sources.Rocq.Utils.moduleDependencies
   :: TypedTermDefinition (Module -> [String])` (a per-element helper) shadowed
   the new kernel field `moduleDependencies :: [ModuleDependency]`. Renamed to
   `moduleDependencyNames` and updated 2 callers. Search for top-level
   `<newField>` definitions across all hosts before declaring the merge done.

4. **Record-construction DSL Term constants need collapsing too.** Files
   that build Module values via `record _Module [_Module_X >>: ..., ...]`
   reference the field-name constants `_Module_termDependencies` and
   `_Module_typeDependencies` directly (not just the accessor function).
   Both go away in favor of `_Module_dependencies`. Found in
   `packages/hydra-haskell/.../Haskell/Testing.hs` and
   `packages/hydra-kernel/.../Test/Transform.hs`; the GHC error is
   "Found hole: _Module_typeDependencies" with the standard "or perhaps
   mis-spelled" suggestion.

5. **Old defensive `concat2 closure inputModules` becomes redundant.** Pre-merge,
   `moduleTypeDepsTransitive` was layered on top of `moduleTermDepsTransitive`
   in a way that made the closure not always self-inclusive at the codegen
   call sites; the call sites compensated with explicit
   `Lists.concat2 schemaModules universeModules`. Post-merge, the unified
   `moduleDepsTransitive` is self-inclusive (it `Sets.union`s the input modules
   into the closure directly), so the explicit concat is dead code. Remove it
   while you're there.

For a tight WIP cadence: land the change in three commits — source side first
(everything in `packages/`, `heads/`, `overlay/`, `demos/src/`), regenerated `dist/` next,
then docs/lexicon last. The split makes the diff readable for reviewers and
keeps `git bisect` tractable: a regression in source vs. a regression in regen
output points at very different layers of the system.

### Changing a field's type (delta from rename)

Working example: `UniversalTestCase.actual` and `.expected` from `string` to
`unit -> string` (#311, 137 files touched).

The mechanics overlap with a rename — every reader sees the new shape — but
there are two extra concerns:

1. **The synthesized encode/decode modules contain DSL Term values whose
   construction reflects the *old* field shape**, not just wire-format strings.
   These are now synthesized in-memory (#448) rather than stored as
   `dist/haskell/.../Sources/{Encode,Decode}/*.hs` files; the synthesizer
   derives them from the type schema, so once the schema flips the new
   shape is picked up automatically on the next sync.
   If the synthesis produces incorrect output for the new shape (e.g., a
   `string → (unit → string)` change where the encoder must force a thunk),
   fix the synthesizer (`encodeModule` / `decodeModule` in `hydra.core.encoding` / `hydra.core.decoding`)
   rather than patching generated files.
   Without a correct synthesizer, `update-json-main` will fail type inference with
   `cannot unify string with (unit → string)` once the schema flips.

2. **`isSerializableByName` drops the `deriving` clause automatically** for
   any record whose transitive field types include a function type. Records
   that previously emitted `deriving (Eq, Ord, Read, Show)` will, post-regen,
   emit no `deriving` clause when given a function-typed field. Hand-patches
   to `dist/haskell/.../<Module>.hs` must mirror this: drop `deriving (Eq,
   Ord, Read, Show)` from the target record *and* from any record that
   transitively contains it (otherwise GHC complains "No instance for `Eq
   UniversalTestCase` arising from `deriving (Eq TestCase)`"). The lexicon
   refresh will also stop indexing the encoder/decoder of the
   newly-unserializable type — that's expected.

3. **Native Python/Java DSL sources have the same ripple as Haskell DSL
   sources, and don't share its source-of-truth.** Any DSL source under
   `packages/hydra-<host>/src/main/{python,java}/hydra/sources/<host>/` that
   `project`s the now-thunked field must force the result with `unit()` (or
   the host's equivalent unit builder). When this is missed, **all** defs
   in the affected DSL module fail inference with `cannot unify string with
   (unit → string)` — not just the one that projects the field, because the
   inferencer processes a module's bindings in a shared context. The fix
   is the per-host syntax for "apply the projection's result to unit":
   - Python: `project(T, Name("field"))(record)(unit())`
   - Java: `apply(apply(project("T", "field"), record), unit())`
   The session that surfaced this had to update Python `testing.py` and Java
   `Testing.java` in separate commits after the staging merge that introduced
   the thunked-UTC schema (`6297145dc`, `a4d3c960c`).

Everything else (DSL helper signatures, callers, dist test data construction
sites, host-side runner code that consumes the field) is the same playbook as
"Adding Fields to Existing Record Types": identify every site by field name,
update one at a time, build, regenerate, build again.

When the new field type is `unit -> string`, target-language code generators
emit `\_ -> body` (Hydra), `lambda _: body` (Python), `Function<Void, String>`
+ `lambda` (Java), `Unit => String` (Scala), `(fn [_] body)` (Clojure),
`(lambda (_) body)` (CL/EL), `(lambda (_) body)` (Scheme), `unit -> string`
(Rocq). Every host's runtime call site that *forces* the thunk must pass a
unit-value argument — `()`, `None`, `null`, `(())`, `nil`, `'()`, `tt` — not
zero arguments. Hydra's `λ_. body` is always a *one-argument* function in the
target.

### Reordering fields in an existing record type (delta from rename)

Working example: `PrimitiveDefinition` and `TermDefinition` reordered so `metadata`
precedes `signature`/`body` (#369).

Reordering fields keeps the same field *set*, so it reads like a no-op — but it is
*not*, for two reasons:

1. **Hydra's inference treats record types as order-sensitive.** A `TermRecord` value
   whose fields appear in a different order than the schema's `TypeRecord` fails
   `update-json` with `cannot unify record{...} with record{...}` — where both
   records list the *same* fields, just permuted. Every DSL-Term-literal that
   *constructs* the record (the `Sources/Decode/*.hs` decoders, which build a
   `Core.Record` field-by-field) must emit fields in the new schema order. Encoders
   are safe — they read fields by name via `project`, which is order-insensitive.

2. **Every *positional* constructor across hosts breaks silently.** Named-field
   construction (Haskell `Foo {fooName = ..}`, the generated `Dsl.Packaging`
   builders' record bodies) is order-independent and compiles unchanged. But
   positional calls — the DSL builder *function* (`termDefinition name metadata
   signature body`), and the hand-written `PrimitiveDefinition`/`TermDefinition`
   sites listed in `reference_primitivedefinition_handwritten_sites` (12 files across
   Haskell/Java/Python/Scala/Lisp) — silently bind the wrong argument to the wrong
   field. In Haskell these usually surface as a type error (`Couldn't match Term with
   Maybe TermSignature`); in dynamically-checked hosts they pass compilation and fail
   only at runtime or round-trip. Grep for every `Packaging.termDefinition`/
   `primitiveDefinition` *call* (not accessor) and reorder its arguments; there were
   ~12 such call sites in the kernel+test+coder sources alone.

### Introducing a new carrier type for an existing field (delta from rename)

Working example: `CaseStatement.cases : [Field]` → `[CaseAlternative]`, where
`CaseAlternative = {name, handler}` is a brand-new kernel type (#369).

This is a rename *plus* a new type, with two extra concerns beyond the rename playbook:

1. **The DSL "funnel" lets you avoid touching thousands of call sites.** Case
   alternatives are built with the same `>>:` operator as record/union fields
   (`(>>:) :: Name -> t -> Field`), used at ~8000 sites. Rather than introduce a new
   operator and rewrite them, retarget the *funnel* — the `cases`/`match` helpers in
   `Dsl/Terms.hs` and `Dsl/Typed/{Phantoms,DeepCore}.hs` — to map `Field →
   CaseAlternative` internally (`match` keeps its `[Field]` parameter; `DeepCore.cases`
   takes `[CaseAlternative]` via a new `DeepCore.caseAlternative` builder). Call sites
   stay byte-identical. Discriminate carefully: a generic `forField`/`rewriteField`
   helper reused for *both* records and case branches needs a sibling
   `forCaseAlternative` so only the case path moves; record/injection paths keep `Field`.

2. **A new *type* (not just a renamed field) requires a synthesizer-level fix.**
   The encode/decode modules are synthesized in-memory from the schema (#448);
   `update-json` uses them before writing JSON. If the synthesizer
   (`hydra.core.encoding` / `hydra.core.decoding`) doesn't yet know how to handle the new type, its
   container's encoder/decoder will reference a non-existent
   `hydra.core.{encode,decode}.model.<newType>`.
   Fix the synthesizer for the new type, or — as a temporary bootstrap patch —
   pre-seed the universe by adding the new type's encoder/decoder Module value
   directly to the driver's universe list in `update-json-main/Main.hs`.
   Also add the runtime `data`, `Dsl` builders/accessors, and `Encode`/`Decode`
   functions to the dist tier as usual.

---

**Questions or Issues?**
Open an issue on the [Hydra repository](https://github.com/CategoricalData/hydra/issues)
or ask on the [LambdaGraph Discord](https://bit.ly/lg-discord).
