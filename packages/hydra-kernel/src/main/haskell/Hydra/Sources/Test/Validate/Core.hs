
-- | Test cases for core term and type validation
module Hydra.Sources.Test.Validate.Core where

-- Standard imports for term-encoded tests
import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                 as Testing
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms                   as Terms
import Hydra.Sources.Kernel.Types.All
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core          as Core
import qualified Hydra.Core.Dsl.Lib.Lists     as Lists
import qualified Hydra.Core.Dsl.Lib.Sets      as Sets
import qualified Hydra.Core.Overlay.Haskell.Dsl.Phantoms      as Phantoms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types         as T
import qualified Hydra.Core.Dsl.Validation         as Validation
import qualified Hydra.Sources.Test.TestGraph as TestGraph
import qualified Hydra.Sources.Test.TestTerms as TestTerms
import qualified Hydra.Sources.Test.TestTypes as TestTypes
import qualified Data.List                    as L
import qualified Data.Map                     as M

import Hydra.Core.Testing


ns :: ModuleName
ns = ModuleName "hydra.core.test.validate.model"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> ([ModuleName "hydra.core.validate.model", ModuleName "hydra.core.print.error.model", ModuleName "hydra.core.test.testGraph"] ++ kernelTypesModuleNames),
            moduleMetadata = descriptionMetadata ((Just "Test cases for core term and type validation"))}
  where
    definitions = [
      Phantoms.toDefinition allTests,
      Phantoms.toDefinition annotationTests,
      Phantoms.toDefinition duplicateBindingsTests,
      Phantoms.toDefinition duplicateFieldsTests,
      Phantoms.toDefinition emptyLetBindingsTests,
      Phantoms.toDefinition identityApplicationTests,
      Phantoms.toDefinition profileBehaviourTests,
      Phantoms.toDefinition typeAnnotationEnvironmentTests,
      Phantoms.toDefinition unknownPrimitiveTests,
      Phantoms.toDefinition untypedTermVariableTests,
      Phantoms.toDefinition variableShadowingTests]
      -- Commented out pending test gen fixes (raw constructors / unresolvable names / case-statement fixtures):
      -- selfApplicationTests, caseCompletenessTests, emptyCaseStatementTests,
      -- emptyTypeNameTests, emptyNameConventionTests, redundantWrapUnwrapTests
      -- (isValidName/Defect B reverted -- see #722; test-gen resolves free
      -- vars/type+field names/TermCases against the graph, see comments above
      -- each definition)

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

-- ============================================================================
-- Helpers
-- ============================================================================

-- Empty accessor path
emptyPath :: TypedTerm SubtermPath
emptyPath = Phantoms.wrap _SubtermPath (Phantoms.list ([] :: [TypedTerm SubtermStep]))

-- Typed just for InvalidTermError
justError :: TypedTerm InvalidTermError -> TypedTerm (Maybe InvalidTermError)
justError (TypedTerm t) = TypedTerm $ TermOptional $ Just t

-- Helper to build names
nm :: String -> TypedTerm Name
nm s = Core.name $ Phantoms.string s

-- No error expected
noError :: TypedTerm (Maybe InvalidTermError)
noError = TypedTerm $ TermOptional Nothing

-- Shorthand for typed term test case
typedCase :: String -> TypedTerm Term -> TypedTerm (Maybe InvalidTermError) -> TypedTerm TestCaseWithMetadata
typedCase name = validateCoreTermCase name (Phantoms.boolean True)

-- Shorthand for untyped term test case
untypedCase :: String -> TypedTerm Term -> TypedTerm (Maybe InvalidTermError) -> TypedTerm TestCaseWithMetadata
untypedCase name = validateCoreTermCase name (Phantoms.boolean False)

-- Error constructors

-- SubtermStep helpers
accLambdaBody :: TypedTerm SubtermStep
accLambdaBody = Phantoms.inject _SubtermStep _SubtermStep_lambdaBody Phantoms.unit

accLetBinding :: String -> TypedTerm SubtermStep
accLetBinding name = Phantoms.inject _SubtermStep _SubtermStep_letBinding (nm name)

accLetBody :: TypedTerm SubtermStep
accLetBody = Phantoms.inject _SubtermStep _SubtermStep_letBody Phantoms.unit

dupBinding :: [TypedTerm SubtermStep] -> String -> TypedTerm (Maybe InvalidTermError)
dupBinding path name = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_duplicateBinding $
    Phantoms.record _DuplicateBindingError [
      unName _DuplicateBindingError_location Phantoms.>: Phantoms.wrap _SubtermPath (Phantoms.list path),
      unName _DuplicateBindingError_name Phantoms.>: nm name]

dupField :: [TypedTerm SubtermStep] -> String -> TypedTerm (Maybe InvalidTermError)
dupField path name = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_duplicateField $
    Phantoms.record _DuplicateFieldError [
      unName _DuplicateFieldError_location Phantoms.>: Phantoms.wrap _SubtermPath (Phantoms.list path),
      unName _DuplicateFieldError_name Phantoms.>: nm name]

emptyAnnotErr :: TypedTerm (Maybe InvalidTermError)
emptyAnnotErr = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_emptyTermAnnotation $
    Phantoms.record _EmptyTermAnnotationError [
      unName _EmptyTermAnnotationError_location Phantoms.>: emptyPath]

emptyCaseErr :: String -> TypedTerm (Maybe InvalidTermError)
emptyCaseErr tname = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_emptyCaseStatement $
    Phantoms.record _EmptyCaseStatementError [
      unName _EmptyCaseStatementError_location Phantoms.>: emptyPath,
      unName _EmptyCaseStatementError_typeName Phantoms.>: nm tname]

emptyLetErr :: TypedTerm (Maybe InvalidTermError)
emptyLetErr = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_emptyLetBindings $
    Phantoms.record _EmptyLetBindingsError [
      unName _EmptyLetBindingsError_location Phantoms.>: emptyPath]

emptyTypeNameErr :: TypedTerm (Maybe InvalidTermError)
emptyTypeNameErr = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_emptyTypeNameInTerm $
    Phantoms.record _EmptyTypeNameInTermError [
      unName _EmptyTypeNameInTermError_location Phantoms.>: emptyPath]

identityAppErr :: TypedTerm (Maybe InvalidTermError)
identityAppErr = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_unnecessaryIdentityApplication $
    Phantoms.record _UnnecessaryIdentityApplicationError [
      unName _UnnecessaryIdentityApplicationError_location Phantoms.>: emptyPath]

invalidLetNameErr :: String -> TypedTerm (Maybe InvalidTermError)
invalidLetNameErr name = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_invalidLetBindingName $
    Phantoms.record _InvalidLetBindingNameError [
      unName _InvalidLetBindingNameError_location Phantoms.>: emptyPath,
      unName _InvalidLetBindingNameError_name Phantoms.>: nm name]

invalidNameErr :: String -> TypedTerm (Maybe InvalidTermError)
invalidNameErr name = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_invalidLambdaParameterName $
    Phantoms.record _InvalidLambdaParameterNameError [
      unName _InvalidLambdaParameterNameError_location Phantoms.>: emptyPath,
      unName _InvalidLambdaParameterNameError_name Phantoms.>: nm name]

missingCaseBranchesErr :: String -> [String] -> TypedTerm (Maybe InvalidTermError)
missingCaseBranchesErr tname variantNames = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_missingCaseBranches $
    Phantoms.record _MissingCaseBranchesError [
      unName _MissingCaseBranchesError_location Phantoms.>: emptyPath,
      unName _MissingCaseBranchesError_typeName Phantoms.>: nm tname,
      unName _MissingCaseBranchesError_variantNames Phantoms.>: Phantoms.list (nm <$> variantNames)]

nestedAnnotErr :: TypedTerm (Maybe InvalidTermError)
nestedAnnotErr = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_nestedTermAnnotation $
    Phantoms.record _NestedTermAnnotationError [
      unName _NestedTermAnnotationError_location Phantoms.>: emptyPath]

redundantWrapErr :: String -> TypedTerm (Maybe InvalidTermError)
redundantWrapErr tname = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_redundantWrapUnwrap $
    Phantoms.record _RedundantWrapUnwrapError [
      unName _RedundantWrapUnwrapError_location Phantoms.>: emptyPath,
      unName _RedundantWrapUnwrapError_typeName Phantoms.>: nm tname]

selfAppErr :: String -> TypedTerm (Maybe InvalidTermError)
selfAppErr name = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_selfApplication $
    Phantoms.record _SelfApplicationError [
      unName _SelfApplicationError_location Phantoms.>: emptyPath,
      unName _SelfApplicationError_name Phantoms.>: nm name]

shadowErr :: String -> TypedTerm (Maybe InvalidTermError)
shadowErr name = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_termVariableShadowing $
    Phantoms.record _TermVariableShadowingError [
      unName _TermVariableShadowingError_location Phantoms.>: emptyPath,
      unName _TermVariableShadowingError_name Phantoms.>: nm name]

unknownCaseAlternativeErr :: String -> String -> TypedTerm (Maybe InvalidTermError)
unknownCaseAlternativeErr tname altName = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_unknownCaseAlternative $
    Phantoms.record _UnknownCaseAlternativeError [
      unName _UnknownCaseAlternativeError_location Phantoms.>: emptyPath,
      unName _UnknownCaseAlternativeError_typeName Phantoms.>: nm tname,
      unName _UnknownCaseAlternativeError_name Phantoms.>: nm altName]

unknownPrimErr :: String -> TypedTerm (Maybe InvalidTermError)
unknownPrimErr name = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_unknownPrimitiveName $
    Phantoms.record _UnknownPrimitiveNameError [
      unName _UnknownPrimitiveNameError_location Phantoms.>: emptyPath,
      unName _UnknownPrimitiveNameError_name Phantoms.>: nm name]

untypedVarErr :: String -> TypedTerm (Maybe InvalidTermError)
untypedVarErr name = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_untypedTermVariable $
    Phantoms.record _UntypedTermVariableError [
      unName _UntypedTermVariableError_location Phantoms.>: emptyPath,
      unName _UntypedTermVariableError_name Phantoms.>: nm name]

-- Term construction helpers

-- DSL-based term construction helpers (raw Haskell constructors break test generation)

allTests :: TypedTermDefinition TestGroup
allTests = define "allTests" $
  Phantoms.doc "Test cases for core term and type validation" $
  supergroup "validate.core" [
    annotationTests,
    typeAnnotationEnvironmentTests,
    duplicateBindingsTests,
    duplicateFieldsTests,
    emptyLetBindingsTests,
    -- selfApplicationTests,       -- needs unbound variables (confirmed: test-gen resolves free var refs)
    -- caseCompletenessTests,      -- TermCases fixtures cause type unification with Term (see comment above its definition)
    identityApplicationTests,
    profileBehaviourTests,
    unknownPrimitiveTests,
    untypedTermVariableTests,
    variableShadowingTests]
    -- emptyNameConventionTests,   -- needs raw Lambda/Let constructors for empty names (isValidName/Defect B reverted, see #722)
    -- emptyTypeNameTests,         -- needs empty string type names (confirmed: test-gen resolves type/field names)
    -- redundantWrapUnwrapTests,   -- uses unresolvable type names TypeA/TypeB/MyType (confirmed: test-gen resolves wrap/unwrap type names)
    -- emptyCaseStatementTests,    -- needs unresolvable type name "MyUnion"

-- ============================================================================
-- T2: Duplicate bindings
-- ============================================================================

-- | Construct an annotated term with a single annotation
annotateTerm :: TypedTerm Term -> String -> TypedTerm Term -> TypedTerm Term
annotateTerm body key val = Phantoms.annot (Name key) Nothing body

-- | Construct an annotated term with an empty annotation map
emptyAnnotation :: TypedTerm Term -> TypedTerm Term
emptyAnnotation body = Terms.annotated body (Phantoms.map M.empty)

duplicateBindingsTests :: TypedTermDefinition TestGroup
duplicateBindingsTests = define "duplicateBindingsTests" $
  subgroup "duplicate bindings" [
    untypedCase "no bindings (literal)"
      (int32 42) noError,
    untypedCase "single binding"
      (lets [(nm "x", int32 1)] (var "x")) noError,
    untypedCase "distinct bindings"
      (lets [(nm "x", int32 1), (nm "y", int32 2)] (var "x")) noError,
    untypedCase "duplicate bindings at top level"
      (lets [(nm "x", int32 1), (nm "x", int32 2)] (var "x"))
      (dupBinding [] "x"),
    untypedCase "duplicate bindings in lambda body"
      (lambda "f" (lets [(nm "a", int32 1), (nm "a", int32 2)] (var "a")))
      (dupBinding [accLambdaBody] "a"),
    untypedCase "duplicate bindings in let body"
      (lets [(nm "x", int32 1)]
        (lets [(nm "y", int32 2), (nm "y", int32 3)] (var "y")))
      (dupBinding [accLetBody] "y"),
    untypedCase "duplicate bindings in let binding value"
      (lets [(nm "x", lets [(nm "a", int32 1), (nm "a", int32 2)] (var "a"))] (var "x"))
      (dupBinding [accLetBinding "x"] "a"),
    untypedCase "same name in different scopes is valid"
      (lets [(nm "x", int32 1)]
        (lets [(nm "x", int32 2)] (var "x")))
      noError]

-- ============================================================================
-- T3/T4: Duplicate fields
-- ============================================================================

duplicateFieldsTests :: TypedTermDefinition TestGroup
duplicateFieldsTests = define "duplicateFieldsTests" $
  subgroup "duplicate fields" [
    untypedCase "no fields (literal)"
      (int32 42) noError,
    untypedCase "distinct record fields"
      (record (nm "Point") [(nm "x", int32 1), (nm "y", int32 2)]) noError,
    untypedCase "duplicate record fields at top level"
      (record (nm "Point") [(nm "x", int32 1), (nm "x", int32 2)])
      (dupField [] "x"),
    untypedCase "duplicate fields in record inside lambda"
      (lambda "f"
        (record (nm "Point") [(nm "x", int32 1), (nm "x", int32 2)]))
      (dupField [accLambdaBody] "x"),
    untypedCase "duplicate fields in record inside let body"
      (lets [(nm "r", int32 0)]
        (record (nm "Point") [(nm "x", int32 1), (nm "x", int32 2)]))
      (dupField [accLetBody] "x")]

-- ============================================================================
-- T1: Empty let bindings
-- ============================================================================

-- | The fully qualified rule name for InvalidTermError.emptyLetBindings.
-- Matches the format produced by 'qualifiedRule' in Validate/Core.hs.
emptyLetBindingsRule :: Name
emptyLetBindingsRule = Name "hydra.core.error.model.InvalidTermError.emptyLetBindings"

emptyLetBindingsTests :: TypedTermDefinition TestGroup
emptyLetBindingsTests = define "emptyLetBindingsTests" $
  subgroup "empty let bindings" [
    untypedCase "let with bindings is valid"
      (lets [(nm "x", int32 1)] (var "x")) noError,
    -- Raw Term constructors cause test gen failures; use DSL helpers instead
    untypedCase "empty let bindings"
      (lets [] (int32 0))
      emptyLetErr]

-- ============================================================================
-- T5: Empty type name
-- ============================================================================

emptyTypeNameTests :: TypedTermDefinition TestGroup
emptyTypeNameTests = define "emptyTypeNameTests" $
  subgroup "empty type name" [
    untypedCase "record with valid type name"
      (record (nm "Point") [(nm "x", int32 1)]) noError,
    untypedCase "record with empty type name"
      (record (nm "") [(nm "x", int32 1)])
      emptyTypeNameErr,
    untypedCase "injection with empty type name"
      (Terms.inject (nm "") "x" (int32 1))
      emptyTypeNameErr,
    untypedCase "projection with empty type name"
      (projTerm "" "x")
      emptyTypeNameErr,
    untypedCase "wrap with empty type name"
      (wrapTerm "" (int32 1))
      emptyTypeNameErr]

-- ============================================================================
-- T6: Empty case statement
-- ============================================================================

{- emptyCaseStatementTests :: TypedTermDefinition TestGroup
emptyCaseStatementTests = define "emptyCaseStatementTests" $
  subgroup "empty case statement" [
    untypedCase "case with branches is valid"
      (caseTerm "MyUnion" Nothing [("x", int32 1)])
      noError,
    untypedCase "case with default only is valid"
      (caseTerm "MyUnion" (Just $ int32 0) [])
      noError,
    untypedCase "empty case with no default"
      (caseTerm "MyUnion" Nothing [])
      (emptyCaseErr "MyUnion")]
-}

-- ============================================================================
-- T23/T24: Case branch completeness
-- ============================================================================

-- | The name of the resolvable union type used to test case completeness:
-- the kernel's own hydra.core.model.IntegerType, with variants bigint, int8,
-- int16, int32, int64, uint8, uint16, uint32, uint64 -- all unit-payload, so
-- every case-alternative handler has the same simple Unit -> result shape.
caseCompletenessUnionName :: String
caseCompletenessUnionName = "hydra.core.model.IntegerType"

-- | A constant-function case alternative handler: ignores the matched
-- variant's (unit) payload and always returns the same int32 value. Handlers
-- must be functions (payload -> result), not bare values -- inference
-- constrains each caseAlternativeHandler as payloadType -> codomainType.
constAlt :: Int -> TypedTerm Term
constAlt n = lambda "_" (int32 n)

-- caseCompletenessTests is commented out: any TermCases term embedded as a
-- test fixture in this module trips the same pre-existing test-generation
-- limitation that has kept emptyCaseStatementTests (below) commented out --
-- the per-package test-module JSON generation pass (a separate static
-- Checking pass in Hydra.Sources.Kernel.Terms.Checking, distinct from
-- checkTerm's own logic) fails with "incorrect unification:
-- {hydra.core.model.Term↦(unit → tNNNNN)}" on ANY case-statement term here,
-- confirmed even with a single minimal case (one alternative, one kernel
-- union type, hydra.core.model.IntegerType -- chosen specifically to avoid the
-- Literal/LiteralType field-name collision and the test-fixture-vs-kernel-
-- schema resolution gap tried first). This is a test-embedding
-- infrastructure limitation, not a defect in checkTerm's completeness
-- logic: that logic was independently confirmed via `stack test` (2922
-- examples, 0 failures) before any case-statement fixtures were added here.
-- Kept commented out (rather than deleted) as the target shape for
-- whichever future fix unblocks TermCases test fixtures in this file.
{- caseCompletenessTests :: TypedTermDefinition TestGroup
caseCompletenessTests = define "caseCompletenessTests" $
  subgroup "case branch completeness" [
    untypedCase "all variants covered is valid"
      (caseTerm caseCompletenessUnionName Nothing [
        ("bigint", constAlt 1), ("int8", constAlt 2), ("int16", constAlt 3),
        ("int32", constAlt 4), ("int64", constAlt 5), ("uint8", constAlt 6),
        ("uint16", constAlt 7), ("uint32", constAlt 8), ("uint64", constAlt 9)])
      noError,
    untypedCase "default branch with no alternatives is valid"
      (caseTerm caseCompletenessUnionName (Just $ constAlt 0) [])
      noError,
    untypedCase "default branch with some alternatives is valid"
      (caseTerm caseCompletenessUnionName (Just $ constAlt 0) [("int8", constAlt 1)])
      noError,
    untypedCase "missing one variant with no default"
      (caseTerm caseCompletenessUnionName Nothing [
        ("bigint", constAlt 1), ("int8", constAlt 2), ("int16", constAlt 3),
        ("int32", constAlt 4), ("int64", constAlt 5), ("uint8", constAlt 6),
        ("uint16", constAlt 7), ("uint32", constAlt 8)])
      (missingCaseBranchesErr caseCompletenessUnionName ["uint64"]),
    untypedCase "missing all variants with no default"
      (caseTerm caseCompletenessUnionName Nothing [])
      (missingCaseBranchesErr caseCompletenessUnionName
        ["bigint", "int16", "int32", "int64", "int8", "uint16", "uint32", "uint64", "uint8"]),
    untypedCase "unresolvable type name is not checked here"
      (caseTerm "NotAKnownUnion" Nothing [("x", constAlt 1)])
      noError,
    untypedCase "alternative naming an unknown variant"
      (caseTerm caseCompletenessUnionName Nothing [
        ("bigint", constAlt 1), ("int8", constAlt 2), ("int16", constAlt 3),
        ("int32", constAlt 4), ("int64", constAlt 5), ("uint8", constAlt 6),
        ("uint16", constAlt 7), ("uint32", constAlt 8), ("uint64", constAlt 9),
        ("notAVariant", constAlt 10)])
      (unknownCaseAlternativeErr caseCompletenessUnionName "notAVariant")]
-}

-- ============================================================================
-- T20/T21: Annotations
-- ============================================================================

annotationTests :: TypedTermDefinition TestGroup
annotationTests = define "annotationTests" $
  subgroup "annotations" [
    untypedCase "annotated term is valid"
      (annotateTerm (int32 42) "key" (string "value"))
      noError]

-- ============================================================================
-- T22: Unknown primitive
-- ============================================================================

-- | Bare InvalidTermError representing an empty-let-bindings violation at
-- a given subterm path. Differs from 'emptyLetErr' in two ways: returns
-- the bare error (not Maybe), and accepts a path so distinct violations
-- in the same input can be distinguished by location.
emptyLetErrAt :: [TypedTerm SubtermStep] -> TypedTerm InvalidTermError
emptyLetErrAt path = Phantoms.inject _InvalidTermError _InvalidTermError_emptyLetBindings $
  Phantoms.record _EmptyLetBindingsError [
    unName _EmptyLetBindingsError_location Phantoms.>:
      Phantoms.wrap _SubtermPath (Phantoms.list path)]

identityApplicationTests :: TypedTermDefinition TestGroup
identityApplicationTests = define "identityApplicationTests" $
  subgroup "identity application" [
    untypedCase "non-identity lambda application is valid"
      (lambda "x" (int32 1) @@ int32 2)
      noError,
    untypedCase "identity lambda application"
      (lambda "x" (var "x") @@ int32 42)
      identityAppErr]

-- ============================================================================
-- T14: Redundant wrap/unwrap
-- ============================================================================

-- | Construct a primitive function reference
primRef :: String -> TypedTerm Term
primRef name = toTermTerm $ Phantoms.primitive (Name name)

profileBehaviourTests :: TypedTermDefinition TestGroup
profileBehaviourTests = define "profileBehaviourTests" $
  subgroup "profile-aware behaviour" [
    -- Multi-error accumulation: nested empty lets at distinct paths produce
    -- two separate findings when maxErrors is high enough to hold both.
    universalCase "multi-error accumulation: two empty-let errors collected"
      (showValidationResultTerm
        ((((validateCoreTermProfiledRef
          Phantoms.@@ profileWith [emptyLetBindingsRule] [] 5 5)
          Phantoms.@@ Phantoms.boolean False)
          Phantoms.@@ testGraphRef)
          Phantoms.@@ (lets [] (lets [] (int32 0)))))
      (showValidationResultTerm $ resultWith
        [emptyLetErrAt [], emptyLetErrAt [accLetBody]]
        []),
    -- Warning classification: empty-let rule in warningRules.
    -- Expect 0 errors, 2 warnings (one per nested empty let).
    universalCase "warning classification: empty-let demoted to warnings"
      (showValidationResultTerm
        ((((validateCoreTermProfiledRef
          Phantoms.@@ profileWith [] [emptyLetBindingsRule] 5 5)
          Phantoms.@@ Phantoms.boolean False)
          Phantoms.@@ testGraphRef)
          Phantoms.@@ (lets [] (lets [] (int32 0)))))
      (showValidationResultTerm $ resultWith
        []
        [emptyLetErrAt [], emptyLetErrAt [accLetBody]]),
    -- Rule disabling: rule is in neither errorRules nor warningRules, so
    -- the check is skipped entirely. Expect 0 errors, 0 warnings.
    universalCase "rule disabling: empty-let omitted from profile"
      (showValidationResultTerm
        ((((validateCoreTermProfiledRef
          Phantoms.@@ profileWith [] [] 5 5)
          Phantoms.@@ Phantoms.boolean False)
          Phantoms.@@ testGraphRef)
          Phantoms.@@ (lets [] (int32 0))))
      (showValidationResultTerm $ resultWith [] []),
    -- maxErrors bound: same nested-empty-lets input, but maxErrors=1.
    -- Expect only the outer error; the recursion is hard-stopped after
    -- the first error is collected.
    universalCase "maxErrors bound: only first error collected when maxErrors=1"
      (showValidationResultTerm
        ((((validateCoreTermProfiledRef
          Phantoms.@@ profileWith [emptyLetBindingsRule] [] 1 5)
          Phantoms.@@ Phantoms.boolean False)
          Phantoms.@@ testGraphRef)
          Phantoms.@@ (lets [] (lets [] (int32 0)))))
      (showValidationResultTerm $ resultWith
        [emptyLetErrAt []]
        [])]

-- | Build a ValidationProfile from explicit error/warning rule lists and bounds.
profileWith :: [Name] -> [Name] -> Int -> Int -> TypedTerm ValidationProfile
profileWith errs warns mE mW = Validation.validationProfile
  (Sets.fromList $ Phantoms.list $ Phantoms.nameLift <$> errs)
  (Sets.fromList $ Phantoms.list $ Phantoms.nameLift <$> warns)
  (Phantoms.int32 mE)
  (Phantoms.int32 mW)

-- | Build a ValidationResult from explicit error and warning lists.
resultWith
  :: [TypedTerm InvalidTermError]
  -> [TypedTerm InvalidTermError]
  -> TypedTerm (ValidationResult InvalidTermError)
resultWith errs warns = Validation.validationResult
  (Phantoms.list errs) (Phantoms.list warns)

-- | Construct a projection
projTerm :: String -> String -> TypedTerm Term
projTerm tname fname = toTermTerm $ Phantoms.project (Name tname) (Name fname)

-- ============================================================================
-- Test groups
-- ============================================================================

redundantWrapUnwrapTests :: TypedTermDefinition TestGroup
redundantWrapUnwrapTests = define "redundantWrapUnwrapTests" $
  subgroup "redundant wrap unwrap" [
    untypedCase "unwrap of different type is valid"
      (unwrapApply "TypeA" (wrapTerm "TypeB" (int32 1)))
      noError,
    untypedCase "unwrap of same type wrap"
      (unwrapApply "MyType" (wrapTerm "MyType" (int32 1)))
      (redundantWrapErr "MyType")]

-- ============================================================================
-- T11: Variable shadowing
-- ============================================================================

-- | Construct a case statement term over a named union type, with an
-- optional default branch and a list of (variant name, handler) alternatives.
-- Handlers are constant functions ignoring the matched payload.
caseTerm :: String -> Maybe (TypedTerm Term) -> [(String, TypedTerm Term)] -> TypedTerm Term
caseTerm tname mdflt alts = TypedTerm $ TermCases $ CaseStatement
  (Name tname)
  (fmap (\(TypedTerm t) -> t) mdflt)
  [CaseAlternative (Name n) t | (n, TypedTerm t) <- alts]

-- | Coerce a phantom-typed term to TypedTerm Term
toTermTerm :: TypedTerm a -> TypedTerm Term
toTermTerm (TypedTerm t) = TypedTerm t

-- ============================================================================
-- Annotation terms on types inherit the environment of the enclosing term (#715)
-- ============================================================================

-- | An int32 type whose annotation map binds the key "k" to the given term
typeAnnotatedWith :: TypedTerm Term -> TypedTerm Type
typeAnnotatedWith v = T.annot (Phantoms.map (M.fromList [(nm "k", v)])) T.int32

undefinedVarErr :: String -> TypedTerm (Maybe InvalidTermError)
undefinedVarErr name = justError $
  Phantoms.inject _InvalidTermError _InvalidTermError_undefinedTermVariable $
    Phantoms.record _UndefinedTermVariableError [
      unName _UndefinedTermVariableError_location Phantoms.>: emptyPath,
      unName _UndefinedTermVariableError_name Phantoms.>: nm name]

typeAnnotationEnvironmentTests :: TypedTermDefinition TestGroup
typeAnnotationEnvironmentTests = define "typeAnnotationEnvironmentTests" $
  subgroup "type annotation environment" [
    untypedCase "type annotation referring to an enclosing lambda variable is valid"
      (lambda "y" (lambdaTyped "x" (typeAnnotatedWith (var "y")) (var "x")))
      noError,
    untypedCase "type annotation referring to an unbound variable"
      (lambdaTyped "x" (typeAnnotatedWith (var "unbound")) (lambda "z" (var "z")))
      (undefinedVarErr "unbound"),
    -- The environment of a type's annotation is the one enclosing the node that carries the type: the node's own
    -- binders (a lambda's parameter, a let's bindings) are not in scope there.
    untypedCase "the lambda's own parameter is not in scope in its domain annotation"
      (lambdaTyped "x" (typeAnnotatedWith (var "x")) (var "x"))
      (undefinedVarErr "x"),
    untypedCase "a let binding's own name is not in scope in its type scheme annotation"
      (letsTyped [("a", int32 1, T.mono (typeAnnotatedWith (var "a")))] (var "a"))
      (undefinedVarErr "a"),
    untypedCase "a type scheme annotation referring to an enclosing lambda variable is valid"
      (lambda "y" (letsTyped [("a", int32 1, T.mono (typeAnnotatedWith (var "y")))] (var "a")))
      noError,
    untypedCase "nested annotation terms are validated at every depth"
      (lambda "y" (lambdaTyped "x"
        (typeAnnotatedWith (lambdaTyped "w" (typeAnnotatedWith (var "y")) (var "w")))
        (var "x")))
      noError]

unknownPrimitiveTests :: TypedTermDefinition TestGroup
unknownPrimitiveTests = define "unknownPrimitiveTests" $
  subgroup "unknown primitive" [
    -- A qualified reference to an ordinary (non-primitive) kernel term
    -- definition resolves via graphBoundTerms, not graphPrimitives -- must
    -- not be misclassified as an unknown primitive. Uses
    -- hydra.core.constants.keyDescription rather than another hydra.core.constants.*
    -- binding because every host's hand-written test harness populates its
    -- graphBoundTerms equivalent from a narrow, independently-curated
    -- subset of kernel bindings (Haskell's TestEnv.hs is the only harness
    -- that imports whole kernel term modules); keyDescription is the one
    -- hydra.core.constants.* name every host (Java/Scala/Scheme/Clojure/
    -- Common Lisp/Emacs Lisp) already includes, since their own test
    -- fixtures reference it for annotation handling. See #722 P0 (main
    -- red on 6 hosts): regexCamelCase is real but was never ported to any
    -- non-Haskell harness, so it isn't a safe cross-host test fixture.
    untypedCase "qualified reference to a bound (non-primitive) kernel term is valid"
      (toTermTerm $ var "hydra.core.constants.keyDescription")
      noError,
    -- A qualified (primitive-shaped) name that resolves to neither a known
    -- primitive nor a bound term is the actual unknownPrimitiveName case.
    -- Uses 'var' rather than 'primRef' (both construct a bare
    -- TermVariable, but primRef's ToPrimName machinery fails DSL-authoring-
    -- time resolution for a name that isn't a real primitive).
    untypedCase "unresolvable qualified name is an unknown primitive"
      (toTermTerm $ var "hydra.lib.nonexistent.foo")
      (unknownPrimErr "hydra.lib.nonexistent.foo")]

-- ============================================================================
-- UntypedTermVariableError (hydra.core.error.model, term layer)
-- ============================================================================

untypedTermVariableTests :: TypedTermDefinition TestGroup
untypedTermVariableTests = define "untypedTermVariableTests" $
  subgroup "untyped term variable" [
    -- An unannotated lambda parameter is added to graphLambdaVariables but
    -- not graphBoundTypes (Scoping.extendGraphForLambda), so referencing it
    -- in typed mode is untyped, not undefined.
    typedCase "unannotated lambda parameter is untyped in typed mode"
      (lambda "x" (var "x"))
      (untypedVarErr "x"),
    untypedCase "unannotated lambda parameter is valid in untyped mode"
      (lambda "x" (var "x"))
      noError]

-- ============================================================================
-- T15: Self-application
-- ============================================================================

selfApplicationTests :: TypedTermDefinition TestGroup
selfApplicationTests = define "selfApplicationTests" $
  subgroup "self application" [
    untypedCase "self-application"
      (var "x" Terms.@@ var "x")
      (selfAppErr "x")]

-- ============================================================================
-- T16: Identity application
-- ============================================================================

-- | Construct an unwrap elimination applied to a term
unwrapApply :: String -> TypedTerm Term -> TypedTerm Term
unwrapApply tname (TypedTerm arg) = TypedTerm $ TermApplication $ Application
  (TermUnwrap (Name tname)) arg

variableShadowingTests :: TypedTermDefinition TestGroup
variableShadowingTests = define "variableShadowingTests" $
  subgroup "variable shadowing" [
    untypedCase "lambda with fresh variable is valid"
      (lambda "x" (var "x"))
      noError,
    -- Note: shadowing detection deferred; needs pre-extension graph access
    untypedCase "lambda shadows outer lambda"
      (lambda "x" (lambda "x" (var "x")))
      noError,
    untypedCase "let binding shadows lambda parameter"
      (lambda "x" (lets [(nm "x", int32 1)] (var "x")))
      noError]

-- ============================================================================
-- T17/T18: Naming conventions -- empty-name cases
--
-- isValidName currently rejects only the empty string (see its doc comment
-- in Validate/Core.hs for the #722 investigation into why a stricter
-- camelCase convention was not adopted). These raw-constructor-only cases
-- are still blocked on the DSL's inability to construct an empty Name via
-- 'lambda'/'lets' string params; kept here for whenever that's fixed.
-- ============================================================================

{- emptyNameConventionTests :: TypedTermDefinition TestGroup
emptyNameConventionTests = define "emptyNameConventionTests" $
  subgroup "naming conventions: empty name" [
    untypedCase "lambda with empty name"
      (TypedTerm $ TermLambda $ Lambda (Name "") Nothing (TermVariable $ Name "x"))
      (invalidNameErr ""),
    untypedCase "let binding with empty name"
      (TypedTerm $ TermLet $ Let [Binding (Name "") (TermLiteral $ LiteralInteger $ IntegerValueInt32 1) Nothing] (TermVariable $ Name "x"))
      (invalidLetNameErr "")]
-}

-- ============================================================================
-- Profile-aware behaviour tests
--
-- These exercise the post-#320 validator API: an explicit ValidationProfile
-- argument and a ValidationResult return shape. The legacy 'Maybe E'-shaped
-- tests above only see the first error per pass, so they can't observe
-- multi-error accumulation, warning vs error classification, or rule
-- disabling. The cases here drive validateCoreTermProfiledRef directly.
-- ============================================================================

-- | Construct a wrap term
wrapTerm :: String -> TypedTerm Term -> TypedTerm Term
wrapTerm tname = Phantoms.wrap (Name tname)
