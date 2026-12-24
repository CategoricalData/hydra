module Hydra.Sources.Kernel.Types.Error.Core where

import           Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Dsl.Annotations (doc)
import           Hydra.Core.Overlay.Haskell.Bootstrap
import           Hydra.Core.Overlay.Haskell.Dsl.Types ((>:))
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types as T
import qualified Hydra.Sources.Kernel.Types.Paths as Paths
import qualified Hydra.Sources.Kernel.Types.Core as Core
import qualified Hydra.Sources.Kernel.Types.Variants as Variants


ns :: ModuleName
ns = ModuleName "hydra.core.error.model"

define :: String -> Type -> TypeDefinition
define = defineType ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = (DefinitionType <$> definitions),
            moduleDependencies = unqualifiedDep <$> [Paths.ns, Core.ns, Variants.ns],
            moduleMetadata = descriptionMetadata (Just "Error types for core type and term validation")}
  where
    definitions = [
      constantConditionError,
      duplicateBindingError,
      duplicateFieldError,
      duplicateRecordTypeFieldNamesError,
      duplicateUnionTypeFieldNamesError,
      emptyCaseStatementError,
      emptyLetBindingsError,
      emptyRecordTypeError,
      emptyTermAnnotationError,
      emptyTypeAnnotationError,
      emptyTypeNameInTermError,
      emptyUnionTypeError,
      extraRecordFieldsError,
      invalidForallParameterNameError,
      invalidLambdaParameterNameError,
      invalidLetBindingNameError,
      invalidLiteralError,
      invalidTermError,
      invalidTypeError,
      invalidTypeLambdaParameterNameError,
      invalidTypeSchemeVariableNameError,
      literalTypeMismatchError,
      missingCaseBranchesError,
      missingRecordFieldsError,
      nestedTermAnnotationError,
      nestedTypeAnnotationError,
      nominalTypeKindMismatchError,
      nonComparableMapKeyTypeError,
      nonComparableSetElementTypeError,
      nonTotalRecursionError,
      redundantWrapUnwrapError,
      selfApplicationError,
      singleVariantUnionError,
      termVariableShadowingError,
      typeVariableShadowingInForallError,
      typeVariableShadowingInTypeLambdaError,
      undeclaredVariantError,
      undefinedFieldError,
      undefinedTermVariableError,
      undefinedTypeVariableError,
      undefinedTypeVariableInBindingTypeError,
      undefinedTypeVariableInLambdaDomainError,
      undefinedTypeVariableInTypeApplicationError,
      unexpectedTermVariantError,
      unexpectedTypeVariantError,
      unknownCaseAlternativeError,
      unknownPrimitiveNameError,
      unknownProjectedFieldError,
      unnecessaryIdentityApplicationError,
      unresolvedNominalTypeError,
      untypedTermVariableError,
      voidInNonBottomPositionError]

-- ============================================================================
-- Existing error types (pre-linter)
-- ============================================================================

-- T13. ConstantConditionError (optional)
constantConditionError :: TypeDefinition
constantConditionError = define "ConstantConditionError" $
  doc "An application of ifElse where the condition is a literal boolean, creating a dead branch (optional)" $
  T.record [
    "location">:
      doc "The path to the constant condition within the term" $
      Paths.subtermPath,
    "value">:
      doc "The constant boolean value of the condition" $
      T.boolean]

-- T14. RedundantWrapUnwrapError (optional)

duplicateBindingError :: TypeDefinition
duplicateBindingError = define "DuplicateBindingError" $
  doc "A duplicate binding name in a let expression" $
  T.record [
    "location">:
      doc "The path to the duplicate binding within the term" $
      Paths.subtermPath,
    "name">:
      doc "The duplicated binding name" $
      Core.name]

duplicateFieldError :: TypeDefinition
duplicateFieldError = define "DuplicateFieldError" $
  doc "A duplicate field name in a record or union type" $
  T.record [
    "location">:
      doc "The path to the duplicate field within the term" $
      Paths.subtermPath,
    "name">:
      doc "The duplicated field name" $
      Core.name]

-- Y4. DuplicateRecordTypeFieldNamesError
duplicateRecordTypeFieldNamesError :: TypeDefinition
duplicateRecordTypeFieldNamesError = define "DuplicateRecordTypeFieldNamesError" $
  doc "A record type with duplicate field names" $
  T.record [
    "location">:
      doc "The path to the record type with duplicate fields" $
      Paths.subtermPath,
    "name">:
      doc "The duplicated field name" $
      Core.name]

-- Y5. DuplicateUnionTypeFieldNamesError

-- Y5. DuplicateUnionTypeFieldNamesError
duplicateUnionTypeFieldNamesError :: TypeDefinition
duplicateUnionTypeFieldNamesError = define "DuplicateUnionTypeFieldNamesError" $
  doc "A union type with duplicate field names" $
  T.record [
    "location">:
      doc "The path to the union type with duplicate fields" $
      Paths.subtermPath,
    "name">:
      doc "The duplicated field name" $
      Core.name]

-- Y6. UndefinedTypeVariableError
-- T6. EmptyCaseStatementError (optional)
emptyCaseStatementError :: TypeDefinition
emptyCaseStatementError = define "EmptyCaseStatementError" $
  doc "A case statement with no cases and no default (optional)" $
  T.record [
    "location">:
      doc "The path to the empty case statement within the term" $
      Paths.subtermPath,
    "typeName">:
      doc "The name of the union type being matched" $
      Core.name]

-- T7. UndefinedTermVariableError (replaces UndefinedTermError)
-- T1. EmptyLetBindingsError (optional)
emptyLetBindingsError :: TypeDefinition
emptyLetBindingsError = define "EmptyLetBindingsError" $
  doc "A let expression with an empty list of bindings (optional)" $
  T.record [
    "location">:
      doc "The path to the empty let expression within the term" $
      Paths.subtermPath]

-- T2. DuplicateLetBindingNamesError — covered by existing DuplicateBindingError

-- T3. DuplicateRecordFieldNamesError — covered by existing DuplicateFieldError (for terms)

-- T4. DuplicateCaseStatementFieldNamesError — covered by existing DuplicateFieldError (for terms)

-- T5. EmptyTypeNameInTermError (optional)
-- Y1. EmptyRecordTypeError (optional)
emptyRecordTypeError :: TypeDefinition
emptyRecordTypeError = define "EmptyRecordTypeError" $
  doc "A record type with no fields; TypeUnit is preferred for the unit-like case (optional)" $
  T.record [
    "location">:
      doc "The path to the empty record type" $
      Paths.subtermPath]

-- Y2. EmptyUnionTypeError (optional)
-- T21. EmptyTermAnnotationError (optional)
emptyTermAnnotationError :: TypeDefinition
emptyTermAnnotationError = define "EmptyTermAnnotationError" $
  doc "A term annotation with an empty annotation map (optional)" $
  T.record [
    "location">:
      doc "The path to the empty annotation within the term" $
      Paths.subtermPath]

-- T22. UnknownPrimitiveNameError
-- Y9. EmptyTypeAnnotationError (optional)
emptyTypeAnnotationError :: TypeDefinition
emptyTypeAnnotationError = define "EmptyTypeAnnotationError" $
  doc "A type annotation with an empty annotation map (optional)" $
  T.record [
    "location">:
      doc "The path to the empty annotation" $
      Paths.subtermPath]

-- Y10. VoidInNonBottomPositionError (optional)
-- T5. EmptyTypeNameInTermError (optional)
emptyTypeNameInTermError :: TypeDefinition
emptyTypeNameInTermError = define "EmptyTypeNameInTermError" $
  doc "A record, injection, projection, or case statement with an empty type name (optional)" $
  T.record [
    "location">:
      doc "The path to the term with the empty type name" $
      Paths.subtermPath]

-- T6. EmptyCaseStatementError (optional)
-- Y2. EmptyUnionTypeError (optional)
emptyUnionTypeError :: TypeDefinition
emptyUnionTypeError = define "EmptyUnionTypeError" $
  doc "A union type with no alternatives; TypeVoid is preferred (optional)" $
  T.record [
    "location">:
      doc "The path to the empty union type" $
      Paths.subtermPath]

-- T25. ExtraRecordFieldsError
extraRecordFieldsError :: TypeDefinition
extraRecordFieldsError = define "ExtraRecordFieldsError" $
  doc "A record term supplying a field that its record type does not declare" $
  T.record [
    "location">:
      doc "The path to the record term within the term" $
      Paths.subtermPath,
    "typeName">:
      doc "The name of the record type" $
      Core.name,
    "fieldNames">:
      doc "The names of the undeclared fields supplied by the record term" $
      T.list Core.name]

-- Y3. SingleVariantUnionError (optional)
-- Y13. InvalidForallParameterNameError (optional)
invalidForallParameterNameError :: TypeDefinition
invalidForallParameterNameError = define "InvalidForallParameterNameError" $
  doc "A forall type parameter name that violates type variable naming conventions (optional)" $
  T.record [
    "location">:
      doc "The path to the forall type" $
      Paths.subtermPath,
    "name">:
      doc "The invalid parameter name" $
      Core.name]

-- Y14. InvalidTypeSchemeVariableNameError (optional)
-- T17. InvalidLambdaParameterNameError (optional)
invalidLambdaParameterNameError :: TypeDefinition
invalidLambdaParameterNameError = define "InvalidLambdaParameterNameError" $
  doc "A lambda parameter name that violates naming conventions (optional)" $
  T.record [
    "location">:
      doc "The path to the lambda within the term" $
      Paths.subtermPath,
    "name">:
      doc "The invalid parameter name" $
      Core.name]

-- T18. InvalidLetBindingNameError (optional)
-- T18. InvalidLetBindingNameError (optional)
invalidLetBindingNameError :: TypeDefinition
invalidLetBindingNameError = define "InvalidLetBindingNameError" $
  doc "A let binding name that violates naming conventions (optional)" $
  T.record [
    "location">:
      doc "The path to the binding within the term" $
      Paths.subtermPath,
    "name">:
      doc "The invalid binding name" $
      Core.name]

-- InvalidLiteralError: the union of all literal validation errors
invalidLiteralError :: TypeDefinition
invalidLiteralError = define "InvalidLiteralError" $
  doc "An error indicating that a literal value is invalid" $
  T.union [
    "typeMismatch">:
      doc "The literal's type does not match the expected literal type" $
      literalTypeMismatchError]

-- T19. InvalidTypeLambdaParameterNameError (optional)
-- InvalidTermError: the union of all term validation errors
invalidTermError :: TypeDefinition
invalidTermError = define "InvalidTermError" $
  doc "An error indicating that a term is invalid" $
  T.union [
    "constantCondition">:
      doc "An ifElse with a literal boolean condition (optional)" $
      constantConditionError,
    "duplicateBinding">:
      doc "A duplicate binding name in a let expression" $
      duplicateBindingError,
    "duplicateField">:
      doc "A duplicate field name in a record or case statement" $
      duplicateFieldError,
    "emptyCaseStatement">:
      doc "A case statement with no cases and no default (optional)" $
      emptyCaseStatementError,
    "emptyLetBindings">:
      doc "A let expression with no bindings (optional)" $
      emptyLetBindingsError,
    "emptyTermAnnotation">:
      doc "A term annotation with an empty annotation map (optional)" $
      emptyTermAnnotationError,
    "emptyTypeNameInTerm">:
      doc "A term with an empty type name (optional)" $
      emptyTypeNameInTermError,
    "extraRecordFields">:
      doc "A record term supplying a field not declared by its record type" $
      extraRecordFieldsError,
    "invalidLambdaParameterName">:
      doc "A lambda parameter name violating naming conventions (optional)" $
      invalidLambdaParameterNameError,
    "invalidLetBindingName">:
      doc "A let binding name violating naming conventions (optional)" $
      invalidLetBindingNameError,
    "invalidTypeLambdaParameterName">:
      doc "A type lambda parameter name violating naming conventions (optional)" $
      invalidTypeLambdaParameterNameError,
    "missingCaseBranches">:
      doc "A case statement that does not cover every variant of the union it matches" $
      missingCaseBranchesError,
    "missingRecordFields">:
      doc "A record term omitting a field declared by its record type" $
      missingRecordFieldsError,
    "nestedTermAnnotation">:
      doc "Nested term annotations that should be merged (optional)" $
      nestedTermAnnotationError,
    "nominalTypeKindMismatch">:
      doc "A nominal type reference resolving to a type of the wrong kind (e.g. a record term naming a union type)" $
      nominalTypeKindMismatchError,
    "nonTotalRecursion">:
      doc "A recursive group of term definitions that is neither structurally recursive nor bounded by a decreasing fuel parameter" $
      nonTotalRecursionError,
    "redundantWrapUnwrap">:
      doc "A no-op unwrap-of-wrap round-trip (optional)" $
      redundantWrapUnwrapError,
    "selfApplication">:
      doc "A variable applied to itself (optional)" $
      selfApplicationError,
    "termVariableShadowing">:
      doc "A binding that shadows a variable already in scope (optional)" $
      termVariableShadowingError,
    "typeVariableShadowingInTypeLambda">:
      doc "A type lambda parameter that shadows a type variable in scope (optional)" $
      typeVariableShadowingInTypeLambdaError,
    "undeclaredVariant">:
      doc "An injection naming a variant that is not declared by its union type" $
      undeclaredVariantError,
    "undefinedTermVariable">:
      doc "A variable reference to an unbound term name" $
      undefinedTermVariableError,
    "undefinedTypeVariableInBindingType">:
      doc "An unbound type variable in a let binding's type scheme" $
      undefinedTypeVariableInBindingTypeError,
    "undefinedTypeVariableInLambdaDomain">:
      doc "An unbound type variable in a lambda domain annotation" $
      undefinedTypeVariableInLambdaDomainError,
    "undefinedTypeVariableInTypeApplication">:
      doc "An unbound type variable in a type application term" $
      undefinedTypeVariableInTypeApplicationError,
    "unknownCaseAlternative">:
      doc "A case statement alternative naming a field that does not exist in the union it matches" $
      unknownCaseAlternativeError,
    "unknownPrimitiveName">:
      doc "A reference to an unknown primitive function" $
      unknownPrimitiveNameError,
    "unknownProjectedField">:
      doc "A projection naming a field that is not declared by its record type" $
      unknownProjectedFieldError,
    "unnecessaryIdentityApplication">:
      doc "An identity lambda applied to an argument (optional)" $
      unnecessaryIdentityApplicationError,
    "unresolvedNominalType">:
      doc "A nominal type reference that does not resolve to any declared type in scope" $
      unresolvedNominalTypeError,
    "untypedTermVariable">:
      doc "A term variable whose type is not known" $
      untypedTermVariableError]

-- ============================================================================
-- Type validation errors
-- ============================================================================

-- Y1. EmptyRecordTypeError (optional)
-- InvalidTypeError: the union of all type validation errors
invalidTypeError :: TypeDefinition
invalidTypeError = define "InvalidTypeError" $
  doc "An error indicating that a type is invalid" $
  T.union [
    "duplicateRecordTypeFieldNames">:
      doc "A record type with duplicate field names" $
      duplicateRecordTypeFieldNamesError,
    "duplicateUnionTypeFieldNames">:
      doc "A union type with duplicate field names" $
      duplicateUnionTypeFieldNamesError,
    "emptyRecordType">:
      doc "A record type with no fields (optional)" $
      emptyRecordTypeError,
    "emptyTypeAnnotation">:
      doc "A type annotation with an empty annotation map (optional)" $
      emptyTypeAnnotationError,
    "emptyUnionType">:
      doc "A union type with no alternatives (optional)" $
      emptyUnionTypeError,
    "invalidForallParameterName">:
      doc "A forall parameter name violating naming conventions (optional)" $
      invalidForallParameterNameError,
    "invalidTypeSchemeVariableName">:
      doc "A type scheme variable name violating naming conventions (optional)" $
      invalidTypeSchemeVariableNameError,
    "nestedTypeAnnotation">:
      doc "Nested type annotations that should be merged (optional)" $
      nestedTypeAnnotationError,
    "nonComparableMapKeyType">:
      doc "A map with a non-comparable key type" $
      nonComparableMapKeyTypeError,
    "nonComparableSetElementType">:
      doc "A set with a non-comparable element type" $
      nonComparableSetElementTypeError,
    "singleVariantUnion">:
      doc "A union type with only one variant (optional)" $
      singleVariantUnionError,
    "typeVariableShadowingInForall">:
      doc "A forall parameter that shadows a type variable in scope (optional)" $
      typeVariableShadowingInForallError,
    "undefinedTypeVariable">:
      doc "A type variable reference to an unbound name" $
      undefinedTypeVariableError,
    "voidInNonBottomPosition">:
      doc "TypeVoid in a position where no value can be constructed (optional)" $
      voidInNonBottomPositionError]

-- ============================================================================
-- Deferred term checks (require more than O(1) analysis)
-- ============================================================================

-- T-D1. UnusedLetBindingError (optional)
--   Requires free-variable computation over the let body and sibling bindings.

-- T-D2. EmptyCollectionFoldError (optional)
--   Requires recognizing primitive fold application patterns across the
--   application spine (variable number of curried arguments).

-- T-D3. DeeplyNestedApplicationError (optional)
--   Requires depth tracking across chains of application terms.

-- ============================================================================
-- Deferred type checks (require more than O(1) analysis)
-- ============================================================================

-- Y-D1. UnusedForallTypeVariableError (optional)
--   Requires free type variable computation over the forall body.

-- Y-D2. NonCanonicalTypeFormError (optional)
--   Requires recognizing beta-reducible type applications (type-level lambda
--   applied to an argument).

-- Y-D3. ExcessiveTypeNestingError (optional)
--   Requires depth tracking across chains of function, application, or
--   forall types.
-- T19. InvalidTypeLambdaParameterNameError (optional)
invalidTypeLambdaParameterNameError :: TypeDefinition
invalidTypeLambdaParameterNameError = define "InvalidTypeLambdaParameterNameError" $
  doc "A type lambda parameter name that violates naming conventions (optional)" $
  T.record [
    "location">:
      doc "The path to the type lambda within the term" $
      Paths.subtermPath,
    "name">:
      doc "The invalid type lambda parameter name" $
      Core.name]

-- T20. NestedTermAnnotationError (optional)
-- Y14. InvalidTypeSchemeVariableNameError (optional)
invalidTypeSchemeVariableNameError :: TypeDefinition
invalidTypeSchemeVariableNameError = define "InvalidTypeSchemeVariableNameError" $
  doc "A type scheme variable name that violates type variable naming conventions (optional)" $
  T.record [
    "location">:
      doc "The path to the type scheme" $
      Paths.subtermPath,
    "name">:
      doc "The invalid variable name" $
      Core.name]

-- LiteralTypeMismatchError: a leaf used by InvalidLiteralError
literalTypeMismatchError :: TypeDefinition
literalTypeMismatchError = define "LiteralTypeMismatchError" $
  doc "A mismatch between an expected literal type and the type of an actual literal value" $
  T.record [
    "expectedType">:
      doc "The expected literal type" $
      Core.literalType,
    "actualType">:
      doc "The actual literal type, derived from the value" $
      Core.literalType]

-- T23. MissingCaseBranchesError
missingCaseBranchesError :: TypeDefinition
missingCaseBranchesError = define "MissingCaseBranchesError" $
  doc "A case statement without a default branch that fails to cover every variant of the union it matches" $
  T.record [
    "location">:
      doc "The path to the case statement within the term" $
      Paths.subtermPath,
    "typeName">:
      doc "The name of the union type being matched" $
      Core.name,
    "variantNames">:
      doc "The names of the uncovered variants" $
      T.list Core.name]

-- T26. MissingRecordFieldsError
missingRecordFieldsError :: TypeDefinition
missingRecordFieldsError = define "MissingRecordFieldsError" $
  doc "A record term omitting a field declared by its record type" $
  T.record [
    "location">:
      doc "The path to the record term within the term" $
      Paths.subtermPath,
    "typeName">:
      doc "The name of the record type" $
      Core.name,
    "fieldNames">:
      doc "The names of the missing fields" $
      T.list Core.name]

-- InvalidTypeError: the union of all type validation errors
-- T20. NestedTermAnnotationError (optional)
nestedTermAnnotationError :: TypeDefinition
nestedTermAnnotationError = define "NestedTermAnnotationError" $
  doc "A term annotation directly wrapping another term annotation; annotations should be merged (optional)" $
  T.record [
    "location">:
      doc "The path to the outer annotation within the term" $
      Paths.subtermPath]

-- T27. NominalTypeKindMismatchError
nominalTypeKindMismatchError :: TypeDefinition
nominalTypeKindMismatchError = define "NominalTypeKindMismatchError" $
  doc "A nominal type reference in a term (inject, cases, record, project, wrap, or unwrap) resolving to a declared type of the wrong kind, e.g. a record term naming a union type" $
  T.record [
    "location">:
      doc "The path to the term with the mismatched nominal type reference" $
      Paths.subtermPath,
    "typeName">:
      doc "The name of the referenced type" $
      Core.name,
    "expectedVariant">:
      doc "The type variant required at this site" $
      Variants.typeVariant,
    "actualVariant">:
      doc "The type variant that the name actually resolves to" $
      Variants.typeVariant]

-- T21. EmptyTermAnnotationError (optional)
-- Y8. NestedTypeAnnotationError (optional)
nestedTypeAnnotationError :: TypeDefinition
nestedTypeAnnotationError = define "NestedTypeAnnotationError" $
  doc "A type annotation directly wrapping another type annotation; annotations should be merged (optional)" $
  T.record [
    "location">:
      doc "The path to the outer annotation" $
      Paths.subtermPath]

-- Y9. EmptyTypeAnnotationError (optional)
-- Y11. NonComparableMapKeyTypeError
nonComparableMapKeyTypeError :: TypeDefinition
nonComparableMapKeyTypeError = define "NonComparableMapKeyTypeError" $
  doc "A map type whose key type is not comparable: it is, or contains (possibly through a nominal type), a function or effect type" $
  T.record [
    "location">:
      doc "The path to the map type" $
      Paths.subtermPath,
    "keyType">:
      doc "The non-comparable key type" $
      Core.type_]

-- Y12. NonComparableSetElementTypeError
-- Y12. NonComparableSetElementTypeError
nonComparableSetElementTypeError :: TypeDefinition
nonComparableSetElementTypeError = define "NonComparableSetElementTypeError" $
  doc "A set type whose element type is not comparable: it is, or contains (possibly through a nominal type), a function or effect type" $
  T.record [
    "location">:
      doc "The path to the set type" $
      Paths.subtermPath,
    "elementType">:
      doc "The non-comparable element type" $
      Core.type_]

-- NonTotalRecursionError
nonTotalRecursionError :: TypeDefinition
nonTotalRecursionError = define "NonTotalRecursionError" $
  doc "A recursive group of term definitions (a strongly connected component of the reference graph, including let-bound recursion) in which some member has no argument position at which every recursive call is either on a strict subterm or on a guarded fuel decrement" $
  T.record [
    "definition">:
      doc "The name of the enclosing term definition" $
      Core.name,
    "member">:
      doc "The member of the recursive group that has no decreasing argument position" $
      Core.name,
    "group">:
      doc "The names of all members of the recursive group" $
      T.list Core.name]

-- Y13. InvalidForallParameterNameError (optional)
-- T14. RedundantWrapUnwrapError (optional)
redundantWrapUnwrapError :: TypeDefinition
redundantWrapUnwrapError = define "RedundantWrapUnwrapError" $
  doc "An unwrap elimination applied to a wrap term of the same type, forming a no-op round-trip (optional)" $
  T.record [
    "location">:
      doc "The path to the redundant wrap/unwrap within the term" $
      Paths.subtermPath,
    "typeName">:
      doc "The type name of the wrapper" $
      Core.name]

-- T15. SelfApplicationError (optional)
-- T15. SelfApplicationError (optional)
selfApplicationError :: TypeDefinition
selfApplicationError = define "SelfApplicationError" $
  doc "A variable applied to itself, which is almost always a mistake in Hydra's type system (optional)" $
  T.record [
    "location">:
      doc "The path to the self-application within the term" $
      Paths.subtermPath,
    "name">:
      doc "The name of the variable applied to itself" $
      Core.name]

-- T16. UnnecessaryIdentityApplicationError (optional)
-- Y3. SingleVariantUnionError (optional)
singleVariantUnionError :: TypeDefinition
singleVariantUnionError = define "SingleVariantUnionError" $
  doc "A union type with exactly one field; could be a wrapped type or record instead (optional)" $
  T.record [
    "location">:
      doc "The path to the single-variant union type" $
      Paths.subtermPath,
    "fieldName">:
      doc "The name of the single field" $
      Core.name]

-- Y4. DuplicateRecordTypeFieldNamesError
-- T11. TermVariableShadowingError (optional)
termVariableShadowingError :: TypeDefinition
termVariableShadowingError = define "TermVariableShadowingError" $
  doc "A lambda parameter or let binding name that shadows a variable already in scope (optional)" $
  T.record [
    "location">:
      doc "The path to the shadowing binding within the term" $
      Paths.subtermPath,
    "name">:
      doc "The name of the shadowed variable" $
      Core.name]

-- T12. TypeVariableShadowingInTypeLambdaError (optional)
-- Y7. TypeVariableShadowingInForallError (optional)
typeVariableShadowingInForallError :: TypeDefinition
typeVariableShadowingInForallError = define "TypeVariableShadowingInForallError" $
  doc "A forall type parameter that shadows a type variable already in scope (optional)" $
  T.record [
    "location">:
      doc "The path to the shadowing forall type" $
      Paths.subtermPath,
    "name">:
      doc "The name of the shadowed type variable" $
      Core.name]

-- Y8. NestedTypeAnnotationError (optional)
-- T12. TypeVariableShadowingInTypeLambdaError (optional)
typeVariableShadowingInTypeLambdaError :: TypeDefinition
typeVariableShadowingInTypeLambdaError = define "TypeVariableShadowingInTypeLambdaError" $
  doc "A type lambda parameter that shadows a type variable already in scope (optional)" $
  T.record [
    "location">:
      doc "The path to the type lambda within the term" $
      Paths.subtermPath,
    "name">:
      doc "The name of the shadowed type variable" $
      Core.name]

-- T28. UndeclaredVariantError
undeclaredVariantError :: TypeDefinition
undeclaredVariantError = define "UndeclaredVariantError" $
  doc "An injection naming a variant that is not declared by its union type" $
  T.record [
    "location">:
      doc "The path to the injection within the term" $
      Paths.subtermPath,
    "typeName">:
      doc "The name of the union type" $
      Core.name,
    "variantName">:
      doc "The undeclared variant name" $
      Core.name]

-- T13. ConstantConditionError (optional)
undefinedFieldError :: TypeDefinition
undefinedFieldError = define "UndefinedFieldError" $
  doc "A reference to a field that does not exist in the given type" $
  T.record [
    "fieldName">:
      doc "The name of the undefined field" $
      Core.name,
    "typeName">:
      doc "The name of the type in which the field was expected" $
      Core.name]
-- T7. UndefinedTermVariableError (replaces UndefinedTermError)
undefinedTermVariableError :: TypeDefinition
undefinedTermVariableError = define "UndefinedTermVariableError" $
  doc "A variable reference to a term name that is not bound in scope" $
  T.record [
    "location">:
      doc "The path to the undefined variable within the term" $
      Paths.subtermPath,
    "name">:
      doc "The name of the undefined variable" $
      Core.name]

-- T8. UndefinedTypeVariableInLambdaDomainError
-- Y6. UndefinedTypeVariableError
undefinedTypeVariableError :: TypeDefinition
undefinedTypeVariableError = define "UndefinedTypeVariableError" $
  doc "A type variable reference to a name that is not bound in scope" $
  T.record [
    "location">:
      doc "The path to the undefined type variable" $
      Paths.subtermPath,
    "name">:
      doc "The name of the undefined type variable" $
      Core.name]

-- Y7. TypeVariableShadowingInForallError (optional)
-- T10. UndefinedTypeVariableInBindingTypeError
undefinedTypeVariableInBindingTypeError :: TypeDefinition
undefinedTypeVariableInBindingTypeError = define "UndefinedTypeVariableInBindingTypeError" $
  doc "A type variable in a let binding's type scheme that is not bound by the scheme or enclosing scope" $
  T.record [
    "location">:
      doc "The path to the binding within the term" $
      Paths.subtermPath,
    "name">:
      doc "The name of the undefined type variable" $
      Core.name]

-- T11. TermVariableShadowingError (optional)
-- T8. UndefinedTypeVariableInLambdaDomainError
undefinedTypeVariableInLambdaDomainError :: TypeDefinition
undefinedTypeVariableInLambdaDomainError = define "UndefinedTypeVariableInLambdaDomainError" $
  doc "A type variable in a lambda domain annotation that is not bound in scope" $
  T.record [
    "location">:
      doc "The path to the lambda within the term" $
      Paths.subtermPath,
    "name">:
      doc "The name of the undefined type variable" $
      Core.name]

-- T9. UndefinedTypeVariableInTypeApplicationError
-- T9. UndefinedTypeVariableInTypeApplicationError
undefinedTypeVariableInTypeApplicationError :: TypeDefinition
undefinedTypeVariableInTypeApplicationError = define "UndefinedTypeVariableInTypeApplicationError" $
  doc "A type variable in a type application term that is not bound in scope" $
  T.record [
    "location">:
      doc "The path to the type application within the term" $
      Paths.subtermPath,
    "name">:
      doc "The name of the undefined type variable" $
      Core.name]

-- T10. UndefinedTypeVariableInBindingTypeError
unexpectedTermVariantError :: TypeDefinition
unexpectedTermVariantError = define "UnexpectedTermVariantError" $
  doc "An unexpected term variant was encountered" $
  T.record [
    "expectedVariant">:
      doc "The expected term variant" $
      Variants.termVariant,
    "actualTerm">:
      doc "The actual term that was encountered" $
      Core.term]
unexpectedTypeVariantError :: TypeDefinition
unexpectedTypeVariantError = define "UnexpectedTypeVariantError" $
  doc "An unexpected type variant was encountered" $
  T.record [
    "expectedVariant">:
      doc "The expected type variant" $
      Variants.typeVariant,
    "actualType">:
      doc "The actual type that was encountered" $
      Core.type_]

-- T24. UnknownCaseAlternativeError
unknownCaseAlternativeError :: TypeDefinition
unknownCaseAlternativeError = define "UnknownCaseAlternativeError" $
  doc "A case statement alternative naming a field that does not exist in the union it matches" $
  T.record [
    "location">:
      doc "The path to the case statement within the term" $
      Paths.subtermPath,
    "typeName">:
      doc "The name of the union type being matched" $
      Core.name,
    "name">:
      doc "The unknown alternative name" $
      Core.name]

-- ============================================================================
-- Term validation errors
-- ============================================================================

-- T1. EmptyLetBindingsError (optional)
-- T22. UnknownPrimitiveNameError
unknownPrimitiveNameError :: TypeDefinition
unknownPrimitiveNameError = define "UnknownPrimitiveNameError" $
  doc "A primitive function reference to a name not in the known primitive registry" $
  T.record [
    "location">:
      doc "The path to the primitive reference within the term" $
      Paths.subtermPath,
    "name">:
      doc "The unknown primitive name" $
      Core.name]

-- T29. UnknownProjectedFieldError
unknownProjectedFieldError :: TypeDefinition
unknownProjectedFieldError = define "UnknownProjectedFieldError" $
  doc "A projection naming a field that is not declared by its record type" $
  T.record [
    "location">:
      doc "The path to the projection within the term" $
      Paths.subtermPath,
    "typeName">:
      doc "The name of the record type" $
      Core.name,
    "fieldName">:
      doc "The unknown projected field name" $
      Core.name]

-- UntypedTermVariableError (replaces UndefinedTypeError)
-- T16. UnnecessaryIdentityApplicationError (optional)
unnecessaryIdentityApplicationError :: TypeDefinition
unnecessaryIdentityApplicationError = define "UnnecessaryIdentityApplicationError" $
  doc "An application of an identity lambda to an argument, which simplifies to the argument (optional)" $
  T.record [
    "location">:
      doc "The path to the identity application within the term" $
      Paths.subtermPath]

-- T30. UnresolvedNominalTypeError
unresolvedNominalTypeError :: TypeDefinition
unresolvedNominalTypeError = define "UnresolvedNominalTypeError" $
  doc "A nominal type reference in a term (inject, cases, record, project, wrap, or unwrap) that does not resolve to any declared type in scope" $
  T.record [
    "location">:
      doc "The path to the term with the unresolved nominal type reference" $
      Paths.subtermPath,
    "typeName">:
      doc "The unresolved type name" $
      Core.name]

-- T17. InvalidLambdaParameterNameError (optional)
-- UntypedTermVariableError (replaces UndefinedTypeError)
untypedTermVariableError :: TypeDefinition
untypedTermVariableError = define "UntypedTermVariableError" $
  doc "A term variable whose type is not known in the current scope" $
  T.record [
    "location">:
      doc "The path to the untyped variable within the term" $
      Paths.subtermPath,
    "name">:
      doc "The name of the untyped variable" $
      Core.name]

-- InvalidTermError: the union of all term validation errors
-- Y10. VoidInNonBottomPositionError (optional)
voidInNonBottomPositionError :: TypeDefinition
voidInNonBottomPositionError = define "VoidInNonBottomPositionError" $
  doc "TypeVoid as a record field, a pair component, a list, set or optional element, or a map key or value (optional). Void is allowed as an either side, a union variant, a function domain or codomain, and an effect result" $
  T.record [
    "location">:
      doc "The path to the void type in a non-bottom position" $
      Paths.subtermPath]

-- Y11. NonComparableMapKeyTypeError
