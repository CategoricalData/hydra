
module Hydra.Sources.Kernel.Terms.Print.Error.Core where

-- Standard imports for kernel terms modules
import Hydra.Kernel
import qualified Hydra.Core.Dsl.Paths    as Paths
import qualified Hydra.Core.Overlay.Haskell.Dsl.Annotations       as Annotations
import qualified Hydra.Core.Dsl.Ast          as Ast
import qualified Hydra.Core.Overlay.Haskell.Bootstrap         as Bootstrap
import qualified Hydra.Core.Dsl.Coders       as Coders
import qualified Hydra.Core.Dsl.Util      as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core         as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Graph        as Graph
import qualified Hydra.Core.Dsl.Json.Model         as Json
import qualified Hydra.Core.Dsl.Lib.Chars    as Chars
import qualified Hydra.Core.Dsl.Lib.Eithers  as Eithers
import qualified Hydra.Core.Dsl.Lib.Equality as Equality
import qualified Hydra.Core.Dsl.Lib.Lists    as Lists
import qualified Hydra.Core.Dsl.Lib.Literals as Literals
import qualified Hydra.Core.Dsl.Lib.Logic    as Logic
import qualified Hydra.Core.Dsl.Lib.Maps     as Maps
import qualified Hydra.Core.Dsl.Lib.Math     as Math
import qualified Hydra.Core.Dsl.Lib.Optionals   as Optionals
import qualified Hydra.Core.Dsl.Lib.Pairs    as Pairs
import qualified Hydra.Core.Dsl.Lib.Sets     as Sets
import qualified Hydra.Core.Dsl.Lib.Strings  as Strings
import qualified Hydra.Core.Overlay.Haskell.Dsl.Literals          as Literals
import qualified Hydra.Core.Overlay.Haskell.Dsl.LiteralTypes      as LiteralTypes
import qualified Hydra.Core.Overlay.Haskell.Dsl.Base         as MetaBase
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms        as MetaTerms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types        as MetaTypes
import qualified Hydra.Core.Dsl.Packaging       as Packaging
import qualified Hydra.Core.Dsl.Parsing      as Parsing
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms     as Phantoms hiding (
  binding, elimination, field, fields, fieldType, floatType, floatValue, function, injection, integerType,
  integerValue, lambda, literal, literalType, term, type_, typeScheme)
import qualified Hydra.Core.Overlay.Haskell.Dsl.Prims             as Prims
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Tabular           as Tabular
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing      as Testing
import qualified Hydra.Core.Overlay.Haskell.Dsl.Terms             as Terms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Tests             as Tests
import qualified Hydra.Core.Dsl.Topology     as Topology
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types             as Types
import qualified Hydra.Core.Dsl.Typing       as Typing
import qualified Hydra.Core.Dsl.Util         as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants     as Variants
import           Hydra.Sources.Kernel.Types.All
import           Prelude hiding ((++))
import qualified Data.Int                    as I
import qualified Data.List                   as L
import qualified Data.Map                    as M
import qualified Data.Set                    as S
import qualified Data.Maybe                  as Y

import qualified Hydra.Sources.Kernel.Terms.Print.Core as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Print.Variants as PrintVariants


ns :: ModuleName
ns = ModuleName "hydra.core.print.error.model"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([PrintCore.ns, PrintVariants.ns] L.++ kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just "String representations of hydra.core.error.model types")}
  where
   definitions = [
     toDefinition constantConditionError,
     toDefinition duplicateBindingError,
     toDefinition duplicateFieldError,
     toDefinition duplicateRecordTypeFieldNamesError,
     toDefinition duplicateUnionTypeFieldNamesError,
     toDefinition emptyCaseStatementError,
     toDefinition emptyLetBindingsError,
     toDefinition emptyRecordTypeError,
     toDefinition emptyTermAnnotationError,
     toDefinition emptyTypeAnnotationError,
     toDefinition emptyTypeNameInTermError,
     toDefinition emptyUnionTypeError,
     toDefinition extraRecordFieldsError,
     toDefinition invalidForallParameterNameError,
     toDefinition invalidLambdaParameterNameError,
     toDefinition invalidLetBindingNameError,
     toDefinition invalidTermError,
     toDefinition invalidTypeError,
     toDefinition invalidTypeLambdaParameterNameError,
     toDefinition invalidTypeSchemeVariableNameError,
     toDefinition missingCaseBranchesError,
     toDefinition missingRecordFieldsError,
     toDefinition nestedTermAnnotationError,
     toDefinition nestedTypeAnnotationError,
     toDefinition nominalTypeKindMismatchError,
     toDefinition nonComparableMapKeyTypeError,
     toDefinition nonComparableSetElementTypeError,
     toDefinition nonTotalRecursionError,
     toDefinition redundantWrapUnwrapError,
     toDefinition selfApplicationError,
     toDefinition singleVariantUnionError,
     toDefinition termVariableShadowingError,
     toDefinition typeVariableShadowingInForallError,
     toDefinition typeVariableShadowingInTypeLambdaError,
     toDefinition undeclaredVariantError,
     toDefinition undefinedFieldError,
     toDefinition undefinedTermVariableError,
     toDefinition undefinedTypeVariableError,
     toDefinition undefinedTypeVariableInBindingTypeError,
     toDefinition undefinedTypeVariableInLambdaDomainError,
     toDefinition undefinedTypeVariableInTypeApplicationError,
     toDefinition unexpectedTermVariantError,
     toDefinition unexpectedTypeVariantError,
     toDefinition unknownCaseAlternativeError,
     toDefinition unknownPrimitiveNameError,
     toDefinition unknownProjectedFieldError,
     toDefinition unnecessaryIdentityApplicationError,
     toDefinition unresolvedNominalTypeError,
     toDefinition untypedTermVariableError,
     toDefinition voidInNonBottomPositionError]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

-- ============================================================================
-- Existing error types
-- ============================================================================

constantConditionError :: TypedTermDefinition (ConstantConditionError -> String)
constantConditionError = define "constantConditionError" $
  doc "Print a constant condition error as a string" $
  "e" ~> Strings.concat $ list [
    string "constant condition: ifElse with literal ",
    Literals.printBoolean $ project _ConstantConditionError _ConstantConditionError_value @@ var "e"]

duplicateBindingError :: TypedTermDefinition (DuplicateBindingError -> String)
duplicateBindingError = define "duplicateBindingError" $
  doc "Print a duplicate binding error as a string" $
  "e" ~> Strings.concat $ list [
    string "duplicate binding: ",
    Core.unName $ project _DuplicateBindingError _DuplicateBindingError_name @@ var "e"]

duplicateFieldError :: TypedTermDefinition (DuplicateFieldError -> String)
duplicateFieldError = define "duplicateFieldError" $
  doc "Print a duplicate field error as a string" $
  "e" ~> Strings.concat $ list [
    string "duplicate field: ",
    Core.unName $ project _DuplicateFieldError _DuplicateFieldError_name @@ var "e"]

duplicateRecordTypeFieldNamesError :: TypedTermDefinition (DuplicateRecordTypeFieldNamesError -> String)
duplicateRecordTypeFieldNamesError = define "duplicateRecordTypeFieldNamesError" $
  doc "Print a duplicate record type field names error as a string" $
  "e" ~> Strings.concat $ list [
    string "duplicate field in record type: ",
    Core.unName $ project _DuplicateRecordTypeFieldNamesError _DuplicateRecordTypeFieldNamesError_name @@ var "e"]

duplicateUnionTypeFieldNamesError :: TypedTermDefinition (DuplicateUnionTypeFieldNamesError -> String)
duplicateUnionTypeFieldNamesError = define "duplicateUnionTypeFieldNamesError" $
  doc "Print a duplicate union type field names error as a string" $
  "e" ~> Strings.concat $ list [
    string "duplicate field in union type: ",
    Core.unName $ project _DuplicateUnionTypeFieldNamesError _DuplicateUnionTypeFieldNamesError_name @@ var "e"]

emptyCaseStatementError :: TypedTermDefinition (EmptyCaseStatementError -> String)
emptyCaseStatementError = define "emptyCaseStatementError" $
  doc "Print an empty case statement error as a string" $
  "e" ~> Strings.concat $ list [
    string "empty case statement for type: ",
    Core.unName $ project _EmptyCaseStatementError _EmptyCaseStatementError_typeName @@ var "e"]

emptyLetBindingsError :: TypedTermDefinition (EmptyLetBindingsError -> String)
emptyLetBindingsError = define "emptyLetBindingsError" $
  doc "Print an empty let bindings error as a string" $
  "e" ~> string "let expression with no bindings"

emptyRecordTypeError :: TypedTermDefinition (EmptyRecordTypeError -> String)
emptyRecordTypeError = define "emptyRecordTypeError" $
  doc "Print an empty record type error as a string" $
  "e" ~> string "record type with no fields (use TypeUnit instead)"

emptyTermAnnotationError :: TypedTermDefinition (EmptyTermAnnotationError -> String)
emptyTermAnnotationError = define "emptyTermAnnotationError" $
  doc "Print an empty term annotation error as a string" $
  "e" ~> string "term annotation with empty annotation map"

emptyTypeAnnotationError :: TypedTermDefinition (EmptyTypeAnnotationError -> String)
emptyTypeAnnotationError = define "emptyTypeAnnotationError" $
  doc "Print an empty type annotation error as a string" $
  "e" ~> string "type annotation with empty annotation map"

emptyTypeNameInTermError :: TypedTermDefinition (EmptyTypeNameInTermError -> String)
emptyTypeNameInTermError = define "emptyTypeNameInTermError" $
  doc "Print an empty type name in term error as a string" $
  "e" ~> string "term with empty type name"

emptyUnionTypeError :: TypedTermDefinition (EmptyUnionTypeError -> String)
emptyUnionTypeError = define "emptyUnionTypeError" $
  doc "Print an empty union type error as a string" $
  "e" ~> string "union type with no alternatives (use TypeVoid instead)"

extraRecordFieldsError :: TypedTermDefinition (ExtraRecordFieldsError -> String)
extraRecordFieldsError = define "extraRecordFieldsError" $
  doc "Print an extra record fields error as a string" $
  "e" ~>
  "tname" <~ project _ExtraRecordFieldsError _ExtraRecordFieldsError_typeName @@ var "e" $
  "fieldNames" <~ project _ExtraRecordFieldsError _ExtraRecordFieldsError_fieldNames @@ var "e" $
  Strings.concat $ list [
    string "record term for type ",
    Core.unName $ var "tname",
    string " supplies undeclared field(s): ",
    Strings.join (string ", ") (Lists.map (reify Core.unName) (var "fieldNames"))]

invalidForallParameterNameError :: TypedTermDefinition (InvalidForallParameterNameError -> String)
invalidForallParameterNameError = define "invalidForallParameterNameError" $
  doc "Print an invalid forall parameter name error as a string" $
  "e" ~> Strings.concat $ list [
    string "invalid forall parameter name: ",
    Core.unName $ project _InvalidForallParameterNameError _InvalidForallParameterNameError_name @@ var "e"]

invalidLambdaParameterNameError :: TypedTermDefinition (InvalidLambdaParameterNameError -> String)
invalidLambdaParameterNameError = define "invalidLambdaParameterNameError" $
  doc "Print an invalid lambda parameter name error as a string" $
  "e" ~> Strings.concat $ list [
    string "invalid lambda parameter name: ",
    Core.unName $ project _InvalidLambdaParameterNameError _InvalidLambdaParameterNameError_name @@ var "e"]

invalidLetBindingNameError :: TypedTermDefinition (InvalidLetBindingNameError -> String)
invalidLetBindingNameError = define "invalidLetBindingNameError" $
  doc "Print an invalid let binding name error as a string" $
  "e" ~> Strings.concat $ list [
    string "invalid let binding name: ",
    Core.unName $ project _InvalidLetBindingNameError _InvalidLetBindingNameError_name @@ var "e"]

invalidTermError :: TypedTermDefinition (InvalidTermError -> String)
invalidTermError = define "invalidTermError" $
  doc "Print an invalid term error as a string" $
  "e" ~> Strings.concat2 (string "invalid term: ") $
    match _InvalidTermError (var "e") Nothing [
      _InvalidTermError_constantCondition>>: constantConditionError,
      _InvalidTermError_duplicateBinding>>: duplicateBindingError,
      _InvalidTermError_duplicateField>>: duplicateFieldError,
      _InvalidTermError_emptyCaseStatement>>: emptyCaseStatementError,
      _InvalidTermError_emptyLetBindings>>: emptyLetBindingsError,
      _InvalidTermError_emptyTermAnnotation>>: emptyTermAnnotationError,
      _InvalidTermError_emptyTypeNameInTerm>>: emptyTypeNameInTermError,
      _InvalidTermError_extraRecordFields>>: extraRecordFieldsError,
      _InvalidTermError_invalidLambdaParameterName>>: invalidLambdaParameterNameError,
      _InvalidTermError_invalidLetBindingName>>: invalidLetBindingNameError,
      _InvalidTermError_invalidTypeLambdaParameterName>>: invalidTypeLambdaParameterNameError,
      _InvalidTermError_missingCaseBranches>>: missingCaseBranchesError,
      _InvalidTermError_missingRecordFields>>: missingRecordFieldsError,
      _InvalidTermError_nestedTermAnnotation>>: nestedTermAnnotationError,
      _InvalidTermError_nominalTypeKindMismatch>>: nominalTypeKindMismatchError,
      _InvalidTermError_nonTotalRecursion>>: nonTotalRecursionError,
      _InvalidTermError_redundantWrapUnwrap>>: redundantWrapUnwrapError,
      _InvalidTermError_selfApplication>>: selfApplicationError,
      _InvalidTermError_termVariableShadowing>>: termVariableShadowingError,
      _InvalidTermError_typeVariableShadowingInTypeLambda>>: typeVariableShadowingInTypeLambdaError,
      _InvalidTermError_undeclaredVariant>>: undeclaredVariantError,
      _InvalidTermError_undefinedTermVariable>>: undefinedTermVariableError,
      _InvalidTermError_undefinedTypeVariableInBindingType>>: undefinedTypeVariableInBindingTypeError,
      _InvalidTermError_undefinedTypeVariableInLambdaDomain>>: undefinedTypeVariableInLambdaDomainError,
      _InvalidTermError_undefinedTypeVariableInTypeApplication>>: undefinedTypeVariableInTypeApplicationError,
      _InvalidTermError_unknownCaseAlternative>>: unknownCaseAlternativeError,
      _InvalidTermError_unknownPrimitiveName>>: unknownPrimitiveNameError,
      _InvalidTermError_unknownProjectedField>>: unknownProjectedFieldError,
      _InvalidTermError_unnecessaryIdentityApplication>>: unnecessaryIdentityApplicationError,
      _InvalidTermError_unresolvedNominalType>>: unresolvedNominalTypeError,
      _InvalidTermError_untypedTermVariable>>: untypedTermVariableError]

-- ============================================================================
-- Type validation error show functions
-- ============================================================================

invalidTypeError :: TypedTermDefinition (InvalidTypeError -> String)
invalidTypeError = define "invalidTypeError" $
  doc "Print an invalid type error as a string" $
  "e" ~> Strings.concat2 (string "invalid type: ") $
    match _InvalidTypeError (var "e") Nothing [
      _InvalidTypeError_duplicateRecordTypeFieldNames>>: duplicateRecordTypeFieldNamesError,
      _InvalidTypeError_duplicateUnionTypeFieldNames>>: duplicateUnionTypeFieldNamesError,
      _InvalidTypeError_emptyRecordType>>: emptyRecordTypeError,
      _InvalidTypeError_emptyTypeAnnotation>>: emptyTypeAnnotationError,
      _InvalidTypeError_emptyUnionType>>: emptyUnionTypeError,
      _InvalidTypeError_invalidForallParameterName>>: invalidForallParameterNameError,
      _InvalidTypeError_invalidTypeSchemeVariableName>>: invalidTypeSchemeVariableNameError,
      _InvalidTypeError_nestedTypeAnnotation>>: nestedTypeAnnotationError,
      _InvalidTypeError_nonComparableMapKeyType>>: nonComparableMapKeyTypeError,
      _InvalidTypeError_nonComparableSetElementType>>: nonComparableSetElementTypeError,
      _InvalidTypeError_singleVariantUnion>>: singleVariantUnionError,
      _InvalidTypeError_typeVariableShadowingInForall>>: typeVariableShadowingInForallError,
      _InvalidTypeError_undefinedTypeVariable>>: undefinedTypeVariableError,
      _InvalidTypeError_voidInNonBottomPosition>>: voidInNonBottomPositionError]

invalidTypeLambdaParameterNameError :: TypedTermDefinition (InvalidTypeLambdaParameterNameError -> String)
invalidTypeLambdaParameterNameError = define "invalidTypeLambdaParameterNameError" $
  doc "Print an invalid type lambda parameter name error as a string" $
  "e" ~> Strings.concat $ list [
    string "invalid type lambda parameter name: ",
    Core.unName $ project _InvalidTypeLambdaParameterNameError _InvalidTypeLambdaParameterNameError_name @@ var "e"]

invalidTypeSchemeVariableNameError :: TypedTermDefinition (InvalidTypeSchemeVariableNameError -> String)
invalidTypeSchemeVariableNameError = define "invalidTypeSchemeVariableNameError" $
  doc "Print an invalid type scheme variable name error as a string" $
  "e" ~> Strings.concat $ list [
    string "invalid type scheme variable name: ",
    Core.unName $ project _InvalidTypeSchemeVariableNameError _InvalidTypeSchemeVariableNameError_name @@ var "e"]

missingCaseBranchesError :: TypedTermDefinition (MissingCaseBranchesError -> String)
missingCaseBranchesError = define "missingCaseBranchesError" $
  doc "Print a missing case branches error as a string" $
  "e" ~>
  "tname" <~ project _MissingCaseBranchesError _MissingCaseBranchesError_typeName @@ var "e" $
  "variantNames" <~ project _MissingCaseBranchesError _MissingCaseBranchesError_variantNames @@ var "e" $
  Strings.concat $ list [
    string "case statement for type ",
    Core.unName $ var "tname",
    string " does not cover variant(s): ",
    Strings.join (string ", ") (Lists.map (reify Core.unName) (var "variantNames"))]

missingRecordFieldsError :: TypedTermDefinition (MissingRecordFieldsError -> String)
missingRecordFieldsError = define "missingRecordFieldsError" $
  doc "Print a missing record fields error as a string" $
  "e" ~>
  "tname" <~ project _MissingRecordFieldsError _MissingRecordFieldsError_typeName @@ var "e" $
  "fieldNames" <~ project _MissingRecordFieldsError _MissingRecordFieldsError_fieldNames @@ var "e" $
  Strings.concat $ list [
    string "record term for type ",
    Core.unName $ var "tname",
    string " is missing declared field(s): ",
    Strings.join (string ", ") (Lists.map (reify Core.unName) (var "fieldNames"))]

nestedTermAnnotationError :: TypedTermDefinition (NestedTermAnnotationError -> String)
nestedTermAnnotationError = define "nestedTermAnnotationError" $
  doc "Print a nested term annotation error as a string" $
  "e" ~> string "nested term annotations should be merged"

nestedTypeAnnotationError :: TypedTermDefinition (NestedTypeAnnotationError -> String)
nestedTypeAnnotationError = define "nestedTypeAnnotationError" $
  doc "Print a nested type annotation error as a string" $
  "e" ~> string "nested type annotations should be merged"

nominalTypeKindMismatchError :: TypedTermDefinition (NominalTypeKindMismatchError -> String)
nominalTypeKindMismatchError = define "nominalTypeKindMismatchError" $
  doc "Print a nominal type kind mismatch error as a string" $
  "e" ~>
  "tname" <~ project _NominalTypeKindMismatchError _NominalTypeKindMismatchError_typeName @@ var "e" $
  "expected" <~ project _NominalTypeKindMismatchError _NominalTypeKindMismatchError_expectedVariant @@ var "e" $
  "actual" <~ project _NominalTypeKindMismatchError _NominalTypeKindMismatchError_actualVariant @@ var "e" $
  Strings.concat $ list [
    string "type name ",
    Core.unName $ var "tname",
    string " is expected to be a ",
    PrintVariants.typeVariant @@ var "expected",
    string " type, but resolves to a ",
    PrintVariants.typeVariant @@ var "actual",
    string " type"]

nonComparableMapKeyTypeError :: TypedTermDefinition (NonComparableMapKeyTypeError -> String)
nonComparableMapKeyTypeError = define "nonComparableMapKeyTypeError" $
  doc "Print a non-comparable map key type error as a string" $
  "e" ~> Strings.concat $ list [
    string "map key type is not comparable (it contains a function or effect type): ",
    PrintCore.type_ @@ (project _NonComparableMapKeyTypeError _NonComparableMapKeyTypeError_keyType @@ var "e")]

nonComparableSetElementTypeError :: TypedTermDefinition (NonComparableSetElementTypeError -> String)
nonComparableSetElementTypeError = define "nonComparableSetElementTypeError" $
  doc "Print a non-comparable set element type error as a string" $
  "e" ~> Strings.concat $ list [
    string "set element type is not comparable (it contains a function or effect type): ",
    PrintCore.type_ @@ (project _NonComparableSetElementTypeError _NonComparableSetElementTypeError_elementType @@ var "e")]

nonTotalRecursionError :: TypedTermDefinition (NonTotalRecursionError -> String)
nonTotalRecursionError = define "nonTotalRecursionError" $
  doc "Print a non-total recursion error as a string" $
  "e" ~> Strings.concat $ list [
    string "recursive definition ",
    Core.unName $ project _NonTotalRecursionError _NonTotalRecursionError_member @@ var "e",
    string " (in ",
    Core.unName $ project _NonTotalRecursionError _NonTotalRecursionError_definition @@ var "e",
    string ") is neither structural nor bounded by a decreasing fuel parameter; recursive group: ",
    Strings.join (string ", ") $
      Lists.map ("n" ~> Core.unName (var "n")) $
        project _NonTotalRecursionError _NonTotalRecursionError_group @@ var "e"]

redundantWrapUnwrapError :: TypedTermDefinition (RedundantWrapUnwrapError -> String)
redundantWrapUnwrapError = define "redundantWrapUnwrapError" $
  doc "Print a redundant wrap/unwrap error as a string" $
  "e" ~> Strings.concat $ list [
    string "redundant wrap/unwrap for type: ",
    Core.unName $ project _RedundantWrapUnwrapError _RedundantWrapUnwrapError_typeName @@ var "e"]

selfApplicationError :: TypedTermDefinition (SelfApplicationError -> String)
selfApplicationError = define "selfApplicationError" $
  doc "Print a self-application error as a string" $
  "e" ~> Strings.concat $ list [
    string "self-application of variable: ",
    Core.unName $ project _SelfApplicationError _SelfApplicationError_name @@ var "e"]

singleVariantUnionError :: TypedTermDefinition (SingleVariantUnionError -> String)
singleVariantUnionError = define "singleVariantUnionError" $
  doc "Print a single variant union error as a string" $
  "e" ~> Strings.concat $ list [
    string "union type with single variant: ",
    Core.unName $ project _SingleVariantUnionError _SingleVariantUnionError_fieldName @@ var "e"]

termVariableShadowingError :: TypedTermDefinition (TermVariableShadowingError -> String)
termVariableShadowingError = define "termVariableShadowingError" $
  doc "Print a term variable shadowing error as a string" $
  "e" ~> Strings.concat $ list [
    string "variable shadowing: ",
    Core.unName $ project _TermVariableShadowingError _TermVariableShadowingError_name @@ var "e"]

typeVariableShadowingInForallError :: TypedTermDefinition (TypeVariableShadowingInForallError -> String)
typeVariableShadowingInForallError = define "typeVariableShadowingInForallError" $
  doc "Print a type variable shadowing in forall error as a string" $
  "e" ~> Strings.concat $ list [
    string "type variable shadowing in forall: ",
    Core.unName $ project _TypeVariableShadowingInForallError _TypeVariableShadowingInForallError_name @@ var "e"]

typeVariableShadowingInTypeLambdaError :: TypedTermDefinition (TypeVariableShadowingInTypeLambdaError -> String)
typeVariableShadowingInTypeLambdaError = define "typeVariableShadowingInTypeLambdaError" $
  doc "Print a type variable shadowing in type lambda error as a string" $
  "e" ~> Strings.concat $ list [
    string "type variable shadowing in type lambda: ",
    Core.unName $ project _TypeVariableShadowingInTypeLambdaError _TypeVariableShadowingInTypeLambdaError_name @@ var "e"]

undeclaredVariantError :: TypedTermDefinition (UndeclaredVariantError -> String)
undeclaredVariantError = define "undeclaredVariantError" $
  doc "Print an undeclared variant error as a string" $
  "e" ~>
  "tname" <~ project _UndeclaredVariantError _UndeclaredVariantError_typeName @@ var "e" $
  "vname" <~ project _UndeclaredVariantError _UndeclaredVariantError_variantName @@ var "e" $
  Strings.concat $ list [
    string "injected variant ",
    Core.unName $ var "vname",
    string " is not declared by union type ",
    Core.unName $ var "tname"]

undefinedFieldError :: TypedTermDefinition (UndefinedFieldError -> String)
undefinedFieldError = define "undefinedFieldError" $
  doc "Print an undefined field error as a string" $
  "e" ~>
  "fname" <~ project _UndefinedFieldError _UndefinedFieldError_fieldName @@ var "e" $
  "tname" <~ project _UndefinedFieldError _UndefinedFieldError_typeName @@ var "e" $
  Strings.concat $ list [
    string "no such field \"",
    Core.unName $ var "fname",
    string "\" in type \"",
    Core.unName $ var "tname",
    string "\""]

undefinedTermVariableError :: TypedTermDefinition (UndefinedTermVariableError -> String)
undefinedTermVariableError = define "undefinedTermVariableError" $
  doc "Print an undefined term variable error as a string" $
  "e" ~> Strings.concat $ list [
    string "undefined term variable: ",
    Core.unName $ project _UndefinedTermVariableError _UndefinedTermVariableError_name @@ var "e"]

undefinedTypeVariableError :: TypedTermDefinition (UndefinedTypeVariableError -> String)
undefinedTypeVariableError = define "undefinedTypeVariableError" $
  doc "Print an undefined type variable error as a string" $
  "e" ~> Strings.concat $ list [
    string "undefined type variable: ",
    Core.unName $ project _UndefinedTypeVariableError _UndefinedTypeVariableError_name @@ var "e"]

undefinedTypeVariableInBindingTypeError :: TypedTermDefinition (UndefinedTypeVariableInBindingTypeError -> String)
undefinedTypeVariableInBindingTypeError = define "undefinedTypeVariableInBindingTypeError" $
  doc "Print an undefined type variable in binding type error as a string" $
  "e" ~> Strings.concat $ list [
    string "undefined type variable in binding type: ",
    Core.unName $ project _UndefinedTypeVariableInBindingTypeError _UndefinedTypeVariableInBindingTypeError_name @@ var "e"]

undefinedTypeVariableInLambdaDomainError :: TypedTermDefinition (UndefinedTypeVariableInLambdaDomainError -> String)
undefinedTypeVariableInLambdaDomainError = define "undefinedTypeVariableInLambdaDomainError" $
  doc "Print an undefined type variable in lambda domain error as a string" $
  "e" ~> Strings.concat $ list [
    string "undefined type variable in lambda domain: ",
    Core.unName $ project _UndefinedTypeVariableInLambdaDomainError _UndefinedTypeVariableInLambdaDomainError_name @@ var "e"]

undefinedTypeVariableInTypeApplicationError :: TypedTermDefinition (UndefinedTypeVariableInTypeApplicationError -> String)
undefinedTypeVariableInTypeApplicationError = define "undefinedTypeVariableInTypeApplicationError" $
  doc "Print an undefined type variable in type application error as a string" $
  "e" ~> Strings.concat $ list [
    string "undefined type variable in type application: ",
    Core.unName $ project _UndefinedTypeVariableInTypeApplicationError _UndefinedTypeVariableInTypeApplicationError_name @@ var "e"]

unexpectedTermVariantError :: TypedTermDefinition (UnexpectedTermVariantError -> String)
unexpectedTermVariantError = define "unexpectedTermVariantError" $
  doc "Print an unexpected term variant error as a string" $
  "e" ~>
  "expected" <~ project _UnexpectedTermVariantError _UnexpectedTermVariantError_expectedVariant @@ var "e" $
  "actual" <~ project _UnexpectedTermVariantError _UnexpectedTermVariantError_actualTerm @@ var "e" $
  Strings.concat $ list [
    string "expected ",
    PrintVariants.termVariant @@ var "expected",
    string " term but found ",
    PrintCore.term @@ var "actual"]

unexpectedTypeVariantError :: TypedTermDefinition (UnexpectedTypeVariantError -> String)
unexpectedTypeVariantError = define "unexpectedTypeVariantError" $
  doc "Print an unexpected type variant error as a string" $
  "e" ~>
  "expected" <~ project _UnexpectedTypeVariantError _UnexpectedTypeVariantError_expectedVariant @@ var "e" $
  "actual" <~ project _UnexpectedTypeVariantError _UnexpectedTypeVariantError_actualType @@ var "e" $
  Strings.concat $ list [
    string "expected ",
    PrintVariants.typeVariant @@ var "expected",
    string " type but found ",
    PrintCore.type_ @@ var "actual"]

-- ============================================================================
-- Term validation error show functions
-- ============================================================================

unknownCaseAlternativeError :: TypedTermDefinition (UnknownCaseAlternativeError -> String)
unknownCaseAlternativeError = define "unknownCaseAlternativeError" $
  doc "Print an unknown case alternative error as a string" $
  "e" ~>
  "tname" <~ project _UnknownCaseAlternativeError _UnknownCaseAlternativeError_typeName @@ var "e" $
  "name" <~ project _UnknownCaseAlternativeError _UnknownCaseAlternativeError_name @@ var "e" $
  Strings.concat $ list [
    string "case alternative ",
    Core.unName $ var "name",
    string " is not a variant of type ",
    Core.unName $ var "tname"]

unknownPrimitiveNameError :: TypedTermDefinition (UnknownPrimitiveNameError -> String)
unknownPrimitiveNameError = define "unknownPrimitiveNameError" $
  doc "Print an unknown primitive name error as a string" $
  "e" ~> Strings.concat $ list [
    string "unknown primitive: ",
    Core.unName $ project _UnknownPrimitiveNameError _UnknownPrimitiveNameError_name @@ var "e"]

unknownProjectedFieldError :: TypedTermDefinition (UnknownProjectedFieldError -> String)
unknownProjectedFieldError = define "unknownProjectedFieldError" $
  doc "Print an unknown projected field error as a string" $
  "e" ~>
  "tname" <~ project _UnknownProjectedFieldError _UnknownProjectedFieldError_typeName @@ var "e" $
  "fname" <~ project _UnknownProjectedFieldError _UnknownProjectedFieldError_fieldName @@ var "e" $
  Strings.concat $ list [
    string "projected field ",
    Core.unName $ var "fname",
    string " is not declared by record type ",
    Core.unName $ var "tname"]

unnecessaryIdentityApplicationError :: TypedTermDefinition (UnnecessaryIdentityApplicationError -> String)
unnecessaryIdentityApplicationError = define "unnecessaryIdentityApplicationError" $
  doc "Print an unnecessary identity application error as a string" $
  "e" ~> string "unnecessary application of identity lambda"

unresolvedNominalTypeError :: TypedTermDefinition (UnresolvedNominalTypeError -> String)
unresolvedNominalTypeError = define "unresolvedNominalTypeError" $
  doc "Print an unresolved nominal type error as a string" $
  "e" ~> Strings.concat $ list [
    string "type name does not resolve to any declared type: ",
    Core.unName $ project _UnresolvedNominalTypeError _UnresolvedNominalTypeError_typeName @@ var "e"]

untypedTermVariableError :: TypedTermDefinition (UntypedTermVariableError -> String)
untypedTermVariableError = define "untypedTermVariableError" $
  doc "Print an untyped term variable error as a string" $
  "e" ~> Strings.concat $ list [
    string "untyped term variable: ",
    Core.unName $ project _UntypedTermVariableError _UntypedTermVariableError_name @@ var "e"]

voidInNonBottomPositionError :: TypedTermDefinition (VoidInNonBottomPositionError -> String)
voidInNonBottomPositionError = define "voidInNonBottomPositionError" $
  doc "Print a void in non-bottom position error as a string" $
  "e" ~> string "TypeVoid in a position where no value can be constructed"
