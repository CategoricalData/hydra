
module Hydra.Sources.Kernel.Terms.Reflect where

-- Standard imports for kernel terms modules
import Hydra.Kernel hiding (
  floatTypePrecision, floatTypes, floatValueType,
  integerTypeIsSigned, integerTypePrecision, integerTypes,
  integerValueType, literalType, literalTypeVariant, literalTypes, literalVariant, literalVariants,
  termVariant, termVariants, typeVariant, typeVariants)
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
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms     as Phantoms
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


ns :: ModuleName
ns = ModuleName "hydra.core.reflect"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> (kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just ("Reflection functions for working with term, type, and literal type variants, as well as numeric precision."))}
  where
    definitions = [
      toDefinition floatTypePrecision,
      toDefinition floatTypes,
      toDefinition floatValueType,
      toDefinition integerTypeIsSigned,
      toDefinition integerTypePrecision,
      toDefinition integerTypes,
      toDefinition integerValueType,
      toDefinition literalType,
      toDefinition literalTypeVariant,
      toDefinition literalTypes,
      toDefinition literalVariant,
      toDefinition literalVariants,
      toDefinition termVariant,
      toDefinition termVariants,
      toDefinition typeVariant,
      toDefinition typeVariants]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

floatTypePrecision :: TypedTermDefinition (FloatType -> Precision)
floatTypePrecision = define "floatTypePrecision" $
  doc "Find the precision of a given floating-point type" $
  "ft" ~> match _FloatType (var "ft") Nothing [
    _FloatType_float32>>: constant $ Util.precisionBits $ int32 32,
    _FloatType_float64>>: constant $ Util.precisionBits $ int32 64]

floatTypes :: TypedTermDefinition [FloatType]
floatTypes = define "floatTypes" $
  doc "All floating-point types in a canonical order" $
  list $ injectUnit _FloatType <$> [
    _FloatType_float32,
    _FloatType_float64]

floatValueType :: TypedTermDefinition (FloatValue -> FloatType)
floatValueType = define "floatValueType" $
  doc "Find the float type for a given floating-point value" $
  "fv" ~> match _FloatValue (var "fv") Nothing [
    _FloatValue_float32>>: constant Core.floatTypeFloat32,
    _FloatValue_float64>>: constant Core.floatTypeFloat64]

integerTypeIsSigned :: TypedTermDefinition (IntegerType -> Bool)
integerTypeIsSigned = define "integerTypeIsSigned" $
  doc "Find whether a given integer type is signed (true) or unsigned (false)" $
  "it" ~> match _IntegerType (var "it") Nothing [
    _IntegerType_bigint>>: constant true,
    _IntegerType_int8>>:   constant true,
    _IntegerType_int16>>:  constant true,
    _IntegerType_int32>>:  constant true,
    _IntegerType_int64>>:  constant true,
    _IntegerType_uint8>>:  constant false,
    _IntegerType_uint16>>: constant false,
    _IntegerType_uint32>>: constant false,
    _IntegerType_uint64>>: constant false]

integerTypePrecision :: TypedTermDefinition (IntegerType -> Precision)
integerTypePrecision = define "integerTypePrecision" $
  doc "Find the precision of a given integer type" $
  "it" ~> match _IntegerType (var "it") Nothing [
    _IntegerType_bigint>>: constant Util.precisionArbitrary,
    _IntegerType_int8>>: constant $ Util.precisionBits $ int32 8,
    _IntegerType_int16>>: constant $ Util.precisionBits $ int32 16,
    _IntegerType_int32>>: constant $ Util.precisionBits $ int32 32,
    _IntegerType_int64>>: constant $ Util.precisionBits $ int32 64,
    _IntegerType_uint8>>: constant $ Util.precisionBits $ int32 8,
    _IntegerType_uint16>>: constant $ Util.precisionBits $ int32 16,
    _IntegerType_uint32>>: constant $ Util.precisionBits $ int32 32,
    _IntegerType_uint64>>: constant $ Util.precisionBits $ int32 64]

integerTypes :: TypedTermDefinition [IntegerType]
integerTypes = define "integerTypes" $
  doc "All integer types, in a canonical order" $
  list $ injectUnit _IntegerType <$> [
    _IntegerType_bigint,
    _IntegerType_int8,
    _IntegerType_int16,
    _IntegerType_int32,
    _IntegerType_int64,
    _IntegerType_uint8,
    _IntegerType_uint16,
    _IntegerType_uint32,
    _IntegerType_uint64]

integerValueType :: TypedTermDefinition (IntegerValue -> IntegerType)
integerValueType = define "integerValueType" $
  doc "Find the integer type for a given integer value" $
  "iv" ~> match _IntegerValue (var "iv") Nothing [
    _IntegerValue_bigint>>: constant Core.integerTypeBigint,
    _IntegerValue_int8>>: constant Core.integerTypeInt8,
    _IntegerValue_int16>>: constant Core.integerTypeInt16,
    _IntegerValue_int32>>: constant Core.integerTypeInt32,
    _IntegerValue_int64>>: constant Core.integerTypeInt64,
    _IntegerValue_uint8>>: constant Core.integerTypeUint8,
    _IntegerValue_uint16>>: constant Core.integerTypeUint16,
    _IntegerValue_uint32>>: constant Core.integerTypeUint32,
    _IntegerValue_uint64>>: constant Core.integerTypeUint64]

literalType :: TypedTermDefinition (Literal -> LiteralType)
literalType = define "literalType" $
  doc "Find the literal type for a given literal value" $
  "lit" ~> match _Literal (var "lit") Nothing [
    _Literal_binary>>: constant $ inject _LiteralType _LiteralType_binary unit,
    _Literal_boolean>>: constant $ inject _LiteralType _LiteralType_boolean unit,
    _Literal_decimal>>: constant $ inject _LiteralType _LiteralType_decimal unit,
    _Literal_float>>: injectLambda _LiteralType _LiteralType_float <.> floatValueType,
    _Literal_integer>>: injectLambda _LiteralType _LiteralType_integer <.> integerValueType,
    _Literal_string>>: constant $ inject _LiteralType _LiteralType_string unit]

literalTypeVariant :: TypedTermDefinition (LiteralType -> LiteralVariant)
literalTypeVariant = define "literalTypeVariant" $
  doc "Find the literal type inject (constructor) for a given literal value" $
  "lt" ~> match _LiteralType (var "lt") Nothing [
    _LiteralType_binary>>:  constant $ Variants.literalVariantBinary,
    _LiteralType_boolean>>: constant $ Variants.literalVariantBoolean,
    _LiteralType_decimal>>: constant $ Variants.literalVariantDecimal,
    _LiteralType_float>>:   constant $ Variants.literalVariantFloat,
    _LiteralType_integer>>: constant $ Variants.literalVariantInteger,
    _LiteralType_string>>:  constant $ Variants.literalVariantString]

literalTypes :: TypedTermDefinition [LiteralType]
literalTypes = define "literalTypes" $
  doc "All literal types, in a canonical order" $
  Lists.concat $ list [
    list [
      Core.literalTypeBinary,
      Core.literalTypeBoolean,
      Core.literalTypeDecimal],
    Lists.map (reify Core.literalTypeFloat) (asTerm floatTypes),
    Lists.map (reify Core.literalTypeInteger) (asTerm integerTypes),
    list [
      Core.literalTypeString]]

literalVariant :: TypedTermDefinition (Literal -> LiteralVariant)
literalVariant = define "literalVariant" $
  doc "Find the literal inject (constructor) for a given literal value" $
  literalTypeVariant <.> literalType

literalVariants :: TypedTermDefinition [LiteralVariant]
literalVariants = define "literalVariants" $
  doc "All literal variants, in a canonical order" $
  list $ injectUnit _LiteralVariant <$> [
    _LiteralVariant_binary,
    _LiteralVariant_boolean,
    _LiteralVariant_decimal,
    _LiteralVariant_float,
    _LiteralVariant_integer,
    _LiteralVariant_string]

termVariant :: TypedTermDefinition (Term -> TermVariant)
termVariant = define "termVariant" $
  doc "Find the term inject (constructor) for a given term" $
  "t" ~> match _Term (var "t") Nothing [
    _Term_annotated>>: constant Variants.termVariantAnnotated,
    _Term_application>>: constant Variants.termVariantApplication,
    _Term_cases>>: constant Variants.termVariantCases,
    _Term_either>>: constant Variants.termVariantEither,
    _Term_lambda>>: constant Variants.termVariantLambda,
    _Term_let>>: constant Variants.termVariantLet,
    _Term_list>>: constant Variants.termVariantList,
    _Term_literal>>: constant Variants.termVariantLiteral,
    _Term_map>>: constant Variants.termVariantMap,
    _Term_optional>>: constant Variants.termVariantOptional,
    _Term_pair>>: constant Variants.termVariantPair,
    _Term_project>>: constant Variants.termVariantProject,
    _Term_record>>: constant Variants.termVariantRecord,
    _Term_set>>: constant Variants.termVariantSet,
    _Term_typeApplication>>: constant Variants.termVariantTypeApplication,
    _Term_typeLambda>>: constant Variants.termVariantTypeLambda,
    _Term_inject>>: constant Variants.termVariantInject,
    _Term_unit>>: constant Variants.termVariantUnit,
    _Term_unwrap>>: constant Variants.termVariantUnwrap,
    _Term_variable>>: constant Variants.termVariantVariable,
    _Term_wrap>>: constant Variants.termVariantWrap]

termVariants :: TypedTermDefinition [TermVariant]
termVariants = define "termVariants" $
  doc "All term (expression) variants, in a canonical order" $
  list $ injectUnit _TermVariant <$> [
    _TermVariant_annotated,
    _TermVariant_application,
    _TermVariant_cases,
    _TermVariant_either,
    _TermVariant_lambda,
    _TermVariant_let,
    _TermVariant_list,
    _TermVariant_literal,
    _TermVariant_map,
    _TermVariant_optional,
    _TermVariant_pair,
    _TermVariant_project,
    _TermVariant_record,
    _TermVariant_set,
    _TermVariant_typeLambda,
    _TermVariant_typeApplication,
    _TermVariant_inject,
    _TermVariant_unit,
    _TermVariant_unwrap,
    _TermVariant_variable,
    _TermVariant_wrap]

typeVariant :: TypedTermDefinition (Type -> TypeVariant)
typeVariant = define "typeVariant" $
  doc "Find the type inject (constructor) for a given type" $
  "typ" ~> match _Type (var "typ") Nothing [
    _Type_annotated>>: constant Variants.typeVariantAnnotated,
    _Type_application>>: constant Variants.typeVariantApplication,
    _Type_effect>>: constant Variants.typeVariantEffect,
    _Type_either>>: constant Variants.typeVariantEither,
    _Type_forall>>: constant Variants.typeVariantForall,
    _Type_function>>: constant Variants.typeVariantFunction,
    _Type_list>>: constant Variants.typeVariantList,
    _Type_literal>>: constant Variants.typeVariantLiteral,
    _Type_map>>: constant Variants.typeVariantMap,
    _Type_optional>>: constant Variants.typeVariantOptional,
    _Type_pair>>: constant Variants.typeVariantPair,
    _Type_record>>: constant Variants.typeVariantRecord,
    _Type_set>>: constant Variants.typeVariantSet,
    _Type_union>>: constant Variants.typeVariantUnion,
    _Type_unit>>: constant Variants.typeVariantUnit,
    _Type_variable>>: constant Variants.typeVariantVariable,
    _Type_void>>: constant Variants.typeVariantVoid,
    _Type_wrap>>: constant Variants.typeVariantWrap]

typeVariants :: TypedTermDefinition [TypeVariant]
typeVariants = define "typeVariants" $
  doc "All type variants, in a canonical order" $
  list $ injectUnit _TypeVariant <$> [
    _TypeVariant_annotated,
    _TypeVariant_application,
    _TypeVariant_effect,
    _TypeVariant_either,
    _TypeVariant_forall,
    _TypeVariant_function,
    _TypeVariant_list,
    _TypeVariant_literal,
    _TypeVariant_map,
    _TypeVariant_optional,
    _TypeVariant_pair,
    _TypeVariant_record,
    _TypeVariant_set,
    _TypeVariant_union,
    _TypeVariant_unit,
    _TypeVariant_variable,
    _TypeVariant_void,
    _TypeVariant_wrap]
