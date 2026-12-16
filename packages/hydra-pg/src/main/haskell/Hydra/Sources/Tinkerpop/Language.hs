{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Tinkerpop.Language where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
import           Hydra.Core.File (_FileExtension)
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                   as Phantoms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Annotations                     as Annotations
import qualified Hydra.Core.Overlay.Haskell.Bootstrap                       as Bootstrap
import qualified Hydra.Core.Overlay.Haskell.Dsl.LiteralTypes                    as LiteralTypes
import qualified Hydra.Core.Overlay.Haskell.Dsl.Literals                        as Literals
import qualified Hydra.Core.Dsl.Paths                      as Paths
import qualified Hydra.Core.Dsl.Ast                        as Ast
import qualified Hydra.Core.Overlay.Haskell.Dsl.Base                       as MetaBase
import qualified Hydra.Core.Dsl.Coders                     as Coders
import qualified Hydra.Core.Dsl.Util                    as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core                       as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Graph                      as Graph
import qualified Hydra.Core.Dsl.Json.Model                       as Json
import qualified Hydra.Core.Dsl.Lib.Chars                  as Chars
import qualified Hydra.Core.Dsl.Lib.Eithers                as Eithers
import qualified Hydra.Core.Dsl.Lib.Equality               as Equality
import qualified Hydra.Core.Dsl.Lib.Lists                  as Lists
import qualified Hydra.Core.Dsl.Lib.Literals               as Literals
import qualified Hydra.Core.Dsl.Lib.Logic                  as Logic
import qualified Hydra.Core.Dsl.Lib.Maps                   as Maps
import qualified Hydra.Core.Dsl.Lib.Math                   as Math
import qualified Hydra.Core.Dsl.Lib.Optionals                 as Optionals
import qualified Hydra.Core.Dsl.Lib.Pairs                  as Pairs
import qualified Hydra.Core.Dsl.Lib.Sets                   as Sets
import qualified Hydra.Core.Dsl.Packaging                     as Packaging
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms                      as MetaTerms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                    as Testing
import qualified Hydra.Core.Dsl.Topology                   as Topology
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types                      as MetaTypes
import qualified Hydra.Core.Dsl.Typing                     as Typing
import qualified Hydra.Core.Dsl.Util                       as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants                   as Variants
import qualified Hydra.Core.Overlay.Haskell.Dsl.Prims                           as Prims
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Tabular                         as Tabular
import qualified Hydra.Core.Overlay.Haskell.Dsl.Terms                           as Terms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Tests                           as Tests
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types                           as Types
import qualified Hydra.Sources.Kernel.Terms.Adapt           as Adapt
import qualified Hydra.Sources.Kernel.Terms.All            as KernelTerms
import qualified Hydra.Sources.Kernel.Terms.Annotations    as Annotations
import qualified Hydra.Sources.Kernel.Terms.Arity          as Arity
import qualified Hydra.Sources.Kernel.Terms.Checking       as Checking
import qualified Hydra.Sources.Kernel.Terms.Constants      as Constants
import qualified Hydra.Sources.Kernel.Terms.Extract.Core   as ExtractCore
import qualified Hydra.Sources.Kernel.Terms.Extract.Util   as ExtractUtil
import qualified Hydra.Sources.Kernel.Terms.Formatting     as Formatting
import qualified Hydra.Sources.Kernel.Terms.Inference      as Inference
import qualified Hydra.Sources.Kernel.Terms.Languages      as Languages
import qualified Hydra.Sources.Kernel.Terms.Lexical        as Lexical
import qualified Hydra.Sources.Kernel.Terms.Literals       as Literals
import qualified Hydra.Sources.Kernel.Terms.Names          as Names
import qualified Hydra.Sources.Kernel.Terms.Reduction      as Reduction
import qualified Hydra.Sources.Kernel.Terms.Reflect        as Reflect
import qualified Hydra.Sources.Kernel.Terms.Strip          as Strip
import qualified Hydra.Sources.Kernel.Terms.Serialization  as Serialization
import qualified Hydra.Sources.Kernel.Terms.Print.Paths as PrintPaths
import qualified Hydra.Sources.Kernel.Terms.Print.Core      as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Print.Graph     as PrintGraph
import qualified Hydra.Sources.Kernel.Terms.Print.Variants  as PrintVariants
import qualified Hydra.Sources.Kernel.Terms.Print.Typing    as PrintTyping
import qualified Hydra.Sources.Kernel.Terms.Sorting        as Sorting
import qualified Hydra.Sources.Kernel.Terms.Substitution   as Substitution
import qualified Hydra.Sources.Kernel.Terms.Templates      as Templates
import qualified Hydra.Sources.Kernel.Terms.Unification    as Unification
import qualified Hydra.Sources.Kernel.Types.All            as KernelTypes
import           Prelude hiding ((++))
import qualified Data.Int                                  as I
import qualified Data.List                                 as L
import qualified Data.Map                                  as M
import qualified Data.Set                                  as S
import qualified Data.Maybe                                as Y

-- Additional imports
import qualified Hydra.Pg.Tinkerpop.Features as TF
import qualified Hydra.Sources.Tinkerpop.Features as TinkerpopFeatures


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.pg.tinkerpop.language"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.coders", ModuleName "hydra.core.file", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.model", ModuleName "hydra.core.strip", ModuleName "hydra.core.util", ModuleName "hydra.core.variants", ModuleName "hydra.pg.tinkerpop.features"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Language constraints based on TinkerPop Graph.Features")}
  where
    definitions = [
      toDefinition tinkerpopLanguage]


-- | Populate language constraints based on TinkerPop Graph.Features.
-- Note: although Graph.Features is phrased such that it defaults to supporting features not explicitly mentioned,
--       for Hydra we cannot support a term or type pattern unless it is provably safe in the target environment.
--       Otherwise, generated expressions could cause failure during runtime operations.
-- Also note that extra features are required on top of Graph.Features, again for reasons of completeness.
tinkerpopLanguage :: TypedTermDefinition (LanguageName -> TF.Features -> TF.ExtraFeatures a -> Language)
tinkerpopLanguage = define "tinkerpopLanguage" $
  doc "Populate language constraints based on TinkerPop Graph.Features" $
  lambda "name" $ lambda "features" $ lambda "extras" $ lets [
    -- Extract vertex property data type features
    "vpFeatures">:
      project TF._VertexPropertyFeatures TF._VertexPropertyFeatures_dataTypeFeatures @@
        (project TF._VertexFeatures TF._VertexFeatures_properties @@
          (project TF._Features TF._Features_vertex @@ var "features")),

    -- Helper: conditional inclusion
    "cond">: lambda "v" $ lambda "b" $
      Logic.ifElse (var "b") (Optionals.given (var "v")) nothing,

    -- Whether lists are supported (any array type is supported)
    "supportsLists">:
      Logic.or (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsBooleanArrayValues @@ var "vpFeatures")
        (Logic.or (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsByteArrayValues @@ var "vpFeatures")
        (Logic.or (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsDoubleArrayValues @@ var "vpFeatures")
        (Logic.or (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsFloatArrayValues @@ var "vpFeatures")
        (Logic.or (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsIntegerArrayValues @@ var "vpFeatures")
        (Logic.or (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsLongArrayValues @@ var "vpFeatures")
          (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsStringArrayValues @@ var "vpFeatures")))))),

    -- Support for at least one of the Graph.Features literal types is assumed.
    "supportsLiterals">: true,

    -- Note: additional constraints are required, beyond Graph.Features, if maps are supported
    "supportsMaps">: project TF._DataTypeFeatures TF._DataTypeFeatures_supportsMapValues @@ var "vpFeatures",


    "literalVariants">: (Sets.fromList (Optionals.givens $ list [
      var "cond" @@ Variants.literalVariantBinary
        @@ (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsByteArrayValues @@ var "vpFeatures"),
      var "cond" @@ Variants.literalVariantBoolean
        @@ (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsBooleanValues @@ var "vpFeatures"),
      var "cond" @@ Variants.literalVariantFloat
        @@ (Logic.or (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsFloatValues @@ var "vpFeatures")
                     (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsDoubleValues @@ var "vpFeatures")),
      var "cond" @@ Variants.literalVariantInteger
        @@ (Logic.or (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsIntegerValues @@ var "vpFeatures")
                     (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsLongValues @@ var "vpFeatures")),
      var "cond" @@ Variants.literalVariantString
        @@ (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsStringValues @@ var "vpFeatures")]) :: TypedTerm (S.Set LiteralVariant)),

    "floatTypes">: (Sets.fromList (Optionals.givens $ list [
      var "cond" @@ Core.floatTypeFloat32
        @@ (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsFloatValues @@ var "vpFeatures"),
      var "cond" @@ Core.floatTypeFloat64
        @@ (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsDoubleValues @@ var "vpFeatures")]) :: TypedTerm (S.Set FloatType)),


    "integerTypes">: (Sets.fromList (Optionals.givens $ list [
      var "cond" @@ Core.integerTypeInt32
        @@ (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsIntegerValues @@ var "vpFeatures"),
      var "cond" @@ Core.integerTypeInt64
        @@ (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsLongValues @@ var "vpFeatures")]) :: TypedTerm (S.Set IntegerType)),

    -- Only lists and literal values may be explicitly supported via Graph.Features.
    "termVariants">: Sets.fromList (Optionals.givens $ list [
      var "cond" @@ Variants.termVariantList @@ var "supportsLists",
      var "cond" @@ Variants.termVariantLiteral @@ var "supportsLiterals",
      var "cond" @@ Variants.termVariantMap @@ var "supportsMaps",
      -- An optional value translates to an absent vertex property
      Optionals.given Variants.termVariantOptional]),

    "typeVariants">: Sets.fromList (Optionals.givens $ list [
      var "cond" @@ Variants.typeVariantList @@ var "supportsLists",
      var "cond" @@ Variants.typeVariantLiteral @@ var "supportsLiterals",
      var "cond" @@ Variants.typeVariantMap @@ var "supportsMaps",
      Optionals.given Variants.typeVariantOptional,
      Optionals.given Variants.typeVariantWrap]),

    "typePredicate">: "typ" ~> lets [
      "dt">: Strip.deannotateType @@ var "typ"] $
      match _Type (var "dt") (Just true) [
        -- Only lists of literal values are supported, as nothing else is mentioned in Graph.Features
        _Type_list>>: "t" ~> match _Type (Strip.deannotateType @@ var "t") (Just false) [
          _Type_literal>>: "lt" ~> match _LiteralType (var "lt") (Just false) [
            _LiteralType_boolean>>: constant
              (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsBooleanArrayValues @@ var "vpFeatures"),
            _LiteralType_float>>: "ft" ~> match _FloatType (var "ft") (Just false) [
              _FloatType_float64>>: constant
                (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsDoubleArrayValues @@ var "vpFeatures"),
              _FloatType_float32>>: constant
                (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsFloatArrayValues @@ var "vpFeatures")],
            _LiteralType_integer>>: "it" ~> match _IntegerType (var "it") (Just false) [
              _IntegerType_uint8>>: constant
                (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsByteArrayValues @@ var "vpFeatures"),
              _IntegerType_int32>>: constant
                (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsIntegerArrayValues @@ var "vpFeatures"),
              _IntegerType_int64>>: constant
                (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsLongArrayValues @@ var "vpFeatures")],
            _LiteralType_string>>: constant
              (project TF._DataTypeFeatures TF._DataTypeFeatures_supportsStringArrayValues @@ var "vpFeatures")]],
        _Type_literal>>: constant true,
        _Type_map>>: "mt" ~>
          project TF._ExtraFeatures TF._ExtraFeatures_supportsMapKey @@ var "extras"
            @@ (project _MapType _MapType_keys @@ var "mt"),
        _Type_wrap>>: constant true,
        _Type_optional>>: "ot" ~> match _Type (Strip.deannotateType @@ var "ot") (Just false) [
          _Type_literal>>: constant true]]] $

  Coders.language
    (var "name")
    (Coders.languageConstraints2
      (var "literalVariants")
      (var "floatTypes")
      (var "integerTypes")
      (var "termVariants")
      (var "typeVariants")
      (var "typePredicate"))
    (Sets.fromList $ list [
      Coders.languageFeaturePartialApplication,
      Coders.languageFeatureNestedCaseStatements,
      Coders.languageFeatureNestedPolymorphicLetBindings])
    (Coders.caseConventions
      Util.caseConventionUpperSnake Util.caseConventionLowerSnake Util.caseConventionPascal
      Util.caseConventionCamel Util.caseConventionLowerSnake Util.caseConventionLowerSnake
      Util.caseConventionCamel Util.caseConventionCamel Util.caseConventionPascal
      Util.caseConventionPascal)
    (wrap _FileExtension (string "groovy"))
