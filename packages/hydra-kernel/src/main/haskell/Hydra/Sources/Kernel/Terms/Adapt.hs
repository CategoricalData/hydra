{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Kernel.Terms.Adapt where

-- Standard imports for kernel terms modules
import Hydra.Kernel hiding (
  adaptFloatType, adaptDataGraph, adaptGraphSchema, adaptIntegerType, adaptLambdaDomains, adaptLiteral,
  adaptLiteralType, adaptLiteralTypesMap, adaptLiteralValue, adaptNestedTypes, adaptPrimitive,
  adaptTerm, adaptTermForLanguage, adaptTermSignature, adaptType, adaptTypeForLanguage, adaptTypeScheme,
  composeCoders, dataGraphToDefinitions, literalTypeSupported,
  prepareFloatType, prepareIntegerType, prepareLiteralType, prepareType, prepareSame,
  pushTypeAppsInward, schemaGraphToDefinitions,
  simpleLanguageAdapter, termAlternatives, typeAlternatives)
import qualified Hydra.Core.Dsl.Paths    as Paths
import qualified Hydra.Core.Overlay.Haskell.Dsl.Annotations       as Annotations
import qualified Hydra.Sources.Kernel.Terms.Annotations as KernelAnnotations
import qualified Hydra.Core.Dsl.Ast          as Ast
import qualified Hydra.Core.Overlay.Haskell.Bootstrap         as Bootstrap
import qualified Hydra.Core.Dsl.Coders       as Coders
import qualified Hydra.Core.Dsl.Util      as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core         as Core
import qualified Hydra.Core.Dsl.Errors       as Error
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Graph        as Graph
import qualified Hydra.Core.Dsl.Json.Model         as Json
import qualified Hydra.Core.Dsl.Lib.Chars    as Chars
import qualified Hydra.Core.Dsl.Lib.Eithers  as Eithers
import qualified Hydra.Core.Dsl.Lib.Equality as Equality
import qualified Hydra.Core.Dsl.Lib.Functions as Functions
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
import qualified Hydra.Core.Dsl.Errors       as Error
import           Hydra.Sources.Kernel.Types.All
import           Prelude hiding ((++))
import qualified Data.Int                    as I
import qualified Data.List                   as L
import qualified Data.Map                    as M
import qualified Data.Set                    as S
import qualified Data.Maybe                  as Y

import qualified Hydra.Sources.Kernel.Terms.Hoisting    as Hoisting
import qualified Hydra.Sources.Kernel.Terms.Inference   as Inference
import qualified Hydra.Sources.Kernel.Terms.Literals    as Literals
import qualified Hydra.Sources.Kernel.Terms.Names       as Names
import qualified Hydra.Sources.Kernel.Terms.Reduction   as Reduction
import qualified Hydra.Sources.Kernel.Terms.Reflect     as Reflect
import qualified Hydra.Sources.Kernel.Terms.Lexical      as Lexical

import qualified Hydra.Sources.Kernel.Terms.Dependencies as Dependencies
import qualified Hydra.Sources.Kernel.Terms.Rewriting   as Rewriting
import qualified Hydra.Sources.Kernel.Terms.Environment  as Environment
import qualified Hydra.Sources.Kernel.Terms.Resolution   as Resolution
import qualified Hydra.Sources.Kernel.Terms.Scoping     as Scoping
import qualified Hydra.Sources.Kernel.Terms.Strip       as Strip
import qualified Hydra.Sources.Kernel.Terms.Variables   as Variables
import qualified Hydra.Sources.Kernel.Terms.Print.Core   as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Print.Errors as PrintError
import qualified Hydra.Sources.Kernel.Terms.Print.Graph  as PrintGraph


ns :: ModuleName
ns = ModuleName "hydra.core.adapt"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([KernelAnnotations.ns, Dependencies.ns, Hoisting.ns, Inference.ns, Lexical.ns, Literals.ns, Names.ns, Reduction.ns, Reflect.ns, Rewriting.ns,
      Scoping.ns, Environment.ns, Resolution.ns, PrintCore.ns, PrintError.ns, PrintGraph.ns, Strip.ns, Variables.ns] L.++ kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Simple, one-way adapters for types and terms")}
  where
    definitions = [
      toDefinition adaptDataGraph,
      toDefinition adaptFloatType,
      toDefinition adaptGraphSchema,
      toDefinition adaptIntegerType,
      toDefinition adaptLambdaDomains,
      toDefinition adaptLiteral,
      toDefinition adaptLiteralType,
      toDefinition adaptLiteralTypesMap,
      toDefinition adaptLiteralValue,
      toDefinition adaptNestedTypes,
      toDefinition adaptPrimitive,
      toDefinition adaptTerm,
      toDefinition adaptTermForLanguage,
      toDefinition adaptTermSignature,
      toDefinition adaptType,
      toDefinition adaptTypeForLanguage,
      toDefinition adaptTypeScheme,
      toDefinition composeCoders,
      toDefinition dataGraphToDefinitions,
      toDefinition literalTypeSupported,
      toDefinition prepareFloatType,
      toDefinition prepareIntegerType,
      toDefinition prepareLiteralType,
      toDefinition prepareSame,
      toDefinition prepareType,
      toDefinition pushTypeAppsInward,
      toDefinition schemaGraphToDefinitions,
      toDefinition simpleLanguageAdapter,
      toDefinition termAlternatives,
      toDefinition typeAlternatives]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

adaptDataGraph :: TypedTermDefinition (LanguageConstraints -> Bool -> [Binding] -> InferenceContext -> Graph -> Prelude.Either Error (Graph, [Binding]))
adaptDataGraph = define "adaptDataGraph" $
  doc ("Adapt a graph and its schema to the given language constraints."
    <> " The doExpand flag controls eta expansion of partial applications."
    <> " Adaptation is type-preserving: binding-level TypeSchemes are adapted (not stripped)."
    <> " Note: case statement hoisting is done separately, prior to adaptation."
    <> " The els0 parameter provides the original ordered bindings."
    <> " Returns both the adapted graph and the ordered adapted bindings.") $
  "constraints" ~> "doExpand" ~> "els0" ~> "cx" ~> "graph0" ~>
  -- Transform a single term: push type apps, eta expand, lift lambdas.
  -- Applied per-binding to avoid O(n²) behavior when processing all bindings as one let.
  "transformTerm" <~ ("g" ~> "term" ~>
    "tx" <~ var "g" $
    "t1" <~ Variables.unshadowVariables @@ (pushTypeAppsInward @@ var "term") $
    "t2" <~ Variables.unshadowVariables @@ (Logic.ifElse (var "doExpand")
      (pushTypeAppsInward @@ (Reduction.etaExpandTerm @@ var "tx" @@ var "t1"))
      (var "t1")) $
    Dependencies.liftLambdaAboveLet @@ var "t2") $
  -- Transform each binding's term individually, preserving name and type
  "transformBinding" <~ ("g" ~> "el" ~>
    Core.binding
      (Core.bindingName $ var "el")
      (var "transformTerm" @@ var "g" @@ (Core.bindingTerm $ var "el"))
      (Core.bindingTypeScheme $ var "el")) $
  "litmap" <<~ adaptLiteralTypesMap @@ var "constraints" $
  "prims0" <~ Graph.graphPrimitives (var "graph0") $
  "schemaTypes0" <~ Graph.graphSchemaTypes (var "graph0") $
  -- Adapt schema types
  "schemaBindings" <~ Environment.typesToDefinitions @@ Maps.map ("ts" ~> Scoping.typeSchemeToFType @@ var "ts") (var "schemaTypes0") $
  "schemaResult" <<~ Logic.ifElse (Maps.isEmpty (var "schemaTypes0" :: TypedTerm (M.Map Name Type)))
    (right (Maps.empty :: TypedTerm (M.Map Name TypeScheme)))
    ("tmap0" <<~ Eithers.bimap formatDecodingError ("x" ~> var "x") (Environment.graphAsTypes @@ var "graph0" @@ var "schemaBindings") $
      "tmap1" <<~ adaptGraphSchema @@ var "constraints" @@ var "litmap" @@ var "tmap0" $
      right $ Maps.map ("t" ~> Resolution.typeToTypeScheme @@ var "t") (var "tmap1")) $
  "adaptedSchemaTypes" <~ var "schemaResult" $
  -- Process each binding individually: transform, wrap in single-binding let,
  -- adapt, rewrite lambda domains, then extract. This avoids building one giant
  -- let with all bindings, which causes bytecode stack overflow in EL.
  "adaptBinding" <~ ("el" ~>
    "transformed" <~ var "transformBinding" @@ var "graph0" @@ var "el" $
    "wrapped" <~ Core.termLet (Core.let_ (Lists.singleton (var "transformed")) Core.termUnit) $
    "adapted" <<~ adaptTerm @@ var "constraints" @@ var "litmap" @@ var "cx" @@ var "graph0" @@ var "wrapped" $
    Rewriting.rewriteTermM @@ (adaptLambdaDomains @@ var "constraints" @@ var "litmap") @@ var "adapted") $
  "adaptedTerms" <<~ Eithers.mapList (var "adaptBinding") (var "els0") $
  "els1Raw" <~ Lists.concat (Lists.map (asTerm Environment.termAsBindings) (var "adaptedTerms")) $

  -- Adapt nested let binding TypeSchemes within each top-level binding's term.
  -- Applied per-binding AFTER termAsBindings so that top-level binding TypeSchemes
  -- (which carry type-class constraints like Ord) are preserved.
  -- Process each binding: adapt nested let TypeSchemes AND adapt top-level TypeSchemes.
  -- Adapting (rather than stripping) TypeSchemes preserves type-class constraints
  -- like Ord needed by decodeSet.
  "processBinding" <~ ("el" ~>
    "newTerm" <<~ Rewriting.rewriteTermM @@ (adaptNestedTypes @@ var "constraints" @@ var "litmap") @@ (Core.bindingTerm $ var "el") $
    "adaptedType" <<~ optCases (Core.bindingTypeScheme $ var "el")
      (right nothing)
      ("ts" ~>
        "ts1" <<~ adaptTypeScheme @@ var "constraints" @@ var "litmap" @@ var "ts" $
        right $ just $ var "ts1") $
    right $ Core.binding
      (Core.bindingName $ var "el")
      (var "newTerm")
      (var "adaptedType")) $
  "els1" <<~ Eithers.mapList (var "processBinding") (var "els1Raw") $
  "primPairs" <<~ Eithers.mapList ("kv" ~>
    "prim1" <<~ adaptPrimitive @@ var "constraints" @@ var "litmap" @@ (Pairs.second $ var "kv") $
    right $ pair (Pairs.first $ var "kv") (var "prim1")) (Maps.toList (var "prims0" :: TypedTerm (M.Map Name Primitive))) $
  "prims1" <~ (Maps.fromList (var "primPairs") :: TypedTerm (M.Map Name Primitive)) $
  "adaptedGraphRaw" <~ (Lexical.buildGraph @@ var "els1" @@ Maps.empty @@ var "prims1") $
  "adaptedGraph" <~ Graph.graphWithSchemaTypes (var "adaptedGraphRaw") (var "adaptedSchemaTypes") $
  right $ pair (var "adaptedGraph") (var "els1")

-- | Rewrite callback for adapting lambda domains in a term.
-- Dispatches on Term variants: for TermLambda, adapts the lambda domain type;
-- for all other variants, returns the term unchanged.
-- This is a top-level function (not inline) so the Python code generator can emit match statements.

adaptFloatType :: TypedTermDefinition (LanguageConstraints -> FloatType -> Prelude.Either Error (Maybe FloatType))
adaptFloatType = define "adaptFloatType" $
  doc "Attempt to adapt a floating-point type using the given language constraints; a cycle of alternatives is an error" $
  "constraints" ~> "ft0" ~>
  "go" <~ ("visited" ~> "ft" ~>
    Logic.ifElse (Sets.member (var "ft" :: TypedTerm FloatType) (var "visited"))
      (left $ Error.errorOther $ Error.otherError $ string "cyclic adaptation of a floating-point type: no alternative is supported")
      ("visited'" <~ Sets.insert (var "ft" :: TypedTerm FloatType) (var "visited") $
       "supported" <~ Sets.member (var "ft") (Coders.languageConstraintsFloatTypes $ var "constraints") $
       "alt" <~ (var "go" @@ var "visited'") $
       "forUnsupported" <~ ("ft" ~> match _FloatType (var "ft")
         Nothing [
         _FloatType_float32>>: constant $ var "alt" @@ Core.floatTypeFloat64,
         _FloatType_float64>>: constant $ var "alt" @@ Core.floatTypeFloat32]) $
       Logic.ifElse (var "supported")
         (right $ just $ var "ft")
         (var "forUnsupported" @@ var "ft"))) $
  var "go" @@ (Sets.empty :: TypedTerm (S.Set FloatType)) @@ var "ft0"

adaptGraphSchema :: TypedTermDefinition (LanguageConstraints -> M.Map LiteralType LiteralType -> M.Map Name Type -> Prelude.Either Error (M.Map Name Type))
adaptGraphSchema = define "adaptGraphSchema" $
  doc "Adapt a schema graph to the given language constraints" $
  "constraints" ~> "litmap" ~> "types0" ~>
  "mapPair" <~ ("pair" ~>
    "name" <~ Pairs.first (var "pair") $
    "typ" <~ Pairs.second (var "pair") $
    "typ1" <<~ adaptType @@ var "constraints" @@ var "litmap" @@ var "typ" $
    right $ pair (var "name") (var "typ1")) $
  "pairs" <<~ Eithers.mapList (var "mapPair") (Maps.toList (var "types0" :: TypedTerm (M.Map Name Type))) $
  right (Maps.fromList (var "pairs") :: TypedTerm (M.Map Name Type))
adaptIntegerType :: TypedTermDefinition (LanguageConstraints -> IntegerType -> Prelude.Either Error (Maybe IntegerType))
adaptIntegerType = define "adaptIntegerType" $
  doc "Attempt to adapt an integer type using the given language constraints; a cycle of alternatives is an error" $
  "constraints" ~> "it0" ~>
  "go" <~ ("visited" ~> "it" ~>
    Logic.ifElse (Sets.member (var "it" :: TypedTerm IntegerType) (var "visited"))
      (left $ Error.errorOther $ Error.otherError $ string "cyclic adaptation of an integer type: no alternative is supported")
      ("visited'" <~ Sets.insert (var "it" :: TypedTerm IntegerType) (var "visited") $
       "supported" <~ Sets.member (var "it") (Coders.languageConstraintsIntegerTypes $ var "constraints") $
       "alt" <~ (var "go" @@ var "visited'") $
       "forUnsupported" <~ ("it" ~> match _IntegerType (var "it")
         Nothing [
         _IntegerType_bigint>>: constant $ right nothing,
         _IntegerType_int8>>: constant $ var "alt" @@ Core.integerTypeUint16,
         _IntegerType_int16>>: constant $ var "alt" @@ Core.integerTypeUint32,
         _IntegerType_int32>>: constant $ var "alt" @@ Core.integerTypeUint64,
         _IntegerType_int64>>: constant $ var "alt" @@ Core.integerTypeBigint,
         _IntegerType_uint8>>: constant $ var "alt" @@ Core.integerTypeInt16,
         _IntegerType_uint16>>: constant $ var "alt" @@ Core.integerTypeInt32,
         _IntegerType_uint32>>: constant $ var "alt" @@ Core.integerTypeInt64,
         _IntegerType_uint64>>: constant $ var "alt" @@ Core.integerTypeBigint]) $
       Logic.ifElse (var "supported")
         (right $ just $ var "it")
         (var "forUnsupported" @@ var "it"))) $
  var "go" @@ (Sets.empty :: TypedTerm (S.Set IntegerType)) @@ var "it0"

-- | Rewrite callback for adapting lambda domains in a term.
-- Dispatches on Term variants: for TermLambda, adapts the lambda domain type;
-- for all other variants, returns the term unchanged.
-- This is a top-level function (not inline) so the Python code generator can emit match statements.
adaptLambdaDomains :: TypedTermDefinition (LanguageConstraints -> M.Map LiteralType LiteralType -> (Term -> Prelude.Either Error Term) -> Term -> Prelude.Either Error Term)
adaptLambdaDomains = define "adaptLambdaDomains" $
  doc "Rewrite callback for adapting lambda domain types in a term" $
  "constraints" ~> "litmap" ~> "recurse" ~> "term" ~>
  "rewritten" <<~ var "recurse" @@ var "term" $
  match _Term (var "rewritten")
    (Just $ right $ var "rewritten") [
    _Term_lambda>>: "l" ~>
      "adaptedDomain" <<~ optCases (Core.lambdaDomain $ var "l")
        (right nothing)
        ("dom" ~>
          "dom1" <<~ adaptType @@ var "constraints" @@ var "litmap" @@ var "dom" $
          right $ just $ var "dom1") $
      right $ Core.termLambda $ Core.lambda
        (Core.lambdaParameter $ var "l")
        (var "adaptedDomain")
        (Core.lambdaBody $ var "l")]

-- | Rewrite callback for adapting nested let binding TypeSchemes in a term.
-- Dispatches on Term variants: for TermLet, adapts the binding TypeSchemes;
-- for all other variants, returns the term unchanged.
-- This is a top-level function (not inline) so the Python code generator can emit match statements.

adaptLiteral :: TypedTermDefinition (LiteralType -> Literal -> Literal)
adaptLiteral = define "adaptLiteral" $
  doc "Convert a literal to a different type" $
  "lt" ~> "l" ~>
  match _Literal (var "l")
    Nothing [
    _Literal_binary>>: "b" ~> match _LiteralType (var "lt")
      Nothing [
      _LiteralType_string>>: constant $ Core.literalString $ Literals.binaryToBase64 $ var "b"],
    _Literal_boolean>>: "b" ~> match _LiteralType (var "lt")
      Nothing [
      _LiteralType_integer>>: "it" ~> Core.literalInteger $
        Literals.bigintToIntegerValue @@ var "it" @@ Logic.ifElse (var "b") (bigint 1) (bigint 0)],
    _Literal_decimal>>: "d" ~> match _LiteralType (var "lt")
      Nothing [
      _LiteralType_float>>: constant $ Core.literalFloat $
        inject _FloatValue _FloatValue_float64 (Literals.decimalToFloat64 (var "d")),
      _LiteralType_string>>: constant $ Core.literalString $ Literals.printDecimal (var "d")],
    _Literal_float>>: "f" ~> match _LiteralType (var "lt")
      Nothing [
      _LiteralType_float>>: "ft" ~> Core.literalFloat $ match _FloatType (var "ft")
        Nothing [
        _FloatType_float32>>: constant $ Core.floatValueFloat32 $ match _FloatValue (var "f")
          Nothing [
          _FloatValue_float32>>: "f32" ~> var "f32",
          _FloatValue_float64>>: "f64" ~> Literals.float64ToFloat32 $ var "f64"],
        _FloatType_float64>>: constant $ Core.floatValueFloat64 $ match _FloatValue (var "f")
          Nothing [
          _FloatValue_float32>>: "f32" ~> Literals.float32ToFloat64 $ var "f32",
          _FloatValue_float64>>: "f64" ~> var "f64"]]],
    _Literal_integer>>: "i" ~> match _LiteralType (var "lt")
      Nothing [
      _LiteralType_integer>>: "it" ~> Core.literalInteger $
        Literals.bigintToIntegerValue @@ var "it" @@ (Literals.integerValueToBigint @@ var "i")]]

adaptLiteralType :: TypedTermDefinition (LanguageConstraints -> LiteralType -> Prelude.Either Error (Maybe LiteralType))
adaptLiteralType = define "adaptLiteralType" $
  doc "Attempt to adapt a literal type using the given language constraints" $
  "constraints" ~> "lt" ~>
  "forUnsupported" <~ ("lt" ~> match _LiteralType (var "lt")
    (Just $ right nothing) [
    _LiteralType_binary>>: constant $ right $ just Core.literalTypeString,
    _LiteralType_boolean>>: constant $ Eithers.map ("m" ~> Optionals.map (reify Core.literalTypeInteger) (var "m")) $
      adaptIntegerType @@ var "constraints" @@ Core.integerTypeInt8,
    _LiteralType_decimal>>: constant $ right $ just $ Core.literalTypeFloat Core.floatTypeFloat64,
    _LiteralType_float>>: "ft" ~> Eithers.map ("m" ~> Optionals.map (reify Core.literalTypeFloat) (var "m")) $
      adaptFloatType @@ var "constraints" @@ var "ft",
    _LiteralType_integer>>: "it" ~> Eithers.map ("m" ~> Optionals.map (reify Core.literalTypeInteger) (var "m")) $
      adaptIntegerType @@ var "constraints" @@ var "it"]) $
  Logic.ifElse (literalTypeSupported @@ var "constraints" @@ var "lt")
    (right nothing)
    (var "forUnsupported" @@ var "lt")

adaptLiteralTypesMap :: TypedTermDefinition (LanguageConstraints -> Prelude.Either Error (M.Map LiteralType LiteralType))
adaptLiteralTypesMap = define "adaptLiteralTypesMap" $
  doc "Derive a map of adapted literal types for the given language constraints" $
  "constraints" ~>
  "tryType" <~ ("lt" ~> Eithers.map
    ("mlt" ~> optCases (var "mlt")
      nothing
      ("lt2" ~> just $ pair (var "lt") (var "lt2")))
    (adaptLiteralType @@ var "constraints" @@ var "lt")) $
  Eithers.map ("pairs" ~> (Maps.fromList (Optionals.givens $ var "pairs") :: TypedTerm (M.Map LiteralType LiteralType)))
    (Eithers.mapList (var "tryType") (asTerm Reflect.literalTypes))

adaptLiteralValue :: TypedTermDefinition (M.Map LiteralType LiteralType -> LiteralType -> Literal -> Literal)
adaptLiteralValue = define "adaptLiteralValue" $
  doc "Adapt a literal value using the given language constraints" $
  "litmap" ~> "lt" ~> "l" ~> optCases (Maps.lookup (var "lt" :: TypedTerm LiteralType) (var "litmap"))
    (Core.literalString $ PrintCore.literal @@ var "l")
    ("lt2" ~> adaptLiteral @@ var "lt2" @@ var "l")

-- | Rewrite callback for adapting nested let binding TypeSchemes in a term.
-- Dispatches on Term variants: for TermLet, adapts the binding TypeSchemes;
-- for all other variants, returns the term unchanged.
-- This is a top-level function (not inline) so the Python code generator can emit match statements.
adaptNestedTypes :: TypedTermDefinition (LanguageConstraints -> M.Map LiteralType LiteralType -> (Term -> Prelude.Either Error Term) -> Term -> Prelude.Either Error Term)
adaptNestedTypes = define "adaptNestedTypes" $
  doc "Rewrite callback for adapting nested let binding TypeSchemes in a term" $
  "constraints" ~> "litmap" ~> "recurse" ~> "term" ~>
  "rewritten" <<~ var "recurse" @@ var "term" $
  match _Term (var "rewritten")
    (Just $ right $ var "rewritten") [
    _Term_let>>: "lt" ~>
      "adaptB" <~ ("b" ~>
        "adaptedBType" <<~ optCases (Core.bindingTypeScheme $ var "b")
          (right nothing)
          ("ts" ~>
            "ts1" <<~ adaptTypeScheme @@ var "constraints" @@ var "litmap" @@ var "ts" $
            right $ just $ var "ts1") $
        right $ Core.binding
          (Core.bindingName $ var "b")
          (Core.bindingTerm $ var "b")
          (var "adaptedBType")) $
      "adaptedBindings" <<~ Eithers.mapList (var "adaptB") (Core.letBindings $ var "lt") $
      right $ Core.termLet $ Core.let_
        (var "adaptedBindings")
        (Core.letBody $ var "lt")]

adaptPrimitive :: TypedTermDefinition (LanguageConstraints -> M.Map LiteralType LiteralType -> Primitive -> Prelude.Either Error Primitive)
adaptPrimitive = define "adaptPrimitive" $
  doc "Adapt a primitive to the given language constraints, prior to inference" $
  "constraints" ~> "litmap" ~> "prim0" ~>
  "def0" <~ Graph.primitiveDefinition (var "prim0") $
  "sig1" <<~ adaptTermSignature @@ var "constraints" @@ var "litmap"
    @@ Packaging.primitiveDefinitionSignature (var "def0") $
  "def1" <~ Packaging.primitiveDefinition
    (Packaging.primitiveDefinitionName (var "def0"))
    (Packaging.primitiveDefinitionMetadata (var "def0"))
    (var "sig1")
    (Packaging.primitiveDefinitionIsPure (var "def0"))
    (Packaging.primitiveDefinitionIsTotal (var "def0"))
    (Packaging.primitiveDefinitionDefaultImplementation (var "def0")) $
  right $ Graph.primitiveWithDefinition (var "prim0") (var "def1")

-- Note: this function could be made more efficient through precomputation of alternatives,
--       similar to what is done for literals.
-- Note: this function could be made more efficient through precomputation of alternatives,
--       similar to what is done for literals.
adaptTerm :: TypedTermDefinition (LanguageConstraints -> M.Map LiteralType LiteralType -> InferenceContext -> Graph -> Term -> Prelude.Either Error Term)
adaptTerm = define "adaptTerm" $
  doc "Adapt a term using the given language constraints" $
  "constraints" ~> "litmap" ~> "cx" ~> "graph" ~> "term0" ~>
  "rewrite" <~ ("recurse" ~> "term0" ~> lets [
    "forSupported">: ("term" ~> match _Term (var "term")
      (Just $ right $ just $ var "term") [
      _Term_literal>>: "l" ~>
        "lt" <~ Reflect.literalType @@ var "l" $
        right $ just $ Logic.ifElse (literalTypeSupported @@ var "constraints" @@ var "lt")
          (var "term")
          (Core.termLiteral $ adaptLiteralValue @@ var "litmap" @@ var "lt" @@ var "l")]),
    "forUnsupported">: ("visited" ~> "term" ~> lets [
      "tryAlts">: ("alts" ~>
        Optionals.match (Lists.uncons $ var "alts") (right nothing) ("uc" ~>
            "mterm" <<~ var "tryTerm" @@ var "visited" @@ (Pairs.first $ var "uc") $
            optCases (var "mterm")
              (var "tryAlts" @@ (Pairs.second $ var "uc"))
              ("t" ~> right $ just $ var "t")))] $
      "alts0" <<~ termAlternatives @@ var "cx" @@ var "graph" @@ var "term" $
      var "tryAlts" @@ var "alts0"),
    -- The visited set holds the terms already tried on the current chain of alternatives; revisiting one is a cycle.
    "tryTerm">: ("visited" ~> "term" ~>
      Logic.ifElse (Sets.member (var "term" :: TypedTerm Term) (var "visited"))
        (left $ Error.errorOther $ Error.otherError $ (string "cyclic term alternatives for: ") ++ (PrintCore.term @@ var "term"))
        ("visited'" <~ Sets.insert (var "term" :: TypedTerm Term) (var "visited") $
         "supportedVariant" <~ Sets.member
           (Reflect.termVariant @@ var "term")
           (Coders.languageConstraintsTermVariants $ var "constraints") $
         Logic.ifElse (var "supportedVariant")
           (var "forSupported" @@ var "term")
           (var "forUnsupported" @@ var "visited'" @@ var "term")))] $
    "term1" <<~ var "recurse" @@ var "term0" $
    -- Type application/lambda wrappers pass through unconditionally.
    -- fsub already recursed into their bodies; we must not strip the wrappers
    -- because they carry type information needed by typeOf in the coders.
    match _Term (var "term1")
      (Just $
        "mterm" <<~ var "tryTerm" @@ (Sets.empty :: TypedTerm (S.Set Term)) @@ var "term1" $
        optCases (var "mterm")
          (left $ Error.errorOther $ Error.otherError $ (string "no alternatives for term: ") ++ (PrintCore.term @@ var "term1"))
          ("term2" ~> right $ var "term2"))
      [_Term_annotated>>:        "_" ~> right $ var "term1",
       _Term_typeApplication>>: "ta" ~>
         "atyp" <<~ adaptType @@ var "constraints" @@ var "litmap" @@ (Core.typeApplicationTermType $ var "ta") $
         right $ Core.termTypeApplication $ Core.typeApplicationTerm
           (Core.typeApplicationTermBody $ var "ta")
           (var "atyp"),
       _Term_typeLambda>>:      "_" ~> right $ var "term1"]) $
  Rewriting.rewriteTermM @@ var "rewrite" @@ var "term0"

adaptTermForLanguage :: TypedTermDefinition (Language -> InferenceContext -> Graph -> Term -> Prelude.Either Error Term)
adaptTermForLanguage = define "adaptTermForLanguage" $
  doc "Adapt a term using the constraints of a given language" $
  "lang" ~> "cx" ~> "g" ~> "term" ~>
  "constraints" <~ Coders.languageConstraints (var "lang") $
  "litmap" <<~ adaptLiteralTypesMap @@ var "constraints" $
  adaptTerm @@ var "constraints" @@ var "litmap" @@ var "cx" @@ var "g" @@ var "term"

adaptTermSignature :: TypedTermDefinition (LanguageConstraints -> M.Map LiteralType LiteralType -> TermSignature -> Prelude.Either Error TermSignature)
adaptTermSignature = define "adaptTermSignature" $
  doc ("Adapt the types within a term signature to the given language constraints, in place."
    <> " Parameter names, descriptions, and per-parameter isLazy flags, as well as type"
    <> " parameters, are preserved; only the parameter and result types are adapted. Unlike"
    <> " routing through TypeScheme (the type-only view), this retains the full TermSignature"
    <> " metadata, including primitive laziness flags.") $
  "constraints" ~> "litmap" ~> "sig0" ~>
  "result0" <~ Typing.termSignatureResult (var "sig0") $
  "resultType1" <<~ adaptType @@ var "constraints" @@ var "litmap" @@ Typing.resultType (var "result0") $
  "params1" <<~ (Eithers.mapList
    ("p" ~>
      Eithers.map
        ("ty1" ~> Typing.parameter
          (Typing.parameterName (var "p"))
          (Typing.parameterDescription (var "p"))
          (var "ty1")
          (Typing.parameterIsLazy (var "p"))
          (Typing.parameterAnnotations (var "p")))
        (adaptType @@ var "constraints" @@ var "litmap" @@ Typing.parameterType (var "p")))
    (Typing.termSignatureParameters (var "sig0"))) $
  right $ Typing.termSignature
    (Typing.termSignatureTypeParameters (var "sig0"))
    (var "params1")
    (Typing.result (Typing.resultDescription (var "result0")) (var "resultType1") (Typing.resultAnnotations (var "result0")))

adaptType :: TypedTermDefinition (LanguageConstraints -> M.Map LiteralType LiteralType -> Type -> Prelude.Either Error Type)
adaptType = define "adaptType" $
  doc "Adapt a type using the given language constraints" $
  "constraints" ~> "litmap" ~> "type0" ~>
  lets [
  "forSupported">: ("typ" ~> match _Type (var "typ")
    (Just $ just $ var "typ") [
    _Type_literal>>: "lt" ~> Logic.ifElse (literalTypeSupported @@ var "constraints" @@ var "lt")
      (just $ var "typ")
      (optCases (Maps.lookup (var "lt" :: TypedTerm LiteralType) (var "litmap"))
        (just $ Core.typeLiteral Core.literalTypeString)
        ("lt2" ~> just $ Core.typeLiteral $ var "lt2"))]),
  "forUnsupported">: ("visited" ~> "typ" ~>
    "tryAlts" <~ ("alts" ~>
      Optionals.match (Lists.uncons $ var "alts") (right nothing) ("uc" ~>
        "mtype" <<~ var "tryType" @@ var "visited" @@ (Pairs.first $ var "uc") $
        optCases (var "mtype")
          (var "tryAlts" @@ (Pairs.second $ var "uc"))
          ("t" ~> right $ just $ var "t"))) $
    "alts0" <~ typeAlternatives @@ var "typ" $
    var "tryAlts" @@ var "alts0"),
  -- The visited set holds the types already tried on the current chain of alternatives; revisiting one is a cycle.
  "tryType">: ("visited" ~> "typ" ~>
    Logic.ifElse (Sets.member (var "typ" :: TypedTerm Type) (var "visited"))
      (left $ Error.errorOther $ Error.otherError $ (string "cyclic type alternatives for: ") ++ (PrintCore.type_ @@ var "typ"))
      ("visited'" <~ Sets.insert (var "typ" :: TypedTerm Type) (var "visited") $
       "supportedVariant" <~ Sets.member
         (Reflect.typeVariant @@ var "typ")
         (Coders.languageConstraintsTypeVariants $ var "constraints") $
       Logic.ifElse (var "supportedVariant")
         (right $ var "forSupported" @@ var "typ")
         (var "forUnsupported" @@ var "visited'" @@ var "typ")))] $
  "rewrite" <~ ("recurse" ~> "typ" ~>
    "type1" <<~ var "recurse" @@ var "typ" $
    "mtype1" <<~ var "tryType" @@ (Sets.empty :: TypedTerm (S.Set Type)) @@ var "type1" $
    optCases (var "mtype1")
      (left $ Error.errorOther $ Error.otherError $ (string "no alternatives for type: ") ++ (PrintCore.type_ @@ var "typ"))
      ("type2" ~> right $ var "type2")) $
  Rewriting.rewriteTypeM @@ var "rewrite" @@ var "type0"

adaptTypeForLanguage :: TypedTermDefinition (Language -> Type -> Prelude.Either Error Type)
adaptTypeForLanguage = define "adaptTypeForLanguage" $
  doc "Adapt a type using the constraints of a given language" $
  "lang" ~> "typ" ~>
  "constraints" <~ Coders.languageConstraints (var "lang") $
  "litmap" <<~ adaptLiteralTypesMap @@ var "constraints" $
  adaptType @@ var "constraints" @@ var "litmap" @@ var "typ"

adaptTypeScheme :: TypedTermDefinition (LanguageConstraints -> M.Map LiteralType LiteralType -> TypeScheme -> Prelude.Either Error TypeScheme)
adaptTypeScheme = define "adaptTypeScheme" $
  doc "Adapt a type scheme to the given language constraints, prior to inference" $
  "constraints" ~> "litmap" ~> "ts0" ~>
  "vars0" <~ Core.typeSchemeVariables (var "ts0") $
  "t0" <~ Core.typeSchemeBody (var "ts0") $
  "t1" <<~ adaptType @@ var "constraints" @@ var "litmap" @@ var "t0" $
  right $ Core.typeScheme (var "vars0") (var "t1") (Core.typeSchemeConstraints (var "ts0"))

composeCoders :: TypedTermDefinition (Coder a b e -> Coder b c e -> Coder a c e)
composeCoders = define "composeCoders" $
  doc "Compose two coders into a single coder" $
  "c1" ~> "c2" ~>
  Coders.coder
    ("a" ~>
      "b1" <<~ Coders.coderEncode (var "c1") @@ var "a" $
      Coders.coderEncode (var "c2") @@ var "b1")
    ("c" ~>
      "b2" <<~ Coders.coderDecode (var "c2") @@ var "c" $
      Coders.coderDecode (var "c1") @@ var "b2")

dataGraphToDefinitions :: TypedTermDefinition (LanguageConstraints -> Bool -> Bool -> Bool -> Bool -> [Binding] -> Graph -> [ModuleName] -> InferenceContext -> Prelude.Either Error (Graph, [[TermDefinition]]))
dataGraphToDefinitions = define "dataGraphToDefinitions" $
  doc ("Given a data graph along with language constraints, original ordered bindings, and a designated list of namespaces,"
    <> " adapt the graph to the language constraints,"
    <> " then return the processed graph along with term definitions grouped by namespace (in the order of the input namespaces)."
    <> " Inference is performed before adaptation if bindings lack type annotations."
    <> " Hoisting must preserve type schemes; if any binding loses its type scheme after hoisting, the pipeline fails."
    <> " Adaptation preserves type application/lambda wrappers and adapts embedded types."
    <> " Post-adaptation inference is performed to ensure binding TypeSchemes are fully consistent."
    <> " The doExpand flag controls eta expansion."
    <> " The doHoistCaseStatements flag controls case statement hoisting (needed for Python)."
    <> " The doHoistPolymorphicLetBindings flag controls polymorphic let binding hoisting (needed for Java)."
    <> " The originalBindings parameter provides the original ordered bindings (from module elements).") $
  "constraints" ~>
  "doInfer" ~> "doExpand" ~> "doHoistCaseStatements" ~> "doHoistPolymorphicLetBindings" ~>
  "originalBindings" ~> "graph0" ~> "namespaces" ~> "cx" ~>

  "namespacesSet" <~ (Sets.fromList (var "namespaces") :: TypedTerm (S.Set ModuleName)) $

  "isParentBinding" <~ ("b" ~> optCases (Names.moduleNameOf @@ (Core.bindingName $ var "b"))
    false
    ("ns" ~> Sets.member (var "ns" :: TypedTerm ModuleName) (var "namespacesSet"))) $

  -- Steps 0a-2: Case statement hoisting pipeline (only for Python target, currently).
  -- 0a: Strip type lambdas so case expressions are visible to the hoister
  --     (the hoister does not traverse into type lambdas).
  -- 0b: Unshadow variables to prevent capture issues after hoisting.
  -- 1:  Hoist case statements before inference.
  -- 2:  Unshadow again after hoisting (hoisting introduces new lambda wrappers).
  "hoistCases" <~ ("bindings" ~>
    -- 0a: Strip type lambdas from bindings
    "stripped" <~ Lists.map ("b" ~>
        Core.binding (Core.bindingName $ var "b")
          (Strip.stripTypeLambdas @@ (Core.bindingTerm $ var "b"))
          (Core.bindingTypeScheme $ var "b"))
        (var "bindings") $
    -- 0b: Unshadow variables
    "term0" <~ Core.termLet (Core.let_ (var "stripped") Core.termUnit) $
    "unshadowed0" <~ Environment.termAsBindings @@ (Variables.unshadowVariables @@ var "term0") $
    -- 1: Hoist case statements
    "hoisted" <~ Hoisting.hoistCaseStatementsInGraph @@ var "unshadowed0" $
    -- 2: Unshadow again after hoisting
    "term1" <~ Core.termLet (Core.let_ (var "hoisted") Core.termUnit) $
    Environment.termAsBindings @@ (Variables.unshadowVariables @@ var "term1")) $

  "hoistPoly" <~ ("bindings" ~>
    "letBefore" <~ Core.let_ (var "bindings") Core.termUnit $
    "letAfter" <~ Hoisting.hoistPolymorphicLetBindings @@ var "isParentBinding" @@ var "letBefore" $
    Core.letBindings $ var "letAfter") $

  -- Note: this is a rough test of typedness, as it only checks that the top-level bindings are typed.
  -- A binding reaching this gate is past inference (or on a no-infer path), so a missing type scheme
  -- is an error here — not the legitimate pre-inference "untyped" state of DSL-defined modules. The
  -- error names each offending binding qualified by its source module (recovered from the binding's
  -- namespace-qualified Name) so a stale/renamed-field regression points straight at the module to
  -- regenerate, rather than dumping bare local names the way it used to (the #368/#414 pain: the
  -- failure surfaced here but never said *where* from). See claude/pitfalls.md "Found untyped bindings".
  "qualifyUntyped" <~ ("b" ~>
    "nm" <~ Core.unName (Core.bindingName $ var "b") $
    optCases (Names.moduleNameOf @@ (Core.bindingName $ var "b"))
      (Strings.concat2 (string "(no module) ") (var "nm"))
      ("ns" ~> Strings.concat (list [Packaging.unModuleName (var "ns"), string " :: ", var "nm"]))) $
  "checkBindingsTyped" <~ ("debugLabel" ~> "bindings" ~>
    "untypedBindings" <~ Lists.map (var "qualifyUntyped")
      (Lists.filter ("b" ~> Logic.not $ Optionals.isGiven (Core.bindingTypeScheme $ var "b")) (var "bindings")) $
    Logic.ifElse (Lists.isEmpty $ var "untypedBindings")
      (right $ var "bindings")
      (left $ Error.errorOther $ Error.otherError $ Strings.concat (list [
        string "Found ", Literals.printInt32 (Lists.length $ var "untypedBindings"),
        string " untyped binding(s) (", var "debugLabel",
        string "); each must carry a type scheme at this stage. ",
        string "This usually means stale dist/json field shapes after a kernel record rename ",
        string "(regenerate the affected package's JSON). Offending bindings (module :: name): ",
        Strings.join (string ", ") (var "untypedBindings")]))) $

  -- Normalize: push type applications inward past applications and lambdas.
  -- This corrects structures where TypeApp wraps App/Lambda after adaptation and eta expansion.
  "normalizeBindings" <~ ("bindings" ~>
    Lists.map ("b" ~> Core.binding
      (Core.bindingName $ var "b")
      (pushTypeAppsInward @@ (Core.bindingTerm $ var "b"))
      (Core.bindingTypeScheme $ var "b"))
    (var "bindings")) $

  -- Helper to rebuild a Graph from bindings, reusing graph0's context
  "rebuildGraph" <~ ("bindings" ~>
    "g" <~ (Lexical.buildGraph @@ var "bindings" @@ Maps.empty @@ Graph.graphPrimitives (var "graph0")) $
    Graph.graphWithSchemaTypes (var "g") (Graph.graphSchemaTypes (var "graph0"))) $

  -- Step 1: hoist case statements if needed (currently, for the Python target)
  -- Use original ordered bindings instead of graphToBindings (which loses order)
  "bins0" <~ var "originalBindings" $
  "bins1" <~ Logic.ifElse (var "doHoistCaseStatements")
    (var "hoistCases" @@ var "bins0")
    (var "bins0") $

  -- Step 2: infer types if necessary
  -- inferGraphTypes now takes ordered bindings and returns (Graph, [Binding])
  "bins2" <<~ Logic.ifElse (var "doInfer")
     (Eithers.map ("result" ~> Pairs.second (Pairs.first (var "result")))
         (Inference.inferGraphTypes @@ var "cx" @@ var "bins1" @@ (var "rebuildGraph" @@ var "bins1")))
     (var "checkBindingsTyped" @@ string "after case hoisting" @@ var "bins1") $

  -- Step 3: hoist let bindings if necessary (currently, for the Java target)
  "bins3" <<~ Logic.ifElse (var "doHoistPolymorphicLetBindings")
    (var "checkBindingsTyped" @@ string "after let hoisting"
      @@ (var "hoistPoly" @@ var "bins2"))
    (right $ var "bins2") $

  -- Step 4: adapt the graph (includes eta expansion if enabled).
  -- Adaptation preserves type application/lambda wrappers and adapts embedded types
  -- (literal types, lambda domains, TypeSchemes).
  -- Pass ordered bins3 to adaptDataGraph so it uses them instead of graphToBindings.
  -- adaptDataGraph returns (Graph, [Binding]) preserving binding order.
  "adaptResult" <<~ adaptDataGraph @@ var "constraints" @@ var "doExpand" @@ var "bins3" @@ var "cx" @@ (var "rebuildGraph" @@ var "bins3") $
  "adapted" <~ Pairs.first (var "adaptResult") $
  "adaptedBindings" <~ Pairs.second (var "adaptResult") $
  "bins4" <<~ var "checkBindingsTyped" @@ (string "after adaptation") @@ var "adaptedBindings" $

  -- Step 5: normalize bindings
  "bins5Raw" <~ var "normalizeBindings" @@ var "bins4" $

  -- Step 5.5: re-attach the outer term-level annotation from originalBindings.
  -- The adaptation pipeline (specifically termAlternatives' handling of TermAnnotated)
  -- strips outer Annotated wrappers when the target language's term variants do not
  -- include termVariantAnnotated. This loses metadata such as 'description' that
  -- downstream coders consume for documentation generation. Walk originalBindings,
  -- pull each binding's outermost annotation map (if any), and re-wrap the
  -- post-adaptation term so the annotation reaches the coder.
  -- Peel one TypeLambda/TypeApplication layer if present, else return term as-is.
  -- Inference wraps polymorphic bindings as TypeLambda{Annotated{...}}, so the
  -- top-level term may not itself be Annotated. Three-level unfold covers
  -- typical TypeLambda chains.
  "peelOne" <~ ("t" ~> match _Term (var "t")
    (Just $ var "t") [
    _Term_typeLambda>>: "tl" ~> Core.typeLambdaBody $ var "tl",
    _Term_typeApplication>>: "ta" ~> Core.typeApplicationTermBody $ var "ta"]) $
  "extractAnn" <~ ("t" ~> match _Term (var "t")
    (Just nothing) [
    _Term_annotated>>: "at" ~> just (Core.annotatedTermAnnotation $ var "at")]) $
  -- Try term as-is, then one level of peel, then two, then three.
  "findAnn" <~ ("t" ~>
    "t1" <~ var "peelOne" @@ var "t" $
    "t2" <~ var "peelOne" @@ var "t1" $
    "t3" <~ var "peelOne" @@ var "t2" $
    optCases (var "extractAnn" @@ var "t") (
      optCases (var "extractAnn" @@ var "t1") (
        optCases (var "extractAnn" @@ var "t2")
          (var "extractAnn" @@ var "t3")
          ("a" ~> just $ var "a"))
        ("a" ~> just $ var "a"))
      ("a" ~> just $ var "a")) $
  "originalAnnotations" <~ (Maps.fromList
    (Optionals.givens (Lists.map
      ("b" ~> optCases (var "findAnn" @@ (Core.bindingTerm $ var "b"))
        nothing
        ("ann" ~> just $ pair (Core.bindingName $ var "b") (var "ann")))
      (var "originalBindings"))) :: TypedTerm (M.Map Name Term)) $
  "reattachAnnotation" <~ ("b" ~>
    optCases (Maps.lookup (Core.bindingName $ var "b") (var "originalAnnotations"))
      (var "b")
      ("ann" ~> Core.binding
        (Core.bindingName $ var "b")
        (match _Term (Core.bindingTerm $ var "b")
          -- If already annotated, merge annotations under the map convention
          -- (post-adaptation annotation wins on conflict). Annotations that
          -- aren't map-shaped contribute the empty map to the union.
          (Just $ Core.termAnnotated $ Core.annotatedTerm
            (Core.bindingTerm $ var "b")
            (var "ann")) [
          _Term_annotated>>: "at" ~> Core.termAnnotated $ Core.annotatedTerm
            (Core.annotatedTermBody $ var "at")
            (KernelAnnotations.wrapAnnotationMap @@ Maps.union
              (KernelAnnotations.getAnnotationMap @@ (Core.annotatedTermAnnotation $ var "at"))
              (KernelAnnotations.getAnnotationMap @@ (var "ann")))])
        (Core.bindingTypeScheme $ var "b"))) $
  "bins5" <~ Lists.map (var "reattachAnnotation") (var "bins5Raw") $

  -- Construct term definitions grouped by namespace
  "toDef" <~ ("el" ~>
    Optionals.map
      ("ts" ~> Packaging.termDefinition
        (Core.bindingName $ var "el")
        nothing
        (just $ Scoping.typeSchemeToTermSignature @@ var "ts")
        (Core.bindingTerm $ var "el"))
      (Core.bindingTypeScheme $ var "el")) $
  -- Filter to elements in the requested namespaces
  "selectedElements" <~ Lists.filter
    ("el" ~> optCases (Names.moduleNameOf @@ (Core.bindingName $ var "el"))
      false
      ("ns" ~> Sets.member (var "ns" :: TypedTerm ModuleName) (var "namespacesSet")))
    (var "bins5") $
  -- Group elements by namespace
  "elementsByNamespace" <~ Lists.foldl
    ("acc" ~> "el" ~>
      optCases (Names.moduleNameOf @@ (Core.bindingName $ var "el"))
        (var "acc")
        ("ns" ~>
          "existing" <~ Optionals.match (Maps.lookup (var "ns" :: TypedTerm ModuleName) (var "acc")) (list ([] :: [TypedTerm Binding])) (reify Functions.identity) $
          Maps.insert (var "ns" :: TypedTerm ModuleName) (Lists.concat2 (var "existing") (list [var "el"])) (var "acc")))
    (Maps.empty :: TypedTerm (M.Map ModuleName [Binding]))
    (var "selectedElements") $
  -- Produce definitions in the order of the input namespaces
  "defsGrouped" <~ Lists.map
    ("ns" ~>
      "elsForNs" <~ Optionals.match (Maps.lookup (var "ns" :: TypedTerm ModuleName) (var "elementsByNamespace")) (list ([] :: [TypedTerm Binding])) (reify Functions.identity) $
      Optionals.givens (Lists.map (var "toDef") (var "elsForNs")))
    (var "namespaces") $

  "g" <~ (Lexical.buildGraph @@ var "bins5" @@ Maps.empty @@ Graph.graphPrimitives (var "adapted")) $
  right $ pair
    (Graph.graphWithSchemaTypes (var "g") (Graph.graphSchemaTypes (var "adapted")))
    (var "defsGrouped")

formatDecodingError :: TypedTerm (DecodingError -> Error)
formatDecodingError = "e" ~> Error.errorDecoding $ var "e"

formatError :: TypedTerm (Error -> String)
formatError = "e" ~> PrintError.error_ @@ var "e"

literalTypeSupported :: TypedTermDefinition (LanguageConstraints -> LiteralType -> Bool)
literalTypeSupported = define "literalTypeSupported" $
  doc "Check if a literal type is supported by the given language constraints" $
  "constraints" ~> "lt" ~>
  "forType" <~ ("lt" ~> match _LiteralType (var "lt")
    (Just true) [
      _LiteralType_float>>: "ft" ~> Sets.member (var "ft") (Coders.languageConstraintsFloatTypes $ var "constraints"),
      _LiteralType_integer>>: "it" ~> Sets.member (var "it") (Coders.languageConstraintsIntegerTypes $ var "constraints")]) $
  Logic.ifElse
    (Sets.member
      (Reflect.literalTypeVariant @@ var "lt")
      (Coders.languageConstraintsLiteralVariants $ var "constraints"))
    (var "forType" @@ var "lt")
    false

-- | Prepare a float type, substituting unsupported types.
prepareFloatType :: TypedTermDefinition (FloatType -> (FloatType, FloatValue -> FloatValue, S.Set String))
prepareFloatType = define "prepareFloatType" $
  doc "Prepare a float type, substituting unsupported types" $
  lambda "ft" $
    (match _FloatType (var "ft") Nothing [
      _FloatType_float32>>: (constant $
        triple
          Core.floatTypeFloat32
          ("v" ~> match _FloatValue (var "v") (Just (var "v")) [
            _FloatValue_float32>>: ("f" ~> inject _FloatValue _FloatValue_float32 (var "f"))])
          (Sets.empty :: TypedTerm (S.Set String))),
      _FloatType_float64>>: (constant $
        triple
          Core.floatTypeFloat64
          ("v" ~> match _FloatValue (var "v") (Just (var "v")) [
            _FloatValue_float64>>: ("f" ~> inject _FloatValue _FloatValue_float64 (var "f"))])
          (Sets.empty :: TypedTerm (S.Set String)))])

-- | Prepare an integer type, substituting unsupported types.

-- | Prepare an integer type, substituting unsupported types.
prepareIntegerType :: TypedTermDefinition (IntegerType -> (IntegerType, IntegerValue -> IntegerValue, S.Set String))
prepareIntegerType = define "prepareIntegerType" $
  doc "Prepare an integer type, substituting unsupported types" $
  lambda "it" $
    (match _IntegerType (var "it") (Just (prepareSame @@ var "it")) [
      _IntegerType_bigint>>: (constant $
        triple
          Core.integerTypeInt64
          ("v" ~> match _IntegerValue (var "v") (Just (var "v")) [
            _IntegerValue_bigint>>: ("i" ~> inject _IntegerValue _IntegerValue_int64 (Literals.bigintToInt64 (var "i")))])
          (Sets.fromList $ list [string "replace arbitrary-precision integers with 64-bit integers"])),
      _IntegerType_uint8>>: (constant $
        triple
          Core.integerTypeInt8
          ("v" ~> match _IntegerValue (var "v") (Just (var "v")) [
            _IntegerValue_uint8>>: ("i" ~> inject _IntegerValue _IntegerValue_int8 (Literals.bigintToInt8 (Literals.uint8ToBigint (var "i"))))])
          (Sets.fromList $ list [string "replace unsigned 8-bit integers with signed 8-bit integers"])),
      _IntegerType_uint32>>: (constant $
        triple
          Core.integerTypeInt32
          ("v" ~> match _IntegerValue (var "v") (Just (var "v")) [
            _IntegerValue_uint32>>: ("i" ~> inject _IntegerValue _IntegerValue_int32 (Literals.bigintToInt32 (Literals.uint32ToBigint (var "i"))))])
          (Sets.fromList $ list [string "replace unsigned 32-bit integers with signed 32-bit integers"])),
      _IntegerType_uint64>>: (constant $
        triple
          Core.integerTypeInt64
          ("v" ~> match _IntegerValue (var "v") (Just (var "v")) [
            _IntegerValue_uint64>>: ("i" ~> inject _IntegerValue _IntegerValue_int64 (Literals.bigintToInt64 (Literals.uint64ToBigint (var "i"))))])
          (Sets.fromList $ list [string "replace unsigned 64-bit integers with signed 64-bit integers"]))])

-- | Prepare a type, substituting unsupported literal types.

-- | Prepare a literal type, substituting unsupported types.
-- Returns (adapted literal type, literal value transformer, diagnostic messages).
prepareLiteralType :: TypedTermDefinition (LiteralType -> (LiteralType, Literal -> Literal, S.Set String))
prepareLiteralType = define "prepareLiteralType" $
  doc "Prepare a literal type, substituting unsupported types" $
  lambda "at" $
    (match _LiteralType (var "at") (Just (prepareSame @@ var "at")) [
      _LiteralType_binary>>: (constant $
        triple
          (Core.literalTypeString)
          ("v" ~> match _Literal (var "v") (Just (var "v")) [
            _Literal_binary>>: ("b" ~> inject _Literal _Literal_string (Literals.binaryToBase64 (var "b")))])
          (Sets.fromList $ list [string "replace binary strings with character strings"])),
      _LiteralType_decimal>>: (constant $
        triple
          (Core.literalTypeFloat Core.floatTypeFloat64)
          ("v" ~> match _Literal (var "v") (Just (var "v")) [
            _Literal_decimal>>: ("d" ~> inject _Literal _Literal_float (inject _FloatValue _FloatValue_float64 (Literals.decimalToFloat64 (var "d"))))])
          (Sets.fromList $ list [string "replace arbitrary-precision decimal numbers with 64-bit floating-point numbers (doubles)"])),
      _LiteralType_float>>: ("ft" ~> lets [
        "result">: prepareFloatType @@ var "ft",
        "rtyp">: Pairs.first (var "result"),
        "rep">: Pairs.first (Pairs.second (var "result")),
        "msgs">: Pairs.second (Pairs.second (var "result"))] $
        triple
          (Core.literalTypeFloat (var "rtyp"))
          ("v" ~> match _Literal (var "v") (Just (var "v")) [
            _Literal_float>>: ("fv" ~> inject _Literal _Literal_float (var "rep" @@ var "fv"))])
          (var "msgs")),
      _LiteralType_integer>>: ("it" ~> lets [
        "result">: prepareIntegerType @@ var "it",
        "rtyp">: Pairs.first (var "result"),
        "rep">: Pairs.first (Pairs.second (var "result")),
        "msgs">: Pairs.second (Pairs.second (var "result"))] $
        triple
          (Core.literalTypeInteger (var "rtyp"))
          ("v" ~> match _Literal (var "v") (Just (var "v")) [
            _Literal_integer>>: ("iv" ~> inject _Literal _Literal_integer (var "rep" @@ var "iv"))])
          (var "msgs"))])

-- | Prepare a float type, substituting unsupported types.

-- | Return a value unchanged with identity transform and no messages.
prepareSame :: TypedTermDefinition (a -> (a, b -> b, S.Set String))
prepareSame = define "prepareSame" $
  doc "Return a value unchanged with identity transform and no messages" $
  lambda "x" $
    triple (var "x") ("y" ~> var "y") (Sets.empty :: TypedTerm (S.Set String))

-- | Prepare a type, substituting unsupported literal types.
prepareType :: TypedTermDefinition (Graph -> Type -> (Type, Term -> Term, S.Set String))
prepareType = define "prepareType" $
  doc "Prepare a type, substituting unsupported literal types" $
  lambda "cx" $ lambda "typ" $
    (match _Type (Strip.deannotateType @@ var "typ") (Just (prepareSame @@ var "typ")) [
      _Type_literal>>: ("at" ~> lets [
        "result">: prepareLiteralType @@ var "at",
        "rtyp">: Pairs.first (var "result"),
        "rep">: Pairs.first (Pairs.second (var "result")),
        "msgs">: Pairs.second (Pairs.second (var "result"))] $
        triple
          (MetaTypes.literal (var "rtyp"))
          ("v" ~> match _Term (var "v") (Just (var "v")) [
            _Term_literal>>: ("av" ~> inject _Term _Term_literal (var "rep" @@ var "av"))])
          (var "msgs"))])

-- | Return a value unchanged with identity transform and no messages.
pushTypeAppsInward :: TypedTermDefinition (Term -> Term)
pushTypeAppsInward = define "pushTypeAppsInward" $
  doc ("Normalize a term by pushing TermTypeApplication inward past TermApplication and"
    <> " TermLambda. This corrects structures produced by poly-let hoisting and"
    <> " eta expansion, where type applications from inference end up wrapping term"
    <> " applications or lambda abstractions instead of being directly on the polymorphic variable.") $
  "term" ~>
  lets [
  "push">: ("body" ~> "typ" ~> match _Term (var "body")
    -- Default: keep TypeApp as-is
    (Just $ Core.termTypeApplication $ Core.typeApplicationTerm (var "body") (var "typ")) [
    -- TypeApp(Annotated(b, ann), τ) → Annotated(push(b, τ), ann)
    -- Annotations are transparent to typing; push the type-app past
    -- the annotation to whichever shape is underneath. See #353.
    _Term_annotated>>: "at" ~> Core.termAnnotated $ Core.annotatedTerm
      (var "push" @@ (Core.annotatedTermBody $ var "at") @@ var "typ")
      (Core.annotatedTermAnnotation $ var "at"),
    -- TypeApp(App(f, arg), τ) → go(App(TypeApp(f, τ), arg))
    _Term_application>>: "a" ~> var "go" @@
      (Core.termApplication $ Core.application
        (Core.termTypeApplication $ Core.typeApplicationTerm
          (Core.applicationFunction $ var "a")
          (var "typ"))
        (Core.applicationArgument $ var "a")),
    -- TypeApp(Lambda(v, d, body), τ) → go(Lambda(v, d, TypeApp(body, τ)))
    _Term_lambda>>: "l" ~> var "go" @@
      (Core.termLambda $ Core.lambda
        (Core.lambdaParameter $ var "l")
        (Core.lambdaDomain $ var "l")
        (Core.termTypeApplication $ Core.typeApplicationTerm
          (Core.lambdaBody $ var "l")
          (var "typ"))),
    -- TypeApp(Let(bindings, body), τ) → go(Let(bindings, TypeApp(body, τ)))
    _Term_let>>: "lt" ~> var "go" @@
      (Core.termLet $ Core.let_
        (Core.letBindings $ var "lt")
        (Core.termTypeApplication $ Core.typeApplicationTerm
          (Core.letBody $ var "lt")
          (var "typ")))]),
  "go">: ("t" ~>
    "forField" <~ ("fld" ~> Core.fieldWithTerm (var "fld") (var "go" @@ (Core.fieldTerm $ var "fld"))) $
    "forCaseAlternative" <~ ("alt" ~> Core.caseAlternativeWithHandler (var "alt") (var "go" @@ (Core.caseAlternativeHandler $ var "alt"))) $
    "forLet" <~ ("lt" ~>
      "mapBinding" <~ ("b" ~> Core.binding
        (Core.bindingName $ var "b")
        (var "go" @@ (Core.bindingTerm $ var "b"))
        (Core.bindingTypeScheme $ var "b")) $
      Core.let_
        (Lists.map (var "mapBinding") (Core.letBindings $ var "lt"))
        (var "go" @@ (Core.letBody $ var "lt"))) $
    "forMap" <~ ("m" ~>
      "forPair" <~ ("p" ~> pair (var "go" @@ (Pairs.first $ var "p")) (var "go" @@ (Pairs.second $ var "p"))) $
      (Maps.fromList (Lists.map (var "forPair") (Maps.toList (var "m" :: TypedTerm (M.Map Term Term)))) :: TypedTerm (M.Map Term Term))) $
    match _Term (var "t") Nothing [
      _Term_annotated>>: "at" ~> Core.termAnnotated $ Core.annotatedTerm
        (var "go" @@ (Core.annotatedTermBody $ var "at"))
        (Core.annotatedTermAnnotation $ var "at"),
      _Term_application>>: "a" ~> Core.termApplication $ Core.application
        (var "go" @@ (Core.applicationFunction $ var "a"))
        (var "go" @@ (Core.applicationArgument $ var "a")),
      _Term_cases>>: "cs" ~> Core.termCases $ Core.caseStatement
        (Core.caseStatementTypeName $ var "cs")
        (Optionals.map (var "go") (Core.caseStatementDefault $ var "cs"))
        (Lists.map (var "forCaseAlternative") (Core.caseStatementCases $ var "cs")),
      _Term_either>>: "e" ~> Core.termEither $ Eithers.either
        ("l" ~> left $ var "go" @@ var "l")
        ("r" ~> right $ var "go" @@ var "r")
        (var "e"),
      _Term_lambda>>: "l" ~> Core.termLambda $ Core.lambda
        (Core.lambdaParameter $ var "l")
        (Core.lambdaDomain $ var "l")
        (var "go" @@ (Core.lambdaBody $ var "l")),
      _Term_let>>: "lt" ~> Core.termLet $ var "forLet" @@ var "lt",
      _Term_list>>: "els" ~> Core.termList $ Lists.map (var "go") (var "els"),
      _Term_literal>>: "v" ~> Core.termLiteral $ var "v",
      _Term_map>>: "m" ~> Core.termMap $ var "forMap" @@ var "m",
      _Term_optional>>: "m" ~> Core.termOptional $ Optionals.map (var "go") (var "m"),
      _Term_pair>>: "p" ~> Core.termPair $ pair
        (var "go" @@ (Pairs.first $ var "p"))
        (var "go" @@ (Pairs.second $ var "p")),
      _Term_project>>: "p" ~> Core.termProject $ var "p",
      _Term_record>>: "r" ~> Core.termRecord $ Core.record
        (Core.recordTypeName $ var "r")
        (Lists.map (var "forField") (Core.recordFields $ var "r")),
      _Term_set>>: "s" ~> Core.termSet $ Sets.fromList $ Lists.map (var "go") $ Sets.toList (var "s" :: TypedTerm (S.Set Term)),
      _Term_typeApplication>>: "tt" ~>
        "body1" <~ var "go" @@ (Core.typeApplicationTermBody $ var "tt") $
        var "push" @@ var "body1" @@ (Core.typeApplicationTermType $ var "tt"),
      _Term_typeLambda>>: "ta" ~> Core.termTypeLambda $ Core.typeLambda
        (Core.typeLambdaParameter $ var "ta")
        (var "go" @@ (Core.typeLambdaBody $ var "ta")),
      _Term_inject>>: "i" ~> Core.termInject $ Core.injection
        (Core.injectionTypeName $ var "i")
        (var "forField" @@ (Core.injectionField $ var "i")),
      _Term_unit>>: constant Core.termUnit,
      _Term_unwrap>>: "n" ~> Core.termUnwrap $ var "n",
      _Term_variable>>: "v" ~> Core.termVariable $ var "v",
      _Term_wrap>>: "wt" ~> Core.termWrap $ Core.wrappedTerm
        (Core.wrappedTermTypeName $ var "wt")
        (var "go" @@ (Core.wrappedTermBody $ var "wt"))])] $
  var "go" @@ var "term"
schemaGraphToDefinitions :: TypedTermDefinition (LanguageConstraints -> Graph -> [[Name]] -> InferenceContext -> Prelude.Either Error (M.Map Name Type, [[TypeDefinition]]))
schemaGraphToDefinitions = define "schemaGraphToDefinitions" $
  doc ("Given a schema graph along with language constraints and a designated list of element names,"
    <> " adapt the graph to the language constraints,"
    <> " then return a corresponding type definition for each element name.") $
  "constraints" ~> "graph" ~> "nameLists" ~> "cx" ~>
  "litmap" <<~ adaptLiteralTypesMap @@ var "constraints" $
  "tmap0" <<~ Eithers.bimap formatDecodingError ("x" ~> var "x") (Environment.graphAsTypes @@ var "graph" @@ (Lexical.graphToBindings @@ var "graph")) $
  "tmap1" <<~ adaptGraphSchema @@ var "constraints" @@ var "litmap" @@ var "tmap0" $
  "toDef" <~ ("pair" ~> Packaging.typeDefinition (Pairs.first $ var "pair") nothing (Core.typeScheme (list ([] :: [TypedTerm Name])) (Pairs.second $ var "pair") Maps.empty)) $
  right $ pair
    (var "tmap1")
    (Lists.map
      ("names" ~> Lists.map (var "toDef") $
        -- Drop names that aren't present in tmap1. The caller is expected to
        -- pass only names that exist in the schema graph, so the filter is
        -- a no-op in practice.
        Optionals.mapOptional
          ("n" ~> Optionals.map ("t" ~> pair (var "n") (var "t")) (Maps.lookup (var "n" :: TypedTerm Name) (var "tmap1")))
          (var "names"))
      (var "nameLists"))
simpleLanguageAdapter :: TypedTermDefinition (Language -> InferenceContext -> Graph -> Type -> Prelude.Either Error (Adapter Type Type Term Term Error))
simpleLanguageAdapter = define "simpleLanguageAdapter" $
  doc "Given a target language and a source type, produce an adapter which rewrites the type and its terms according to the language's constraints. The encode direction adapts terms; the decode direction is identity." $
  "lang" ~> "cx" ~> "g" ~> "typ" ~>
  "constraints" <~ Coders.languageConstraints (var "lang") $
  "litmap" <<~ adaptLiteralTypesMap @@ var "constraints" $
  "adaptedType" <<~ adaptType @@ var "constraints" @@ var "litmap" @@ var "typ" $
  right $ Coders.adapter
    false
    (var "typ")
    (var "adaptedType")
    (Coders.coder
      ("term" ~>
          adaptTerm @@ var "constraints" @@ var "litmap" @@ var "cx" @@ var "g" @@ var "term")
      ("term" ~> right $ var "term"))


--------------------------------------------------------------------------------
-- Type preparation functions
-- TODO: these functions duplicate logic already in adaptFloatType, adaptIntegerType,
-- adaptLiteralType, etc. above. They differ in that they return a triple of
-- (adapted type, term transformer, diagnostic messages) rather than just the adapted type.
-- They should be simplified or eliminated in a future refactoring pass.
--------------------------------------------------------------------------------

-- | Prepare a literal type, substituting unsupported types.
-- Returns (adapted literal type, literal value transformer, diagnostic messages).
termAlternatives :: TypedTermDefinition (InferenceContext -> Graph -> Term -> Prelude.Either Error [Term])
termAlternatives = define "termAlternatives" $
  doc "Find a list of alternatives for a given term, if any" $
  "cx" ~> "graph" ~> "term" ~> match _Term (var "term")
    (Just $ right $ list ([] :: [TypedTerm Term])) [
    _Term_annotated>>: "at" ~>
      "term2" <~ Core.annotatedTermBody (var "at") $
      right $ list [
        var "term2"], -- Lossy: outer Annotated wrapper is dropped here when
                      -- the target language's termVariants does not include
                      -- termVariantAnnotated. dataGraphToDefinitions
                      -- re-attaches the description annotation post-adaptation
                      -- so coders can emit it as documentation. See #349.
    _Term_optional>>: "ot" ~> right $ list [
      Core.termList $ optCases (var "ot")
        (list ([] :: [TypedTerm Term]))
        ("term2" ~> list [var "term2"])],
    _Term_typeLambda>>: "abs" ~>
      "term2" <~ Core.typeLambdaBody (var "abs") $
      right $ list [var "term2"],
    _Term_typeApplication>>: "ta" ~>
      "term2" <~ Core.typeApplicationTermBody (var "ta") $
      right $ list [var "term2"],
    _Term_inject>>: "inj" ~>
      "tname" <~ Core.injectionTypeName (var "inj") $
      "field" <~ Core.injectionField (var "inj") $
      "fname" <~ Core.fieldName (var "field") $
      "fterm" <~ Core.fieldTerm (var "field") $
      "forFieldType" <~ ("ft" ~>
        "ftname" <~ Core.fieldTypeName (var "ft") $
        Core.field (var "fname") $ Core.termOptional $ Logic.ifElse (Equality.equal (var "ftname") (var "fname"))
          (just $ var "fterm")
          (nothing)) $
      "rt" <<~ Resolution.requireUnionType @@ var "cx" @@ var "graph" @@ var "tname" $
      right $ list [
        Core.termRecord $ Core.record (var "tname") (Lists.map (var "forFieldType") (var "rt"))],
    _Term_unit>>: constant $ right $ list [
      Core.termLiteral $ Core.literalBoolean true],
    _Term_wrap>>: "wt" ~>
      "term2" <~ Core.wrappedTermBody (var "wt") $
      right $ list [
         var "term2"]]
typeAlternatives :: TypedTermDefinition (Type -> [Type])
typeAlternatives = define "typeAlternatives" $
  doc "Find a list of alternatives for a given type, if any" $
  "type" ~> match _Type (var "type")
    (Just $ list ([] :: [TypedTerm Type])) [
    _Type_annotated>>: "at" ~>
      "type2" <~ Core.annotatedTypeBody (var "at") $
       list [var "type2"], -- TODO: lossy
    _Type_effect>>: "et" ~> list [
      var "et"], -- effect<t> adapts transparently to its inner type t
    _Type_optional>>: "ot" ~> list [
      Core.typeList $ var "ot"],
    _Type_union>>: "rt" ~>
      "toOptField" <~ ("f" ~> Core.fieldType (Core.fieldTypeName $ var "f") (MetaTypes.optional $ Core.fieldTypeType $ var "f")) $
      "optFields" <~ Lists.map (var "toOptField") (var "rt") $
      list [
        Core.typeRecord (var "optFields")],
    _Type_unit>>: constant $ list [
      Core.typeLiteral $ Core.literalTypeBoolean],
    _Type_void>>: constant $ list [
      Core.typeUnit]]
