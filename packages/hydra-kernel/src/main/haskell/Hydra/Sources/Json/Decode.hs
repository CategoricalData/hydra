{-# LANGUAGE ScopedTypeVariables #-}

-- | The decoder half of Hydra's JSON coder, paired with 'Hydra.Sources.Json.Encode'.
-- Every choice in this module is in service of byte-stable round-trip with the
-- encoder; the wire-format rules are specified in @docs/json-format.md@.
module Hydra.Sources.Json.Decode where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                   as Phantoms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Annotations                     as Annotations
import qualified Hydra.Core.Overlay.Haskell.Bootstrap                       as Bootstrap
import qualified Hydra.Core.Overlay.Haskell.Dsl.LiteralTypes                    as LiteralTypes
import qualified Hydra.Core.Overlay.Haskell.Dsl.Literals                        as Literals
import qualified Hydra.Core.Dsl.Paths                  as Paths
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
--import qualified Hydra.Sources.Kernel.Terms.All            as KernelTerms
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
import qualified Hydra.Sources.Kernel.Terms.Resolution      as Resolution
import qualified Hydra.Sources.Kernel.Terms.Strip          as Strip
import qualified Hydra.Sources.Kernel.Terms.Serialization  as Serialization
import qualified Hydra.Sources.Kernel.Terms.Print.Paths as PrintPaths
import qualified Hydra.Sources.Kernel.Terms.Print.Core      as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Print.Graph     as PrintGraph
import qualified Hydra.Sources.Kernel.Terms.Print.Variants      as PrintVariants
import qualified Hydra.Sources.Kernel.Terms.Print.Typing    as PrintTyping
import qualified Hydra.Sources.Kernel.Terms.Sorting        as Sorting
import qualified Hydra.Sources.Kernel.Terms.Substitution   as Substitution
import qualified Hydra.Sources.Kernel.Terms.Templates      as Templates
import qualified Hydra.Sources.Kernel.Terms.Unification    as Unification
import qualified Hydra.Sources.Kernel.Terms.Variables      as Variables
import qualified Hydra.Sources.Json.Encode                 as Encode
import qualified Hydra.Sources.Kernel.Types.All            as KernelTypes
import           Prelude hiding ((++), decodeFloat)
import qualified Data.Int                                  as I
import qualified Data.List                                 as L
import qualified Data.Map                                  as M
import qualified Data.Scientific                           as Sci
import qualified Data.Set                                  as S
import qualified Data.Maybe                                as Y

-- Additional imports
import Hydra.Core.Json.Model


ns :: ModuleName
ns = ModuleName "hydra.core.json.decode"

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModuleName ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([Encode.ns, Resolution.ns, Strip.ns, Substitution.ns, PrintCore.ns, Variables.ns, moduleName Literals.module_, moduleName ExtractCore.module_] L.++ KernelTypes.kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just "JSON decoding for Hydra terms. Converts JSON Values to Terms using Either for error handling.")}
  where
    definitions = [
      toDefinition compileDecoder,
      toDefinition decodeFloat,
      toDefinition decodeInteger,
      toDefinition decodeLiteral,
      toDefinition expectArray,
      toDefinition expectNumber,
      toDefinition expectObject,
      toDefinition expectString,
      toDefinition fromJson,
      toDefinition jsonCoder,
      toDefinition parseSpecialFloat,
      toDefinition parseSpecialFloat32]

-- | Compile a type into a staged JSON decoder node (#850). A node is a 'Coder' whose decode
-- function takes a resolver for named types (supplied by 'jsonCoder') paired with a JSON value;
-- its encode function is an unused stub. Nodes are data rather than bare functions because the
-- coders eta-expand bare functions to their full arity, which would move the compile-time work
-- back under the per-value lambda. All schema work happens once here; every error is still
-- reported at decode time with fromJson's message, so behavior matches fromJson exactly.
compileDecoder :: TypedTermDefinition (M.Map Name Type -> Bool -> Name -> Type -> Coder Term (Name -> Value -> Either String Term, Value) String)
compileDecoder = define "compileDecoder" $
  doc ("Compile a type into a staged JSON decoder node (#850). A node is a Coder whose decode"
    <> " function takes a resolver for named types (see jsonCoder) paired with a JSON value; its"
    <> " encode function is unused. Nodes are data rather than bare functions so that no host's"
    <> " eta expansion can move the compile-time work under the decoding lambda. All schema work"
    <> " (annotation stripping, type-application reduction, field and variant tables) happens once"
    <> " here rather than at every node of every decoded value, while every error is still reported"
    <> " at decode time, exactly as fromJson reports it.") $
  "types" ~> "compactMaps" ~> "tname" ~> "typ" ~>
  "stripped" <~ (Strip.deannotateType @@ var "typ") $
  "recurse" <~ ("t" ~> compileDecoder @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "t") $
  "decodeVariablePayload" <~ ("payload" ~> match _Value (var "payload")
    (Just $ left $ string "expected a JSON string as the \"@var\" variable name")
    [_Value_string>>: "s" ~> right $ Core.termVariable $ Core.name $ var "s"]) $
  -- The reserved {"@var": "name"} marker (#798); see the note in fromJson.
  "checkVariable" <~ ("f" ~> "run" ~> "value" ~> match _Value (var "value")
    (Just $ var "f" @@ var "run" @@ var "value") [
    _Value_object>>: "pairs" ~>
      Logic.ifElse (Equality.equal (Lists.length $ var "pairs") (int32 1))
        ("onlyPair" <~ (Optionals.withDefault (pair (string "") Json.valueNull) (Lists.at (int32 0) (var "pairs"))) $
          Logic.ifElse (Equality.equal (Pairs.first $ var "onlyPair") (string "@var"))
            (var "decodeVariablePayload" @@ (Pairs.second $ var "onlyPair"))
            (var "f" @@ var "run" @@ var "value"))
        (var "f" @@ var "run" @@ var "value")]) $
  "unusedEncode" <~ (constant $ left $ string "a compiled JSON decoder node does not encode") $
  -- Optional and wrap nodes defer the marker check to their inner node, as fromJson does.
  "plainNode" <~ ("f" ~> Coders.coder (var "unusedEncode")
    ("rv" ~> var "f" @@ (Pairs.first $ var "rv") @@ (Pairs.second $ var "rv"))) $
  "checkedNode" <~ ("f" ~> Coders.coder (var "unusedEncode")
    ("rv" ~> var "checkVariable" @@ var "f" @@ (Pairs.first $ var "rv") @@ (Pairs.second $ var "rv"))) $
  "applyNode" <~ ("d" ~> "run" ~> "v" ~> Coders.coderDecode (var "d") @@ pair (var "run") (var "v")) $
  "failWith" <~ ("msg" ~> var "checkedNode" @@ ("run" ~> "value" ~> left (var "msg"))) $
  "withVariableCheck" <~ ("d" ~> var "checkedNode" @@ ("run" ~> "value" ~> var "applyNode" @@ var "d" @@ var "run" @@ var "value")) $
  "reduceApp" <~ ("app" ~>
    "fn" <~ (Strip.deannotateType @@ (Core.applicationTypeFunction $ var "app")) $
    "arg" <~ (Core.applicationTypeArgument $ var "app") $
    match _Type (var "fn")
      (Just $ left $ Strings.concat $ list [
        string "cannot apply a non-parametric type: ",
        PrintCore.type_ @@ var "fn"]) [
      _Type_application>>: "innerApp" ~>
        Eithers.either
          ("err" ~> left $ var "err")
          ("reducedFn" ~> var "reduceApp" @@ (Core.applicationType (var "reducedFn") (var "arg")))
          (var "reduceApp" @@ var "innerApp"),
      _Type_forall>>: "ft" ~>
        right $ Substitution.substInType
          @@ (Substitution.singletonTypeSubst @@ (Core.forallTypeParameter $ var "ft") @@ var "arg")
          @@ (Core.forallTypeBody $ var "ft"),
      _Type_variable>>: "name" ~>
        Optionals.match (Maps.lookup (var "name" :: TypedTerm Name) (var "types")) (left $ Strings.concat $ list [
            string "unknown type variable: ",
            Core.unName $ var "name"]) ("resolvedFn" ~> var "reduceApp" @@ (Core.applicationType (var "resolvedFn") (var "arg")))]) $
  "decodeElements" <~ ("elemDecoder" ~> "run" ~> "arr" ~>
    Eithers.mapList ("v" ~> var "applyNode" @@ var "elemDecoder" @@ var "run" @@ var "v") (var "arr")) $
  match _Type (var "stripped")
    (Just $ var "failWith" @@ (Strings.concat $ list [
      string "unsupported type for JSON decoding: ",
      PrintCore.type_ @@ var "typ"])) [

    -- As in fromJson, the reduced type is compiled under the name of the application's head when that
    -- head is a named type, so the record inside wrap(Measurement TimeUnit) is named Measurement (#854).
    _Type_application>>: "at" ~>
      "appHead" <~ ("t" ~> match _Type (Strip.deannotateType @@ var "t") (Just $ var "t") [
        _Type_application>>: "inner" ~> var "appHead" @@ (Core.applicationTypeFunction $ var "inner")]) $
      "headName" <~ (match _Type (Strip.deannotateType @@ (var "appHead" @@ (Core.applicationTypeFunction $ var "at")))
        (Just $ var "tname") [
        _Type_variable>>: "name" ~> var "name"]) $
      Eithers.either
        ("err" ~> var "failWith" @@ var "err")
        ("reducedType" ~> var "withVariableCheck"
          @@ (compileDecoder @@ var "types" @@ var "compactMaps" @@ var "headName" @@ var "reducedType"))
        (var "reduceApp" @@ var "at"),

    _Type_forall>>: "ft" ~> var "withVariableCheck" @@ (var "recurse" @@ (Core.forallTypeBody $ var "ft")),

    _Type_literal>>: "lt" ~> var "checkedNode" @@ ("run" ~> "value" ~> decodeLiteral @@ var "lt" @@ var "value"),

    _Type_list>>: "elemType" ~>
      "elemDecoder" <~ (var "recurse" @@ var "elemType") $
      var "checkedNode" @@ ("run" ~> "value" ~> match _Value (var "value")
        (Just $ left $ string "expected array") [
        _Value_null>>: constant $ right $ Core.termList (list ([] :: [TypedTerm Term])),
        _Value_array>>: "arr" ~> Eithers.map ("ts" ~> Core.termList $ var "ts")
          (var "decodeElements" @@ var "elemDecoder" @@ var "run" @@ var "arr")]),

    _Type_set>>: "elemType" ~>
      "elemDecoder" <~ (var "recurse" @@ var "elemType") $
      var "checkedNode" @@ ("run" ~> "value" ~> match _Value (var "value")
        (Just $ left $ string "expected array") [
        _Value_null>>: constant $ right $ Core.termSet Sets.empty,
        _Value_array>>: "arr" ~> Eithers.map ("elems" ~> Core.termSet $ Sets.fromList $ var "elems")
          (var "decodeElements" @@ var "elemDecoder" @@ var "run" @@ var "arr")]),

    _Type_optional>>: "innerType" ~>
      "innerDecoder" <~ (var "recurse" @@ var "innerType") $
      "isNestedMaybe" <~ (match _Type (Strip.deannotateType @@ var "innerType") (Just false) [
        _Type_optional>>: constant true]) $
      "decodeGiven" <~ ("run" ~> "v" ~>
        Eithers.map ("t" ~> Core.termOptional $ just $ var "t") (var "applyNode" @@ var "innerDecoder" @@ var "run" @@ var "v")) $
      Logic.ifElse (var "isNestedMaybe")
        (var "plainNode" @@ ("run" ~> "value" ~> match _Value (var "value")
          (Just $ left $ string "expected null or single-element array for nested optional") [
          _Value_null>>: constant $ right $ Core.termOptional nothing,
          _Value_array>>: "arr" ~>
            "len" <~ (Lists.length $ var "arr") $
            Logic.ifElse (Equality.equal (var "len") (int32 0))
              (right $ Core.termOptional nothing)
              (Logic.ifElse (Equality.equal (var "len") (int32 1))
                (Optionals.match (Lists.head $ var "arr")
                  (left $ string "expected single-element array for given")
                  ("firstVal" ~> var "decodeGiven" @@ var "run" @@ var "firstVal"))
                (left $ string "expected single-element array for given"))]))
        (var "plainNode" @@ ("run" ~> "value" ~> match _Value (var "value")
          (Just $ var "decodeGiven" @@ var "run" @@ var "value") [
          _Value_null>>: constant $ right $ Core.termOptional nothing])),

    _Type_record>>: "rt" ~>
      "fieldDecoders" <~ (Lists.map
        ("ft" ~> pair (Core.fieldTypeName $ var "ft") (var "recurse" @@ (Core.fieldTypeType $ var "ft")))
        (var "rt")) $
      var "checkedNode" @@ ("run" ~> "value" ~> match _Value (var "value")
        (Just $ left $ string "expected object") [
        _Value_object>>: "pairs" ~>
          "obj" <~ (Maps.fromList $ var "pairs" :: TypedTerm (M.Map String Value)) $
          "decodeField" <~ ("fd" ~>
            "fname" <~ (Pairs.first $ var "fd") $
            Eithers.map ("v" ~> Core.field (var "fname") (var "v"))
              (var "applyNode" @@ (Pairs.second $ var "fd") @@ var "run"
                @@ (Maps.findWithDefault Json.valueNull (Core.unName $ var "fname") (var "obj")))) $
          Eithers.map
            ("fs" ~> Core.termRecord $ Core.record (var "tname") (var "fs"))
            (Eithers.mapList (var "decodeField") (var "fieldDecoders"))]),

    -- Variants are tabulated by name once. The list is reversed so that, as with fromJson's
    -- linear search, the first of any duplicate names wins.
    _Type_union>>: "rt" ~>
      "isUnitType" <~ ("t" ~> match _Type (Strip.deannotateType @@ var "t") (Just false) [
        _Type_unit>>: constant true]) $
      "variants" <~ (Maps.fromList $ Lists.reverse $ Lists.map
        ("ft" ~> pair
          (Core.unName $ Core.fieldTypeName $ var "ft")
          (pair
            (var "isUnitType" @@ (Core.fieldTypeType $ var "ft"))
            (var "recurse" @@ (Core.fieldTypeType $ var "ft"))))
        (var "rt")) $
      "toInjection" <~ ("key" ~> "t" ~> Core.termInject $ Core.injection
        (var "tname")
        (Core.field (Core.name $ var "key") (var "t"))) $
      "unknownVariant" <~ ("key" ~> left $ Strings.concat $ list [string "unknown variant: ", var "key"]) $
      var "checkedNode" @@ ("run" ~> "value" ~> match _Value (var "value")
        (Just $ left $ string "expected string or object for union") [
        _Value_string>>: "s" ~>
          Optionals.match (Maps.lookup (var "s" :: TypedTerm String) (var "variants"))
            (var "unknownVariant" @@ var "s")
            ("variant" ~> Logic.ifElse (Pairs.first $ var "variant")
              (right $ var "toInjection" @@ var "s" @@ Core.termUnit)
              (left $ Strings.concat $ list [string "compact string form requires unit-typed variant, got non-unit type for variant: ", var "s"])),
        _Value_object>>: "obj" ~>
          "objMap" <~ (Maps.fromList $ var "obj" :: TypedTerm (M.Map String Value)) $
          "objKeys" <~ (Maps.keys $ var "objMap") $
          Logic.ifElse (Equality.equal (Lists.length $ var "objKeys") (int32 1))
            (Optionals.match (Lists.head $ var "objKeys")
              (left $ string "expected single-key object for union")
              ("k" ~> Optionals.match (Maps.lookup (var "k" :: TypedTerm String) (var "variants"))
                (var "unknownVariant" @@ var "k")
                ("variant" ~> Eithers.map ("t" ~> var "toInjection" @@ var "k" @@ var "t")
                  (var "applyNode" @@ (Pairs.second $ var "variant") @@ var "run"
                    @@ (Maps.findWithDefault Json.valueNull (var "k") (var "objMap"))))))
            (left $ string "expected single-key object for union")]),

    _Type_unit>>: constant $ var "checkedNode" @@ ("run" ~> "value" ~> match _Value (var "value")
      (Just $ left $ string "expected object") [
      _Value_object>>: constant $ right Core.termUnit]),

    _Type_wrap>>: "wn" ~>
      "bodyDecoder" <~ (var "recurse" @@ var "wn") $
      var "plainNode" @@ ("run" ~> "value" ~> Eithers.map
        ("v" ~> Core.termWrap $ Core.wrappedTerm (var "tname") (var "v"))
        (var "applyNode" @@ var "bodyDecoder" @@ var "run" @@ var "value")),

    _Type_map>>: "mt" ~>
      "keyDecoder" <~ (var "recurse" @@ (Core.mapTypeKeys $ var "mt")) $
      "valDecoder" <~ (var "recurse" @@ (Core.mapTypeValues $ var "mt")) $
      "compact" <~ (Logic.and (var "compactMaps") (Resolution.mapKeyResolvesToString @@ var "types" @@ (Core.mapTypeKeys $ var "mt"))) $
      "decodeEntry" <~ ("run" ~> "kj" ~> "vj" ~>
        Eithers.either
          ("err" ~> left $ var "err")
          ("k" ~> Eithers.map ("v" ~> pair (var "k") (var "v")) (var "applyNode" @@ var "valDecoder" @@ var "run" @@ var "vj"))
          (var "applyNode" @@ var "keyDecoder" @@ var "run" @@ var "kj")) $
      "decodeArrayEntry" <~ ("run" ~> "entryJson" ~>
        Eithers.either
          ("err" ~> left $ var "err")
          ("entryObj" ~>
            Optionals.match (Maps.lookup (string "key") (var "entryObj")) (left $ string "missing key in map entry") ("kj" ~>
              Optionals.match (Maps.lookup (string "value") (var "entryObj")) (left $ string "missing value in map entry") ("vj" ~>
                var "decodeEntry" @@ var "run" @@ var "kj" @@ var "vj")))
          (expectObject @@ var "entryJson")) $
      "toMapTerm" <~ ("entries" ~> Eithers.map ("es" ~> Core.termMap $ Maps.fromList $ var "es") (var "entries")) $
      var "checkedNode" @@ ("run" ~> "value" ~> match _Value (var "value")
        (Just $ left $ string "expected object or array for map") [
        _Value_null>>: constant (right $ Core.termMap Maps.empty),
        _Value_array>>: "arr" ~> var "toMapTerm" @@ (Eithers.mapList ("e" ~> var "decodeArrayEntry" @@ var "run" @@ var "e") (var "arr")),
        _Value_object>>: "obj" ~>
          Logic.ifElse (var "compact")
            ("rawKeys" <~ (Lists.map (reify Pairs.first) (var "obj" :: TypedTerm [(String, Value)])) $
              Logic.ifElse (Equality.equal (Lists.length $ var "rawKeys") (Lists.length $ Lists.distinct $ var "rawKeys"))
                (var "toMapTerm" @@ (Eithers.mapList
                  ("kv" ~> var "decodeEntry" @@ var "run" @@ (Json.valueString $ Pairs.first $ var "kv") @@ (Pairs.second $ var "kv"))
                  (var "obj")))
                (left $ string "duplicate key in compact map object"))
            (left $ string "expected array for map with non-string-resolving key type")]),

    _Type_pair>>: "pt" ~>
      "firstDecoder" <~ (var "recurse" @@ (Core.pairTypeFirst $ var "pt")) $
      "secondDecoder" <~ (var "recurse" @@ (Core.pairTypeSecond $ var "pt")) $
      var "checkedNode" @@ ("run" ~> "value" ~> Eithers.either
        ("err" ~> left $ var "err")
        ("obj" ~>
          Optionals.match (Maps.lookup (string "first") (var "obj")) (left $ string "missing first in pair") ("fj" ~>
            Optionals.match (Maps.lookup (string "second") (var "obj")) (left $ string "missing second in pair") ("sj" ~>
              Eithers.either
                ("err" ~> left $ var "err")
                ("f" ~> Eithers.map ("s" ~> Core.termPair $ pair (var "f") (var "s")) (var "applyNode" @@ var "secondDecoder" @@ var "run" @@ var "sj"))
                (var "applyNode" @@ var "firstDecoder" @@ var "run" @@ var "fj"))))
        (expectObject @@ var "value")),

    _Type_either>>: "et" ~>
      "leftDecoder" <~ (var "recurse" @@ (Core.eitherTypeLeft $ var "et")) $
      "rightDecoder" <~ (var "recurse" @@ (Core.eitherTypeRight $ var "et")) $
      var "checkedNode" @@ ("run" ~> "value" ~> Eithers.either
        ("err" ~> left $ var "err")
        ("obj" ~>
          "leftJson" <~ (Maps.lookup (string "left") (var "obj")) $
          "rightJson" <~ (Maps.lookup (string "right") (var "obj")) $
          Logic.ifElse (Logic.and (Optionals.isGiven $ var "leftJson") (Optionals.isGiven $ var "rightJson"))
            (left $ string "Either object must not carry both left and right keys")
            (Optionals.match (var "leftJson")
              (Optionals.match (var "rightJson") (left $ string "expected left or right in Either") ("rj" ~>
                Eithers.map ("v" ~> Core.termEither $ right $ var "v") (var "applyNode" @@ var "rightDecoder" @@ var "run" @@ var "rj")))
              ("lj" ~> Eithers.map ("v" ~> Core.termEither $ left $ var "v") (var "applyNode" @@ var "leftDecoder" @@ var "run" @@ var "lj"))))
        (expectObject @@ var "value")),

    -- Named types are resolved at decode time through the resolver, which jsonCoder backs with
    -- a table of decoders compiled once per reachable name.
    _Type_variable>>: "name" ~> var "checkedNode" @@ ("run" ~> "value" ~> var "run" @@ var "name" @@ var "value")]

-- | Decode a JSON value to a float term
-- Float32 and Float64 accept finite values as JSON numbers
-- Special values (NaN, Infinity, -Infinity, -0.0) are accepted as JSON string sentinels for all float types
decodeFloat :: TypedTermDefinition (FloatType -> Value -> Either String Term)
decodeFloat = define "decodeFloat" $
  doc "Decode a JSON value to a float term. Finite values arrive as JSON numbers; NaN/Inf/-0.0 arrive as JSON string sentinels. Float32 and Float64 are symmetric." $
  "ft" ~> "value" ~>
  match _FloatType (var "ft") Nothing [
    -- Float32: JSON number (Scientific) -> float32, or special sentinel string
    _FloatType_float32>>: constant $
      match _Value (var "value")
        (Just $ left $ string "expected number or special float string for float32") [
        _Value_number>>: "n" ~> right $ Core.termLiteral $ Core.literalFloat $ Core.floatValueFloat32 $ Literals.decimalToFloat32 $ var "n",
        _Value_string>>: "s" ~>
          Optionals.match (parseSpecialFloat32 @@ var "s") (left $ Strings.concat $ list [string "invalid float32 sentinel: ", var "s"]) ("v" ~> right $ Core.termLiteral $ Core.literalFloat $ Core.floatValueFloat32 $ var "v")],
    -- Float64: JSON number (Scientific) -> float64, or special sentinel string
    _FloatType_float64>>: constant $
      match _Value (var "value")
        (Just $ left $ string "expected number or special float string for float64") [
        _Value_number>>: "n" ~> right $ Core.termLiteral $ Core.literalFloat $ Core.floatValueFloat64 $ Literals.decimalToFloat64 $ var "n",
        _Value_string>>: "s" ~>
          Optionals.match (parseSpecialFloat @@ var "s") (left $ Strings.concat $ list [string "invalid float64 sentinel: ", var "s"]) ("v" ~> right $ Core.termLiteral $ Core.literalFloat $ Core.floatValueFloat64 $ var "v")]]

-- | Parse a string as an IEEE sentinel float that the JSON number grammar cannot express:
-- "NaN", "Infinity", "-Infinity", or "-0.0". Returns Nothing for unrecognized strings.
-- The -0.0 case is here so that IEEE negative zero survives a round trip through JSON via
-- the encoder's string-escape path; Scientific-backed number decoding would normalize it to 0.
-- | Decode a JSON value to an integer term
-- Small integers (int8, int16, int32, uint8, uint16, uint32) are decoded from JSON numbers;
-- uint32 also accepts a string for forward compatibility with pre-change JSON.
-- Large integers (int64, uint64, bigint) are decoded from JSON strings.
decodeInteger :: TypedTermDefinition (IntegerType -> Value -> Either String Term)
decodeInteger = define "decodeInteger" $
  doc "Decode a JSON value to an integer term. Small ints from numbers; large ints from strings. A number that is fractional or outside the width's range is an error, not rounded or wrapped." $
  "it" ~> "value" ~>
  match _IntegerType (var "it") Nothing [
    -- Large integers: decode from JSON string
    _IntegerType_bigint>>: constant $
      "strResult" <~ (expectString @@ var "value") $
      Eithers.either
        ("err" ~> left $ var "err")
        ("s" ~>
          "parsed" <~ (Literals.parseBigint $ var "s") $
          Optionals.match (var "parsed") (left $ Strings.concat $ list [string "invalid bigint: ", var "s"]) ("v" ~> right $ Core.termLiteral $ Core.literalInteger $ Core.integerValueBigint $ var "v"))
        (var "strResult"),
    _IntegerType_int64>>: constant $
      "strResult" <~ (expectString @@ var "value") $
      Eithers.either
        ("err" ~> left $ var "err")
        ("s" ~>
          "parsed" <~ (Literals.parseInt64 $ var "s") $
          Optionals.match (var "parsed") (left $ Strings.concat $ list [string "invalid int64: ", var "s"]) ("v" ~> right $ Core.termLiteral $ Core.literalInteger $ Core.integerValueInt64 $ var "v"))
        (var "strResult"),
    _IntegerType_uint64>>: constant $
      "strResult" <~ (expectString @@ var "value") $
      Eithers.either
        ("err" ~> left $ var "err")
        ("s" ~>
          "parsed" <~ (Literals.parseUint64 $ var "s") $
          Optionals.match (var "parsed") (left $ Strings.concat $ list [string "invalid uint64: ", var "s"]) ("v" ~> right $ Core.termLiteral $ Core.literalInteger $ Core.integerValueUint64 $ var "v"))
        (var "strResult"),
    -- Small integers: decode from JSON number
    _IntegerType_int8>>: constant $
      "numResult" <~ (expectNumber @@ var "value") $
      Eithers.either
        ("err" ~> left $ var "err")
        ("n" ~>
          "b" <~ (Literals.decimalToBigint $ var "n") $
          Logic.ifElse (Logic.and (Equality.equal (Literals.bigintToDecimal $ var "b") (var "n")) (Equality.equal (Literals.int8ToBigint $ Literals.bigintToInt8 $ var "b") (var "b")))
            (right $ Core.termLiteral $ Core.literalInteger $ Core.integerValueInt8 $ Literals.bigintToInt8 $ var "b")
            (left $ Strings.concat $ list [string "invalid int8: ", Literals.printDecimal $ var "n"]))
        (var "numResult"),
    _IntegerType_int16>>: constant $
      "numResult" <~ (expectNumber @@ var "value") $
      Eithers.either
        ("err" ~> left $ var "err")
        ("n" ~>
          "b" <~ (Literals.decimalToBigint $ var "n") $
          Logic.ifElse (Logic.and (Equality.equal (Literals.bigintToDecimal $ var "b") (var "n")) (Equality.equal (Literals.int16ToBigint $ Literals.bigintToInt16 $ var "b") (var "b")))
            (right $ Core.termLiteral $ Core.literalInteger $ Core.integerValueInt16 $ Literals.bigintToInt16 $ var "b")
            (left $ Strings.concat $ list [string "invalid int16: ", Literals.printDecimal $ var "n"]))
        (var "numResult"),
    _IntegerType_int32>>: constant $
      "numResult" <~ (expectNumber @@ var "value") $
      Eithers.either
        ("err" ~> left $ var "err")
        ("n" ~>
          "b" <~ (Literals.decimalToBigint $ var "n") $
          Logic.ifElse (Logic.and (Equality.equal (Literals.bigintToDecimal $ var "b") (var "n")) (Equality.equal (Literals.int32ToBigint $ Literals.bigintToInt32 $ var "b") (var "b")))
            (right $ Core.termLiteral $ Core.literalInteger $ Core.integerValueInt32 $ Literals.bigintToInt32 $ var "b")
            (left $ Strings.concat $ list [string "invalid int32: ", Literals.printDecimal $ var "n"]))
        (var "numResult"),
    _IntegerType_uint8>>: constant $
      "numResult" <~ (expectNumber @@ var "value") $
      Eithers.either
        ("err" ~> left $ var "err")
        ("n" ~>
          "b" <~ (Literals.decimalToBigint $ var "n") $
          Logic.ifElse (Logic.and (Equality.equal (Literals.bigintToDecimal $ var "b") (var "n")) (Equality.equal (Literals.uint8ToBigint $ Literals.bigintToUint8 $ var "b") (var "b")))
            (right $ Core.termLiteral $ Core.literalInteger $ Core.integerValueUint8 $ Literals.bigintToUint8 $ var "b")
            (left $ Strings.concat $ list [string "invalid uint8: ", Literals.printDecimal $ var "n"]))
        (var "numResult"),
    _IntegerType_uint16>>: constant $
      "numResult" <~ (expectNumber @@ var "value") $
      Eithers.either
        ("err" ~> left $ var "err")
        ("n" ~>
          "b" <~ (Literals.decimalToBigint $ var "n") $
          Logic.ifElse (Logic.and (Equality.equal (Literals.bigintToDecimal $ var "b") (var "n")) (Equality.equal (Literals.uint16ToBigint $ Literals.bigintToUint16 $ var "b") (var "b")))
            (right $ Core.termLiteral $ Core.literalInteger $ Core.integerValueUint16 $ Literals.bigintToUint16 $ var "b")
            (left $ Strings.concat $ list [string "invalid uint16: ", Literals.printDecimal $ var "n"]))
        (var "numResult"),
    -- uint32 fits within JS's 2^53-1 safe range, so it decodes from a JSON number.
    -- For forward compatibility with format-version-1 JSON written before this change,
    -- a string-encoded uint32 is still accepted.
    _IntegerType_uint32>>: constant $
      match _Value (var "value")
        (Just $ left $ string "expected number or string for uint32") [
        _Value_number>>: "n" ~>
          "b" <~ (Literals.decimalToBigint $ var "n") $
          Logic.ifElse (Logic.and (Equality.equal (Literals.bigintToDecimal $ var "b") (var "n")) (Equality.equal (Literals.uint32ToBigint $ Literals.bigintToUint32 $ var "b") (var "b")))
            (right $ Core.termLiteral $ Core.literalInteger $ Core.integerValueUint32 $ Literals.bigintToUint32 $ var "b")
            (left $ Strings.concat $ list [string "invalid uint32: ", Literals.printDecimal $ var "n"]),
        _Value_string>>: "s" ~>
          "parsed" <~ (Literals.parseUint32 $ var "s") $
          Optionals.match (var "parsed")
            (left $ Strings.concat $ list [string "invalid uint32: ", var "s"])
            ("v" ~> right $ Core.termLiteral $ Core.literalInteger $ Core.integerValueUint32 $ var "v")]]

-- | Extract a string from a JSON value
-- | Decode a JSON value to a literal term given a literal type
decodeLiteral :: TypedTermDefinition (LiteralType -> Value -> Either String Term)
decodeLiteral = define "decodeLiteral" $
  doc "Decode a JSON value to a literal term" $
  "lt" ~> "value" ~>
  match _LiteralType (var "lt") Nothing [
    _LiteralType_binary>>: constant $
      "strResult" <~ (expectString @@ var "value") $
      Eithers.map ("s" ~> Core.termLiteral $ Core.literalBinary $ Literals.base64ToBinary $ var "s") (var "strResult"),

    _LiteralType_boolean>>: constant $
      match _Value (var "value")
        (Just $ left $ string "expected boolean") [
        _Value_boolean>>: "b" ~> right $ Core.termLiteral $ Core.literalBoolean $ var "b"],

    _LiteralType_decimal>>: constant $
      match _Value (var "value")
        (Just $ left $ string "expected number for decimal") [
        _Value_number>>: "n" ~> right $ Core.termLiteral $ Core.literalDecimal $ var "n"],

    _LiteralType_float>>: "ft" ~> decodeFloat @@ var "ft" @@ var "value",

    _LiteralType_integer>>: "it" ~> decodeInteger @@ var "it" @@ var "value",

    _LiteralType_string>>: constant $
      "strResult" <~ (expectString @@ var "value") $
      Eithers.map ("s" ~> Core.termLiteral $ Core.literalString $ var "s") (var "strResult")]

-- | Extract an array from a JSON value
expectArray :: TypedTermDefinition (Value -> Either String [Value])
expectArray = define "expectArray" $
  doc "Extract an array from a JSON value" $
  "value" ~> match _Value (var "value")
    (Just $ left $ string "expected array") [
    _Value_array>>: "arr" ~> right $ var "arr"]

-- | Extract an object from a JSON value
-- | Extract a number from a JSON value
expectNumber :: TypedTermDefinition (Value -> Either String Sci.Scientific)
expectNumber = define "expectNumber" $
  doc "Extract a number from a JSON value" $
  "value" ~> match _Value (var "value")
    (Just $ left $ string "expected number") [
    _Value_number>>: "n" ~> right $ var "n"]
-- | Extract an object from a JSON value
expectObject :: TypedTermDefinition (Value -> Either String (M.Map String Value))
expectObject = define "expectObject" $
  doc "Extract an object from a JSON value as a name-keyed map. Field order is not preserved here; decoding looks fields up by name." $
  "value" ~> match _Value (var "value")
    (Just $ left $ string "expected object") [
    _Value_object>>: "obj" ~> right $ (Maps.fromList $ var "obj" :: TypedTerm (M.Map String Value))]

-- | Extract a number from a JSON value
-- | Extract a string from a JSON value
expectString :: TypedTermDefinition (Value -> Either String String)
expectString = define "expectString" $
  doc "Extract a string from a JSON value" $
  "value" ~> match _Value (var "value")
    (Just $ left $ string "expected string") [
    _Value_string>>: "s" ~> right $ var "s"]

-- | Extract an array from a JSON value
-- | Decode a JSON Value to a Term given a Type and type lookup table.
-- Returns Left with an error message for type mismatches or invalid JSON.
fromJson :: TypedTermDefinition (M.Map Name Type -> Bool -> Name -> Type -> Value -> Either String Term)
fromJson = define "fromJson" $
  doc ("Decode a JSON value to a Hydra term given a type and type name. Returns Left for type"
    <> " mismatches. The compactMaps flag mirrors toJson's: it must be False for any caller"
    <> " reading the checked-in dist/json module-bootstrapping representation, since a"
    <> " byte-stable published-host decoder must be able to read that data unmodified.") $
  "types" ~> "compactMaps" ~> "tname" ~> "typ" ~> "value" ~>
  "stripped" <~ (Strip.deannotateType @@ var "typ") $
  -- A reserved single-key object {"@var": "name"} decodes to Term.variable at any
  -- type-directed position (#798), independent of the expected type. Checked before the
  -- type-dispatch match below, mirroring toJson's symmetric check. asVariablePayload holds
  -- the raw JSON value under the "@var" key when the shape matches, so that a non-string
  -- payload (malformed marker) is reported as a decode error rather than silently falling
  -- through to the ordinary type-dispatch logic.
  --
  -- Exception: optional and wrap targets always defer to the ordinary dispatch below, even
  -- when value has the {"@var": ...} shape. Those two branches reconstruct their wrapper
  -- (Optional/Just, or Term.wrap) around whatever their own recursive fromJson call decodes;
  -- a variable payload at an optional/wrap position must still go through that recursive
  -- call (which will then see the {"@var": ...} shape against the INNER type, and correctly
  -- decode to a bare Term.variable one level down) so the outer wrapper is restored. Checking
  -- the marker here, before that dispatch, would short-circuit past the wrapper reconstruction
  -- and decode e.g. Term.optional(Just(Term.variable "x")) back as a bare Term.variable "x",
  -- losing the Optional layer -- a round-trip regression that doesn't occur for ordinary
  -- (non-variable) values, since the ordinary dispatch always runs for those.
  "typeDefersVariableCheck" <~ (match _Type (var "stripped") (Just false) [
    _Type_optional>>: constant true,
    _Type_wrap>>: constant true]) $
  "asVariablePayload" <~ (Logic.ifElse (var "typeDefersVariableCheck")
    nothing
    (match _Value (var "value") (Just nothing) [
      _Value_object>>: "pairs" ~>
        Logic.ifElse (Equality.equal (Lists.length $ var "pairs") (int32 1))
          ("onlyPair" <~ (Optionals.withDefault (pair (string "") Json.valueNull) (Lists.at (int32 0) (var "pairs"))) $
            Logic.ifElse (Equality.equal (Pairs.first $ var "onlyPair") (string "@var"))
              (just $ Pairs.second $ var "onlyPair")
              nothing)
          nothing])) $
  Optionals.match (var "asVariablePayload")
    (
  -- Beta-reduce a type application by resolving the function side down to a Forall
  -- (following Variable lookups and nested Applications as needed), then substituting
  -- the argument for the bound parameter in the Forall's body.
  "reduceApp" <~ ("app" ~>
    "fn" <~ (Strip.deannotateType @@ (Core.applicationTypeFunction $ var "app")) $
    "arg" <~ (Core.applicationTypeArgument $ var "app") $
    match _Type (var "fn")
      (Just $ left $ Strings.concat $ list [
        string "cannot apply a non-parametric type: ",
        PrintCore.type_ @@ var "fn"]) [
      _Type_application>>: "innerApp" ~>
        Eithers.either
          ("err" ~> left $ var "err")
          ("reducedFn" ~> var "reduceApp" @@ (Core.applicationType (var "reducedFn") (var "arg")))
          (var "reduceApp" @@ var "innerApp"),
      _Type_forall>>: "ft" ~>
        right $ Substitution.substInType
          @@ (Substitution.singletonTypeSubst @@ (Core.forallTypeParameter $ var "ft") @@ var "arg")
          @@ (Core.forallTypeBody $ var "ft"),
      _Type_variable>>: "name" ~>
        "lookedUp" <~ (Maps.lookup (var "name" :: TypedTerm Name) (var "types")) $
        Optionals.match (var "lookedUp") (left $ Strings.concat $ list [
            string "unknown type variable: ",
            Core.unName $ var "name"]) ("resolvedFn" ~> var "reduceApp" @@ (Core.applicationType (var "resolvedFn") (var "arg")))]) $
  match _Type (var "stripped")
    (Just $ left $ Strings.concat $ list [
      string "unsupported type for JSON decoding: ",
      PrintCore.type_ @@ var "typ"]) [

    -- Type applications (parametric type instantiation): beta-reduce, then decode. When the
    -- application's head is a named type (e.g. Measurement in (Measurement TimeUnit)), decode
    -- against that name rather than the enclosing one, so a record or union reached through the
    -- application is named after its own type, not after a wrapper around the application (#854).
    _Type_application>>: "at" ~>
      "appHead" <~ ("t" ~> match _Type (Strip.deannotateType @@ var "t") (Just $ var "t") [
        _Type_application>>: "inner" ~> var "appHead" @@ (Core.applicationTypeFunction $ var "inner")]) $
      "headName" <~ (match _Type (Strip.deannotateType @@ (var "appHead" @@ (Core.applicationTypeFunction $ var "at")))
        (Just $ var "tname") [
        _Type_variable>>: "name" ~> var "name"]) $
      Eithers.either
        ("err" ~> left $ var "err")
        ("reducedType" ~> fromJson @@ var "types" @@ var "compactMaps" @@ var "headName" @@ var "reducedType" @@ var "value")
        (var "reduceApp" @@ var "at"),

    -- Forall reached directly (not via an enclosing Application): decode the body.
    -- This covers a type parameter already fully instantiated by an outer Application;
    -- a genuinely-unbound parameter surfaces as an "unknown type variable" error when
    -- the body is decoded, rather than being special-cased here.
    _Type_forall>>: "ft" ~> fromJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ (Core.forallTypeBody $ var "ft") @@ var "value",

    -- Literals
    _Type_literal>>: "lt" ~> decodeLiteral @@ var "lt" @@ var "value",

    -- Lists. A JSON null decodes as the empty list, so that a list-typed field newly added
    -- to an existing record can be absent from JSON predating the field (mirrors _Type_optional's
    -- null handling; see docs/specification/json-format.md "Format versioning").
    _Type_list>>: "elemType" ~>
      "decodeElem" <~ ("v" ~> fromJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "elemType" @@ var "v") $
      match _Value (var "value")
        (Just $
          Eithers.either
            ("err" ~> left $ var "err")
            ("arr" ~>
              "decoded" <~ (Eithers.mapList (var "decodeElem") (var "arr")) $
              Eithers.map ("ts" ~> Core.termList $ var "ts") (var "decoded"))
            (expectArray @@ var "value")) [
        _Value_null>>: constant $ right $ Core.termList (list ([] :: [TypedTerm Term]))],

    -- Sets. See the note on _Type_list: a JSON null decodes as the empty set.
    _Type_set>>: "elemType" ~>
      "decodeElem" <~ ("v" ~> fromJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "elemType" @@ var "v") $
      match _Value (var "value")
        (Just $
          Eithers.either
            ("err" ~> left $ var "err")
            ("arr" ~>
              "decoded" <~ (Eithers.mapList (var "decodeElem") (var "arr")) $
              Eithers.map ("elems" ~> Core.termSet $ Sets.fromList $ var "elems") (var "decoded"))
            (expectArray @@ var "value")) [
        _Value_null>>: constant $ right $ Core.termSet Sets.empty],

    -- Maybe: decoding depends on whether the inner type is itself Maybe
    --   Simple Maybe(T): null -> Nothing, any other value -> Just (decoded as T)
    --   Nested Maybe(Maybe(T)): null -> Nothing, [v] -> Just v (array-wrapped)
    _Type_optional>>: "innerType" ~>
      "innerStripped" <~ (Strip.deannotateType @@ var "innerType") $
      "isNestedMaybe" <~ (match _Type (var "innerStripped") (Just false) [
        _Type_optional>>: constant true]) $
      Logic.ifElse (var "isNestedMaybe")
        -- Nested Maybe: use array-wrapped encoding (null -> Nothing, [v] -> Just v)
        ("decodeJust" <~ ("arr" ~>
          Optionals.match (Lists.head $ var "arr") (left $ string "expected single-element array for given") ("firstVal" ~>
              Eithers.map ("v" ~> Core.termOptional $ just $ var "v")
                (fromJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "innerType" @@ var "firstVal"))) $
        "decodeMaybeArray" <~ ("arr" ~>
          "len" <~ (Lists.length $ var "arr") $
          Logic.ifElse (Equality.equal (var "len") (int32 0))
            (right $ Core.termOptional nothing)
            (Logic.ifElse (Equality.equal (var "len") (int32 1))
              (var "decodeJust" @@ var "arr")
              (left $ string "expected single-element array for given"))) $
        match _Value (var "value")
          (Just $ left $ string "expected null or single-element array for nested optional") [
          _Value_null>>: constant $ right $ Core.termOptional nothing,
          _Value_array>>: "arr" ~> var "decodeMaybeArray" @@ var "arr"])
        -- Simple Maybe: idiomatic encoding (null -> Nothing, value -> Just)
        (match _Value (var "value")
          (Just $
            Eithers.map ("v" ~> Core.termOptional $ just $ var "v")
              (fromJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "innerType" @@ var "value")) [
          _Value_null>>: constant $ right $ Core.termOptional nothing]),

    -- Records
    _Type_record>>: "rt" ~>
      "objResult" <~ (expectObject @@ var "value") $
      Eithers.either
        ("err" ~> left $ var "err")
        ("obj" ~>
          "decodeField" <~ ("ft" ~>
            "fname" <~ (Core.fieldTypeName $ var "ft") $
            "ftype" <~ (Core.fieldTypeType $ var "ft") $
            "mval" <~ (Maps.lookup (Core.unName $ var "fname") (var "obj")) $
            -- Use empty object as default for missing optional fields
            "defaultVal" <~ Json.valueNull $
            "jsonVal" <~ (Optionals.withDefault (var "defaultVal") (var "mval")) $
            "decoded" <~ (fromJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "ftype" @@ var "jsonVal") $
            Eithers.map ("v" ~> Core.field (var "fname") (var "v")) (var "decoded")) $
          "decodedFields" <~ (Eithers.mapList (var "decodeField") (var "rt")) $
          Eithers.map
            ("fs" ~> Core.termRecord $ Core.record (var "tname") (var "fs"))
            (var "decodedFields"))
        (var "objResult"),

    -- Unions (single-key object, or bare string for unit-valued variants)
    _Type_union>>: "rt" ~>
      -- Helper to decode a field once found
      "decodeVariant" <~ ("key" ~> "val" ~> "ftype" ~>
        "jsonVal" <~ (Optionals.withDefault Json.valueNull (var "val")) $
        "decoded" <~ (fromJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "ftype" @@ var "jsonVal") $
        Eithers.map
          ("v" ~> Core.termInject $ Core.injection
            (var "tname")
            (Core.field (Core.name $ var "key") (var "v")))
          (var "decoded")) $
      -- Find matching field and decode (finds the field whose name matches `key`,
      -- then decodes its value; returns an error if no matching variant is present).
      "findAndDecode" <~ ("key" ~> "val" ~> "fts" ~>
        Optionals.match (Lists.find
            ("ft" ~> Equality.equal (Core.unName $ Core.fieldTypeName $ var "ft") (var "key"))
            (var "fts")) (left $ Strings.concat $ list [string "unknown variant: ", var "key"]) ("ft" ~> var "decodeVariant" @@ var "key" @@ var "val" @@ (Core.fieldTypeType $ var "ft"))) $
      -- Helper to decode a single-key object
      "decodeSingleKey" <~ ("obj" ~>
        Optionals.match (Lists.head $ Maps.keys (var "obj" :: TypedTerm (M.Map String Value))) (left $ string "expected single-key object for union") ("k" ~> var "findAndDecode"
            @@ var "k"
            @@ (Maps.lookup (var "k" :: TypedTerm String) (var "obj"))
            @@ var "rt")) $
      -- Process the union object
      "processUnion" <~ ("obj" ~>
        Logic.ifElse (Equality.equal (Lists.length $ Maps.keys (var "obj" :: TypedTerm (M.Map String Value))) (int32 1))
          (var "decodeSingleKey" @@ var "obj")
          (left $ string "expected single-key object for union")) $
      -- Decode compact string form: "variantName" -> inject with unit payload
      "decodeCompactString" <~ ("s" ~>
        Optionals.match (Lists.find
            ("ft" ~> Equality.equal (Core.unName $ Core.fieldTypeName $ var "ft") (var "s"))
            (var "rt")) (left $ Strings.concat $ list [string "unknown variant: ", var "s"])
          ("ft" ~>
            "ftypeStripped" <~ (Strip.deannotateType @@ (Core.fieldTypeType $ var "ft")) $
            match _Type (var "ftypeStripped") (Just $ left $ Strings.concat $ list [string "compact string form requires unit-typed variant, got non-unit type for variant: ", var "s"]) [
              _Type_unit>>: constant $ right $ Core.termInject $ Core.injection
                (var "tname")
                (Core.field (Core.name $ var "s") Core.termUnit)])) $
      match _Value (var "value")
        (Just $ left $ string "expected string or object for union") [
        _Value_string>>: "s" ~> var "decodeCompactString" @@ var "s",
        _Value_object>>: "obj" ~>
          "objAsMap" <~ (Maps.fromList $ var "obj" :: TypedTerm (M.Map String Value)) $
          var "processUnion" @@ var "objAsMap"],

    -- Unit (empty object)
    _Type_unit>>: constant $
      "objResult" <~ (expectObject @@ var "value") $
      Eithers.map (constant Core.termUnit) (var "objResult"),

    -- Wrapped types (look up in type table and extract inner type if needed)
    _Type_wrap>>: "wn" ~>
      -- TypeWrap now directly holds the inner Type; decode with it and wrap the result
      "decoded" <~ (fromJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "wn" @@ var "value") $
      Eithers.map
        ("v" ~> Core.termWrap $ Core.wrappedTerm (var "tname") (var "v"))
        (var "decoded"),

    -- Map -> compact JSON object {k: v, ...} for string-resolving key types (also accepted:
    -- legacy array of {key, value}, for backward compatibility), else array of {key, value} only
    -- (see docs/specification/json-format.md #Maps)
    _Type_map>>: "mt" ~>
      "keyType" <~ (Core.mapTypeKeys $ var "mt") $
      "valType" <~ (Core.mapTypeValues $ var "mt") $
      "compact" <~ (Logic.and (var "compactMaps") (Resolution.mapKeyResolvesToString @@ var "types" @@ var "keyType")) $
      "decodeArrayEntry" <~ ("entryJson" ~>
        "objResult" <~ (expectObject @@ var "entryJson") $
        Eithers.either
          ("err" ~> left $ var "err")
          ("entryObj" ~>
            "keyJson" <~ (Maps.lookup (string "key") (var "entryObj")) $
            "valJson" <~ (Maps.lookup (string "value") (var "entryObj")) $
            Optionals.match (var "keyJson") (left $ string "missing key in map entry") ("kj" ~> Optionals.match (var "valJson") (left $ string "missing value in map entry") ("vj" ~>
                  "decodedKey" <~ (fromJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "keyType" @@ var "kj") $
                  "decodedVal" <~ (fromJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "valType" @@ var "vj") $
                  Eithers.either
                    ("err" ~> left $ var "err")
                    ("k" ~> Eithers.map ("v" ~> pair (var "k") (var "v")) (var "decodedVal"))
                    (var "decodedKey"))))
          (var "objResult")) $
      "decodeArrayForm" <~ ("arr" ~>
        "entries" <~ (Eithers.mapList (var "decodeArrayEntry") (var "arr")) $
        Eithers.map ("es" ~> Core.termMap $ Maps.fromList $ var "es") (var "entries")) $
      "decodeCompactForm" <~ ("obj" ~>
        "rawKeys" <~ (Lists.map (reify Pairs.first) (var "obj" :: TypedTerm [(String, Value)])) $
        Logic.ifElse (Equality.equal (Lists.length $ var "rawKeys") (Lists.length $ Lists.distinct $ var "rawKeys"))
          ("decodeCompactEntry" <~ ("kv" ~>
              "kStr" <~ (Pairs.first $ var "kv") $
              "vJson" <~ (Pairs.second $ var "kv") $
              "decodedKey" <~ (fromJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "keyType" @@ (Json.valueString $ var "kStr")) $
              "decodedVal" <~ (fromJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "valType" @@ var "vJson") $
              Eithers.either
                ("err" ~> left $ var "err")
                ("k" ~> Eithers.map ("v" ~> pair (var "k") (var "v")) (var "decodedVal"))
                (var "decodedKey")) $
            "entries" <~ (Eithers.mapList (var "decodeCompactEntry") (var "obj")) $
            Eithers.map ("es" ~> Core.termMap $ Maps.fromList $ var "es") (var "entries"))
          (left $ string "duplicate key in compact map object")) $
      match _Value (var "value")
        (Just $ left $ string "expected object or array for map") [
        _Value_null>>: constant (right $ Core.termMap Maps.empty),
        _Value_array>>: "arr" ~> var "decodeArrayForm" @@ var "arr",
        _Value_object>>: "obj" ~>
          Logic.ifElse (var "compact")
            (var "decodeCompactForm" @@ var "obj")
            (left $ string "expected array for map with non-string-resolving key type")],

    -- Pair -> {first, second}
    _Type_pair>>: "pt" ~>
      "firstType" <~ (Core.pairTypeFirst $ var "pt") $
      "secondType" <~ (Core.pairTypeSecond $ var "pt") $
      "objResult" <~ (expectObject @@ var "value") $
      Eithers.either
        ("err" ~> left $ var "err")
        ("obj" ~>
          "firstJson" <~ (Maps.lookup (string "first") (var "obj")) $
          "secondJson" <~ (Maps.lookup (string "second") (var "obj")) $
          Optionals.match (var "firstJson") (left $ string "missing first in pair") ("fj" ~> Optionals.match (var "secondJson") (left $ string "missing second in pair") ("sj" ~>
                "decodedFirst" <~ (fromJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "firstType" @@ var "fj") $
                "decodedSecond" <~ (fromJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "secondType" @@ var "sj") $
                Eithers.either
                  ("err" ~> left $ var "err")
                  ("f" ~> Eithers.map ("s" ~> Core.termPair $ pair (var "f") (var "s")) (var "decodedSecond"))
                  (var "decodedFirst"))))
        (var "objResult"),

    -- Either -> {left} or {right}
    _Type_either>>: "et" ~>
      "leftType" <~ (Core.eitherTypeLeft $ var "et") $
      "rightType" <~ (Core.eitherTypeRight $ var "et") $
      "objResult" <~ (expectObject @@ var "value") $
      Eithers.either
        ("err" ~> left $ var "err")
        ("obj" ~>
          "leftJson" <~ (Maps.lookup (string "left") (var "obj")) $
          "rightJson" <~ (Maps.lookup (string "right") (var "obj")) $
          Logic.ifElse (Logic.and (Optionals.isGiven $ var "leftJson") (Optionals.isGiven $ var "rightJson"))
            (left $ string "Either object must not carry both left and right keys")
            (Optionals.match (var "leftJson") (Optionals.match (var "rightJson") (left $ string "expected left or right in Either") ("rj" ~>
                  "decoded" <~ (fromJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "rightType" @@ var "rj") $
                  Eithers.map ("v" ~> Core.termEither $ right $ var "v") (var "decoded"))) ("lj" ~>
                "decoded" <~ (fromJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "leftType" @@ var "lj") $
                Eithers.map ("v" ~> Core.termEither $ left $ var "v") (var "decoded"))))
        (var "objResult"),

    -- Type variables (look up in type table and recurse)
    _Type_variable>>: "name" ~>
      "lookedUp" <~ (Maps.lookup (var "name" :: TypedTerm Name) (var "types")) $
      Optionals.match (var "lookedUp") (left $ Strings.concat $ list [
          string "unknown type variable: ",
          Core.unName $ var "name"]) ("resolvedType" ~> fromJson @@ var "types" @@ var "compactMaps" @@ var "name" @@ var "resolvedType" @@ var "value")])
    ("payload" ~> match _Value (var "payload")
      (Just $ left $ string "expected a JSON string as the \"@var\" variable name")
      [_Value_string>>: "s" ~> right $ Core.termVariable $ Core.name $ var "s"])

-- | Build a staged JSON coder for a type (#850). Its decode function is equivalent to 'fromJson'
-- applied to the same arguments, and its encode function to 'toJson'; but the schema is compiled
-- once, when the coder is built, so a caller that keeps the coder and applies it to many values
-- does not re-interpret the schema per value. (Rebuilding the coder for every value is slower
-- than fromJson, which is why fromJson keeps its own implementation.) Each reachable named type is
-- compiled exactly once, into tables consulted through recursive local resolver functions rather
-- than recursive values, so no host needs lazy let-bindings to terminate.
jsonCoder :: TypedTermDefinition (M.Map Name Type -> Bool -> Name -> Type -> Coder Term Value String)
jsonCoder = define "jsonCoder" $
  doc ("Build a staged JSON coder for a type (#850). Its decode function is equivalent to fromJson"
    <> " applied to the same arguments, and its encode function to toJson, but the schema is compiled"
    <> " once when the coder is built, so a caller that keeps the coder and applies it to many values"
    <> " does not re-interpret the schema for each one. Each named type reachable from the given type"
    <> " is compiled exactly once, and named-type references go through a recursive local function"
    <> " rather than a recursive value, so no host needs lazy let-bindings.") $
  "types" ~> "compactMaps" ~> "tname" ~> "typ" ~>
  "namesIn" <~ ("n" ~> Optionals.match (Maps.lookup (var "n" :: TypedTerm Name) (var "types"))
    Sets.empty
    ("t" ~> Variables.freeVariablesInType @@ var "t")) $
  "reach" <~ ("pending" ~> "visited" ~> Logic.ifElse (Sets.isEmpty $ var "pending")
    (var "visited")
    ("newVisited" <~ (Sets.union (var "visited") (var "pending")) $
      "next" <~ (Sets.unions $ Lists.map (var "namesIn") (Sets.toList $ var "pending")) $
      var "reach" @@ (Sets.difference (var "next") (var "newVisited")) @@ var "newVisited")) $
  "reachable" <~ (var "reach" @@ (Variables.freeVariablesInType @@ var "typ") @@ Sets.empty) $
  "decoders" <~ (Maps.fromList $ Optionals.givens $ Lists.map
    ("n" ~> Optionals.match (Maps.lookup (var "n" :: TypedTerm Name) (var "types"))
      nothing
      ("t" ~> just $ pair (var "n") (compileDecoder @@ var "types" @@ var "compactMaps" @@ var "n" @@ var "t")))
    (Sets.toList $ var "reachable")) $
  "runDecoder" <~ ("name" ~> "value" ~> Optionals.match (Maps.lookup (var "name" :: TypedTerm Name) (var "decoders"))
    (left $ Strings.concat $ list [
      string "unknown type variable: ",
      Core.unName $ var "name"])
    ("d" ~> Coders.coderDecode (var "d") @@ pair (var "runDecoder") (var "value"))) $
  "encoders" <~ (Maps.fromList $ Optionals.givens $ Lists.map
    ("n" ~> Optionals.match (Maps.lookup (var "n" :: TypedTerm Name) (var "types"))
      nothing
      ("t" ~> just $ pair (var "n") (Encode.compileEncoder @@ var "types" @@ var "compactMaps" @@ var "t")))
    (Sets.toList $ var "reachable")) $
  "runEncoder" <~ ("name" ~> "term" ~> Optionals.match (Maps.lookup (var "name" :: TypedTerm Name) (var "encoders"))
    (Encode.toJsonUntyped @@ var "term")
    ("e" ~> Coders.coderEncode (var "e") @@ pair (var "runEncoder") (var "term"))) $
  "rootDecoder" <~ (compileDecoder @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "typ") $
  "rootEncoder" <~ (Encode.compileEncoder @@ var "types" @@ var "compactMaps" @@ var "typ") $
  Coders.coder
    ("term" ~> Coders.coderEncode (var "rootEncoder") @@ pair (var "runEncoder") (var "term"))
    ("value" ~> Coders.coderDecode (var "rootDecoder") @@ pair (var "runDecoder") (var "value"))

-- | Decode a JSON value to a literal term given a literal type
-- | Parse a string as an IEEE sentinel float that the JSON number grammar cannot express:
-- "NaN", "Infinity", "-Infinity", or "-0.0". Returns Nothing for unrecognized strings.
-- The -0.0 case is here so that IEEE negative zero survives a round trip through JSON via
-- the encoder's string-escape path; Scientific-backed number decoding would normalize it to 0.
parseSpecialFloat :: TypedTermDefinition (String -> Maybe Double)
parseSpecialFloat = define "parseSpecialFloat" $
  doc "Parse an IEEE sentinel string (NaN, Infinity, -Infinity, -0.0) to a float64. Returns none for unrecognized strings." $
  "s" ~>
    Logic.ifElse
      (Logic.or (Equality.equal (var "s") (string "NaN")) $
       Logic.or (Equality.equal (var "s") (string "Infinity")) $
       Logic.or (Equality.equal (var "s") (string "-Infinity"))
                (Equality.equal (var "s") (string "-0.0")))
      (Literals.parseFloat64 $ var "s")
      Phantoms.nothing

-- | Parse a string as an IEEE sentinel float32. Same accepted strings as 'parseSpecialFloat',
-- but returns a float32 value.
-- | Parse a string as an IEEE sentinel float32. Same accepted strings as 'parseSpecialFloat',
-- but returns a float32 value.
parseSpecialFloat32 :: TypedTermDefinition (String -> Maybe Float)
parseSpecialFloat32 = define "parseSpecialFloat32" $
  doc "Parse an IEEE sentinel string (NaN, Infinity, -Infinity, -0.0) to a float32. Returns none for unrecognized strings." $
  "s" ~>
    Logic.ifElse
      (Logic.or (Equality.equal (var "s") (string "NaN")) $
       Logic.or (Equality.equal (var "s") (string "Infinity")) $
       Logic.or (Equality.equal (var "s") (string "-Infinity"))
                (Equality.equal (var "s") (string "-0.0")))
      (Literals.parseFloat32 $ var "s")
      Phantoms.nothing
