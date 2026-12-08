{-# LANGUAGE ScopedTypeVariables #-}

-- | The encoder half of Hydra's JSON coder. Every choice in this module is in
-- service of byte-stable round-trip with 'Hydra.Sources.Json.Decode'. The
-- wire-format rules — tagged-union encoding, the four-rule optional scheme,
-- IEEE float sentinels, the safe-integer threshold, etc. — are specified in
-- @docs/json-format.md@; this module is their implementation.
module Hydra.Sources.Json.Encode where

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
import qualified Hydra.Sources.Kernel.Types.All            as KernelTypes
import           Prelude hiding ((++), encodeFloat)
import qualified Data.Int                                  as I
import qualified Data.List                                 as L
import qualified Data.Map                                  as M
import qualified Data.Set                                  as S
import qualified Data.Maybe                                as Y

-- Additional imports
import Hydra.Core.Json.Model


ns :: ModuleName
ns = ModuleName "hydra.core.json.encode"

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModuleName ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([Resolution.ns, Strip.ns, Substitution.ns, PrintCore.ns, moduleName Literals.module_, moduleName ExtractCore.module_] L.++ KernelTypes.kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just "JSON encoding for Hydra terms. Converts Terms to JSON Values using Either for error handling.")}
  where
    definitions = [
      toDefinition compileEncoder,
      toDefinition encodeFloat,
      toDefinition encodeInteger,
      toDefinition encodeLiteral,
      toDefinition recordFieldsMismatch,
      toDefinition requiresJsonStringSentinel,
      toDefinition toJson,
      toDefinition toJsonUntyped]

-- | Compile a type into a staged JSON encoder node (#850), the encoding counterpart of
-- 'Hydra.Sources.Json.Decode.compileDecoder'. A node is a 'Coder' whose encode function takes a
-- resolver for named types (supplied by jsonCoder) paired with a term; its decode function is an
-- unused stub. Nodes (including per-field encoders) are data rather than bare functions, so that
-- no host's eta expansion can move compile-time work under the per-term lambda. Every error is
-- still reported at encode time with toJson's message, so behavior matches toJson exactly.
compileEncoder :: TypedTermDefinition (M.Map Name Type -> Bool -> Type -> Coder (Name -> Term -> Either String Value, Term) Value String)
compileEncoder = define "compileEncoder" $
  doc ("Compile a type into a staged JSON encoder node (#850). A node is a Coder whose encode"
    <> " function takes a resolver for named types (see hydra.core.json.decode.jsonCoder) paired with"
    <> " a term; its decode function is unused. Nodes are data rather than bare functions so that no"
    <> " host's eta expansion can move the compile-time work under the encoding lambda. All schema"
    <> " work happens once here rather than at every node of every encoded term, while every error is"
    <> " still reported at encode time, exactly as toJson reports it.") $
  "types" ~> "compactMaps" ~> "typ" ~>
  "recurse" <~ ("t" ~> compileEncoder @@ var "types" @@ var "compactMaps" @@ var "t") $
  "unusedDecode" <~ (constant $ left $ string "a compiled JSON encoder node does not decode") $
  -- Every node first checks for a variable term (#798), as toJson does at every position.
  "node" <~ ("f" ~> Coders.coder
    ("rt" ~>
      "term" <~ (Pairs.second $ var "rt") $
      "strippedTerm" <~ (Strip.deannotateTerm @@ var "term") $
      match _Term (var "strippedTerm")
        (Just $ var "f" @@ (Pairs.first $ var "rt") @@ var "term" @@ var "strippedTerm") [
        _Term_variable>>: "n" ~>
          right $ Json.valueObject $ list [pair (string "@var") (Json.valueString $ Core.unName $ var "n")]])
    (var "unusedDecode")) $
  "applyNode" <~ ("e" ~> "run" ~> "t" ~> Coders.coderEncode (var "e") @@ pair (var "run") (var "t")) $
  "failWith" <~ ("msg" ~> var "node" @@ ("run" ~> "term" ~> "strippedTerm" ~> left (var "msg"))) $
  "encodeElements" <~ ("elemEncoder" ~> "run" ~> "terms" ~>
    Eithers.mapList ("t" ~> var "applyNode" @@ var "elemEncoder" @@ var "run" @@ var "t") (var "terms")) $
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
  match _Type (Strip.deannotateType @@ var "typ")
    (Just $ var "failWith" @@ (Strings.concat $ list [
      string "unsupported type for JSON encoding: ",
      PrintCore.type_ @@ var "typ"])) [

    _Type_application>>: "at" ~>
      Eithers.either
        ("err" ~> var "failWith" @@ var "err")
        ("reducedType" ~> var "recurse" @@ var "reducedType")
        (var "reduceApp" @@ var "at"),

    _Type_forall>>: "ft" ~> var "recurse" @@ (Core.forallTypeBody $ var "ft"),

    _Type_literal>>: constant $ var "node" @@ ("run" ~> "term" ~> "strippedTerm" ~>
      match _Term (var "strippedTerm")
        (Just $ left $ string "expected literal term") [
        _Term_literal>>: "lit" ~> encodeLiteral @@ var "lit"]),

    _Type_list>>: "elemType" ~>
      "elemEncoder" <~ (var "recurse" @@ var "elemType") $
      var "node" @@ ("run" ~> "term" ~> "strippedTerm" ~>
        match _Term (var "strippedTerm")
          (Just $ left $ string "expected list term") [
          _Term_list>>: "terms" ~> Eithers.map ("vs" ~> Json.valueArray $ var "vs")
            (var "encodeElements" @@ var "elemEncoder" @@ var "run" @@ var "terms")]),

    _Type_set>>: "elemType" ~>
      "elemEncoder" <~ (var "recurse" @@ var "elemType") $
      var "node" @@ ("run" ~> "term" ~> "strippedTerm" ~>
        match _Term (var "strippedTerm")
          (Just $ left $ string "expected set term") [
          _Term_set>>: "vals" ~> Eithers.map ("vs" ~> Json.valueArray $ var "vs")
            (var "encodeElements" @@ var "elemEncoder" @@ var "run" @@ (Sets.toList $ var "vals"))]),

    _Type_optional>>: "innerType" ~>
      "innerEncoder" <~ (var "recurse" @@ var "innerType") $
      "isNestedMaybe" <~ (match _Type (Strip.deannotateType @@ var "innerType") (Just false) [
        _Type_optional>>: constant true]) $
      var "node" @@ ("run" ~> "term" ~> "strippedTerm" ~>
        match _Term (var "strippedTerm")
          (Just $ left $ string "expected maybe term") [
          _Term_optional>>: "opt" ~> optCases (var "opt")
            (right Json.valueNull)
            ("v" ~>
              "encoded" <~ (var "applyNode" @@ var "innerEncoder" @@ var "run" @@ var "v") $
              Logic.ifElse (var "isNestedMaybe")
                (Eithers.map ("ev" ~> Json.valueArray $ list [var "ev"]) (var "encoded"))
                (var "encoded"))]),

    -- Field encoders are compiled per field type and paired positionally with the record's
    -- fields, as toJson does. A simple optional field (Maybe T, T not Maybe) is omitted when
    -- absent and encoded as its plain value when present.
    _Type_record>>: "rt" ~>
      "isSimpleMaybe" <~ ("ftype" ~>
        match _Type (Strip.deannotateType @@ var "ftype") (Just false) [
          _Type_optional>>: "innerT" ~>
            match _Type (Strip.deannotateType @@ var "innerT") (Just true) [
              _Type_optional>>: constant false]]) $
      "fieldNode" <~ ("g" ~> Coders.coder
        ("rf" ~> var "g" @@ (Pairs.first $ var "rf") @@ (Pairs.second $ var "rf"))
        (var "unusedDecode")) $
      "fieldEncoder" <~ ("ft" ~>
        "ftype" <~ (Core.fieldTypeType $ var "ft") $
        Logic.ifElse (var "isSimpleMaybe" @@ var "ftype")
          ("innerEncoder" <~ (var "recurse" @@ (match _Type (Strip.deannotateType @@ var "ftype") (Just $ var "ftype") [
              _Type_optional>>: "it" ~> var "it"])) $
            var "fieldNode" @@ ("run" ~> "f" ~>
              "fname" <~ (Core.unName $ Core.fieldName $ var "f") $
              match _Term (Strip.deannotateTerm @@ (Core.fieldTerm $ var "f"))
                (Just $ left $ Strings.concat (list [string "expected maybe term for optional field ", Core.unName $ Core.fieldTypeName $ var "ft"])) [
                _Term_optional>>: "opt" ~> optCases (var "opt")
                  (right nothing)
                  ("v" ~> Eithers.map ("ev" ~> just $ pair (var "fname") (var "ev"))
                    (var "applyNode" @@ var "innerEncoder" @@ var "run" @@ var "v"))]))
          ("valueEncoder" <~ (var "recurse" @@ var "ftype") $
            var "fieldNode" @@ ("run" ~> "f" ~>
              Eithers.map ("ev" ~> just $ pair (Core.unName $ Core.fieldName $ var "f") (var "ev"))
                (var "applyNode" @@ var "valueEncoder" @@ var "run" @@ (Core.fieldTerm $ var "f"))))) $
      "encoders" <~ (Lists.map (var "fieldEncoder") (var "rt")) $
      var "node" @@ ("run" ~> "term" ~> "strippedTerm" ~>
        match _Term (var "strippedTerm")
          (Just $ left $ string "expected record term") [
          _Term_record>>: "r" ~> Optionals.match (recordFieldsMismatch @@ var "rt" @@ var "r")
            (Eithers.map ("ps" ~> Json.valueObject $ Optionals.givens $ var "ps")
              (Eithers.mapList
                ("ef" ~> Coders.coderEncode (Pairs.first $ var "ef") @@ pair (var "run") (Pairs.second $ var "ef"))
                (Lists.zip (var "encoders") (Core.recordFields $ var "r"))))
            ("err" ~> left (var "err"))]),

    -- Variants are tabulated by name once; reversed so that the first of any duplicate names
    -- wins, as with toJson's linear search.
    _Type_union>>: "rt" ~>
      "variants" <~ (Maps.fromList $ Lists.reverse $ Lists.map
        ("ft" ~> pair
          (Core.unName $ Core.fieldTypeName $ var "ft")
          (pair
            (match _Type (Strip.deannotateType @@ (Core.fieldTypeType $ var "ft")) (Just false) [
              _Type_unit>>: constant true])
            (var "recurse" @@ (Core.fieldTypeType $ var "ft"))))
        (var "rt")) $
      var "node" @@ ("run" ~> "term" ~> "strippedTerm" ~>
        match _Term (var "strippedTerm")
          (Just $ left $ string "expected union term") [
          _Term_inject>>: "inj" ~>
            "field" <~ (Core.injectionField $ var "inj") $
            "fname" <~ (Core.unName $ Core.fieldName $ var "field") $
            Optionals.match (Maps.lookup (var "fname" :: TypedTerm String) (var "variants"))
              (left $ Strings.concat $ list [string "unknown variant: ", var "fname"])
              ("variant" ~> Logic.ifElse (Pairs.first $ var "variant")
                (right $ Json.valueString $ var "fname")
                (Eithers.map ("v" ~> Json.valueObject $ list [pair (var "fname") (var "v")])
                  (var "applyNode" @@ (Pairs.second $ var "variant") @@ var "run" @@ (Core.fieldTerm $ var "field"))))]),

    _Type_unit>>: constant $ var "node" @@ ("run" ~> "term" ~> "strippedTerm" ~>
      right $ Json.valueObject $ list ([] :: [TypedTerm (String, Value)])),

    _Type_wrap>>: "wn" ~>
      "bodyEncoder" <~ (var "recurse" @@ var "wn") $
      var "node" @@ ("run" ~> "term" ~> "strippedTerm" ~>
        match _Term (var "strippedTerm")
          (Just $ left $ string "expected wrapped term") [
          _Term_wrap>>: "wt" ~> var "applyNode" @@ var "bodyEncoder" @@ var "run" @@ (Core.wrappedTermBody $ var "wt")]),

    _Type_map>>: "mt" ~>
      "keyEncoder" <~ (var "recurse" @@ (Core.mapTypeKeys $ var "mt")) $
      "valEncoder" <~ (var "recurse" @@ (Core.mapTypeValues $ var "mt")) $
      "typeAllowsCompact" <~ (Logic.and (var "compactMaps") (Resolution.mapKeyResolvesToString @@ var "types" @@ (Core.mapTypeKeys $ var "mt"))) $
      var "node" @@ ("run" ~> "term" ~> "strippedTerm" ~>
        match _Term (var "strippedTerm")
          (Just $ left $ string "expected map term") [
          _Term_map>>: "m" ~>
            "hasVariableKey" <~ (Optionals.match (Lists.find
                ("k" ~> match _Term (Strip.deannotateTerm @@ var "k") (Just false) [
                  _Term_variable>>: constant true])
                (Maps.keys $ var "m"))
              false
              (constant true)) $
            "compact" <~ (Logic.and (var "typeAllowsCompact") (Logic.not (var "hasVariableKey"))) $
            Logic.ifElse (var "compact")
              ("encodeCompactEntry" <~ ("kv" ~> Eithers.either
                  ("err" ~> left $ var "err")
                  ("ek" ~> Eithers.either
                    ("err" ~> left $ var "err")
                    ("ks" ~> Eithers.map ("ev" ~> pair (var "ks") (var "ev"))
                      (var "applyNode" @@ var "valEncoder" @@ var "run" @@ (Pairs.second $ var "kv")))
                    (match _Value (var "ek")
                      (Just $ left $ string "internal error: string-resolving map key did not encode to a JSON string") [
                      _Value_string>>: "s" ~> right $ var "s"]))
                  (var "applyNode" @@ var "keyEncoder" @@ var "run" @@ (Pairs.first $ var "kv"))) $
                Eithers.map ("es" ~> Json.valueObject $ var "es")
                  (Eithers.mapList (var "encodeCompactEntry") (Maps.toList $ var "m")))
              ("encodeEntry" <~ ("kv" ~> Eithers.either
                  ("err" ~> left $ var "err")
                  ("ek" ~> Eithers.map
                    ("ev" ~> Json.valueObject $ list [pair (string "key") (var "ek"), pair (string "value") (var "ev")])
                    (var "applyNode" @@ var "valEncoder" @@ var "run" @@ (Pairs.second $ var "kv")))
                  (var "applyNode" @@ var "keyEncoder" @@ var "run" @@ (Pairs.first $ var "kv"))) $
                Eithers.map ("es" ~> Json.valueArray $ var "es")
                  (Eithers.mapList (var "encodeEntry") (Maps.toList $ var "m")))]),

    _Type_pair>>: "pt" ~>
      "firstEncoder" <~ (var "recurse" @@ (Core.pairTypeFirst $ var "pt")) $
      "secondEncoder" <~ (var "recurse" @@ (Core.pairTypeSecond $ var "pt")) $
      var "node" @@ ("run" ~> "term" ~> "strippedTerm" ~>
        match _Term (var "strippedTerm")
          (Just $ left $ string "expected pair term") [
          _Term_pair>>: "p" ~> Eithers.either
            ("err" ~> left $ var "err")
            ("ef" ~> Eithers.map
              ("es" ~> Json.valueObject $ list [pair (string "first") (var "ef"), pair (string "second") (var "es")])
              (var "applyNode" @@ var "secondEncoder" @@ var "run" @@ (Pairs.second $ var "p")))
            (var "applyNode" @@ var "firstEncoder" @@ var "run" @@ (Pairs.first $ var "p"))]),

    _Type_either>>: "et" ~>
      "leftEncoder" <~ (var "recurse" @@ (Core.eitherTypeLeft $ var "et")) $
      "rightEncoder" <~ (var "recurse" @@ (Core.eitherTypeRight $ var "et")) $
      var "node" @@ ("run" ~> "term" ~> "strippedTerm" ~>
        match _Term (var "strippedTerm")
          (Just $ left $ string "expected either term") [
          _Term_either>>: "e" ~> Eithers.either
            ("l" ~> Eithers.map ("v" ~> Json.valueObject $ list [pair (string "left") (var "v")])
              (var "applyNode" @@ var "leftEncoder" @@ var "run" @@ var "l"))
            ("r" ~> Eithers.map ("v" ~> Json.valueObject $ list [pair (string "right") (var "v")])
              (var "applyNode" @@ var "rightEncoder" @@ var "run" @@ var "r"))
            (var "e")]),

    -- Named types are resolved at encode time through the resolver; jsonCoder falls back to
    -- toJsonUntyped for a name with no definition, as toJson does.
    _Type_variable>>: "name" ~> var "node" @@ ("run" ~> "term" ~> "strippedTerm" ~> var "run" @@ var "name" @@ var "term")]

-- | Encode a float value to JSON.
-- Float32 and Float64 encode finite, non-negative-zero values as JSON numbers; values the
-- JSON grammar cannot express (NaN, ±Infinity, -0.0) are encoded as JSON string sentinels
-- to keep those IEEE values round-trippable through JSON.
encodeFloat :: TypedTermDefinition (FloatValue -> Either String Value)
encodeFloat = define "encodeFloat" $
  doc "Encode a float value to JSON. Finite values become JSON numbers (shortest round-trip); IEEE specials (NaN/Inf/-0.0) become JSON strings. Float32 and Float64 are symmetric; the schema disambiguates precision on decode." $
  "fv" ~> match _FloatValue (var "fv") Nothing [
    _FloatValue_float32>>: "f" ~>
      "s" <~ (Literals.printFloat32 $ var "f") $
      Logic.ifElse (requiresJsonStringSentinel @@ var "s")
        (right $ Json.valueString $ var "s")
        (right $ Json.valueNumber $ Literals.float32ToDecimal $ var "f"),
    _FloatValue_float64>>: "f" ~>
      "s" <~ (Literals.printFloat64 $ var "f") $
      Logic.ifElse (requiresJsonStringSentinel @@ var "s")
        (right $ Json.valueString $ var "s")
        (right $ Json.valueNumber $ Literals.float64ToDecimal $ var "f")]

-- | Check whether a float's string form is an IEEE value that the JSON number grammar or
-- Scientific-backed decoding cannot round-trip: NaN, Infinity, -Infinity, or -0.0.
-- | Encode an integer value to JSON
-- Small integers (int8, int16, int32, uint8, uint16, uint32) use native JSON numbers; every
-- value fits within JavaScript's 2^53-1 safe-integer range.
-- Large integers (int64, uint64, bigint) use strings to preserve precision beyond 2^53-1.
encodeInteger :: TypedTermDefinition (IntegerValue -> Either String Value)
encodeInteger = define "encodeInteger" $
  doc "Encode an integer value to JSON. Small ints use native numbers; large ints use strings." $
  "iv" ~> match _IntegerValue (var "iv") Nothing [
    -- Large integers: use strings to preserve precision
    _IntegerValue_bigint>>: "bi" ~> right $ Json.valueString $ Literals.printBigint $ var "bi",
    _IntegerValue_int64>>: "i" ~> right $ Json.valueString $ Literals.printInt64 $ var "i",
    _IntegerValue_uint64>>: "i" ~> right $ Json.valueString $ Literals.printUint64 $ var "i",
    -- Small integers: use native JSON numbers (convert to decimal for JSON)
    _IntegerValue_int8>>: "i" ~> right $ Json.valueNumber $ Literals.bigintToDecimal $ Literals.int8ToBigint $ var "i",
    _IntegerValue_int16>>: "i" ~> right $ Json.valueNumber $ Literals.bigintToDecimal $ Literals.int16ToBigint $ var "i",
    _IntegerValue_int32>>: "i" ~> right $ Json.valueNumber $ Literals.bigintToDecimal $ Literals.int32ToBigint $ var "i",
    _IntegerValue_uint8>>: "i" ~> right $ Json.valueNumber $ Literals.bigintToDecimal $ Literals.uint8ToBigint $ var "i",
    _IntegerValue_uint16>>: "i" ~> right $ Json.valueNumber $ Literals.bigintToDecimal $ Literals.uint16ToBigint $ var "i",
    _IntegerValue_uint32>>: "i" ~> right $ Json.valueNumber $ Literals.bigintToDecimal $ Literals.uint32ToBigint $ var "i"]
-- | Encode a literal value to JSON
encodeLiteral :: TypedTermDefinition (Literal -> Either String Value)
encodeLiteral = define "encodeLiteral" $
  doc "Encode a Hydra literal to a JSON value" $
  "lit" ~> match _Literal (var "lit") Nothing [
    _Literal_binary>>: "b" ~> right $ Json.valueString $ Literals.binaryToBase64 $ var "b",
    _Literal_boolean>>: "b" ~> right $ Json.valueBoolean $ var "b",
    _Literal_decimal>>: "d" ~> right $ Json.valueNumber $ var "d",
    _Literal_float>>: "f" ~> encodeFloat @@ var "f",
    _Literal_integer>>: "i" ~> encodeInteger @@ var "i",
    _Literal_string>>: "s" ~> right $ Json.valueString $ var "s"]

-- | Encode a float value to JSON.
-- Float32 and Float64 encode finite, non-negative-zero values as JSON numbers; values the
-- JSON grammar cannot express (NaN, ±Infinity, -0.0) are encoded as JSON string sentinels
-- to keep those IEEE values round-trippable through JSON.
-- | Check whether a float's string form is an IEEE value that the JSON number grammar or
-- Scientific-backed decoding cannot round-trip: NaN, Infinity, -Infinity, or -0.0.
-- | Name the fields a record term is missing, or has that its record type lacks, or nothing if
-- there are none (#877). Field encoders pair fields with field types by position, so a record term
-- with a missing or extra field would otherwise fail on the wrong field, or not at all.
recordFieldsMismatch :: TypedTermDefinition ([FieldType] -> Record -> Maybe String)
recordFieldsMismatch = define "recordFieldsMismatch" $
  doc "Name the fields a record term is missing or has in excess of its type, or nothing if there are none (#877)" $
  "fts" ~> "r" ~>
  "typeNames" <~ Lists.map ("ft" ~> Core.fieldTypeName $ var "ft") (var "fts") $
  "termNames" <~ Lists.map ("f" ~> Core.fieldName $ var "f") (Core.recordFields $ var "r") $
  "showNames" <~ ("ns" ~> Strings.join (string ", ") (Lists.map ("n" ~> Core.unName $ var "n") (var "ns"))) $
  "missing" <~ Lists.filter ("n" ~> Logic.not (Sets.member (var "n") (Sets.fromList $ var "termNames"))) (var "typeNames") $
  "extra" <~ Lists.filter ("n" ~> Logic.not (Sets.member (var "n") (Sets.fromList $ var "typeNames"))) (var "termNames") $
  Logic.ifElse (Logic.and (Lists.isEmpty $ var "missing") (Lists.isEmpty $ var "extra"))
    nothing
    (just $ Strings.concat (list [
      string "record term of type ", Core.unName (Core.recordTypeName $ var "r"),
      string " does not match its type's fields",
      Logic.ifElse (Lists.isEmpty $ var "missing") (string "")
        (Strings.concat (list [string "; missing: ", var "showNames" @@ var "missing"])),
      Logic.ifElse (Lists.isEmpty $ var "extra") (string "")
        (Strings.concat (list [string "; unexpected: ", var "showNames" @@ var "extra"]))]))

requiresJsonStringSentinel :: TypedTermDefinition (String -> Bool)
requiresJsonStringSentinel = define "requiresJsonStringSentinel" $
  doc "True for IEEE sentinel strings that JSON must escape as a string to preserve." $
  "s" ~> Logic.or (Equality.equal (var "s") (string "NaN")) $
         Logic.or (Equality.equal (var "s") (string "Infinity")) $
         Logic.or (Equality.equal (var "s") (string "-Infinity"))
                  (Equality.equal (var "s") (string "-0.0"))

-- | Encode a Term to a JSON Value, given a type and type lookup table.
-- Returns Left with an error message for unsupported term constructs.
-- The type is used to determine idiomatic encoding for optional (Maybe) fields:
--   Maybe(T) where T is not Maybe: Nothing -> null, Just v -> v (plain value)
--   Maybe(Maybe(T)): Nothing -> null, Just v -> [v] (array-wrapped, for round-trip fidelity)
-- In record context, Nothing fields of simple Maybe type are omitted entirely.
toJson :: TypedTermDefinition (M.Map Name Type -> Bool -> Name -> Type -> Term -> Either String Value)
toJson = define "toJson" $
  doc ("Encode a Hydra term to a JSON value given a type and type name. Returns Left for"
    <> " unsupported constructs. The compactMaps flag enables the #624 compact object form for"
    <> " string-resolving map keys; it must be False for any caller that reads/writes the"
    <> " checked-in dist/json module-bootstrapping representation (moduleToJson,"
    <> " decodeModuleFromJson, verify-json-kernel), since that wire format is consumed by the"
    <> " published (pre-#624) host and must stay byte-stable. New callers encoding/decoding"
    <> " arbitrary values against a schema (e.g. hydra.build.format digests) may pass True.") $
  "types" ~> "compactMaps" ~> "tname" ~> "typ" ~> "term" ~>
  "stripped" <~ (Strip.deannotateType @@ var "typ") $
  "strippedTerm" <~ (Strip.deannotateTerm @@ var "term") $
  -- A Term.variable is legal at any type-directed position (#798): encode it as the reserved
  -- single-key object {"@var": "name"} instead of dispatching on the target type at all. This
  -- must be checked before the type-dispatch match below, since a variable is admissible
  -- regardless of what type is expected at this position.
  "isVariableTerm" <~ (match _Term (var "strippedTerm") (Just false) [
    _Term_variable>>: constant true]) $
  Logic.ifElse (var "isVariableTerm")
    (match _Term (var "strippedTerm")
      (Just $ left $ string "expected variable term")
      [_Term_variable>>: "n" ~>
        right $ Json.valueObject $ list [pair (string "@var") (Json.valueString $ Core.unName $ var "n")]])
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
      string "unsupported type for JSON encoding: ",
      PrintCore.type_ @@ var "typ"]) [

    -- Type applications (parametric type instantiation): beta-reduce, then encode
    _Type_application>>: "at" ~>
      Eithers.either
        ("err" ~> left $ var "err")
        ("reducedType" ~> toJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "reducedType" @@ var "term")
        (var "reduceApp" @@ var "at"),

    -- Forall reached directly (not via an enclosing Application): encode against the body.
    _Type_forall>>: "ft" ~> toJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ (Core.forallTypeBody $ var "ft") @@ var "term",

    -- Literals
    _Type_literal>>: constant $
      match _Term (var "strippedTerm")
        (Just $ left $ string "expected literal term") [
        _Term_literal>>: "lit" ~> encodeLiteral @@ var "lit"],

    -- Lists
    _Type_list>>: "elemType" ~>
      match _Term (var "strippedTerm")
        (Just $ left $ string "expected list term") [
        _Term_list>>: "terms" ~>
          "results" <~ (Eithers.mapList ("t" ~> toJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "elemType" @@ var "t") (var "terms")) $
          Eithers.map ("vs" ~> Json.valueArray $ var "vs") (var "results")],

    -- Sets (encode as arrays)
    _Type_set>>: "elemType" ~>
      match _Term (var "strippedTerm")
        (Just $ left $ string "expected set term") [
        _Term_set>>: "vals" ~>
          "terms" <~ (Sets.toList (var "vals" :: TypedTerm (S.Set Term))) $
          "results" <~ (Eithers.mapList ("t" ~> toJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "elemType" @@ var "t") (var "terms")) $
          Eithers.map ("vs" ~> Json.valueArray $ var "vs") (var "results")],

    -- Maybe: encoding depends on whether the inner type is itself Maybe
    _Type_optional>>: "innerType" ~>
      "innerStripped" <~ (Strip.deannotateType @@ var "innerType") $
      "isNestedMaybe" <~ (match _Type (var "innerStripped") (Just false) [
        _Type_optional>>: constant true]) $
      match _Term (var "strippedTerm")
        (Just $ left $ string "expected maybe term") [
        _Term_optional>>: "opt" ~> optCases (var "opt")
          -- Nothing: always null
          (right Json.valueNull)
          -- Just v: plain value for simple Maybe, array-wrapped for nested Maybe
          ("v" ~>
            "encoded" <~ (toJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "innerType" @@ var "v") $
            Logic.ifElse (var "isNestedMaybe")
              (Eithers.map ("ev" ~> Json.valueArray $ list [var "ev"]) (var "encoded"))
              (var "encoded"))],

    -- Records
    _Type_record>>: "rt" ~>
      match _Term (var "strippedTerm")
        (Just $ left $ string "expected record term") [
        _Term_record>>: "r" ~>
          -- Helper to check if a field type is simple Maybe (i.e. Maybe(T) where T is not Maybe)
          "isSimpleMaybe" <~ ("ftype" ~>
            match _Type (Strip.deannotateType @@ var "ftype") (Just false) [
              _Type_optional>>: "innerT" ~>
                match _Type (Strip.deannotateType @@ var "innerT") (Just true) [
                  _Type_optional>>: constant false]]) $
          -- Encode a (fieldType, field) pair. For simple Maybe fields, omit Nothing and encode Just as plain value.
          "encodeFieldWithType" <~ ("ft" ~> "f" ~>
            "fname" <~ (Core.unName $ Core.fieldName $ var "f") $
            "fterm" <~ (Core.fieldTerm $ var "f") $
            "ftype" <~ (Core.fieldTypeType $ var "ft") $
            Logic.ifElse (var "isSimpleMaybe" @@ var "ftype")
              -- Simple Maybe field: omit Nothing, encode Just as plain value
              (match _Term (Strip.deannotateTerm @@ var "fterm")
                (Just $ left $ Strings.concat (list [string "expected maybe term for optional field ", Core.unName $ Core.fieldTypeName $ var "ft"])) [
                _Term_optional>>: "opt" ~> optCases (var "opt")
                  (right nothing)  -- Nothing -> omit field (signal with Nothing)
                  ("v" ~>
                    "innerType" <~ (match _Type (Strip.deannotateType @@ var "ftype") (Just $ var "ftype") [
                      _Type_optional>>: "it" ~> var "it"]) $
                    "encoded" <~ (toJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "innerType" @@ var "v") $
                    Eithers.map ("ev" ~> just $ pair (var "fname") (var "ev")) (var "encoded"))])
              -- Non-optional field: encode normally
              ("encoded" <~ (toJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "ftype" @@ var "fterm") $
                Eithers.map ("ev" ~> just $ pair (var "fname") (var "ev")) (var "encoded"))) $
          -- Zip field types with field terms and encode
          "fieldTypes" <~ (var "rt") $
          "fields" <~ (Core.recordFields $ var "r") $
          "encodedPairs" <~ (Eithers.mapList
            ("ftf" ~> var "encodeFieldWithType" @@ (Pairs.first $ var "ftf") @@ (Pairs.second $ var "ftf"))
            (Lists.zip (var "fieldTypes") (var "fields"))) $
          -- Filter out Nothing entries (omitted optional fields) and build object
          Optionals.match (recordFieldsMismatch @@ var "fieldTypes" @@ var "r")
            (Eithers.map ("pairs" ~>
              Json.valueObject $ Optionals.givens $ var "pairs")
              (var "encodedPairs"))
            ("err" ~> left (var "err"))],

    -- Unions (single-key object)
    _Type_union>>: "rt" ~>
      match _Term (var "strippedTerm")
        (Just $ left $ string "expected union term") [
        _Term_inject>>: "inj" ~>
          "field" <~ (Core.injectionField $ var "inj") $
          "fname" <~ (Core.unName $ Core.fieldName $ var "field") $
          "fterm" <~ (Core.fieldTerm $ var "field") $
          -- Find the field type that matches this variant
          "ftypeResult" <~ (
            Optionals.match (Lists.find
                ("ft" ~> Equality.equal (Core.unName $ Core.fieldTypeName $ var "ft") (var "fname"))
                (var "rt")) (left $ Strings.concat $ list [string "unknown variant: ", var "fname"]) ("ft" ~> right $ Core.fieldTypeType $ var "ft")) $
          Eithers.either
            ("err" ~> left $ var "err")
            ("ftype" ~>
              "ftypeStripped" <~ (Strip.deannotateType @@ var "ftype") $
              "isUnit" <~ (match _Type (var "ftypeStripped") (Just false) [
                _Type_unit>>: constant true]) $
              Logic.ifElse (var "isUnit")
                (right $ Json.valueString $ var "fname")
                ("encodedUnion" <~ (toJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "ftype" @@ var "fterm") $
                  Eithers.map
                    ("v" ~> Json.valueObject $ list [pair (var "fname") (var "v")])
                    (var "encodedUnion")))
            (var "ftypeResult")],

    -- Unit (empty object)
    _Type_unit>>: constant $
      right $ Json.valueObject $ list ([] :: [TypedTerm (String, Value)]),

    -- Wrapped types (look up inner type and recurse)
    _Type_wrap>>: "wn" ~>
      match _Term (var "strippedTerm")
        (Just $ left $ string "expected wrapped term") [
        _Term_wrap>>: "wt" ~>
          toJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "wn" @@ (Core.wrappedTermBody $ var "wt")],

    -- Maps -> compact JSON object {k: v, ...} if the key type resolves to string,
    -- else array of {\"key\": k, \"value\": v} (see docs/specification/json-format.md #Maps)
    _Type_map>>: "mt" ~>
      "keyType" <~ (Core.mapTypeKeys $ var "mt") $
      "valType" <~ (Core.mapTypeValues $ var "mt") $
      "typeAllowsCompact" <~ (Logic.and (var "compactMaps") (Resolution.mapKeyResolvesToString @@ var "types" @@ var "keyType")) $
      match _Term (var "strippedTerm")
        (Just $ left $ string "expected map term") [
        _Term_map>>: "m" ~>
          -- #798: a variable key can't be written in the compact string-keyed object form, so
          -- any variable key forces the whole map out of compact form into the entry-array form
          -- (not just that one entry), even for otherwise string-resolving keys alongside it.
          "hasVariableKey" <~ (Optionals.match (Lists.find
              ("k" ~> match _Term (Strip.deannotateTerm @@ var "k") (Just false) [_Term_variable>>: constant true])
              (Maps.keys (var "m" :: TypedTerm (M.Map Term Term))))
            false ("_" ~> true)) $
          "compact" <~ (Logic.and (var "typeAllowsCompact") (Logic.not (var "hasVariableKey"))) $
          Logic.ifElse (var "compact")
            ("encodeCompactEntry" <~ ("kv" ~>
                "k" <~ (Pairs.first $ var "kv") $
                "v" <~ (Pairs.second $ var "kv") $
                "encodedK" <~ (toJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "keyType" @@ var "k") $
                "encodedV" <~ (toJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "valType" @@ var "v") $
                Eithers.either
                  ("err" ~> left $ var "err")
                  ("ek" ~>
                    "keyStrResult" <~ (match _Value (var "ek")
                      (Just $ left $ string "internal error: string-resolving map key did not encode to a JSON string")
                      [_Value_string>>: "s" ~> right $ var "s"]) $
                    Eithers.either
                      ("err" ~> left $ var "err")
                      ("ks" ~> Eithers.map ("ev" ~> pair (var "ks") (var "ev")) (var "encodedV"))
                      (var "keyStrResult"))
                  (var "encodedK")) $
              "entries" <~ (Eithers.mapList (var "encodeCompactEntry") (Maps.toList (var "m" :: TypedTerm (M.Map Term Term)))) $
              Eithers.map ("es" ~> Json.valueObject $ var "es") (var "entries"))
            ("encodeEntry" <~ ("kv" ~>
                "k" <~ (Pairs.first $ var "kv") $
                "v" <~ (Pairs.second $ var "kv") $
                "encodedK" <~ (toJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "keyType" @@ var "k") $
                "encodedV" <~ (toJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "valType" @@ var "v") $
                Eithers.either
                  ("err" ~> left $ var "err")
                  ("ek" ~> Eithers.map
                    ("ev" ~> Json.valueObject $ list [
                      pair (string "key") (var "ek"),
                      pair (string "value") (var "ev")])
                    (var "encodedV"))
                  (var "encodedK")) $
              "entries" <~ (Eithers.mapList (var "encodeEntry") (Maps.toList (var "m" :: TypedTerm (M.Map Term Term)))) $
              Eithers.map ("es" ~> Json.valueArray $ var "es") (var "entries"))],

    -- Pairs -> {\"first\": ..., \"second\": ...}
    _Type_pair>>: "pt" ~>
      "firstType" <~ (Core.pairTypeFirst $ var "pt") $
      "secondType" <~ (Core.pairTypeSecond $ var "pt") $
      match _Term (var "strippedTerm")
        (Just $ left $ string "expected pair term") [
        _Term_pair>>: "p" ~>
          "first" <~ (Pairs.first $ var "p") $
          "second" <~ (Pairs.second $ var "p") $
          "encodedFirst" <~ (toJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "firstType" @@ var "first") $
          "encodedSecond" <~ (toJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "secondType" @@ var "second") $
          Eithers.either
            ("err" ~> left $ var "err")
            ("ef" ~> Eithers.map
              ("es" ~> Json.valueObject $ list [
                pair (string "first") (var "ef"),
                pair (string "second") (var "es")])
              (var "encodedSecond"))
            (var "encodedFirst")],

    -- Either -> {\"left\": ...} or {\"right\": ...}
    _Type_either>>: "et" ~>
      "leftType" <~ (Core.eitherTypeLeft $ var "et") $
      "rightType" <~ (Core.eitherTypeRight $ var "et") $
      match _Term (var "strippedTerm")
        (Just $ left $ string "expected either term") [
        _Term_either>>: "e" ~>
          Eithers.either
            ("l" ~>
              "encodedL" <~ (toJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "leftType" @@ var "l") $
              Eithers.map
                ("v" ~> Json.valueObject $ list [pair (string "left") (var "v")])
                (var "encodedL"))
            ("r" ~>
              "encodedR" <~ (toJson @@ var "types" @@ var "compactMaps" @@ var "tname" @@ var "rightType" @@ var "r") $
              Eithers.map
                ("v" ~> Json.valueObject $ list [pair (string "right") (var "v")])
                (var "encodedR"))
            (var "e")],

    -- Type variables (look up in type table and recurse; fall back to untyped encoding)
    _Type_variable>>: "name" ~>
      "lookedUp" <~ (Maps.lookup (var "name") (var "types" :: TypedTerm (M.Map Name Type))) $
      Optionals.match (var "lookedUp") (toJsonUntyped @@ var "term") ("resolvedType" ~> toJson @@ var "types" @@ var "compactMaps" @@ var "name" @@ var "resolvedType" @@ var "term")])

-- | Encode a Term to a JSON Value without type information.
-- This is a structural fallback used when type information is unavailable (e.g. unresolved
-- type variables). It encodes terms based on their structure alone, using the legacy encoding
-- for Maybe (null/[value]) since without type info we cannot determine if idiomatic encoding
-- is safe.
-- | Encode a Term to a JSON Value without type information.
-- This is a structural fallback used when type information is unavailable (e.g. unresolved
-- type variables). It encodes terms based on their structure alone, using the legacy encoding
-- for Maybe (null/[value]) since without type info we cannot determine if idiomatic encoding
-- is safe.
toJsonUntyped :: TypedTermDefinition (Term -> Either String Value)
toJsonUntyped = define "toJsonUntyped" $
  doc "Encode a Hydra term to a JSON value without type information. Falls back to array-wrapped optional encoding." $
  "term" ~>
  "stripped" <~ (Strip.deannotateTerm @@ var "term") $
  match _Term (var "stripped")
    (Just $ left $ Strings.concat $ list [
      string "unsupported term variant for JSON encoding: ",
      PrintCore.term @@ var "term"]) [
    -- Variables (#798): reserved single-key object, same as the typed path.
    _Term_variable>>: "n" ~>
      right $ Json.valueObject $ list [pair (string "@var") (Json.valueString $ Core.unName $ var "n")],

    -- Literals
    _Term_literal>>: "lit" ~> encodeLiteral @@ var "lit",

    -- Lists
    _Term_list>>: "terms" ~>
      "results" <~ (Eithers.mapList ("t" ~> toJsonUntyped @@ var "t") (var "terms")) $
      Eithers.map ("vs" ~> Json.valueArray $ var "vs") (var "results"),

    -- Sets (encode as arrays)
    _Term_set>>: "vals" ~>
      "terms" <~ (Sets.toList (var "vals" :: TypedTerm (S.Set Term))) $
      "results" <~ (Eithers.mapList ("t" ~> toJsonUntyped @@ var "t") (var "terms")) $
      Eithers.map ("vs" ~> Json.valueArray $ var "vs") (var "results"),

    -- Maybe (legacy encoding: null/[value], since we don't know if it's nested)
    _Term_optional>>: "opt" ~> optCases (var "opt")
      (right Json.valueNull)
      ("v" ~>
        "encodedMaybe" <~ (toJsonUntyped @@ var "v") $
        Eithers.map ("encoded" ~> Json.valueArray $ list [var "encoded"]) (var "encodedMaybe")),

    -- Records
    _Term_record>>: "r" ~>
      "encodeField" <~ ("f" ~>
        "fname" <~ (Core.unName $ Core.fieldName $ var "f") $
        "fterm" <~ (Core.fieldTerm $ var "f") $
        "encodedField" <~ (toJsonUntyped @@ var "fterm") $
        Eithers.map ("v" ~> pair (var "fname") (var "v")) (var "encodedField")) $
      "fields" <~ (Core.recordFields $ var "r") $
      "encodedFields" <~ (Eithers.mapList (var "encodeField") (var "fields")) $
      Eithers.map ("fs" ~> Json.valueObject $ var "fs") (var "encodedFields"),

    -- Unions (single-key object, or bare string for unit-valued variants)
    _Term_inject>>: "inj" ~>
      "field" <~ (Core.injectionField $ var "inj") $
      "fname" <~ (Core.unName $ Core.fieldName $ var "field") $
      "fterm" <~ (Core.fieldTerm $ var "field") $
      "ftermStripped" <~ (Strip.deannotateTerm @@ var "fterm") $
      "isUnit" <~ (match _Term (var "ftermStripped") (Just false) [
        _Term_unit>>: constant true]) $
      Logic.ifElse (var "isUnit")
        (right $ Json.valueString $ var "fname")
        ("encodedUnion" <~ (toJsonUntyped @@ var "fterm") $
          Eithers.map
            ("v" ~> Json.valueObject $ list [pair (var "fname") (var "v")])
            (var "encodedUnion")),

    -- Unit
    _Term_unit>>: constant $ right $ Json.valueObject $ list ([] :: [TypedTerm (String, Value)]),

    -- Wrapped terms (transparent)
    _Term_wrap>>: "wt" ~> toJsonUntyped @@ (Core.wrappedTermBody $ var "wt"),

    -- Maps -> array of {\"key\": k, \"value\": v}
    _Term_map>>: "m" ~>
      "encodeEntry" <~ ("kv" ~>
        "k" <~ (Pairs.first $ var "kv") $
        "v" <~ (Pairs.second $ var "kv") $
        "encodedK" <~ (toJsonUntyped @@ var "k") $
        "encodedV" <~ (toJsonUntyped @@ var "v") $
        Eithers.either
          ("err" ~> left $ var "err")
          ("ek" ~> Eithers.map
            ("ev" ~> Json.valueObject $ list [
              pair (string "key") (var "ek"),
              pair (string "value") (var "ev")])
            (var "encodedV"))
          (var "encodedK")) $
      "entries" <~ (Eithers.mapList (var "encodeEntry") (Maps.toList (var "m" :: TypedTerm (M.Map Term Term)))) $
      Eithers.map ("es" ~> Json.valueArray $ var "es") (var "entries"),

    -- Pairs -> {\"first\": ..., \"second\": ...}
    _Term_pair>>: "p" ~>
      "first" <~ (Pairs.first $ var "p") $
      "second" <~ (Pairs.second $ var "p") $
      "encodedFirst" <~ (toJsonUntyped @@ var "first") $
      "encodedSecond" <~ (toJsonUntyped @@ var "second") $
      Eithers.either
        ("err" ~> left $ var "err")
        ("ef" ~> Eithers.map
          ("es" ~> Json.valueObject $ list [
            pair (string "first") (var "ef"),
            pair (string "second") (var "es")])
          (var "encodedSecond"))
        (var "encodedFirst"),

    -- Either -> {\"left\": ...} or {\"right\": ...}
    _Term_either>>: "e" ~>
      Eithers.either
        ("l" ~>
          "encodedL" <~ (toJsonUntyped @@ var "l") $
          Eithers.map
            ("v" ~> Json.valueObject $ list [pair (string "left") (var "v")])
            (var "encodedL"))
        ("r" ~>
          "encodedR" <~ (toJsonUntyped @@ var "r") $
          Eithers.map
            ("v" ~> Json.valueObject $ list [pair (string "right") (var "v")])
            (var "encodedR"))
        (var "e")]

-- | Encode a literal value to JSON
