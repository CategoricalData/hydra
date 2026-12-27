{-# LANGUAGE FlexibleContexts #-}

-- | Round-trip test cases for the JSON encoder and decoder
--
-- These tests verify that:
-- 1. Terms can be encoded to JSON and decoded back to the original term
-- 2. The encoder and decoder handle all supported term constructs correctly
module Hydra.Sources.Test.Json.Roundtrip where

-- Standard imports for tests
import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                 as Testing
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms                   as Terms hiding ((@@))
import Hydra.Sources.Kernel.Types.All
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core          as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Literals      as Literals
import qualified Hydra.Core.Overlay.Haskell.Dsl.Phantoms      as Phantoms
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                ((@@))
import qualified Hydra.Core.Dsl.Coders        as Coders
import qualified Hydra.Core.Dsl.Lib.Eithers   as Eithers
import qualified Hydra.Core.Dsl.Lib.Equality  as Equality
import qualified Hydra.Core.Dsl.Lib.Logic     as Logic
import qualified Hydra.Core.Dsl.Lib.Maps      as Maps
import qualified Hydra.Core.Dsl.Lib.Strings   as Strings
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types         as T
import qualified Hydra.Sources.Test.TestGraph as TestGraph
import qualified Hydra.Sources.Test.TestTerms as TestTerms
import qualified Hydra.Sources.Test.TestTypes as TestTypes
import qualified Data.List                    as L
import qualified Data.Map                     as M
import qualified Data.Scientific              as Sci

-- Additional imports specific to this module
import Hydra.Core.Testing
import Hydra.Core.Json.Model (Value)
import qualified Hydra.Core.Json.Model as Model
import qualified Hydra.Core.Encode.Json.Model as EncodeJsonModel
import qualified Hydra.Core.Typed as Typed
import qualified Hydra.Sources.Kernel.Terms.Print.Core as PrintCore
import qualified Hydra.Sources.Json.Encode as EncodeModule
import qualified Hydra.Sources.Json.Decode as JsonDecode
import qualified Hydra.Sources.Json.Writer as JsonWriter


ns :: ModuleName
ns = ModuleName "hydra.core.test.json.roundtrip"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> ([PrintCore.ns, ModuleName "hydra.core.json.encode", ModuleName "hydra.core.json.decode", ModuleName "hydra.core.json.writer"] ++ kernelTypesModuleNames),
            moduleMetadata = descriptionMetadata ((Just "Round-trip test cases for JSON encoding and decoding"))}
  where
    definitions = [
        Phantoms.toDefinition allTests]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

-- Local alias for polymorphic application

allTests :: TypedTermDefinition TestGroup
allTests = define "allTests" $
    Phantoms.doc "Round-trip test cases for JSON encoding and decoding" $
    supergroup "JSON round-trip" [
      literalRoundtripGroup,
      decimalRoundtripGroup,
      collectionRoundtripGroup,
      optionalRoundtripGroup,
      recordRoundtripGroup,
      parametricTypeRoundtripGroup,
      eitherRoundtripGroup,
      unionRoundtripGroup,
      mapRoundtripGroup,
      variableRoundtripGroup,
      integerDecodeRangeGroup,
      wireShapeGroup]

-- | The top-level type name used by tests that do not supply their own.
defaultTypeName :: TypedTerm Name
defaultTypeName = Core.name (Phantoms.string "test")

-- | Decode with fromJson, and require the staged jsonCoder (#850) built for the same arguments to
-- agree exactly (the same term, or the same error). Every decoding test below goes through this,
-- so the whole suite also covers the staged decoder; a disagreement surfaces as a distinctive error.
-- Decoded terms are compared in printed form, as the tests compare them, since a NaN float is not
-- equal to itself.
agreedDecode :: TypedTerm (M.Map Name Type) -> TypedTerm Bool -> TypedTerm Name -> TypedTerm Type -> TypedTerm Value
  -> TypedTerm (Either String Term)
agreedDecode types compactMaps tname typ jsonVal = Logic.ifElse
  (Equality.equal
    (printed $ Coders.coderDecode (JsonDecode.jsonCoder @@ types @@ compactMaps @@ tname @@ typ) @@ jsonVal)
    (printed reference))
  reference
  (Phantoms.left $ Phantoms.string "staged jsonCoder decode disagrees with fromJson")
  where
    reference = JsonDecode.fromJson @@ types @@ compactMaps @@ tname @@ typ @@ jsonVal
    printed = Eithers.map (Phantoms.lambda "t" $ PrintCore.term @@ Phantoms.var "t")

-- | Encode with toJson, and require the staged jsonCoder (#850) to agree exactly, as for agreedDecode.
agreedEncode :: TypedTerm (M.Map Name Type) -> TypedTerm Bool -> TypedTerm Type -> TypedTerm Term -> TypedTerm (Either String Value)
agreedEncode types compactMaps typ term = Logic.ifElse
  (Equality.equal
    (Coders.coderEncode (JsonDecode.jsonCoder @@ types @@ compactMaps @@ defaultTypeName @@ typ) @@ term)
    reference)
  reference
  (Phantoms.left $ Phantoms.string "staged jsonCoder encode disagrees with toJson")
  where
    reference = EncodeModule.toJson @@ types @@ compactMaps @@ defaultTypeName @@ typ @@ term

-- Helper for creating JSON round-trip test cases (universal)
-- Encodes term to JSON, decodes back, shows both and compares.
roundtripTest :: String -> TypedTerm Type -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
roundtripTest testName typ term = roundtripTestWithTags testName [] typ term

roundtripTestWithTags :: String -> [Tag] -> TypedTerm Type -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
roundtripTestWithTags testName tags typ term = universalCaseWithTags testName tags
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "json" $
      Eithers.either
        (Phantoms.lambda "e" $ Phantoms.var "e")
        (Phantoms.lambda "decoded" $ PrintCore.term @@ Phantoms.var "decoded")
        (agreedDecode Maps.empty Literals.true defaultTypeName typ (Phantoms.var "json")))
    (agreedEncode Maps.empty Literals.true typ term))
  (PrintCore.term @@ term)

-- Helper that pins the encoder's exact wire shape: encodes a term to JSON, serializes
-- the resulting Value to a JSON string, and compares against the literal expected text.
-- Unlike roundtripTest (which compares decoded terms), this catches encoding asymmetries
-- such as a small integer being quoted as a string.
wireShapeTest :: String -> TypedTerm Type -> TypedTerm Term -> String -> TypedTerm TestCaseWithMetadata
wireShapeTest testName typ term expectedJson = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "json" $ JsonWriter.printJson @@ Phantoms.var "json")
    (agreedEncode Maps.empty Literals.true typ term))
  (Phantoms.string expectedJson)

-- Like wireShapeTest, but with an explicit compactMaps flag instead of always True. Used to
-- prove that compactMaps=False (the setting required for callers reading/writing the
-- checked-in dist/json module-bootstrapping representation) suppresses the #624 compact
-- object form even for a string-resolving key type -- regression coverage for the bug where
-- the compact form leaked into dist/json and broke the published-host cold-seeder's decoder.
wireShapeTestWithCompactMaps :: String -> TypedTerm Bool -> TypedTerm Type -> TypedTerm Term -> String -> TypedTerm TestCaseWithMetadata
wireShapeTestWithCompactMaps testName compactMaps typ term expectedJson = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "json" $ JsonWriter.printJson @@ Phantoms.var "json")
    (agreedEncode Maps.empty compactMaps typ term))
  (Phantoms.string expectedJson)

-- Like roundtripTest, but with a caller-supplied type lookup table instead of an empty
-- one. Needed to exercise Type.Variable / Type.Application / Type.Forall, which resolve
-- named types via the table.
roundtripTestWithTypes :: String -> TypedTerm (M.Map Name Type) -> TypedTerm Type -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
roundtripTestWithTypes testName types typ term = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "json" $
      Eithers.either
        (Phantoms.lambda "e" $ Phantoms.var "e")
        (Phantoms.lambda "decoded" $ PrintCore.term @@ Phantoms.var "decoded")
        (agreedDecode types Literals.true defaultTypeName typ (Phantoms.var "json")))
    (agreedEncode types Literals.true typ term))
  (PrintCore.term @@ term)

----------------------------------------
-- Literal types
----------------------------------------

literalRoundtripGroup :: TypedTerm TestGroup
literalRoundtripGroup = subgroup "literal types" [
    -- Booleans
    roundtripTest "boolean true" T.boolean (boolean True),
    roundtripTest "boolean false" T.boolean (boolean False),

    -- Integers (native JSON numbers - fit within JSON's 2^53-1 safe-integer range)
    roundtripTest "int8 positive" T.int8 (int8 42),
    roundtripTest "int8 negative" T.int8 (int8 (-17)),
    roundtripTest "int16" T.int16 (int16 1000),
    roundtripTest "int32" T.int32 (int32 100000),
    roundtripTest "uint8" T.uint8 (uint8 200),
    roundtripTest "uint16" T.uint16 (uint16 50000),
    roundtripTest "uint32" T.uint32 (uint32 4000000000),

    -- Large integers (may exceed 2^53-1; encoded as JSON strings to preserve precision)
    roundtripTest "int64" T.int64 (int64 1000000000000),

    -- Floats
    roundtripTest "float32" T.float32 (float32 1.5),
    roundtripTest "float64" T.float64 (float64 3.14159),

    -- Special floats (NaN, Infinity, -Infinity, -0.0) encoded as JSON string sentinels.
    roundtripTest "float32 NaN" T.float32 (float32 (0/0)),
    roundtripTest "float32 positive infinity" T.float32 (float32 (1/0)),
    roundtripTest "float32 negative infinity" T.float32 (float32 (-1/0)),
    roundtripTest "float32 negative zero" T.float32 (float32 (-0.0)),
    roundtripTest "float64 NaN" T.float64 (float64 (0/0)),
    roundtripTest "float64 positive infinity" T.float64 (float64 (1/0)),
    roundtripTest "float64 negative infinity" T.float64 (float64 (-1/0)),
    roundtripTest "float64 negative zero" T.float64 (float64 (-0.0)),

    -- Strings
    roundtripTest "string simple" T.string (string "hello"),
    roundtripTest "string empty" T.string (string ""),
    roundtripTest "string with spaces" T.string (string "hello world")]

----------------------------------------
-- Decimal precision
----------------------------------------

-- | Decimal round-trips must preserve arbitrary precision. Covers values that Double
-- could express exactly (everyday decimals, modest exponents) — hosts with native
-- arbitrary-precision decimals (BigDecimal in Java/Scala/Clojure, Decimal in Python) also
-- preserve large-integer precision, but dialects like Scheme/Common Lisp/Emacs Lisp emit
-- decimal literals as Double and lose it before the round trip begins, so we don't test
-- values outside Double's exact range at this level.
decimalRoundtripGroup :: TypedTerm TestGroup
decimalRoundtripGroup = subgroup "decimal precision" [
    roundtripTest "decimal zero" T.decimal (decimal 0),
    roundtripTest "decimal whole" T.decimal (decimal 42),
    roundtripTest "decimal negative whole" T.decimal (decimal (-17)),
    roundtripTest "decimal fraction" T.decimal (decimal 3.14),
    roundtripTest "decimal negative fraction" T.decimal (decimal (-2.5)),
    -- Tiny and huge exponents (single-coefficient, representable as Double)
    roundtripTestWithTags "decimal tiny exponent" [tag_scaleDistinct]
      T.decimal
      (decimal (Sci.scientific 1 (-20))),
    roundtripTestWithTags "decimal huge exponent" [tag_scaleDistinct]
      T.decimal
      (decimal (Sci.scientific 1 20))]

----------------------------------------
-- Collection types
----------------------------------------

collectionRoundtripGroup :: TypedTerm TestGroup
collectionRoundtripGroup = subgroup "collection types" [
    -- Lists
    roundtripTest "list of integers"
      (T.list T.int32)
      (list [int32 1, int32 2, int32 3]),
    roundtripTest "list of strings"
      (T.list T.string)
      (list [string "a", string "b"]),
    roundtripTest "empty list"
      (T.list T.int32)
      (list []),
    roundtripTest "nested list"
      (T.list $ T.list T.int32)
      (list [list [int32 1, int32 2], list [int32 3]]),

    -- Sets (encoded as arrays)
    roundtripTest "set of strings"
      (T.set T.string)
      (set [string "a", string "b"]),
    roundtripTest "empty set"
      (T.set T.int32)
      (set [])]

----------------------------------------
-- Optional types
----------------------------------------

optionalRoundtripGroup :: TypedTerm TestGroup
optionalRoundtripGroup = subgroup "optional types" [
    -- Simple Maybe (idiomatic encoding: null for Nothing, plain value for Just)
    roundtripTest "optional string with value"
      (T.optional T.string)
      (optional $ just $ string "hello"),
    roundtripTest "optional string nothing"
      (T.optional T.string)
      (optional nothing),
    roundtripTest "optional int with value"
      (T.optional T.int32)
      (optional $ just $ int32 42),

    -- Nested Maybe (array-wrapped encoding for round-trip fidelity)
    roundtripTest "nested optional: nothing"
      (T.optional $ T.optional T.string)
      (optional nothing),
    roundtripTest "nested optional: just nothing"
      (T.optional $ T.optional T.string)
      (optional $ just $ optional nothing),
    roundtripTest "nested optional: just just value"
      (T.optional $ T.optional T.string)
      (optional $ just $ optional $ just $ string "hello")]

----------------------------------------
-- Record types with optional fields
----------------------------------------

recordRoundtripGroup :: TypedTerm TestGroup
recordRoundtripGroup = subgroup "record types" [
    -- Record with all required fields
    roundtripTest "record with required fields"
      (T.record (name "test") ["name">: T.string, "age">: T.int32])
      (record (name "test") ["name">: string "Alice", "age">: int32 30]),

    -- Record with optional field present
    roundtripTest "record with optional field present"
      (T.record (name "test") ["name">: T.string, "email">: T.optional T.string])
      (record (name "test") ["name">: string "Alice", "email">: optional (just $ string "alice@example.com")]),

    -- Record with optional field absent (Nothing -> field omitted in JSON)
    roundtripTest "record with optional field absent"
      (T.record (name "test") ["name">: T.string, "email">: T.optional T.string])
      (record (name "test") ["name">: string "Alice", "email">: optional nothing]),

    -- Record with multiple optional fields, some present some absent
    roundtripTest "record with mixed optional fields"
      (T.record (name "test") [
        "name">: T.string,
        "email">: T.optional T.string,
        "age">: T.optional T.int32])
      (record (name "test") [
        "name">: string "Bob",
        "email">: optional nothing,
        "age">: optional (just $ int32 25)]),

    -- Record with nested Maybe field (uses array-wrapped encoding, field not omitted)
    roundtripTest "record with nested optional field"
      (T.record (name "test") [
        "name">: T.string,
        "value">: T.optional (T.optional T.int32)])
      (record (name "test") [
        "name">: string "test",
        "value">: optional (just $ optional (just $ int32 42))])]

----------------------------------------
-- Parametric types (Type.Application / Type.Forall) -- regression for #531
----------------------------------------

-- | A polymorphic record type: forall a. { target: a, note: string }
relationshipTypeName :: TypedTerm Name
relationshipTypeName = name "Relationship"

relationshipType :: TypedTerm Type
relationshipType = T.forAll "a" $ T.record (name "Relationship") [
  "target">: T.variable "a",
  "note">: T.string]

relationshipTypes :: TypedTerm (M.Map Name Type)
relationshipTypes = Maps.fromList $ Phantoms.list [
  Phantoms.pair relationshipTypeName relationshipType]

parametricTypeRoundtripGroup :: TypedTerm TestGroup
parametricTypeRoundtripGroup = subgroup "parametric types" [
    -- A field typed as a direct instantiation of a polymorphic type: (Relationship @ string).
    -- The decoded record is named after the applied type (Relationship), not the harness's
    -- top-level type name ("test") (#854).
    roundtripTestWithTypes "type application of a polymorphic record"
      relationshipTypes
      (T.apply (T.variable "Relationship") T.string)
      (record (name "Relationship") [
        "target">: string "example.AtomId",
        "note">: string "authored by"]),

    -- The instantiation nested inside a list, matching the issue's repro shape
    -- (a list field whose element type is a type application)
    roundtripTestWithTypes "list of a type application"
      relationshipTypes
      (T.list $ T.apply (T.variable "Relationship") T.string)
      (list [
        record (name "Relationship") [
          "target">: string "example.AtomId1",
          "note">: string "authored by"],
        record (name "Relationship") [
          "target">: string "example.AtomId2",
          "note">: string "cites"]]),

    -- A wrapper over an application of a polymorphic record, itself wrapped (#854):
    -- Offset = wrap(Duration), Duration = wrap(Measurement TimeUnit). The record must be named
    -- after Measurement, not after the enclosing wrapper Duration.
    roundtripTestWithTypes "wrapper over a type application of a polymorphic record"
      measurementTypes
      (T.variable "Offset")
      measurementOffsetTerm,

    decodeTestWithTypes "decode a wrapper over a type application of a polymorphic record"
      measurementTypes
      (name "Offset")
      (T.variable "Offset")
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueObject [
        ("unit", Model.ValueString "second"),
        ("value", Model.ValueNumber 1.5)])))
      measurementOffsetTerm]

-- | Measurement = forall u. {unit: u, value: float64, error: optional<float64>};
-- TimeUnit = union {millisecond, second}; Duration = wrap(Measurement TimeUnit); Offset = wrap(Duration)
measurementTypes :: TypedTerm (M.Map Name Type)
measurementTypes = Maps.fromList $ Phantoms.list [
  Phantoms.pair (name "Measurement") (T.forAll "u" $ T.record (name "Measurement") [
    "unit">: T.variable "u",
    "value">: T.float64,
    "error">: T.optional T.float64]),
  Phantoms.pair (name "TimeUnit") (T.union (name "TimeUnit") [
    "millisecond">: T.unit,
    "second">: T.unit]),
  Phantoms.pair (name "Duration") (T.wrap (name "Duration") (T.apply (T.variable "Measurement") (T.variable "TimeUnit"))),
  Phantoms.pair (name "Offset") (T.wrap (name "Offset") (T.variable "Duration"))]

measurementOffsetTerm :: TypedTerm Term
measurementOffsetTerm = wrap (name "Offset") $ wrap (name "Duration") $ record (name "Measurement") [
  "unit">: inject (name "TimeUnit") "second" unit,
  "value">: float64 1.5,
  "error">: optional nothing]

-- | Like decodeTest, but with a caller-supplied type lookup table and top-level type name.
decodeTestWithTypes :: String -> TypedTerm (M.Map Name Type) -> TypedTerm Name -> TypedTerm Type -> TypedTerm Value
  -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
decodeTestWithTypes testName types tname typ jsonVal expectedTerm = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "decoded" $ PrintCore.term @@ Phantoms.var "decoded")
    (agreedDecode types Literals.true tname typ jsonVal))
  (PrintCore.term @@ expectedTerm)

-- | Decode a pre-built JSON Value to a Term and show the result.
-- Used for backward-compat tests: verify the old {"variant": {}} form still decodes.
decodeTest :: String -> TypedTerm Type -> TypedTerm Value -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
decodeTest testName typ jsonVal expectedTerm = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "decoded" $ PrintCore.term @@ Phantoms.var "decoded")
    (agreedDecode Maps.empty Literals.true defaultTypeName typ jsonVal))
  (PrintCore.term @@ expectedTerm)

-- | Decode a pre-built JSON Value and assert that decoding is rejected (returns an error).
-- Used for negative tests: e.g. a malformed tagged-union object must not silently decode.
decodeFailureTest :: String -> TypedTerm Type -> TypedTerm Value -> TypedTerm TestCaseWithMetadata
decodeFailureTest testName typ jsonVal = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.string "rejected")
    (Phantoms.lambda "decoded" $ Strings.concat2 (Phantoms.string "unexpected: ") (PrintCore.term @@ Phantoms.var "decoded"))
    (agreedDecode Maps.empty Literals.true defaultTypeName typ jsonVal))
  (Phantoms.string "rejected")

----------------------------------------
-- Integer decoding range
----------------------------------------

-- | A JSON number that is fractional or outside the declared width must be rejected, not rounded or
-- wrapped (#998); string-encoded 64-bit values are range-checked the same way.
integerDecodeRangeGroup :: TypedTerm TestGroup
integerDecodeRangeGroup = subgroup "integer decoding range" [
    decodeFailureTest "int8 128 is rejected" T.int8
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (128)))),
    decodeFailureTest "int8 -129 is rejected" T.int8
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (-129)))),
    decodeFailureTest "int16 32768 is rejected" T.int16
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (32768)))),
    decodeFailureTest "int32 2147483648 is rejected" T.int32
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (2147483648)))),
    decodeFailureTest "int32 -2147483649 is rejected" T.int32
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (-2147483649)))),
    decodeFailureTest "uint8 256 is rejected" T.uint8
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (256)))),
    decodeFailureTest "uint8 -1 is rejected" T.uint8
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (-1)))),
    decodeFailureTest "uint16 65536 is rejected" T.uint16
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (65536)))),
    decodeFailureTest "uint32 -1 is rejected" T.uint32
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (-1)))),
    decodeFailureTest "uint32 4294967296 is rejected" T.uint32
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (4294967296)))),
    decodeFailureTest "int32 1.5 is rejected" T.int32
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (1.5)))),
    decodeFailureTest "int32 2.9 is rejected" T.int32
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (2.9)))),
    decodeFailureTest "int32 -1.5 is rejected" T.int32
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (-1.5)))),
    decodeTest "int8 127 is accepted" T.int8
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (127))))
      (int8 (127)),
    decodeTest "int8 -128 is accepted" T.int8
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (-128))))
      (int8 (-128)),
    decodeTest "uint8 255 is accepted" T.uint8
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (255))))
      (uint8 (255)),
    decodeTest "int32 2147483647 is accepted" T.int32
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (2147483647))))
      (int32 (2147483647)),
    decodeTest "int32 -2147483648 is accepted" T.int32
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (-2147483648))))
      (int32 (-2147483648)),
    decodeTest "uint32 4294967295 is accepted" T.uint32
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueNumber (4294967295))))
      (uint32 (4294967295))]

----------------------------------------
-- Either types
----------------------------------------

eitherType :: TypedTerm Type
eitherType = T.either_ T.string T.int32

eitherRoundtripGroup :: TypedTerm TestGroup
eitherRoundtripGroup = subgroup "either types" [
    roundtripTest "either left"
      eitherType
      (left (string "hello")),

    roundtripTest "either right"
      eitherType
      (right (int32 42)),

    -- #743: an Either object carrying both "left" and "right" keys must be rejected,
    -- not silently decoded as Left (discarding the "right" value).
    decodeFailureTest "either both keys present is rejected"
      eitherType
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueObject [
        ("left", Model.ValueString "hello"),
        ("right", Model.ValueNumber 42)])))]

----------------------------------------
-- Union types (compact string form for unit-valued variants)
----------------------------------------

unionType :: TypedTerm Type
unionType = T.union (name "test") [
    "bool">: T.boolean,
    "string">: T.string,
    "unit">: T.unit]

unionRoundtripGroup :: TypedTerm TestGroup
unionRoundtripGroup = subgroup "union types" [
    -- Non-unit variant: uses single-key object encoding (unchanged behaviour)
    roundtripTest "union non-unit variant (string)"
      unionType
      (inject (name "test") "string" (string "hello")),

    roundtripTest "union non-unit variant (bool)"
      unionType
      (inject (name "test") "bool" (boolean True)),

    -- Unit-valued variant: compact string encoding ("unit" instead of {"unit": {}})
    roundtripTest "union unit variant round-trip"
      unionType
      (inject (name "test") "unit" unit),

    wireShapeTest "union unit variant wire shape"
      unionType
      (inject (name "test") "unit" unit)
      "\"unit\"",

    wireShapeTest "union non-unit variant wire shape"
      unionType
      (inject (name "test") "string" (string "hello"))
      "{\"string\": \"hello\"}",

    -- Backward compatibility: old {"unit": {}} form must still decode correctly
    decodeTest "union unit variant legacy object form"
      unionType
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueObject [("unit", Model.ValueObject [])])))
      (inject (name "test") "unit" unit)]

----------------------------------------
-- Map types (compact object form for string-resolving key types) -- #624
----------------------------------------

-- | EmailAddress = string (a plain alias, dereferenced via the type lookup table)
emailAliasName :: TypedTerm Name
emailAliasName = name "EmailAddress"

emailAliasTypes :: TypedTerm (M.Map Name Type)
emailAliasTypes = Maps.fromList $ Phantoms.list [
  Phantoms.pair emailAliasName T.string]

-- | hydra.core.model.Name-style wrapper: wrap(string)
wrappedStringType :: TypedTerm Type
wrappedStringType = T.wrap (name "WrappedString") T.string

-- | A transitive double wrapper: wrap(wrap(string))
doubleWrappedStringType :: TypedTerm Type
doubleWrappedStringType = T.wrap (name "DoubleWrappedString") wrappedStringType

-- | wrap(alias-to-string): combines both resolution axes
wrappedAliasType :: TypedTerm Type
wrappedAliasType = T.wrap (name "WrappedEmail") (T.variable "EmailAddress")

-- | A single-field record whose only field is a string -- must NOT collapse to compact form
recordKeyType :: TypedTerm Type
recordKeyType = T.record (name "RecordKey") ["value">: T.string]

stringKeyedMap :: TypedTerm Term
stringKeyedMap = Terms.map (Maps.fromList $ Phantoms.list [
  Phantoms.pair (string "a") (int32 1),
  Phantoms.pair (string "b") (int32 2)])

mapRoundtripGroup :: TypedTerm TestGroup
mapRoundtripGroup = subgroup "map types" [
    ------------------------------------
    -- Positive: string-resolving keys use the compact object form
    ------------------------------------

    roundtripTest "map with plain string keys"
      (T.map T.string T.int32)
      stringKeyedMap,

    wireShapeTest "map with plain string keys wire shape"
      (T.map T.string T.int32)
      stringKeyedMap
      "{\"a\": 1, \"b\": 2}",

    wireShapeTest "empty string-keyed map wire shape"
      (T.map T.string T.int32)
      (Terms.map (Maps.fromList $ Phantoms.list ([] :: [TypedTerm (Term, Term)])))
      "{}",

    -- Regression coverage: compactMaps=False must suppress the compact form even for a
    -- string-resolving key type -- this is the setting required by callers reading/writing
    -- dist/json's module-bootstrapping representation (moduleToJson, decodeModuleFromJson,
    -- verify-json-kernel), which broke main when the compact form leaked into it.
    wireShapeTestWithCompactMaps "map with plain string keys, compactMaps=False stays entry-array"
      Literals.false
      (T.map T.string T.int32)
      stringKeyedMap
      "[{\"key\": \"a\", \"value\": 1}, {\"key\": \"b\", \"value\": 2}]",

    roundtripTestWithTypes "map with alias-to-string keys"
      emailAliasTypes
      (T.map (T.variable "EmailAddress") T.int32)
      (Terms.map (Maps.fromList $ Phantoms.list [Phantoms.pair (string "alice@example.com") (int32 1)])),

    wireShapeTest "map with alias-to-string keys wire shape (direct string type, same shape)"
      (T.map T.string T.int32)
      (Terms.map (Maps.fromList $ Phantoms.list [Phantoms.pair (string "alice@example.com") (int32 1)]))
      "{\"alice@example.com\": 1}",

    -- Note: the wrap tag is "test" (the harness's fixed root type name, not the type's own
    -- name "WrappedString") because the encoder/decoder always re-stamp a decoded WrappedTerm
    -- with the ambient tname threaded through toJson/fromJson (see roundtripTest / the record
    -- group's comment above on parametricTypeRoundtripGroup for the same harness quirk).
    roundtripTest "map with wrap(string) keys"
      (T.map wrappedStringType T.int32)
      (Terms.map (Maps.fromList $ Phantoms.list [Phantoms.pair (wrap (name "test") (string "k1")) (int32 1)])),

    wireShapeTest "map with wrap(string) keys wire shape"
      (T.map wrappedStringType T.int32)
      (Terms.map (Maps.fromList $ Phantoms.list [Phantoms.pair (wrap (name "test") (string "k1")) (int32 1)]))
      "{\"k1\": 1}",

    roundtripTest "map with wrap(wrap(string)) keys (transitive)"
      (T.map doubleWrappedStringType T.int32)
      (Terms.map (Maps.fromList $ Phantoms.list [
        Phantoms.pair (wrap (name "test") (wrap (name "test") (string "k1"))) (int32 1)])),

    roundtripTestWithTypes "map with wrap(alias-to-string) keys"
      emailAliasTypes
      (T.map wrappedAliasType T.int32)
      (Terms.map (Maps.fromList $ Phantoms.list [
        Phantoms.pair (wrap (name "test") (string "alice@example.com")) (int32 1)])),

    -- Backward compatibility: legacy entry-array form must still decode for string-keyed maps
    decodeTest "map with plain string keys legacy array form"
      (T.map T.string T.int32)
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueArray [
        Model.ValueObject [("key", Model.ValueString "a"), ("value", Model.ValueNumber 1)],
        Model.ValueObject [("key", Model.ValueString "b"), ("value", Model.ValueNumber 2)]])))
      stringKeyedMap,

    ------------------------------------
    -- Negative: non-string-resolving keys stay entry-array, unchanged
    ------------------------------------

    -- Note: the record's tag is "test" (the harness's fixed root type name), matching the same
    -- decode-retagging quirk as the wrap-keyed tests above.
    roundtripTest "map with record keys stays entry-array (even single-field record)"
      (T.map recordKeyType T.int32)
      (Terms.map (Maps.fromList $ Phantoms.list [
        Phantoms.pair (record (name "test") ["value">: string "k1"]) (int32 1)])),

    wireShapeTest "map with record keys wire shape (unchanged array form)"
      (T.map recordKeyType T.int32)
      (Terms.map (Maps.fromList $ Phantoms.list [
        Phantoms.pair (record (name "RecordKey") ["value">: string "k1"]) (int32 1)]))
      "[{\"key\": {\"value\": \"k1\"}, \"value\": 1}]",

    roundtripTest "map with union keys stays entry-array"
      (T.map unionType T.int32)
      (Terms.map (Maps.fromList $ Phantoms.list [
        Phantoms.pair (inject (name "test") "string" (string "k1")) (int32 1)])),

    roundtripTest "map with list keys stays entry-array"
      (T.map (T.list T.string) T.int32)
      (Terms.map (Maps.fromList $ Phantoms.list [
        Phantoms.pair (list [string "k1"]) (int32 1)])),

    roundtripTest "map with optional keys stays entry-array"
      (T.map (T.optional T.string) T.int32)
      (Terms.map (Maps.fromList $ Phantoms.list [
        Phantoms.pair (optional (just $ string "k1")) (int32 1)]))]

----------------------------------------
-- Variables (#798): a Term.variable at any type-directed position encodes as the reserved
-- single-key object {"@var": "name"}, independent of the expected type.
----------------------------------------

variableRoundtripGroup :: TypedTerm TestGroup
variableRoundtripGroup = subgroup "variables" [
    -- A variable at a literal-typed (here string) position -- the position most at risk of
    -- ambiguity with a real string value under a string-prefix design; the object-key design
    -- has no such ambiguity, which this test and the next one jointly demonstrate.
    roundtripTest "variable at a string-typed position"
      T.string
      (Terms.var "lon42"),

    wireShapeTest "variable at a string-typed position wire shape"
      T.string
      (Terms.var "lon42")
      "{\"@var\": \"lon42\"}",

    -- A real string value that happens to look like the reserved marker's payload is encoded
    -- and decoded as an ordinary string, not misread as a variable -- there is no escaping
    -- rule to apply because the two forms are never shape-ambiguous (a string literal always
    -- encodes as a bare JSON string, never as a single-key object).
    roundtripTest "string value adjacent in shape to the variable marker is unaffected"
      T.string
      (string "@var"),

    wireShapeTest "string value adjacent in shape to the variable marker wire shape"
      T.string
      (string "@var")
      "\"@var\"",

    -- Qualified name
    roundtripTest "variable with a qualified name"
      T.string
      (Terms.var "example.ns.lon42"),

    wireShapeTest "variable with a qualified name wire shape"
      T.string
      (Terms.var "example.ns.lon42")
      "{\"@var\": \"example.ns.lon42\"}",

    -- Record field. Note: like every other roundtripTest case involving a record, the input
    -- term's tag is "test" (the harness's fixed root type name), not the type's own name
    -- "Point" -- the decoder always re-stamps with the ambient tname (see
    -- parametricTypeRoundtripGroup's comment above for the same harness quirk).
    roundtripTest "variable in a record field"
      (T.record (name "Point") ["latitude">: T.float64, "longitude">: T.float64])
      (record (name "test") ["latitude">: float64 47.6, "longitude">: Terms.var "lon42"]),

    -- List element
    roundtripTest "variable as a list element"
      (T.list T.string)
      (list [string "a", Terms.var "b", string "c"]),

    -- Set element
    roundtripTest "variable as a set element"
      (T.set T.string)
      (set [Terms.var "x"]),

    -- Optional payload
    roundtripTest "variable as an optional payload"
      (T.optional T.string)
      (optional (just $ Terms.var "opt1")),

    -- Union payload
    roundtripTest "variable as a union payload"
      unionType
      (inject (name "test") "string" (Terms.var "u1")),

    -- Wrapped-type body
    roundtripTest "variable as a wrapped-type body"
      wrappedStringType
      (wrap (name "test") (Terms.var "w1")),

    -- Map value
    roundtripTest "variable as a map value"
      (T.map T.string T.string)
      (Terms.map (Maps.fromList $ Phantoms.list [
        Phantoms.pair (string "a") (Terms.var "v1")])),

    -- Map key: forces the whole map out of compact form, even for an otherwise
    -- string-resolving key type, per the #798 whole-map-fallback rule. Entry order follows
    -- the Term Ord instance's constructor order (Term.variable sorts after Term.literal), not
    -- insertion order -- confirmed empirically, matching how every other map test in this
    -- file observes Map's key-order iteration rather than assuming insertion order.
    wireShapeTest "variable as a map key forces entry-array form for the whole map"
      (T.map T.string T.int32)
      (Terms.map (Maps.fromList $ Phantoms.list [
        Phantoms.pair (Terms.var "k1") (int32 1),
        Phantoms.pair (string "k2") (int32 2)]))
      "[{\"key\": \"k2\", \"value\": 2}, {\"key\": {\"@var\": \"k1\"}, \"value\": 1}]",

    roundtripTest "variable as a map key round-trips"
      (T.map T.string T.int32)
      (Terms.map (Maps.fromList $ Phantoms.list [
        Phantoms.pair (Terms.var "k1") (int32 1),
        Phantoms.pair (string "k2") (int32 2)])),

    -- Untyped fallback path (toJsonUntyped): an unresolved type variable makes toJson fall
    -- back to untyped encoding (toJsonUntyped), which must also accept a Term.variable. This
    -- is encode-only: fromJson has no untyped decode counterpart (an unresolved type variable
    -- is always a decode error, independent of #798), so this is a wireShapeTest, not a
    -- roundtripTest.
    wireShapeTest "variable encoded via the untyped fallback path"
      (T.variable "Unresolved")
      (Terms.var "lon42")
      "{\"@var\": \"lon42\"}",

    -- Malformed marker: {"@var": <non-string>} is rejected, not silently misdecoded.
    decodeFailureTest "malformed variable marker with a non-string payload is rejected"
      T.string
      (Typed.TypedTerm (EncodeJsonModel.value (Model.ValueObject [("@var", Model.ValueNumber 1)])))]

----------------------------------------
-- Wire shape (encoder output)
----------------------------------------

-- | Pins the exact JSON the encoder emits for each integer precision class.
-- Small integers (including uint32, whose maximum 2^32-1 is well below JS's 2^53-1
-- safe-integer boundary) are emitted as JSON numbers; large integers that may exceed
-- 2^53-1 (int64, uint64, bigint) are emitted as quoted strings to preserve precision.
-- Numeric literals are chosen to avoid the writer's shorter-form scientific notation
-- (e.g. 4000000000 would serialize as "4.0e9"), so the unquoted-number shape is explicit.
wireShapeGroup :: TypedTerm TestGroup
wireShapeGroup = subgroup "wire shape" [
    -- Small integers: JSON numbers (unquoted)
    wireShapeTest "int8" T.int8 (int8 42) "42",
    wireShapeTest "int16" T.int16 (int16 1000) "1000",
    wireShapeTest "int32" T.int32 (int32 100003) "100003",
    wireShapeTest "uint8" T.uint8 (uint8 200) "200",
    wireShapeTest "uint16" T.uint16 (uint16 50003) "50003",
    wireShapeTest "uint32" T.uint32 (uint32 4000000001) "4000000001",

    -- Large integers: quoted strings
    wireShapeTest "int64" T.int64 (int64 1000000000007) "\"1000000000007\"",
    wireShapeTest "uint64" T.uint64 (uint64 1000000000007) "\"1000000000007\"",
    wireShapeTest "bigint" T.bigint (bigint 1000000000007) "\"1000000000007\"",

    -- Field order (HYDRA-JSON-FIELD-ORDER-STABLE): declaration order, not alphabetical
    wireShapeTest "record fields are emitted in declaration order"
      (T.record (name "test") ["zeta">: T.int32, "alpha">: T.string])
      (record (name "test") ["zeta">: int32 1, "alpha">: string "a"])
      "{\"zeta\": 1, \"alpha\": \"a\"}",

    -- Canonical collection order (json-format.md, "Stability of byte order"): ascending, whatever the construction order
    wireShapeTest "set elements are emitted in canonical order"
      (T.set T.int32)
      (set [int32 3, int32 1, int32 2])
      "[1, 2, 3]",
    wireShapeTest "set of strings is emitted in canonical order"
      (T.set T.string)
      (set [string "b", string "a"])
      "[\"a\", \"b\"]",
    wireShapeTest "map entries are emitted in canonical key order"
      (T.map T.int32 T.string)
      (Terms.map (Maps.fromList $ Phantoms.list [
        Phantoms.pair (int32 3) (string "c"),
        Phantoms.pair (int32 1) (string "a")]))
      "[{\"key\": 1, \"value\": \"a\"}, {\"key\": 3, \"value\": \"c\"}]"]
