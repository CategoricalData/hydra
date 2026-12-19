module Hydra.Sources.Avro.Schema where

-- Standard imports for type-level sources outside of the kernel
import           Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Dsl.Annotations
import           Hydra.Core.Overlay.Haskell.Bootstrap
import           Hydra.Core.Overlay.Haskell.Dsl.Types                 ((>:))
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types                 as T
import qualified Hydra.Sources.Kernel.Types.Core as Core
import qualified Data.List                       as L
import qualified Data.Map                        as M
import qualified Data.Set                        as S
import qualified Data.Maybe                      as Y

-- Additional imports
import qualified Hydra.Sources.Json.Model        as JsonModel


ns :: ModuleName
ns = ModuleName "hydra.ext.avro.schema"

define :: String -> Type -> TypeDefinition
define = defineType ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = (DefinitionType <$> definitions),
            moduleDependencies = unqualifiedDep <$> [
              ModuleName "hydra.core.json.model"],
            moduleMetadata = descriptionMetadata (Just ("A model for Avro schemas. Based on the Avro 1.11.1 specification:\n" ++
      "  https://avro.apache.org/docs/1.11.1/specification"))}
  where
    definitions = [
      array_,
      enum_,
      field_,
      fixed_,
      map_,
      named,
      namedType,
      order,
      primitive,
      record_,
      schema,
      union_]

array_ :: TypeDefinition
array_ = define "Array" $
  doc "An Avro array schema" $
  T.record [
    "items">: avro "Schema"]

avro :: String -> Type
avro = typeref ns

enum_ :: TypeDefinition
enum_ = define "Enum" $
  doc "An Avro enum schema" $
  T.record [
    "symbols">:
      doc ("a JSON array, listing symbols, as JSON strings. All symbols in an enum must be unique; " ++
        "duplicates are prohibited. Every symbol must match the regular expression [A-Za-z_][A-Za-z0-9_]* " ++
        "(the same requirement as for names)") $
      T.list T.string,
    "default">:
      doc ("A default value for this enumeration, used during resolution when the reader encounters " ++
        "a symbol from the writer that isn't defined in the reader's schema. " ++
        "The value provided here must be a JSON string that's a member of the symbols array") $
      T.optional T.string]

field_ :: TypeDefinition
field_ = define "Field" $
  doc "An Avro record field" $
  T.record [
    "name">:
      doc "a JSON string providing the name of the field"
      T.string,
    "doc">:
      doc "a JSON string describing this field for users" $
      T.optional T.string,
    "type">:
      doc "a schema" $
      avro "Schema",
    "default">:
      doc "default value for this field, only used when reading instances that lack the field for schema evolution purposes" $
      T.optional $ json "Value",
    "order">:
      doc "specifies how this field impacts sort ordering of this record" $
      T.optional $ avro "Order",
    "aliases">:
      doc "a JSON array of strings, providing alternate names for this field" $
      T.optional $ T.list T.string,
    "annotations">:
      doc "Any additional key/value pairs attached to the field" $
      T.map T.string $ json "Value"]

fixed_ :: TypeDefinition
fixed_ = define "Fixed" $
  doc "An Avro fixed-size binary schema" $
  T.record [
    "size">:
      doc "an integer, specifying the number of bytes per value"
      T.int32]

json :: String -> Type
json = typeref $ JsonModel.ns

map_ :: TypeDefinition
map_ = define "Map" $
  doc "An Avro map schema" $
  T.record [
    "values">: avro "Schema"]

named :: TypeDefinition
named = define "Named" $
  doc "An Avro named schema: enum, fixed, or record" $
  T.record [
    "name">:
      doc "a string naming this schema"
      T.string,
    "namespace">:
      doc "a string that qualifies the name" $
      T.optional T.string,
    "aliases">:
      doc "a JSON array of strings, providing alternate names for this schema" $
      T.optional $ T.list T.string,
    "doc">:
      doc "a JSON string providing documentation to the user of this schema" $
      T.optional T.string,
    "type">: avro "NamedType",
    "annotations">:
      doc "Any additional key/value pairs attached to the type" $
      T.map T.string $ json "Value"]

namedType :: TypeDefinition
namedType = define "NamedType" $
  doc "The type-specific content of an Avro named schema" $
  T.union [
    "enum">: avro "Enum",
    "fixed">: avro "Fixed",
    "record">: avro "Record"]

order :: TypeDefinition
order = define "Order" $
  doc "Specifies how a field impacts sort ordering of its enclosing record" $
  T.enum ["ascending", "descending", "ignore"]

primitive :: TypeDefinition
primitive = define "Primitive" $
  doc "An Avro primitive type" $
  T.union [
    "null">:
      doc "no value" T.unit,
    "boolean">:
      doc "A binary value" T.unit,
    "int">:
      doc "32-bit signed integer" T.unit,
    "long">:
      doc "64-bit signed integer" T.unit,
    "float">:
      doc "single precision (32-bit) IEEE 754 floating-point number" T.unit,
    "double">:
      doc "double precision (64-bit) IEEE 754 floating-point number" T.unit,
    "bytes">:
      doc "sequence of 8-bit unsigned bytes" T.unit,
    "string">:
      doc "unicode character sequence" T.unit]

record_ :: TypeDefinition
record_ = define "Record" $
  doc "An Avro record schema" $
  T.record [
    "fields">:
      doc "a JSON array, listing fields" $
      T.list $ avro "Field"]

schema :: TypeDefinition
schema = define "Schema" $
  doc "An Avro schema, in any of its forms" $
  T.union [
    "array">: avro "Array",
    "map">: avro "Map",
    "named">: avro "Named",
    "primitive">: avro "Primitive",
    "reference">: -- Note: "reference" is not described in the Avro specification; this has been added
      doc "A reference by name to a previously defined type" T.string,
    "union">: avro "Union"
  ]

union_ :: TypeDefinition
union_ = define "Union" $
  doc "An Avro union schema: a list of alternative schemas" $
  T.wrap $ T.list $ avro "Schema"
