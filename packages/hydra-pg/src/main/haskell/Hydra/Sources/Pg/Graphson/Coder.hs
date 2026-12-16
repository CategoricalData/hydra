{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Pg.Graphson.Coder where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel hiding (
  adjacentEdgeToJson, doubleValueToJson, edgeMapToJson, edgePropertyMapToJson,
  floatValueToJson, mapToJson, toJsonObject, typedValueToJson, valueToJson,
  vertexPropertyMapToJson, vertexPropertyValueToJson, vertexToJson)
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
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
import           Hydra.Sources.Kernel.Types.All
import qualified Hydra.Sources.Pg.Graphson.Syntax as GraphsonSyntax
import qualified Hydra.Sources.Json.Model as JsonModel
import qualified Hydra.Pg.Graphson.Syntax as G  -- Generated phantom types
import qualified Hydra.Core.Json.Model as JM         -- Generated JSON types


ns :: ModuleName
ns = ModuleName "hydra.pg.graphson.coder"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.json.model", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.lib.strings", ModuleName "hydra.pg.graphson.syntax"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Encoding functions for converting GraphSON syntax to JSON.")}
  where
    definitions = [
      toDefinition adjacentEdgeToJson,
      toDefinition doubleValueToJson,
      toDefinition edgeMapToJson,
      toDefinition edgePropertyMapToJson,
      toDefinition floatValueToJson,
      toDefinition mapToJson,
      toDefinition toJsonObject,
      toDefinition typedValueToJson,
      toDefinition valueToJson,
      toDefinition vertexPropertyMapToJson,
      toDefinition vertexPropertyValueToJson,
      toDefinition vertexToJson]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

-- | Convert an AdjacentEdge to JSON
adjacentEdgeToJson :: TypedTermDefinition (Bool -> G.AdjacentEdge -> JM.Value)
adjacentEdgeToJson = define "adjacentEdgeToJson" $
  doc "Convert a GraphSON AdjacentEdge to a JSON Value. The Bool indicates whether this is an outgoing edge." $
  "out" ~> "ae" ~>
    toJsonObject @@ list [
      pair (string "id") (just $ valueToJson @@ (project G._AdjacentEdge G._AdjacentEdge_id @@ var "ae")),
      pair (string "inV") (Logic.ifElse (var "out")
        (just $ valueToJson @@ (project G._AdjacentEdge G._AdjacentEdge_vertexId @@ var "ae"))
        nothing),
      pair (string "outV") (Logic.ifElse (var "out")
        nothing
        (just $ valueToJson @@ (project G._AdjacentEdge G._AdjacentEdge_vertexId @@ var "ae"))),
      pair (string "properties") (edgePropertyMapToJson @@ (project G._AdjacentEdge G._AdjacentEdge_properties @@ var "ae"))]

-- | Convert a DoubleValue to JSON
doubleValueToJson :: TypedTermDefinition (G.DoubleValue -> JM.Value)
doubleValueToJson = define "doubleValueToJson" $
  doc "Convert a GraphSON DoubleValue to a JSON Value" $
  cases G._DoubleValue Nothing [
    G._DoubleValue_finite>>: "d" ~> Json.valueNumber (Literals.float64ToDecimal $ var "d"),
    G._DoubleValue_infinity>>: constant $ Json.valueString (string "Infinity"),
    G._DoubleValue_negativeInfinity>>: constant $ Json.valueString (string "-Infinity"),
    G._DoubleValue_notANumber>>: constant $ Json.valueString (string "NaN")]

-- | Convert edge map to JSON
edgeMapToJson :: TypedTermDefinition (Bool -> M.Map G.EdgeLabel [G.AdjacentEdge] -> Maybe JM.Value)
edgeMapToJson = define "edgeMapToJson" $
  doc "Convert a map of edges by label to an optional JSON Value" $
  "out" ~> "m" ~>
    Logic.ifElse (Maps.isEmpty (var "m" :: TypedTerm (M.Map G.EdgeLabel [G.AdjacentEdge])))
      nothing
      (just $ Json.valueObject $ Lists.map
        ("p" ~> pair
          (unwrap G._EdgeLabel @@ (Pairs.first $ var "p"))
          (Json.valueArray $ Lists.map (adjacentEdgeToJson @@ var "out") (Pairs.second $ var "p")))
        (Maps.toList (var "m" :: TypedTerm (M.Map G.EdgeLabel [G.AdjacentEdge]))))

-- | Convert edge properties map to JSON
edgePropertyMapToJson :: TypedTermDefinition (M.Map G.PropertyKey G.Value -> Maybe JM.Value)
edgePropertyMapToJson = define "edgePropertyMapToJson" $
  doc "Convert a map of edge properties to an optional JSON Value" $
  "m" ~>
    Logic.ifElse (Maps.isEmpty (var "m" :: TypedTerm (M.Map G.PropertyKey G.Value)))
      nothing
      (just $ Json.valueObject $ Lists.map
        ("p" ~> pair
          (unwrap G._PropertyKey @@ (Pairs.first $ var "p"))
          (valueToJson @@ (Pairs.second $ var "p")))
        (Maps.toList (var "m" :: TypedTerm (M.Map G.PropertyKey G.Value))))

-- | Convert a FloatValue to JSON
floatValueToJson :: TypedTermDefinition (G.FloatValue -> JM.Value)
floatValueToJson = define "floatValueToJson" $
  doc "Convert a GraphSON FloatValue to a JSON Value" $
  cases G._FloatValue Nothing [
    G._FloatValue_finite>>: "f" ~> Json.valueNumber (Literals.float32ToDecimal $ var "f"),
    G._FloatValue_infinity>>: constant $ Json.valueString (string "Infinity"),
    G._FloatValue_negativeInfinity>>: constant $ Json.valueString (string "-Infinity"),
    G._FloatValue_notANumber>>: constant $ Json.valueString (string "NaN")]

-- Type references
gson :: String -> Type
gson = Bootstrap.typeref GraphsonSyntax.ns

jsonValue :: Type
jsonValue = Bootstrap.typeref JsonModel.ns "Value"

-- | Convert a GraphSON Map to JSON
mapToJson :: TypedTermDefinition (G.Map -> JM.Value)
mapToJson = define "mapToJson" $
  doc "Convert a GraphSON Map to a JSON array of alternating keys and values" $
  "m" ~>
    Json.valueArray $ Lists.concat $ Lists.map
      ("vp" ~> list [
        valueToJson @@ (project G._ValuePair G._ValuePair_first @@ var "vp"),
        valueToJson @@ (project G._ValuePair G._ValuePair_second @@ var "vp")])
      (unwrap G._Map @@ var "m")

-- | Create a JSON object from a list of key-value pairs, filtering out Nothing values
toJsonObject :: TypedTermDefinition ([(String, Maybe JM.Value)] -> JM.Value)
toJsonObject = define "toJsonObject" $
  doc "Create a JSON object from a list of key-value pairs, filtering out Nothing values" $
  "pairs" ~>
    Json.valueObject $ Optionals.givens $ Lists.map
      ("p" ~> Optionals.map
        ("v" ~> pair (Pairs.first $ var "p") (var "v"))
        (Pairs.second $ var "p"))
      (var "pairs")

-- | Create a typed JSON object with @type and @value fields
typedValueToJson :: TypedTermDefinition (String -> JM.Value -> JM.Value)
typedValueToJson = define "typedValueToJson" $
  doc "Create a typed JSON object with @type and @value fields" $
  "typeName" ~> "valueJson" ~>
    toJsonObject @@ list [
      pair (string "@type") (just $ Json.valueString $ var "typeName"),
      pair (string "@value") (just $ var "valueJson")]

-- | Convert a GraphSON Value to JSON
valueToJson :: TypedTermDefinition (G.Value -> JM.Value)
valueToJson = define "valueToJson" $
  doc "Convert a GraphSON Value to a JSON Value" $
  cases G._Value Nothing [
    G._Value_bigDecimal>>: "bd" ~>
      typedValueToJson @@ string "gx:BigDecimal" @@ (Json.valueString $ unwrap G._BigDecimalValue @@ var "bd"),
    G._Value_bigInteger>>: "i" ~>
      typedValueToJson @@ string "gx:BigInteger" @@ (Json.valueNumber $ Literals.bigintToDecimal $ var "i"),
    -- Note: binary is represented as base64-encoded string in GraphSON
    G._Value_binary>>: "b" ~>
      typedValueToJson @@ string "gx:ByteBuffer" @@ (Json.valueString $ var "b"),
    G._Value_boolean>>: "b" ~> Json.valueBoolean (var "b"),
    G._Value_byte>>: "b" ~>
      typedValueToJson @@ string "gx:Byte" @@ (Json.valueNumber $ Literals.bigintToDecimal $ Literals.uint8ToBigint $ var "b"),
    G._Value_char>>: "c" ~>
      typedValueToJson @@ string "gx:Char" @@ (Json.valueString $ Strings.fromList $ Lists.singleton $ Literals.bigintToInt32 $ Literals.uint32ToBigint $ var "c"),
    G._Value_composite>>: "ctv" ~>
      typedValueToJson
        @@ (unwrap G._TypeName @@ (project G._CompositeTypedValue G._CompositeTypedValue_type @@ var "ctv"))
        @@ (mapToJson @@ (project G._CompositeTypedValue G._CompositeTypedValue_fields @@ var "ctv")),
    G._Value_dateTime>>: "dt" ~>
      typedValueToJson @@ string "g:Date" @@ (Json.valueString $ unwrap G._DateTime @@ var "dt"),
    G._Value_double>>: "dv" ~>
      typedValueToJson @@ string "g:Double" @@ (doubleValueToJson @@ var "dv"),
    G._Value_duration>>: "dur" ~>
      typedValueToJson @@ string "gx:Duration" @@ (Json.valueString $ unwrap G._Duration @@ var "dur"),
    G._Value_float>>: "fv" ~>
      typedValueToJson @@ string "g:Float" @@ (floatValueToJson @@ var "fv"),
    G._Value_integer>>: "i" ~>
      typedValueToJson @@ string "g:Int32" @@ (Json.valueNumber $ Literals.bigintToDecimal $ Literals.int32ToBigint $ var "i"),
    G._Value_list>>: "vals" ~>
      typedValueToJson @@ string "g:List" @@ (Json.valueArray $ Lists.map (asTerm valueToJson) $ var "vals"),
    G._Value_long>>: "l" ~>
      typedValueToJson @@ string "g:Int64" @@ (Json.valueNumber $ Literals.bigintToDecimal $ Literals.int64ToBigint $ var "l"),
    G._Value_map>>: "m" ~>
      typedValueToJson @@ string "g:Map" @@ (mapToJson @@ var "m"),
    G._Value_null>>: constant Json.valueNull,
    G._Value_primitive>>: "ptv" ~>
      typedValueToJson @@ string "g:PrimitivePdt" @@ (Json.valueString $ project G._PrimitiveTypedValue G._PrimitiveTypedValue_value @@ var "ptv"),
    G._Value_set>>: "vals" ~>
      typedValueToJson @@ string "g:Set" @@ (Json.valueArray $ Lists.map (asTerm valueToJson) $ var "vals"),
    G._Value_short>>: "i" ~>
      typedValueToJson @@ string "gx:Int16" @@ (Json.valueNumber $ Literals.bigintToDecimal $ Literals.int16ToBigint $ var "i"),
    G._Value_string>>: "s" ~> Json.valueString (var "s"),
    G._Value_uuid>>: "u" ~>
      typedValueToJson @@ string "g:UUID" @@ (Json.valueString $ unwrap G._Uuid @@ var "u")]

-- | Convert vertex properties map to JSON
vertexPropertyMapToJson :: TypedTermDefinition (M.Map G.PropertyKey [G.VertexPropertyValue] -> Maybe JM.Value)
vertexPropertyMapToJson = define "vertexPropertyMapToJson" $
  doc "Convert a map of vertex properties to an optional JSON Value" $
  "m" ~>
    Logic.ifElse (Maps.isEmpty (var "m" :: TypedTerm (M.Map G.PropertyKey [G.VertexPropertyValue])))
      nothing
      (just $ Json.valueObject $ Lists.map
        ("p" ~> pair
          (unwrap G._PropertyKey @@ (Pairs.first $ var "p"))
          (Json.valueArray $ Lists.map (asTerm vertexPropertyValueToJson) (Pairs.second $ var "p")))
        (Maps.toList (var "m" :: TypedTerm (M.Map G.PropertyKey [G.VertexPropertyValue]))))

-- | Convert a VertexPropertyValue to JSON
vertexPropertyValueToJson :: TypedTermDefinition (G.VertexPropertyValue -> JM.Value)
vertexPropertyValueToJson = define "vertexPropertyValueToJson" $
  doc "Convert a GraphSON VertexPropertyValue to a JSON Value" $
  "vpv" ~>
    toJsonObject @@ list [
      pair (string "id") (Optionals.map (asTerm valueToJson) $ project G._VertexPropertyValue G._VertexPropertyValue_id @@ var "vpv"),
      pair (string "value") (just $ valueToJson @@ (project G._VertexPropertyValue G._VertexPropertyValue_value @@ var "vpv"))]

-- | Convert a GraphSON Vertex to JSON
vertexToJson :: TypedTermDefinition (G.Vertex -> JM.Value)
vertexToJson = define "vertexToJson" $
  doc "Convert a GraphSON Vertex to a JSON Value" $
  "v" ~>
    toJsonObject @@ list [
      pair (string "id") (just $ valueToJson @@ (project G._Vertex G._Vertex_id @@ var "v")),
      pair (string "label") (Optionals.map
        ("lbl" ~> Json.valueString $ unwrap G._VertexLabel @@ var "lbl")
        (project G._Vertex G._Vertex_label @@ var "v")),
      pair (string "inE") (edgeMapToJson @@ boolean False @@ (project G._Vertex G._Vertex_inEdges @@ var "v")),
      pair (string "outE") (edgeMapToJson @@ boolean True @@ (project G._Vertex G._Vertex_outEdges @@ var "v")),
      pair (string "properties") (vertexPropertyMapToJson @@ (project G._Vertex G._Vertex_properties @@ var "v"))]
