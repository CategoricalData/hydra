{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Pg.Graphson.Utils where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel hiding (
  elementsToVerticesWithAdjacentEdges, encodeStringValue, encodeTermValue,
  pgElementsToGraphson)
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
import qualified Hydra.Core.Dsl.Errors                      as Error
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
import           Hydra.Sources.Kernel.Types.All
import qualified Hydra.Sources.Pg.Graphson.Syntax as GraphsonSyntax
import qualified Hydra.Sources.Pg.Graphson.Construct as GraphsonConstruct
import qualified Hydra.Sources.Pg.Model as PgModel
import qualified Hydra.Sources.Json.Model as JsonModel
import qualified Hydra.Pg.Graphson.Syntax as G  -- Generated phantom types
import qualified Hydra.Pg.Model as PG            -- Generated PG model types
import qualified Hydra.Core.Json.Model as JM          -- Generated JSON types


ns :: ModuleName
ns = ModuleName "hydra.pg.graphson.utils"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.errors", ModuleName "hydra.core.lib.eithers", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.model", ModuleName "hydra.core.strip", ModuleName "hydra.pg.graphson.construct", ModuleName "hydra.pg.graphson.syntax", ModuleName "hydra.pg.model"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Utility functions for GraphSON encoding and property graph conversion.")}
  where
    definitions = [
      toDefinition (elementsToVerticesWithAdjacentEdges :: TypedTermDefinition ([PG.Element String] -> [PG.VertexWithAdjacentEdges String])),
      toDefinition encodeLiteralValue,
      toDefinition encodeStringValue,
      toDefinition encodeTermValue,
      toDefinition (pgElementsToGraphson :: TypedTermDefinition ((String -> Either Error G.Value) -> [PG.Element String] -> Either Error [JM.Value]))]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

-- | Convert a list of PG elements to vertices with adjacent edges
-- This and pgElementsToGraphson carry `Ord v` + `forall` because their maps are keyed by the
-- polymorphic vertex type `v`, and the generated `Hydra.Core.Dsl.Lib.Maps` exposes the primitive's `Ord`
-- key constraint (the old hand-written `Meta.Lib.Maps` did not). This also forces a placeholder
-- concrete type at registration in `definitions`; `v` is phantom/erased so the choice is arbitrary. See #467.
elementsToVerticesWithAdjacentEdges :: forall v. Ord v => TypedTermDefinition ([PG.Element v] -> [PG.VertexWithAdjacentEdges v])
elementsToVerticesWithAdjacentEdges = define "elementsToVerticesWithAdjacentEdges" $
  doc "Convert a list of property graph elements to a list of vertices with their adjacent edges" $
  "els" ~>
    -- Partition elements into vertices and edges
    "partitioned" <~ (Lists.foldl
      ("acc" ~> "el" ~>
        cases PG._Element Nothing [
          PG._Element_vertex>>: "v" ~>
            pair
              (Lists.cons (var "v") (Pairs.first $ var "acc"))
              (Pairs.second $ var "acc"),
          PG._Element_edge>>: "e" ~>
            pair
              (Pairs.first $ var "acc")
              (Lists.cons (var "e") (Pairs.second $ var "acc"))]
        @@ var "el")
      (pair (list ([] :: [TypedTerm (PG.Vertex v)])) (list ([] :: [TypedTerm (PG.Edge v)])))
      (var "els")) $
    -- Note: foldl with cons reverses the list, so we reverse back to preserve input order
    "vertices" <~ (Lists.reverse $ Pairs.first $ var "partitioned") $
    "edges" <~ (Lists.reverse $ Pairs.second $ var "partitioned") $
    -- Build initial vertex map (vertex id -> VertexWithAdjacentEdges with empty edge lists)
    "vertexMap0" <~ ((Maps.fromList $ Lists.map
      ("v" ~>
        pair
          (project PG._Vertex PG._Vertex_id @@ var "v")
          (record PG._VertexWithAdjacentEdges [
            PG._VertexWithAdjacentEdges_vertex>>: var "v",
            PG._VertexWithAdjacentEdges_ins>>: list ([] :: [TypedTerm (PG.AdjacentEdge v)]),
            PG._VertexWithAdjacentEdges_outs>>: list ([] :: [TypedTerm (PG.AdjacentEdge v)])]))
      (var "vertices")) :: TypedTerm (M.Map v (PG.VertexWithAdjacentEdges v))) $
    -- Add edges to the vertex map
    "vertexMap1" <~ (Lists.foldl
      ("vmap" ~> "edge" ~>
        "label" <~ (project PG._Edge PG._Edge_label @@ var "edge") $
        "edgeId" <~ (project PG._Edge PG._Edge_id @@ var "edge") $
        "outV" <~ (project PG._Edge PG._Edge_out @@ var "edge") $
        "inV" <~ (project PG._Edge PG._Edge_in @@ var "edge") $
        "props" <~ (project PG._Edge PG._Edge_properties @@ var "edge") $
        -- Create adjacent edge for out-vertex (points to in-vertex)
        "adjEdgeOut" <~ (record PG._AdjacentEdge [
          PG._AdjacentEdge_label>>: var "label",
          PG._AdjacentEdge_id>>: var "edgeId",
          PG._AdjacentEdge_vertex>>: var "inV",
          PG._AdjacentEdge_properties>>: var "props"]) $
        -- Create adjacent edge for in-vertex (points to out-vertex)
        "adjEdgeIn" <~ (record PG._AdjacentEdge [
          PG._AdjacentEdge_label>>: var "label",
          PG._AdjacentEdge_id>>: var "edgeId",
          PG._AdjacentEdge_vertex>>: var "outV",
          PG._AdjacentEdge_properties>>: var "props"]) $
        -- Add to out-vertex's outs list
        "vmap1" <~ (Optionals.match (Maps.lookup (var "outV") (var "vmap" :: TypedTerm (M.Map v (PG.VertexWithAdjacentEdges v)))) (var "vmap") ("vae" ~>
            Maps.insert (var "outV")
              (record PG._VertexWithAdjacentEdges [
                PG._VertexWithAdjacentEdges_vertex>>: project PG._VertexWithAdjacentEdges PG._VertexWithAdjacentEdges_vertex @@ var "vae",
                PG._VertexWithAdjacentEdges_ins>>: project PG._VertexWithAdjacentEdges PG._VertexWithAdjacentEdges_ins @@ var "vae",
                PG._VertexWithAdjacentEdges_outs>>: Lists.cons (var "adjEdgeOut") (project PG._VertexWithAdjacentEdges PG._VertexWithAdjacentEdges_outs @@ var "vae")])
              (var "vmap" :: TypedTerm (M.Map v (PG.VertexWithAdjacentEdges v))))) $
        -- Add to in-vertex's ins list
        Optionals.match (Maps.lookup (var "inV") (var "vmap1" :: TypedTerm (M.Map v (PG.VertexWithAdjacentEdges v)))) (var "vmap1") ("vae" ~>
            Maps.insert (var "inV")
              (record PG._VertexWithAdjacentEdges [
                PG._VertexWithAdjacentEdges_vertex>>: project PG._VertexWithAdjacentEdges PG._VertexWithAdjacentEdges_vertex @@ var "vae",
                PG._VertexWithAdjacentEdges_ins>>: Lists.cons (var "adjEdgeIn") (project PG._VertexWithAdjacentEdges PG._VertexWithAdjacentEdges_ins @@ var "vae"),
                PG._VertexWithAdjacentEdges_outs>>: project PG._VertexWithAdjacentEdges PG._VertexWithAdjacentEdges_outs @@ var "vae"])
              (var "vmap1" :: TypedTerm (M.Map v (PG.VertexWithAdjacentEdges v)))))
      (var "vertexMap0")
      (var "edges")) $
    Maps.elems (var "vertexMap1" :: TypedTerm (M.Map v (PG.VertexWithAdjacentEdges v)))

-- | Encode a String value to GraphSON
encodeStringValue :: TypedTermDefinition (String -> Either Error G.Value)
encodeStringValue = define "encodeStringValue" $
  doc "Encode a String value as a GraphSON Value" $
  "s" ~>
    right $ inject G._Value G._Value_string (var "s")

-- | Encode a Literal value to GraphSON
encodeLiteralValue :: TypedTermDefinition (Literal -> Either Error G.Value)
encodeLiteralValue = define "encodeLiteralValue" $
  doc ("Encode a Hydra Literal as a GraphSON Value. Every integer width and decimal maps to one "
    <> "of the modeled Value slots (byte/short/integer/long/char/bigInteger/bigDecimal); int8 and "
    <> "uint16 have no dedicated GraphSON slot and widen through bigint into short/char "
    <> "respectively.") $
  "lit" ~>
    cases _Literal (Just $ left (Error.errorOther $ Error.otherError (string "unsupported literal type for GraphSON encoding"))) [
      _Literal_binary>>: "b" ~>
        right $ inject G._Value G._Value_binary (Literals.binaryToBase64 $ var "b"),
      _Literal_boolean>>: "b" ~>
        right $ inject G._Value G._Value_boolean (var "b"),
      _Literal_float>>: "fv" ~>
        cases _FloatValue (Just $ left (Error.errorOther $ Error.otherError (string "unsupported float type"))) [
          _FloatValue_float32>>: "f" ~>
            right $ inject G._Value G._Value_float
              (inject G._FloatValue G._FloatValue_finite (var "f")),
          _FloatValue_float64>>: "f" ~>
            right $ inject G._Value G._Value_double
              (inject G._DoubleValue G._DoubleValue_finite (var "f"))]
        @@ var "fv",
      _Literal_integer>>: "iv" ~>
        cases _IntegerValue (Just $ left (Error.errorOther $ Error.otherError (string "unsupported integer type"))) [
          _IntegerValue_bigint>>: "i" ~>
            right $ inject G._Value G._Value_bigInteger (var "i"),
          _IntegerValue_int8>>: "i" ~>
            right $ inject G._Value G._Value_short (Literals.bigintToInt16 $ Literals.int8ToBigint $ var "i"),
          _IntegerValue_int16>>: "i" ~>
            right $ inject G._Value G._Value_short (var "i"),
          _IntegerValue_int32>>: "i" ~>
            right $ inject G._Value G._Value_integer (var "i"),
          _IntegerValue_int64>>: "i" ~>
            right $ inject G._Value G._Value_long (var "i"),
          _IntegerValue_uint8>>: "i" ~>
            right $ inject G._Value G._Value_byte (var "i"),
          _IntegerValue_uint16>>: "i" ~>
            right $ inject G._Value G._Value_char (Literals.bigintToUint32 $ Literals.uint16ToBigint $ var "i"),
          _IntegerValue_uint32>>: "i" ~>
            right $ inject G._Value G._Value_char (var "i"),
          _IntegerValue_uint64>>: "i" ~>
            right $ inject G._Value G._Value_bigInteger (Literals.uint64ToBigint $ var "i")]
        @@ var "iv",
      _Literal_decimal>>: "d" ~>
        right $ inject G._Value G._Value_bigDecimal (wrap G._BigDecimalValue (Literals.printDecimal $ var "d")),
      _Literal_string>>: "s" ~>
        right $ inject G._Value G._Value_string (var "s")]
    @@ var "lit"

-- | Encode a Term value to GraphSON
encodeTermValue :: TypedTermDefinition (Term -> Either Error G.Value)
encodeTermValue = define "encodeTermValue" $
  doc "Encode a Hydra Term as a GraphSON Value. Supports literals and unit values." $
  "term" ~>
    cases _Term (Just $ left (Error.errorOther $ Error.otherError (string "unsupported term variant for GraphSON encoding"))) [
      _Term_literal>>: "lit" ~>
        (encodeLiteralValue :: TypedTermDefinition (Literal -> Either Error G.Value)) @@ var "lit",
      _Term_unit>>: constant $
        right $ injectUnit G._Value G._Value_null]
    @@ (Strip.deannotateTerm @@ var "term")

-- Type references
gson :: String -> Type
gson = Bootstrap.typeref GraphsonSyntax.ns

jsonValue :: Type
jsonValue = Bootstrap.typeref JsonModel.ns "Value"

pg :: String -> Type
pg = Bootstrap.typeref PgModel.ns

-- | Convert PG elements to GraphSON JSON values
pgElementsToGraphson :: forall v. Ord v => TypedTermDefinition ((v -> Either Error G.Value) -> [PG.Element v] -> Either Error [JM.Value])
pgElementsToGraphson = define "pgElementsToGraphson" $
  doc "Convert property graph elements to a list of GraphSON JSON values" $
  "encodeValue" ~> "els" ~>
    Eithers.mapList
      (GraphsonConstruct.pgVertexWithAdjacentEdgesToJson @@ var "encodeValue")
      ((elementsToVerticesWithAdjacentEdges :: TypedTermDefinition ([PG.Element v] -> [PG.VertexWithAdjacentEdges v])) @@ var "els")
