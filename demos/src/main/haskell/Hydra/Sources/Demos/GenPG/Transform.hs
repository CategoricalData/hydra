{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Demos.GenPG.Transform where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
import Hydra.Core.Overlay.Haskell.Libraries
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
import qualified Hydra.Core.Dsl.Errors                      as Error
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
import qualified Hydra.Sources.Kernel.Terms.Rewriting      as Rewriting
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
import qualified Hydra.Sources.Kernel.Types.Tabular as TabularModel
import qualified Hydra.Sources.Kernel.Types.Relational as RelationalModel
import qualified Hydra.Sources.Pg.Model as PgModel
import qualified Hydra.Pg.Model as PG            -- Generated PG model types
import qualified Hydra.Core.Tabular as Tab            -- Generated tabular types
import qualified Hydra.Core.Relational as Rel         -- Generated relational types


ns :: ModuleName
ns = ModuleName "hydra.pg.demos.genpg.transform"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.coders", ModuleName "hydra.core.extract.model", ModuleName "hydra.core.lib.chars", ModuleName "hydra.core.lib.eithers", ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.model", ModuleName "hydra.core.reduction", ModuleName "hydra.core.relational", ModuleName "hydra.core.rewriting", ModuleName "hydra.core.strip", ModuleName "hydra.core.tabular", ModuleName "hydra.pg.model"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Functions for transforming property graph mappings into property graph elements.")}
  where
    definitions = [
      toDefinition concatPairs,
      toDefinition decodeCell,
      toDefinition decodeRow,
      toDefinition decodeTable,
      toDefinition elementIsEdge,
      toDefinition elementIsVertex,
      toDefinition elementSpecsByTable,
      toDefinition evaluateEdge,
      toDefinition evaluateProperties,
      toDefinition evaluateVertex,
      toDefinition findTablesInTerm,
      toDefinition findTablesInTerms,
      toDefinition listAny,
      toDefinition makeLazyGraph,
      toDefinition normalizeField,
      toDefinition parseCsvChar,
      toDefinition parseCsvLine,
      toDefinition parseSingleLine,
      toDefinition parseTableLines,
      toDefinition stripWhitespace,
      toDefinition tableForEdge,
      toDefinition tableForVertex,
      toDefinition tableTypesByName,
      toDefinition termRowToRecord,
      toDefinition transformRecord,
      toDefinition transformTableRows]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

-- Type references
pg :: String -> Type
pg = Bootstrap.typeref PgModel.ns

tab :: String -> Type
tab = Bootstrap.typeref TabularModel.ns

-- | Evaluate properties by applying each spec to the record and extracting optional values
evaluateProperties :: TypedTermDefinition (InferenceContext -> Graph -> M.Map PG.PropertyKey Term -> Term -> Either Error (M.Map PG.PropertyKey Term))
evaluateProperties = define "evaluateProperties" $
  doc "Evaluate property specifications against a record term" $
  "cx" ~> "g" ~> "specs" ~> "record" ~>
    -- Lift the match extractor outside the inner lambda to avoid Python inline match issues
    -- This takes the key as parameter so it doesn't need to capture it
    "extractMaybe" <~ ("k" ~> "term" ~>
      cases _Term Nothing [
        _Term_optional>>: "mv" ~>
          right $ Optionals.map ("v" ~> pair (var "k") (var "v")) (var "mv")]
      @@ var "term") $
    Eithers.map
      ("pairs" ~> ((Maps.fromList $ Optionals.givens $ var "pairs") :: TypedTerm (M.Map PG.PropertyKey Term)))
      (Eithers.mapList
        ("pair" ~>
          "k" <~ Pairs.first (var "pair") $
          "spec" <~ Pairs.second (var "pair") $
          Eithers.bind
            (Reduction.reduceTerm @@ var "cx" @@ var "g" @@ boolean True @@ (Core.termApplication $ Core.application (var "spec") (var "record")))
            ("value" ~> var "extractMaybe" @@ var "k" @@ (Strip.deannotateTerm @@ var "value")))
        (Maps.toList $ (var "specs" :: TypedTerm (M.Map PG.PropertyKey Term))))

-- | Evaluate an edge specification against a record term
evaluateEdge :: TypedTermDefinition (InferenceContext -> Graph -> PG.Edge Term -> Term -> Either Error (Maybe (PG.Edge Term)))
evaluateEdge = define "evaluateEdge" $
  doc "Evaluate an edge specification against a record term to produce an optional edge" $
  "cx" ~> "g" ~> "edgeSpec" ~> "record" ~>
    "label" <~ (project PG._Edge PG._Edge_label @@ var "edgeSpec") $
    "idSpec" <~ (project PG._Edge PG._Edge_id @@ var "edgeSpec") $
    "outSpec" <~ (project PG._Edge PG._Edge_out @@ var "edgeSpec") $
    "inSpec" <~ (project PG._Edge PG._Edge_in @@ var "edgeSpec") $
    "propSpecs" <~ (project PG._Edge PG._Edge_properties @@ var "edgeSpec") $
    Eithers.bind
      (Reduction.reduceTerm @@ var "cx" @@ var "g" @@ boolean True @@ (Core.termApplication $ Core.application (var "idSpec") (var "record")))
      ("id" ~>
        Eithers.bind
          (Eithers.bind
            (Reduction.reduceTerm @@ var "cx" @@ var "g" @@ boolean True @@ (Core.termApplication $ Core.application (var "outSpec") (var "record")))
            ("__term" ~>
              ExtractCore.optionalTerm @@ ("t" ~> right (var "t")) @@ var "g" @@ var "__term"))
          ("mOutId" ~>
            Eithers.bind
              (Eithers.bind
                (Reduction.reduceTerm @@ var "cx" @@ var "g" @@ boolean True @@ (Core.termApplication $ Core.application (var "inSpec") (var "record")))
                ("__term" ~>
                  ExtractCore.optionalTerm @@ ("t" ~> right (var "t")) @@ var "g" @@ var "__term"))
              ("mInId" ~>
                Eithers.bind
                  (evaluateProperties @@ var "cx" @@ var "g" @@ var "propSpecs" @@ var "record")
                  ("props" ~>
                    right $
                      Optionals.bind (var "mOutId")
                        ("outId" ~>
                          Optionals.map
                            ("inId" ~>
                              record PG._Edge [
                                PG._Edge_label>>: var "label",
                                PG._Edge_id>>: var "id",
                                PG._Edge_out>>: var "outId",
                                PG._Edge_in>>: var "inId",
                                PG._Edge_properties>>: var "props"])
                            (var "mInId"))))))

-- | Evaluate a vertex specification against a record term
evaluateVertex :: TypedTermDefinition (InferenceContext -> Graph -> PG.Vertex Term -> Term -> Either Error (Maybe (PG.Vertex Term)))
evaluateVertex = define "evaluateVertex" $
  doc "Evaluate a vertex specification against a record term to produce an optional vertex" $
  "cx" ~> "g" ~> "vertexSpec" ~> "record" ~>
    "label" <~ (project PG._Vertex PG._Vertex_label @@ var "vertexSpec") $
    "idSpec" <~ (project PG._Vertex PG._Vertex_id @@ var "vertexSpec") $
    "propSpecs" <~ (project PG._Vertex PG._Vertex_properties @@ var "vertexSpec") $
    Eithers.bind
      (Eithers.bind
        (Reduction.reduceTerm @@ var "cx" @@ var "g" @@ boolean True @@ (Core.termApplication $ Core.application (var "idSpec") (var "record")))
        ("__term" ~>
          ExtractCore.optionalTerm @@ ("t" ~> right (var "t")) @@ var "g" @@ var "__term"))
      ("mId" ~>
        Eithers.bind
          (evaluateProperties @@ var "cx" @@ var "g" @@ var "propSpecs" @@ var "record")
          ("props" ~>
            right $
              Optionals.map
                ("id" ~>
                  record PG._Vertex [
                    PG._Vertex_label>>: var "label",
                    PG._Vertex_id>>: var "id",
                    PG._Vertex_properties>>: var "props"])
                (var "mId")))

-- | Check if an element is an edge
elementIsEdge :: TypedTermDefinition (PG.Element a -> Bool)
elementIsEdge = define "elementIsEdge" $
  doc "Check if an element is an edge" $
  "el" ~>
    cases PG._Element (Just $ boolean False) [
      PG._Element_edge>>: constant $ boolean True]
    @@ var "el"

-- | Check if an element is a vertex
elementIsVertex :: TypedTermDefinition (PG.Element a -> Bool)
elementIsVertex = define "elementIsVertex" $
  doc "Check if an element is a vertex" $
  "el" ~>
    cases PG._Element (Just $ boolean False) [
      PG._Element_vertex>>: constant $ boolean True]
    @@ var "el"

-- | Find table names referenced in a term by looking for record projections
findTablesInTerm :: TypedTermDefinition (Term -> S.Set String)
findTablesInTerm = define "findTablesInTerm" $
  doc "Find table names referenced in a term by looking for record projections" $
  "term" ~>
    Rewriting.foldOverTerm @@ Coders.traversalOrderPre
      @@ ("names" ~> "t" ~>
        cases _Term (Just $ var "names") [
          _Term_project>>: "proj" ~>
            Sets.insert
              (Core.unName (project _Projection _Projection_typeName @@ var "proj"))
              (var "names")]
        @@ var "t")
      @@ (Sets.empty :: TypedTerm (S.Set String))
      @@ var "term"

-- | Find table names referenced in multiple terms
findTablesInTerms :: TypedTermDefinition ([Term] -> S.Set String)
findTablesInTerms = define "findTablesInTerms" $
  doc "Find table names referenced in multiple terms" $
  "terms" ~>
    Sets.unions $ Lists.map (asTerm findTablesInTerm) (var "terms")

-- | Get the table name for an edge specification
tableForEdge :: TypedTermDefinition (PG.Edge Term -> Either String String)
tableForEdge = define "tableForEdge" $
  doc "Get the table name for an edge specification. Returns an error if not exactly one table is referenced." $
  "edge" ~>
    "label" <~ (project PG._Edge PG._Edge_label @@ var "edge") $
    "id" <~ (project PG._Edge PG._Edge_id @@ var "edge") $
    "outId" <~ (project PG._Edge PG._Edge_out @@ var "edge") $
    "inId" <~ (project PG._Edge PG._Edge_in @@ var "edge") $
    "props" <~ (project PG._Edge PG._Edge_properties @@ var "edge") $
    "tables" <~ (findTablesInTerms @@ Lists.concat2
      (list [var "id", var "outId", var "inId"])
      (Maps.elems $ (var "props" :: TypedTerm (M.Map PG.PropertyKey Term)))) $
    Logic.ifElse (Equality.equal (Sets.size $ (var "tables" :: TypedTerm (S.Set String))) (int32 1))
      (Optionals.match
        (Lists.head $ Sets.toList $ (var "tables" :: TypedTerm (S.Set String)))
        (left $ string "unreachable: empty tables set")
        (reify right))
      (left $ Strings.concat $ list [
        string "Specification for ",
        unwrap PG._EdgeLabel @@ var "label",
        string " edges has wrong number of tables"])

-- | Get the table name for a vertex specification
tableForVertex :: TypedTermDefinition (PG.Vertex Term -> Either String String)
tableForVertex = define "tableForVertex" $
  doc "Get the table name for a vertex specification. Returns an error if not exactly one table is referenced." $
  "vertex" ~>
    "label" <~ (project PG._Vertex PG._Vertex_label @@ var "vertex") $
    "id" <~ (project PG._Vertex PG._Vertex_id @@ var "vertex") $
    "props" <~ (project PG._Vertex PG._Vertex_properties @@ var "vertex") $
    "tables" <~ (findTablesInTerms @@ Lists.cons (var "id") (Maps.elems $ (var "props" :: TypedTerm (M.Map PG.PropertyKey Term)))) $
    Logic.ifElse (Equality.equal (Sets.size $ (var "tables" :: TypedTerm (S.Set String))) (int32 1))
      (Optionals.match
        (Lists.head $ Sets.toList $ (var "tables" :: TypedTerm (S.Set String)))
        (left $ string "unreachable: empty tables set")
        (reify right))
      (left $ Strings.concat $ list [
        string "Specification for ",
        unwrap PG._VertexLabel @@ var "label",
        string " vertices has wrong number of tables"])

-- | Group element specifications by their source table
elementSpecsByTable :: TypedTermDefinition (PG.LazyGraph Term -> Either String (M.Map String ([PG.Vertex Term], [PG.Edge Term])))
elementSpecsByTable = define "elementSpecsByTable" $
  doc "Group element specifications by their source table" $
  "graph" ~>
    "vertices" <~ (project PG._LazyGraph PG._LazyGraph_vertices @@ var "graph") $
    "edges" <~ (project PG._LazyGraph PG._LazyGraph_edges @@ var "graph") $
    -- Map vertices to (table, vertex) pairs
    Eithers.bind
      (Eithers.mapList
        ("v" ~> Eithers.map ("t" ~> pair (var "t") (var "v")) (tableForVertex @@ var "v"))
        (var "vertices"))
      ("vertexPairs" ~>
        -- Map edges to (table, edge) pairs
        Eithers.bind
          (Eithers.mapList
            ("e" ~> Eithers.map ("t" ~> pair (var "t") (var "e")) (tableForEdge @@ var "e"))
            (var "edges"))
          ("edgePairs" ~>
            -- Build the map by folding over pairs
            "addVertex" <~ ("m" ~> "p" ~>
              "table" <~ Pairs.first (var "p") $
              "v" <~ Pairs.second (var "p") $
              "existing" <~ Maps.lookup (var "table") (var "m" :: TypedTerm (M.Map String ([PG.Vertex Term], [PG.Edge Term]))) $
              "current" <~ Optionals.withDefault (pair (list ([] :: [TypedTerm (PG.Vertex Term)])) (list ([] :: [TypedTerm (PG.Edge Term)]))) (var "existing") $
              Maps.insert (var "table")
                (pair
                  (Lists.cons (var "v") (Pairs.first $ var "current"))
                  (Pairs.second $ var "current"))
                (var "m" :: TypedTerm (M.Map String ([PG.Vertex Term], [PG.Edge Term])))) $
            "addEdge" <~ ("m" ~> "p" ~>
              "table" <~ Pairs.first (var "p") $
              "e" <~ Pairs.second (var "p") $
              "existing" <~ Maps.lookup (var "table") (var "m" :: TypedTerm (M.Map String ([PG.Vertex Term], [PG.Edge Term]))) $
              "current" <~ Optionals.withDefault (pair (list ([] :: [TypedTerm (PG.Vertex Term)])) (list ([] :: [TypedTerm (PG.Edge Term)]))) (var "existing") $
              Maps.insert (var "table")
                (pair
                  (Pairs.first $ var "current")
                  (Lists.cons (var "e") (Pairs.second $ var "current")))
                (var "m" :: TypedTerm (M.Map String ([PG.Vertex Term], [PG.Edge Term])))) $
            "vertexMap" <~ Lists.foldl (var "addVertex") (Maps.empty :: TypedTerm (M.Map String ([PG.Vertex Term], [PG.Edge Term]))) (var "vertexPairs") $
            right $ Lists.foldl (var "addEdge") (var "vertexMap") (var "edgePairs")))

-- | Convert a data row to a record term given a table type
termRowToRecord :: TypedTermDefinition (Tab.TableType -> Tab.DataRow Term -> Term)
termRowToRecord = define "termRowToRecord" $
  doc "Convert a data row to a record term given a table type" $
  "tableType" ~> "row" ~>
    "tname" <~ (unwrap Rel._RelationName @@ (project Tab._TableType Tab._TableType_name @@ var "tableType")) $
    "colTypes" <~ (project Tab._TableType Tab._TableType_columns @@ var "tableType") $
    "cells" <~ (unwrap Tab._DataRow @@ var "row") $
    Core.termRecord $ Core.record (wrap _Name $ var "tname") $
      Lists.zipWith
        ("colType" ~> "mvalue" ~>
          "cname" <~ (unwrap Rel._ColumnName @@ (project Tab._ColumnType Tab._ColumnType_name @@ var "colType")) $
          Core.field (wrap _Name $ var "cname") (Core.termOptional $ var "mvalue"))
        (var "colTypes")
        (var "cells")

-- | Transform a record through vertex and edge specifications
transformRecord :: TypedTermDefinition (InferenceContext -> Graph -> [PG.Vertex Term] -> [PG.Edge Term] -> Term -> Either Error ([PG.Vertex Term], [PG.Edge Term]))
transformRecord = define "transformRecord" $
  doc "Transform a record through vertex and edge specifications to produce vertices and edges" $
  "cx" ~> "g" ~> "vspecs" ~> "especs" ~> "record" ~>
    Eithers.bind
      (Eithers.mapList ("spec" ~> evaluateVertex @@ var "cx" @@ var "g" @@ var "spec" @@ var "record") (var "vspecs"))
      ("mVertices" ~>
        Eithers.bind
          (Eithers.mapList ("spec" ~> evaluateEdge @@ var "cx" @@ var "g" @@ var "spec" @@ var "record") (var "especs"))
          ("mEdges" ~>
            right $ pair (Optionals.givens $ var "mVertices") (Optionals.givens $ var "mEdges")))

--------------------------------------------------------------------------------
-- CSV Parsing (pure functions)

-- | Parse a CSV line into a list of optional string values
-- Empty fields become Nothing, non-empty fields become Just value
-- Handles quoted fields (double-quote to escape quotes within quoted fields)
parseCsvLine :: TypedTermDefinition (String -> Either String [Maybe String])
parseCsvLine = define "parseCsvLine" $
  doc "Parse a CSV line into fields. Empty fields become Nothing." $
  "line" ~>
    -- State is (accumulator, currentField, inQuotes) as a nested pair
    -- ((acc, field), inQuotes)
    "chars" <~ Strings.toList (var "line") $
    "initState" <~ pair (pair (list ([] :: [TypedTerm (Maybe String)])) (string "")) (boolean False) $
    "finalState" <~ Lists.foldl (asTerm parseCsvChar) (var "initState") (var "chars") $
    -- Extract final state
    "acc" <~ Pairs.first (Pairs.first $ var "finalState") $
    "field" <~ Pairs.second (Pairs.first $ var "finalState") $
    "inQuotes" <~ Pairs.second (var "finalState") $
    -- Finalize: check for unclosed quote, add final field
    Logic.ifElse (var "inQuotes")
      (left $ string "Unclosed quoted field")
      (right $ Lists.reverse $ Lists.cons (normalizeField @@ var "field") (var "acc"))

-- | Process a single character during CSV parsing
-- State: ((accumulator, currentField), inQuotes)
parseCsvChar :: TypedTermDefinition ((([Maybe String], String), Bool) -> Int -> (([Maybe String], String), Bool))
parseCsvChar = define "parseCsvChar" $
  doc "Process a single character during CSV parsing" $
  "state" ~> "c" ~>
    "acc" <~ Pairs.first (Pairs.first $ var "state") $
    "field" <~ Pairs.second (Pairs.first $ var "state") $
    "inQuotes" <~ Pairs.second (var "state") $
    Logic.ifElse (Equality.equal (var "c") (int32 34))  -- '"' = 34
      (-- Quote character
        Logic.ifElse (var "inQuotes")
          (-- Inside quotes - this ends the quoted section
            pair (pair (var "acc") (var "field")) (boolean False))
          (-- Not inside quotes - start quoted section (only if field is empty)
            Logic.ifElse (Strings.isEmpty $ var "field")
              (pair (pair (var "acc") (var "field")) (boolean True))
              (-- Quote inside non-empty unquoted field - just add it (simplified behavior)
                pair (pair (var "acc") (Strings.concat2 (var "field") (string "\""))) (var "inQuotes"))))
      (-- Not a quote
        Logic.ifElse (Logic.and (Equality.equal (var "c") (int32 44)) (Logic.not $ var "inQuotes"))  -- ',' = 44
          (-- Comma outside quotes - end of field
            pair (pair (Lists.cons (normalizeField @@ var "field") (var "acc")) (string "")) (boolean False))
          (-- Regular character - append to field
            pair (pair (var "acc") (Strings.concat2 (var "field") (Strings.fromList $ list [var "c"]))) (var "inQuotes")))

-- | Normalize a CSV field - empty string becomes Nothing, otherwise Just
normalizeField :: TypedTermDefinition (String -> Maybe String)
normalizeField = define "normalizeField" $
  doc "Normalize a CSV field value - empty becomes Nothing" $
  "s" ~>
    Logic.ifElse (Strings.isEmpty $ var "s")
      nothing
      (just $ var "s")

-- | Concatenate two pairs of lists (used for accumulating vertices and edges)
concatPairs :: TypedTermDefinition (([a], [b]) -> ([a], [b]) -> ([a], [b]))
concatPairs = define "concatPairs" $
  doc "Concatenate two pairs of lists" $
  "acc" ~> "p" ~>
    pair
      (Lists.concat2 (Pairs.first $ var "acc") (Pairs.first $ var "p"))
      (Lists.concat2 (Pairs.second $ var "acc") (Pairs.second $ var "p"))

-- | Build a map from table name to table type for efficient lookup
tableTypesByName :: TypedTermDefinition ([Tab.TableType] -> M.Map Rel.RelationName Tab.TableType)
tableTypesByName = define "tableTypesByName" $
  doc "Build a map from table name to table type" $
  "tableTypes" ~>
    ((Maps.fromList $ Lists.map
      ("t" ~> pair (project Tab._TableType Tab._TableType_name @@ var "t") (var "t"))
      (var "tableTypes")) :: TypedTerm (M.Map Rel.RelationName Tab.TableType))

-- | Strip leading and trailing whitespace from a string
stripWhitespace :: TypedTermDefinition (String -> String)
stripWhitespace = define "stripWhitespace" $
  doc "Strip leading and trailing whitespace from a string" $
  "s" ~>
    -- Convert to list of chars, drop leading spaces, reverse, drop leading spaces, reverse back
    "chars" <~ Strings.toList (var "s") $
    "isSpaceChar" <~ ("c" ~> Chars.isSpace (var "c")) $
    "trimLeft" <~ Lists.dropWhile (var "isSpaceChar") (var "chars") $
    "trimRight" <~ Lists.reverse (Lists.dropWhile (var "isSpaceChar") (Lists.reverse $ var "trimLeft")) $
    Strings.fromList (var "trimRight")

-- | Check if any element in a list satisfies a predicate
listAny :: TypedTermDefinition ((a -> Bool) -> [a] -> Bool)
listAny = define "listAny" $
  doc "Check if any element in a list satisfies a predicate" $
  "pred" ~> "xs" ~>
    Logic.not $ Lists.isEmpty $ Lists.filter (var "pred") (var "xs")

-- | Parse a single CSV line, returning Nothing for empty/whitespace-only lines
parseSingleLine :: TypedTermDefinition (String -> Either String (Maybe [Maybe String]))
parseSingleLine = define "parseSingleLine" $
  doc "Parse a single CSV line, returning Nothing for empty lines" $
  "line" ~>
    "trimmed" <~ (stripWhitespace @@ var "line") $
    Logic.ifElse (Strings.isEmpty $ var "trimmed")
      (right nothing)
      (Eithers.map ("x" ~> just (var "x")) (parseCsvLine @@ var "trimmed"))

-- | Parse raw CSV lines into a Table of strings
-- Takes: hasHeader flag, list of raw lines
-- Returns: Either error or Table String
parseTableLines :: TypedTermDefinition (Bool -> [String] -> Either String (Tab.Table String))
parseTableLines = define "parseTableLines" $
  doc "Parse raw CSV lines into a Table of strings" $
  "hasHeader" ~> "rawLines" ~>
    -- Parse each line (returns Either String (Maybe [Maybe String]) for each)
    Eithers.bind
      (Eithers.mapList ("ln" ~> parseSingleLine @@ var "ln") (var "rawLines"))
      ("parsedRows" ~>
        -- Filter out empty lines (Nothing values) to get [[Maybe String]]
        "rows" <~ Optionals.givens (var "parsedRows") $
        -- Build the table based on hasHeader flag
        Logic.ifElse (var "hasHeader")
          (-- With header: first row is header, rest are data
            Optionals.match
              (Lists.uncons (var "rows"))
              (left $ string "empty rows: cannot parse header")
              (lambda "p" $ lets [
                "headerRow">: Pairs.first (var "p"),
                "dataRows">: Pairs.second (var "p")] $
                -- Check for null headers
                Logic.ifElse (listAny @@ ("m" ~> Optionals.isNone (var "m")) @@ var "headerRow")
                  (left $ string "null header column(s)")
                  (right $ record Tab._Table [
                    Tab._Table_header>>: just (wrap Tab._HeaderRow $ Optionals.givens $ var "headerRow"),
                    Tab._Table_data>>: Lists.map ("r" ~> wrap Tab._DataRow (var "r")) (var "dataRows")])))
          (-- No header: all rows are data
            right $ record Tab._Table [
              Tab._Table_header>>: nothing,
              Tab._Table_data>>: Lists.map ("r" ~> wrap Tab._DataRow (var "r")) (var "rows")]))

-- | Transform all rows from a decoded table through vertex/edge specs
-- This is the pure part of table transformation (runs in Either monad)
transformTableRows :: TypedTermDefinition (InferenceContext -> Graph -> [PG.Vertex Term] -> [PG.Edge Term] -> Tab.TableType -> [Tab.DataRow Term] -> Either Error ([PG.Vertex Term], [PG.Edge Term]))
transformTableRows = define "transformTableRows" $
  doc "Transform all rows from a table through vertex/edge specifications" $
  "cx" ~> "g" ~> "vspecs" ~> "especs" ~> "tableType" ~> "rows" ~>
    Eithers.map
      ("pairs" ~> Lists.foldl (asTerm concatPairs) (pair (list ([] :: [TypedTerm (PG.Vertex Term)])) (list ([] :: [TypedTerm (PG.Edge Term)]))) (var "pairs"))
      (Eithers.mapList
        ("row" ~> transformRecord @@ var "cx" @@ var "g" @@ var "vspecs" @@ var "especs" @@ (termRowToRecord @@ var "tableType" @@ var "row"))
        (var "rows"))

-- | Construct a LazyGraph from lists of vertices and edges
makeLazyGraph :: TypedTermDefinition ([PG.Vertex Term] -> [PG.Edge Term] -> PG.LazyGraph Term)
makeLazyGraph = define "makeLazyGraph" $
  doc "Construct a LazyGraph from vertices and edges" $
  "vertices" ~> "edges" ~>
    record PG._LazyGraph [
      PG._LazyGraph_vertices>>: var "vertices",
      PG._LazyGraph_edges>>: var "edges"]

--------------------------------------------------------------------------------
-- Table Decoding (pure functions)

-- | Decode a table of strings into a table of terms based on column types
decodeTable :: TypedTermDefinition (Tab.TableType -> Tab.Table String -> Either String (Tab.Table Term))
decodeTable = define "decodeTable" $
  doc "Decode a table of strings into a table of terms based on column type specifications" $
  "tableType" ~> "table" ~>
    "colTypes" <~ (project Tab._TableType Tab._TableType_columns @@ var "tableType") $
    "header" <~ (project Tab._Table Tab._Table_header @@ var "table") $
    "rows" <~ (project Tab._Table Tab._Table_data @@ var "table") $
    Eithers.map
      ("decodedRows" ~>
        record Tab._Table [
          Tab._Table_header>>: var "header",
          Tab._Table_data>>: var "decodedRows"])
      (Eithers.mapList
        ("row" ~> decodeRow @@ var "colTypes" @@ var "row")
        (var "rows"))

-- | Decode a single row based on column types
decodeRow :: TypedTermDefinition ([Tab.ColumnType] -> Tab.DataRow String -> Either String (Tab.DataRow Term))
decodeRow = define "decodeRow" $
  doc "Decode a single data row based on column types" $
  "colTypes" ~> "row" ~>
    "cells" <~ (unwrap Tab._DataRow @@ var "row") $
    Eithers.map
      ("decodedCells" ~> wrap Tab._DataRow (var "decodedCells"))
      (Eithers.mapList
        ("pair" ~>
          "colType" <~ Pairs.first (var "pair") $
          "mvalue" <~ Pairs.second (var "pair") $
          decodeCell @@ var "colType" @@ var "mvalue")
        (Lists.zip (var "colTypes") (var "cells")))

-- | Decode a single cell value based on its column type
decodeCell :: TypedTermDefinition (Tab.ColumnType -> Maybe String -> Either String (Maybe Term))
decodeCell = define "decodeCell" $
  doc "Decode a single cell value based on its column type" $
  "colType" ~> "mvalue" ~>
    "cname" <~ (unwrap Rel._ColumnName @@ (project Tab._ColumnType Tab._ColumnType_name @@ var "colType")) $
    "typ" <~ (project Tab._ColumnType Tab._ColumnType_type @@ var "colType") $
    -- Lift the decoder function to a let binding before Optionals.match
    -- This avoids Python issues with match statements inside inline lambdas
    "decodeValue" <~ ("value" ~>
      "parseError" <~ (Strings.concat $ list [
        string "Invalid value for column ",
        var "cname",
        string ": ",
        var "value"]) $
      cases _Type (Just $ left $ Strings.concat $ list [
        string "Unsupported type for column ",
        var "cname"]) [
        _Type_literal>>: "lt" ~>
          cases _LiteralType (Just $ left $ Strings.concat $ list [
            string "Unsupported literal type for column ",
            var "cname"]) [
            _LiteralType_boolean>>: constant $
              Optionals.match
                (Literals.parseBoolean $ var "value")
                (left $ var "parseError")
                ("parsed" ~> right $ just $ Core.termLiteral $ Core.literalBoolean $ var "parsed"),
            _LiteralType_float>>: "ft" ~>
              cases _FloatType (Just $ left $ Strings.concat $ list [
                string "Unsupported float type for column ",
                var "cname"]) [
                _FloatType_float32>>: constant $
                  Optionals.match
                    (Literals.parseFloat32 $ var "value")
                    (left $ var "parseError")
                    ("parsed" ~> right $ just $ Core.termLiteral $ Core.literalFloat $ Core.floatValueFloat32 $ var "parsed"),
                _FloatType_float64>>: constant $
                  Optionals.match
                    (Literals.parseFloat64 $ var "value")
                    (left $ var "parseError")
                    ("parsed" ~> right $ just $ Core.termLiteral $ Core.literalFloat $ Core.floatValueFloat64 $ var "parsed")]
              @@ var "ft",
            _LiteralType_integer>>: "it" ~>
              cases _IntegerType (Just $ left $ Strings.concat $ list [
                string "Unsupported integer type for column ",
                var "cname"]) [
                _IntegerType_int32>>: constant $
                  Optionals.match
                    (Literals.parseInt32 $ var "value")
                    (left $ var "parseError")
                    ("parsed" ~> right $ just $ Core.termLiteral $ Core.literalInteger $ Core.integerValueInt32 $ var "parsed"),
                _IntegerType_int64>>: constant $
                  Optionals.match
                    (Literals.parseInt64 $ var "value")
                    (left $ var "parseError")
                    ("parsed" ~> right $ just $ Core.termLiteral $ Core.literalInteger $ Core.integerValueInt64 $ var "parsed")]
              @@ var "it",
            _LiteralType_string>>: constant $
              right $ just $ Core.termLiteral $ Core.literalString $ var "value"]
          @@ var "lt"]
      @@ var "typ") $
    Optionals.match
      (var "mvalue")
      (right nothing)  -- No value - return Nothing
      (var "decodeValue")
