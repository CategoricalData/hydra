{-# LANGUAGE ScopedTypeVariables #-}
module Hydra.Sources.Pg.TermsToElements where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel hiding (
  applyPattern, decodeEdgeLabel, decodeEdgeSpec, decodeElementSpec,
  decodePropertyKey, decodePropertySpec, decodeValueSpec, decodeVertexLabel,
  decodeVertexSpec, evalPath, evalStep, expectList, parseEdgeIdPattern,
  parseEdgeSpec, parseElementSpec, parsePattern, parsePropertySpec,
  parseValueSpec, parseVertexIdPattern, parseVertexSpec, readField,
  readInjection, readRecord, requireUnique, termToElementsAdapter,
  termToString)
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
import qualified Hydra.Sources.Kernel.Terms.Strip          as Strip
import qualified Hydra.Sources.Kernel.Terms.Resolution    as Resolution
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
import qualified Hydra.Pg.Model as PG
import qualified Hydra.Pg.Mapping as PGM
import qualified Hydra.Sources.Pg.Model as PgModel
import qualified Hydra.Sources.Pg.Mapping as PgMapping


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.pg.termsToElements"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.annotations", ModuleName "hydra.core.coders", ModuleName "hydra.core.errors", ModuleName "hydra.core.extract.model", ModuleName "hydra.core.lib.eithers", ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.model", ModuleName "hydra.core.print.model", ModuleName "hydra.core.resolution", ModuleName "hydra.core.strip", ModuleName "hydra.pg.mapping", ModuleName "hydra.pg.model"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Functions for mapping Hydra terms to property graph elements using mapping specifications")}
  where
    definitions = [
      toDefinition applyPattern,
      toDefinition decodeEdgeLabel,
      toDefinition decodeEdgeSpec,
      toDefinition decodeElementSpec,
      toDefinition decodePropertyKey,
      toDefinition decodePropertySpec,
      toDefinition decodeValueSpec,
      toDefinition decodeVertexLabel,
      toDefinition decodeVertexSpec,
      toDefinition evalPath,
      toDefinition evalStep,
      toDefinition expectList,
      toDefinition parseEdgeIdPattern,
      toDefinition parseEdgeSpec,
      toDefinition parseElementSpec,
      toDefinition parsePattern,
      toDefinition parsePropertySpec,
      toDefinition parseValueSpec,
      toDefinition parseVertexIdPattern,
      toDefinition parseVertexSpec,
      toDefinition readField,
      toDefinition readInjection,
      toDefinition readRecord,
      toDefinition requireUnique,
      toDefinition termToElementsAdapter,
      toDefinition termToString]

-- | Apply a parsed pattern (list of literal/path pairs) to a term, producing string term results.
--   The pattern is represented as: (firstLiteral, [(pathSteps, trailingLiteral), ...])
--   We build result strings by starting with firstLit, then for each pair, evaluating the path
--   on the term to get strings, and appending pathResult ++ trailingLiteral.
applyPattern :: TypedTermDefinition (InferenceContext -> String -> [([String], String)] -> Term -> Either Error [Term])
applyPattern = define "applyPattern" $
  doc "Apply a parsed pattern to a term, producing string terms" $
  "cx" ~> "firstLit" ~> "pairs" ~> "term" ~>
    Logic.ifElse (Lists.isEmpty $ var "pairs")
      -- No path expressions: just return the literal as a string term
      (right (list [inject _Term _Term_literal (inject _Literal _Literal_string (var "firstLit"))]))
      -- Evaluate all paths, then combine
      (Eithers.bind (Eithers.mapList
        ("pp" ~> Eithers.map
          ("terms" ~> pair (Lists.map ("t" ~> termToString @@ var "t") (var "terms")) (Pairs.second $ var "pp"))
          (evalPath @@ var "cx" @@ (Pairs.first $ var "pp") @@ var "term"))
        (var "pairs"))
        ("evaluated" ~>
          -- Fold over evaluated pairs, building up accumulator strings
          right (Lists.map
            ("s" ~> inject _Term _Term_literal (inject _Literal _Literal_string (var "s")))
            (Lists.foldl
              ("accum" ~> "ep" ~> lets [
                "pStrs">: Pairs.first $ var "ep",
                "litP">: Pairs.second $ var "ep"] $
                Lists.concat (Lists.map
                  ("pStr" ~> Lists.map ("a" ~> var "a" ++ var "pStr" ++ var "litP") (var "accum"))
                  (var "pStrs")))
              (list [var "firstLit"])
              (var "evaluated")))))

-- | Decode an edge label from a term
decodeEdgeLabel :: TypedTermDefinition (InferenceContext -> Graph -> Term -> Either Error PG.EdgeLabel)
decodeEdgeLabel = define "decodeEdgeLabel" $
  doc "Decode an edge label from a term" $
  "cx" ~> "g" ~> "t" ~>
    Eithers.map ("_x" ~> wrap PG._EdgeLabel (var "_x")) (ExtractCore.string @@ var "g" @@ var "t")

-- | Decode an edge specification from a term
decodeEdgeSpec :: TypedTermDefinition (InferenceContext -> Graph -> Term -> Either Error PGM.EdgeSpec)
decodeEdgeSpec = define "decodeEdgeSpec" $
  doc "Decode an edge specification from a term" $
  "cx" ~> "g" ~> "term" ~>
    (readRecord @@ var "cx" @@ var "g"
      @@ ("fields" ~>
        Eithers.bind (readField @@ var "cx" @@ var "fields" @@ (Core.name $ string "label") @@ (decodeEdgeLabel @@ var "cx" @@ var "g"))
          ("_a" ~> Eithers.bind (readField @@ var "cx" @@ var "fields" @@ (Core.name $ string "id") @@ (decodeValueSpec @@ var "cx" @@ var "g"))
            ("_b" ~> Eithers.bind (readField @@ var "cx" @@ var "fields" @@ (Core.name $ string "out") @@ (decodeValueSpec @@ var "cx" @@ var "g"))
              ("_c" ~> Eithers.bind (readField @@ var "cx" @@ var "fields" @@ (Core.name $ string "in") @@ (decodeValueSpec @@ var "cx" @@ var "g"))
                ("_d" ~> Eithers.map
                  ("_e" ~> record PGM._EdgeSpec [
                    PGM._EdgeSpec_label>>: var "_a",
                    PGM._EdgeSpec_id>>: var "_b",
                    PGM._EdgeSpec_out>>: var "_c",
                    PGM._EdgeSpec_in>>: var "_d",
                    PGM._EdgeSpec_properties>>: var "_e"])
                  (readField @@ var "cx" @@ var "fields" @@ (Core.name $ string "properties")
                    @@ (expectList @@ var "cx" @@ var "g" @@ decodePropertySpec)))))))
      @@ var "term")

-- | Decode an element specification from a term
decodeElementSpec :: TypedTermDefinition (InferenceContext -> Graph -> Term -> Either Error PGM.ElementSpec)
decodeElementSpec = define "decodeElementSpec" $
  doc "Decode an element specification from a term" $
  "cx" ~> "g" ~> "term" ~>
    readInjection @@ var "cx" @@ var "g"
      @@ list [
        pair (Core.name $ string "vertex") ("t" ~> Eithers.map ("_x" ~> inject PGM._ElementSpec PGM._ElementSpec_vertex (var "_x")) (decodeVertexSpec @@ var "cx" @@ var "g" @@ var "t")),
        pair (Core.name $ string "edge") ("t" ~> Eithers.map ("_x" ~> inject PGM._ElementSpec PGM._ElementSpec_edge (var "_x")) (decodeEdgeSpec @@ var "cx" @@ var "g" @@ var "t"))]
      @@ var "term"

-- | Decode a property key from a term
decodePropertyKey :: TypedTermDefinition (InferenceContext -> Graph -> Term -> Either Error PG.PropertyKey)
decodePropertyKey = define "decodePropertyKey" $
  doc "Decode a property key from a term" $
  "cx" ~> "g" ~> "t" ~>
    Eithers.map ("_x" ~> wrap PG._PropertyKey (var "_x")) (ExtractCore.string @@ var "g" @@ var "t")

-- | Decode a property specification from a term
decodePropertySpec :: TypedTermDefinition (InferenceContext -> Graph -> Term -> Either Error PGM.PropertySpec)
decodePropertySpec = define "decodePropertySpec" $
  doc "Decode a property specification from a term" $
  "cx" ~> "g" ~> "term" ~>
    readRecord @@ var "cx" @@ var "g"
      @@ ("fields" ~>
        Eithers.bind (readField @@ var "cx" @@ var "fields" @@ (Core.name $ string "key") @@ (decodePropertyKey @@ var "cx" @@ var "g"))
          ("_a" ~> Eithers.map
            ("_b" ~> record PGM._PropertySpec [
              PGM._PropertySpec_key>>: var "_a",
              PGM._PropertySpec_value>>: var "_b"])
            (readField @@ var "cx" @@ var "fields" @@ (Core.name $ string "value") @@ (decodeValueSpec @@ var "cx" @@ var "g"))))
      @@ var "term"

-- | Decode a value specification from a term
decodeValueSpec :: TypedTermDefinition (InferenceContext -> Graph -> Term -> Either Error PGM.ValueSpec)
decodeValueSpec = define "decodeValueSpec" $
  doc "Decode a value specification from a term" $
  "cx" ~> "g" ~> "term" ~>
    -- Allow an abbreviated specification consisting of only the pattern string
    match _Term (Strip.deannotateTerm @@ var "term") (Just $
      readInjection @@ var "cx" @@ var "g"
        @@ list [
          pair (Core.name $ string "value") (constant $ right (inject PGM._ValueSpec PGM._ValueSpec_value $ unit)),
          pair (Core.name $ string "pattern") ("t" ~> Eithers.map ("_x" ~> inject PGM._ValueSpec PGM._ValueSpec_pattern (var "_x")) (ExtractCore.string @@ var "g" @@ var "t"))]
        @@ var "term") [
      _Term_literal>>: "lit" ~>
        match _Literal (var "lit") (Just $
          readInjection @@ var "cx" @@ var "g"
            @@ list [
              pair (Core.name $ string "value") (constant $ right (inject PGM._ValueSpec PGM._ValueSpec_value $ unit)),
              pair (Core.name $ string "pattern") ("t" ~> Eithers.map ("_x" ~> inject PGM._ValueSpec PGM._ValueSpec_pattern (var "_x")) (ExtractCore.string @@ var "g" @@ var "t"))]
            @@ var "term") [
          _Literal_string>>: "s" ~>
            right (inject PGM._ValueSpec PGM._ValueSpec_pattern (var "s"))]]

-- | Decode a vertex label from a term
decodeVertexLabel :: TypedTermDefinition (InferenceContext -> Graph -> Term -> Either Error PG.VertexLabel)
decodeVertexLabel = define "decodeVertexLabel" $
  doc "Decode a vertex label from a term" $
  "cx" ~> "g" ~> "t" ~>
    Eithers.map ("_x" ~> wrap PG._VertexLabel (var "_x")) (ExtractCore.string @@ var "g" @@ var "t")

-- | Decode a vertex specification from a term
decodeVertexSpec :: TypedTermDefinition (InferenceContext -> Graph -> Term -> Either Error PGM.VertexSpec)
decodeVertexSpec = define "decodeVertexSpec" $
  doc "Decode a vertex specification from a term" $
  "cx" ~> "g" ~> "term" ~>
    readRecord @@ var "cx" @@ var "g"
      @@ ("fields" ~>
        Eithers.bind (readField @@ var "cx" @@ var "fields" @@ (Core.name $ string "label") @@ (decodeVertexLabel @@ var "cx" @@ var "g"))
          ("_a" ~> Eithers.bind (readField @@ var "cx" @@ var "fields" @@ (Core.name $ string "id") @@ (decodeValueSpec @@ var "cx" @@ var "g"))
            ("_b" ~> Eithers.map
              ("_c" ~> record PGM._VertexSpec [
                PGM._VertexSpec_label>>: var "_a",
                PGM._VertexSpec_id>>: var "_b",
                PGM._VertexSpec_properties>>: var "_c"])
              (readField @@ var "cx" @@ var "fields" @@ (Core.name $ string "properties")
                @@ (expectList @@ var "cx" @@ var "g" @@ decodePropertySpec)))))
      @@ var "term"

-- | Evaluate a path (list of steps) on a term, returning all resulting terms
evalPath :: TypedTermDefinition (InferenceContext -> [String] -> Term -> Either Error [Term])
evalPath = define "evalPath" $
  doc "Evaluate a path (list of steps) on a term, returning all resulting terms" $
  "cx" ~> "path" ~> "term" ~>
    Optionals.match (Lists.uncons $ var "path") (right (list [var "term"])) (lambda "p" $
        Eithers.bind (evalStep @@ var "cx" @@ Pairs.first (var "p") @@ var "term")
          ("results" ~> Eithers.map (lambda "xs" $ Lists.concat (var "xs"))
            (Eithers.mapList (evalPath @@ var "cx" @@ Pairs.second (var "p")) (var "results"))))

-- | Evaluate a single step of a path traversal on a term
evalStep :: TypedTermDefinition (InferenceContext -> String -> Term -> Either Error [Term])
evalStep = define "evalStep" $
  doc "Evaluate a single step of a path traversal on a term" $
  "cx" ~> "step" ~> "term" ~>
    Logic.ifElse (Strings.isEmpty $ var "step")
      (right (list [var "term"]))
      (match _Term (Strip.deannotateTerm @@ var "term")
        (Just $ left (Error.errorOther $ Error.otherError $ string "Can't traverse through term for step " ++ var "step")) [
        _Term_list>>: "terms" ~>
          Eithers.map (lambda "xs" $ Lists.concat (var "xs")) (Eithers.mapList (evalStep @@ var "cx" @@ var "step") (var "terms")),
        _Term_optional>>: "mt" ~>
          Optionals.match (var "mt") (right (list ([] :: [TypedTerm Term]))) ("t" ~> evalStep @@ var "cx" @@ var "step" @@ var "t"),
        _Term_record>>: "rec" ~>
          Optionals.match (Maps.lookup (Core.name $ var "step") (Resolution.fieldMap @@ (Core.recordFields $ var "rec"))) (left $ Error.errorOther $ Error.otherError $ string "No such field " ++ var "step" ++ string " in record") ("t" ~> right (list [var "t"])),
        _Term_inject>>: "inj" ~>
          Logic.ifElse (Equality.equal (Core.unName $ Core.fieldName $ Core.injectionField $ var "inj") (var "step"))
            (evalStep @@ var "cx" @@ var "step" @@ (Core.fieldTerm $ Core.injectionField $ var "inj"))
            (right (list ([] :: [TypedTerm Term]))),
        _Term_wrap>>: "wt" ~>
          evalStep @@ var "cx" @@ var "step" @@ (Core.wrappedTermBody $ var "wt")])

-- | Extract a list from a term and apply a decoder to each element
expectList :: TypedTermDefinition (InferenceContext -> Graph -> (InferenceContext ->Graph -> Term -> Either Error x) -> Term -> Either Error [x])
expectList = define "expectList" $
  doc "Extract a list from a term and apply a decoder to each element" $
  "cx" ~> "g" ~> "f" ~> "term" ~>
    Eithers.bind (ExtractCore.list @@ var "g" @@ var "term")
      ("elems" ~> Eithers.mapList (var "f" @@ var "cx" @@ var "g") (var "elems"))

-- | Parse an edge id pattern from a value spec and schema
parseEdgeIdPattern :: TypedTermDefinition (InferenceContext -> Graph -> PGM.Schema s t v e -> PGM.ValueSpec -> Either Error (InferenceContext ->Term -> Either Error [v]))
parseEdgeIdPattern = define "parseEdgeIdPattern" $
  doc "Parse an edge id pattern from a value spec and schema" $
  "cx" ~> "g" ~> "schema" ~> "spec" ~>
    Eithers.bind (parseValueSpec @@ var "cx" @@ var "g" @@ var "spec")
      ("fun" ~> right
        ("cx'" ~> "term" ~>
          Eithers.bind (var "fun" @@ var "cx'" @@ var "term")
            ("terms" ~> Eithers.mapList (Coders.coderEncode (project PGM._Schema PGM._Schema_edgeIds @@ var "schema")) (var "terms"))))

-- | Parse an edge specification into a label and encoder function
-- This and parseVertexSpec use `forall s t v.` (no constraint) only to bring `v` into scope for an
-- in-body `:: TypedTerm (M.Map PG.PropertyKey v)` annotation, needed now that the generated
-- `Hydra.Core.Dsl.Lib.Maps` requires the map type to be pinned (the key here is concrete, so no `Ord`). See #467.
parseEdgeSpec :: forall s t v e. TypedTermDefinition (InferenceContext -> Graph -> PGM.Schema s t v e -> PGM.EdgeSpec
  -> Either Error (PG.Label, InferenceContext -> Term -> Either Error [PG.Element v]))
parseEdgeSpec = define "parseEdgeSpec" $
  doc "Parse an edge specification into a label and encoder function" $
  "cx" ~> "g" ~> "schema" ~> "spec" ~> lets [
    "label">: project PGM._EdgeSpec PGM._EdgeSpec_label @@ var "spec",
    "id">: project PGM._EdgeSpec PGM._EdgeSpec_id @@ var "spec",
    "outV">: project PGM._EdgeSpec PGM._EdgeSpec_out @@ var "spec",
    "inV">: project PGM._EdgeSpec PGM._EdgeSpec_in @@ var "spec",
    "props">: project PGM._EdgeSpec PGM._EdgeSpec_properties @@ var "spec"] $
    Eithers.bind (parseEdgeIdPattern @@ var "cx" @@ var "g" @@ var "schema" @@ var "id")
      ("getId" ~> Eithers.bind (parseVertexIdPattern @@ var "cx" @@ var "g" @@ var "schema" @@ var "outV")
        ("getOut" ~> Eithers.bind (parseVertexIdPattern @@ var "cx" @@ var "g" @@ var "schema" @@ var "inV")
          ("getIn" ~> Eithers.bind (Eithers.mapList (parsePropertySpec @@ var "cx" @@ var "g" @@ var "schema") (var "props"))
            ("getProps" ~> right (pair
              (inject PG._Label PG._Label_edge $ var "label")
              ("cx'" ~> "term" ~>
                Eithers.bind (requireUnique @@ var "cx'" @@ string "edge id" @@ (var "getId" @@ var "cx'") @@ var "term")
                  ("tid" ~> Eithers.bind (requireUnique @@ var "cx'" @@ string "vertex id" @@ (var "getOut" @@ var "cx'") @@ var "term")
                    ("tout" ~> Eithers.bind (requireUnique @@ var "cx'" @@ string "edge id" @@ (var "getIn" @@ var "cx'") @@ var "term")
                      ("tin" ~> Eithers.bind (Eithers.map ("_xs" ~> (Maps.fromList (var "_xs") :: TypedTerm (M.Map PG.PropertyKey v))) (Eithers.mapList ("gf" ~> requireUnique @@ var "cx'" @@ string "property key" @@ (var "gf" @@ var "cx'") @@ var "term") (var "getProps")))
                        ("tprops" ~> right (list [inject PG._Element PG._Element_edge
                          (record PG._Edge [
                            PG._Edge_label>>: var "label",
                            PG._Edge_id>>: var "tid",
                            PG._Edge_out>>: var "tout",
                            PG._Edge_in>>: var "tin",
                            PG._Edge_properties>>: var "tprops"])])))))))))))

-- | Parse an element specification into a label and encoder function
parseElementSpec :: TypedTermDefinition (InferenceContext -> Graph -> PGM.Schema s t v e -> PGM.ElementSpec
  -> Either Error (PG.Label, InferenceContext -> Term -> Either Error [PG.Element v]))
parseElementSpec = define "parseElementSpec" $
  doc "Parse an element specification into a label and encoder function" $
  "cx" ~> "g" ~> "schema" ~> "spec" ~>
    cases PGM._ElementSpec Nothing [
      PGM._ElementSpec_vertex>>: "vspec" ~> parseVertexSpec @@ var "cx" @@ var "g" @@ var "schema" @@ var "vspec",
      PGM._ElementSpec_edge>>: "espec" ~> parseEdgeSpec @@ var "cx" @@ var "g" @@ var "schema" @@ var "espec"]
    @@ var "spec"

-- | Parse a string pattern into a function that traverses terms.
--   Patterns can contain ${path/to/field} expressions that are evaluated against terms.
parsePattern :: TypedTermDefinition (InferenceContext -> Graph -> String -> Either Error (InferenceContext ->Term -> Either Error [Term]))
parsePattern = define "parsePattern" $
  doc "Parse a string pattern into a function that traverses terms" $
  "cx" ~> "_g" ~> "pat" ~> lets [
    -- Split on "${" to get segments. First segment is a literal prefix.
    -- Remaining segments each start with a path (up to "}") followed by a literal.
    "segments">: Strings.splitOn (string "${") (var "pat"),
    "firstLit">: Optionals.withDefault (var "pat") (Lists.head $ var "segments"),
    "rest">: Lists.drop (int32 1) (var "segments"),
    -- Parse each remaining segment into (pathSteps, trailingLiteral) pairs
    "parsed">: Lists.map
      ("seg" ~> lets [
        "parts">: Strings.splitOn (string "}") (var "seg"),
        "pathStr">: Optionals.withDefault (string "") (Lists.head $ var "parts"),
        "litPart">: Strings.join (string "}") (Lists.drop (int32 1) (var "parts")),
        "pathSteps">: Strings.splitOn (string "/") (var "pathStr")] $
        pair (var "pathSteps") (var "litPart"))
      (var "rest")] $
    right ("cx'" ~> "term" ~>
      applyPattern @@ var "cx'" @@ var "firstLit" @@ var "parsed" @@ var "term")

-- | Parse a property specification into an encoder function
parsePropertySpec :: TypedTermDefinition (InferenceContext -> Graph -> PGM.Schema s t v e -> PGM.PropertySpec
  -> Either Error (InferenceContext ->Term -> Either Error [(PG.PropertyKey, v)]))
parsePropertySpec = define "parsePropertySpec" $
  doc "Parse a property specification into an encoder function" $
  "cx" ~> "g" ~> "schema" ~> "spec" ~> lets [
    "key">: project PGM._PropertySpec PGM._PropertySpec_key @@ var "spec",
    "value">: project PGM._PropertySpec PGM._PropertySpec_value @@ var "spec"] $
    Eithers.bind (parseValueSpec @@ var "cx" @@ var "g" @@ var "value")
      ("fun" ~> right
        ("cx'" ~> "term" ~>
          Eithers.bind (var "fun" @@ var "cx'" @@ var "term")
            ("results" ~> Eithers.bind (Eithers.mapList (Coders.coderEncode (project PGM._Schema PGM._Schema_propertyValues @@ var "schema")) (var "results"))
              ("values" ~> right (Lists.map ("v" ~> pair (var "key") (var "v")) (var "values"))))))

-- | Parse a value specification into a function that processes terms
parseValueSpec :: TypedTermDefinition (InferenceContext -> Graph -> PGM.ValueSpec -> Either Error (InferenceContext ->Term -> Either Error [Term]))
parseValueSpec = define "parseValueSpec" $
  doc "Parse a value specification into a function that processes terms" $
  "cx" ~> "g" ~> "spec" ~>
    cases PGM._ValueSpec Nothing [
      PGM._ValueSpec_value>>: constant $ right ("_cx" ~> "term" ~> right (list [var "term"])),
      PGM._ValueSpec_pattern>>: "pat" ~> parsePattern @@ var "cx" @@ var "g" @@ var "pat"]
    @@ var "spec"

-- | Parse a vertex id pattern from a value spec and schema
parseVertexIdPattern :: TypedTermDefinition (InferenceContext -> Graph -> PGM.Schema s t v e -> PGM.ValueSpec -> Either Error (InferenceContext ->Term -> Either Error [v]))
parseVertexIdPattern = define "parseVertexIdPattern" $
  doc "Parse a vertex id pattern from a value spec and schema" $
  "cx" ~> "g" ~> "schema" ~> "spec" ~>
    Eithers.bind (parseValueSpec @@ var "cx" @@ var "g" @@ var "spec")
      ("fun" ~> right
        ("cx'" ~> "term" ~>
          Eithers.bind (var "fun" @@ var "cx'" @@ var "term")
            ("terms" ~> Eithers.mapList (Coders.coderEncode (project PGM._Schema PGM._Schema_vertexIds @@ var "schema")) (var "terms"))))

-- | Parse a vertex specification into a label and encoder function
parseVertexSpec :: forall s t v e. TypedTermDefinition (InferenceContext -> Graph -> PGM.Schema s t v e -> PGM.VertexSpec
  -> Either Error (PG.Label, InferenceContext -> Term -> Either Error [PG.Element v]))
parseVertexSpec = define "parseVertexSpec" $
  doc "Parse a vertex specification into a label and encoder function" $
  "cx" ~> "g" ~> "schema" ~> "spec" ~> lets [
    "label">: project PGM._VertexSpec PGM._VertexSpec_label @@ var "spec",
    "id">: project PGM._VertexSpec PGM._VertexSpec_id @@ var "spec",
    "props">: project PGM._VertexSpec PGM._VertexSpec_properties @@ var "spec"] $
    Eithers.bind (parseVertexIdPattern @@ var "cx" @@ var "g" @@ var "schema" @@ var "id")
      ("getId" ~> Eithers.bind (Eithers.mapList (parsePropertySpec @@ var "cx" @@ var "g" @@ var "schema") (var "props"))
        ("getProps" ~> right (pair
          (inject PG._Label PG._Label_vertex $ var "label")
          ("cx'" ~> "term" ~>
            Eithers.bind (requireUnique @@ var "cx'" @@ string "vertex id" @@ (var "getId" @@ var "cx'") @@ var "term")
              ("tid" ~> Eithers.bind (Eithers.map ("_xs" ~> (Maps.fromList (var "_xs") :: TypedTerm (M.Map PG.PropertyKey v))) (Eithers.mapList ("gf" ~> requireUnique @@ var "cx'" @@ string "property key" @@ (var "gf" @@ var "cx'") @@ var "term") (var "getProps")))
                ("tprops" ~> right (list [inject PG._Element PG._Element_vertex
                  (record PG._Vertex [
                    PG._Vertex_label>>: var "label",
                    PG._Vertex_id>>: var "tid",
                    PG._Vertex_properties>>: var "tprops"])])))))))

-- | Read a field from a map of fields by name
readField :: TypedTermDefinition (InferenceContext -> M.Map Name Term -> Name -> (Term -> Either Error a) -> Either Error a)
readField = define "readField" $
  doc "Read a field from a map of fields by name" $
  "cx" ~> "fields" ~> "fname" ~> "fun" ~>
    Optionals.match (Maps.lookup (var "fname") ((var "fields") :: TypedTerm (M.Map Name Term))) (left $ Error.errorOther $ Error.otherError (string "no such field: " ++ (Core.unName $ var "fname"))) (var "fun")

-- | Read an injection (union value) from a term
readInjection :: TypedTermDefinition (InferenceContext -> Graph -> [(Name, Term -> Either Error x)] -> Term -> Either Error x)
readInjection = define "readInjection" $
  doc "Read an injection (union value) from a term" $
  "cx" ~> "g" ~> "cases" ~> "encoded" ~>
    Eithers.bind ((ExtractCore.map @@ ("k" ~> Eithers.map ("_n" ~> Core.name (var "_n")) (ExtractCore.string @@ var "g" @@ var "k")) @@ ("_v" ~> right (var "_v")) @@ var "g" @@ var "encoded") :: TypedTerm (Either Error (M.Map Name Term)))
      ("mp" ~> lets [
        "entries">: Maps.toList ((var "mp") :: TypedTerm (M.Map Name Term))] $
        Optionals.match (Lists.head $ var "entries") (left $ Error.errorOther $ Error.otherError $ string "empty injection") (lambda "f" $ lets [
            "key">: Pairs.first $ var "f",
            "val">: Pairs.second $ var "f",
            "matching">: Lists.filter ("c" ~> Equality.equal (Pairs.first $ var "c") (var "key")) (var "cases")] $
            Optionals.match (Lists.head $ var "matching") (left $ Error.errorOther $ Error.otherError $ string "unexpected field: " ++ (Core.unName $ var "key")) (lambda "m" $ lets ["handler">: Pairs.second $ var "m"] $ var "handler" @@ var "val")))

-- | Read a record from a term as a map of field names to values
readRecord :: TypedTermDefinition (InferenceContext -> Graph -> (M.Map Name Term -> Either Error x) -> Term -> Either Error x)
readRecord = define "readRecord" $
  doc "Read a record from a term as a map of field names to values" $
  "cx" ~> "g" ~> "cons" ~> "term" ~>
    Eithers.bind ((ExtractCore.map @@ ("k" ~> Eithers.map ("_n" ~> Core.name (var "_n")) (ExtractCore.string @@ var "g" @@ var "k")) @@ ("_v" ~> right (var "_v")) @@ var "g" @@ var "term") :: TypedTerm (Either Error (M.Map Name Term)))
      (var "cons")

-- | Require exactly one result from a list-producing function
requireUnique :: TypedTermDefinition (InferenceContext -> String -> (Term -> Either Error [x]) -> Term -> Either Error x)
requireUnique = define "requireUnique" $
  doc "Require exactly one result from a list-producing function" $
  "cx" ~> "context" ~> "fun" ~> "term" ~>
    Eithers.bind (var "fun" @@ var "term")
      ("results" ~>
        Logic.ifElse (Lists.isEmpty $ var "results")
          (left $ Error.errorOther $ Error.otherError $ string "No value found: " ++ var "context")
          (Logic.ifElse (Equality.equal (Lists.length $ var "results") (int32 1))
            (Optionals.match (Lists.head $ var "results") (left $ Error.errorOther $ Error.otherError $ string "Multiple values found: " ++ var "context") (reify right))
            (left $ Error.errorOther $ Error.otherError $ string "Multiple values found: " ++ var "context")))

-- | Create an adapter that maps terms to property graph elements using a mapping specification
termToElementsAdapter :: TypedTermDefinition (InferenceContext -> Graph -> PGM.Schema s t v e -> Type
  -> Either Error (Adapter Type [PG.Label] Term [PG.Element v] e))
termToElementsAdapter = define "termToElementsAdapter" $
  doc "Create an adapter that maps terms to property graph elements using a mapping specification" $
  "cx" ~> "g" ~> "schema" ~> "typ" ~> lets [
    "key_elements">: Core.name (string "elements")] $
    Optionals.match (Annotations.getTypeAnnotation @@ var "key_elements" @@ var "typ") (right $ Coders.adapter false (var "typ") (list ([] :: [TypedTerm PG.Label]))
        (Coders.coder
          ("_t" ~> right (list ([] :: [TypedTerm (PG.Element ())])))
          ("_els" ~> left (Error.errorOther $ Error.otherError $ string "no corresponding element type")))) ("term" ~>
        Eithers.bind (expectList @@ var "cx" @@ var "g" @@ decodeElementSpec @@ var "term")
          ("specTerms" ~> Eithers.bind (Eithers.mapList (parseElementSpec @@ var "cx" @@ var "g" @@ var "schema") (var "specTerms"))
            ("specs" ~> lets [
              "labels">: (Lists.distinct :: TypedTerm [PG.Label] -> TypedTerm [PG.Label]) (Lists.map ("_p" ~> Pairs.first (var "_p")) (var "specs")),
              "encoders">: Lists.map ("_p" ~> Pairs.second (var "_p")) (var "specs")] $
              right (Coders.adapter false (var "typ") (var "labels")
                (Coders.coder
                  ("t" ~>
                    Eithers.map ("_xs" ~> Lists.concat (var "_xs")) (Eithers.mapList ("e" ~> var "e" @@ var "cx" @@ var "t") (var "encoders")))
                  ("_els" ~> left (Error.errorOther $ Error.otherError $ string "element decoding is not yet supported")))))))

-- | Convert a term to its string representation
termToString :: TypedTermDefinition (Term -> String)
termToString = define "termToString" $
  doc "Convert a term to its string representation" $
  "term" ~>
    match _Term (Strip.deannotateTerm @@ var "term")
      (Just $ PrintCore.term @@ var "term") [
      _Term_literal>>: "lit" ~>
        match _Literal (var "lit") (Just $ PrintCore.term @@ var "term") [
          _Literal_string>>: lambda "s" $ var "s",
          _Literal_boolean>>: "b" ~> Logic.ifElse (var "b") (string "true") (string "false"),
          _Literal_integer>>: "i" ~>
            match _IntegerValue (var "i") (Just $ PrintCore.term @@ var "term") [
              _IntegerValue_int32>>: "n" ~> Literals.printInt32 (var "n")],
          _Literal_float>>: "f" ~>
            match _FloatValue (var "f") (Just $ PrintCore.term @@ var "term") [
              _FloatValue_float64>>: "n" ~> Literals.printFloat64 (var "n")]],
      _Term_optional>>: "mt" ~>
        Optionals.match (var "mt") (string "none") ("t" ~> termToString @@ var "t")]
