{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Pg.Coder where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel hiding (
  check, checkRecordName, constructEdgeCoder, constructVertexCoder,
  edgeCoder, edgeIdAdapter, elementCoder, elementTreeEdge, elementTreeVertex,
  elementTypeTreeEdge, elementTypeTreeVertex, encodeProperties, encodeProperty,
  extractString, findAdjacenEdgeAdapters, findIdProjectionSpec,
  findIncidentVertexAdapter, findLabelString, findProjectionSpec,
  findPropertySpecs, findSingleFieldWithAnnotationKey, hasVertexAdapters,
  projectionAdapter, propertyAdapter, propertyTypes, selectEdgeId,
  selectVertexId, traverseToSingleTerm, vertexCoder, vertexIdAdapter)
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
import qualified Hydra.Core.Dsl.Lib.Ordering as Ordering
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
import qualified Hydra.Core.Encode.Model                         as EncodeCore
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
import qualified Hydra.Sources.Pg.TermsToElements as TermsToElements


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.pg.coder"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.annotations", ModuleName "hydra.core.coders", ModuleName "hydra.core.errors", ModuleName "hydra.core.extract.model", ModuleName "hydra.core.graph", ModuleName "hydra.core.lib.eithers", ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.ordering", ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.model", ModuleName "hydra.core.resolution", ModuleName "hydra.core.strip", ModuleName "hydra.pg.mapping", ModuleName "hydra.pg.model", ModuleName "hydra.pg.termsToElements"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Property graph element coders for mapping Hydra terms to property graph elements")}
  where
    definitions = [
      toDefinition check,
      toDefinition checkRecordName,
      toDefinition constructEdgeCoder,
      toDefinition constructVertexCoder,
      toDefinition edgeCoder,
      toDefinition edgeIdAdapter,
      toDefinition elementCoder,
      toDefinition elementTreeEdge,
      toDefinition elementTreeVertex,
      toDefinition elementTypeTreeEdge,
      toDefinition elementTypeTreeVertex,
      toDefinition (encodeProperties :: TypedTermDefinition (InferenceContext -> M.Map Name Term -> [Adapter FieldType (PG.PropertyType Type) Field (PG.Property String) Error]
        -> Either Error (M.Map PG.PropertyKey String))),
      toDefinition encodeProperty,
      toDefinition extractString,
      toDefinition findAdjacenEdgeAdapters,
      toDefinition findIdProjectionSpec,
      toDefinition findIncidentVertexAdapter,
      toDefinition findLabelString,
      toDefinition findProjectionSpec,
      toDefinition findPropertySpecs,
      toDefinition findSingleFieldWithAnnotationKey,
      toDefinition hasVertexAdapters,
      toDefinition projectionAdapter,
      toDefinition propertyAdapter,
      toDefinition propertyTypes,
      toDefinition selectEdgeId,
      toDefinition selectVertexId,
      toDefinition traverseToSingleTerm,
      toDefinition (vertexCoder :: TypedTermDefinition (InferenceContext -> Graph -> PGM.Schema Graph Type String Error -> Type -> Type -> Name -> PG.VertexLabel
        -> (Name, Adapter Type Type Term String Error)
        -> [Adapter FieldType (PG.PropertyType Type) Field (PG.Property String) Error]
        -> [(PG.Direction, FieldType, PG.EdgeLabel, Adapter Type (PG.ElementTypeTree Type) Term (PG.ElementTree String) Error)]
        -> Adapter Type (PG.ElementTypeTree Type) Term (PG.ElementTree String) Error)),
      toDefinition vertexIdAdapter]

-- | Check a condition, returning an error if false
check :: TypedTermDefinition (InferenceContext -> Bool -> Either Error () -> Either Error ())
check = define "check" $
  doc "Check a condition, returning an error if false" $
  "_cx" ~> "b" ~> "e" ~>
    Logic.ifElse (var "b") (right unit) (var "e")

-- | Check that a record name matches the expected name.
--   Skips the check when the expected name is a placeholder (used when the type has no intrinsic name).
checkRecordName :: TypedTermDefinition (InferenceContext -> Name -> Name -> Either Error ())
checkRecordName = define "checkRecordName" $
  doc "Check that a record name matches the expected name" $
  "cx" ~> "expected" ~> "actual" ~>
    check @@ var "cx"
      @@ (Logic.or
        (Equality.equal (Core.unName $ var "expected") (string "placeholder"))
        (Equality.equal (Core.unName $ var "actual") (Core.unName $ var "expected")))
      @@ (err (var "cx") (string "Expected record of type " ++ (Core.unName $ var "expected") ++ string ", found record of type " ++ (Core.unName $ var "actual")))

-- | Construct an edge coder from components
constructEdgeCoder :: TypedTermDefinition (InferenceContext -> Graph -> PG.VertexLabel -> PGM.Schema Graph t v e -> Type -> t -> t -> PG.Direction -> Name -> [FieldType]
  -> [Adapter FieldType (PG.PropertyType t) Field (PG.Property v) e]
  -> Y.Maybe (FieldType, PGM.ValueSpec, Y.Maybe String)
  -> Y.Maybe (FieldType, PGM.ValueSpec, Y.Maybe String)
  -> Either Error (Adapter Type (PG.ElementTypeTree t) Term (PG.ElementTree v) e))
constructEdgeCoder = define "constructEdgeCoder" $
  doc "Construct an edge coder from components" $
  "cx" ~> "g" ~> "parentLabel" ~> "schema" ~> "source" ~> "vidType" ~> "eidType" ~> "dir" ~> "name" ~> "fields" ~>
  "propAdapters" ~> "mOutSpec" ~> "mInSpec" ~>
    Eithers.bind (findLabelString @@ var "cx" @@ var "g" @@ var "source" @@ var "name" @@ (Core.name $ project PGM._AnnotationSchema PGM._AnnotationSchema_edgeLabel @@ (project PGM._Schema PGM._Schema_annotations @@ var "schema")))
      ("labelStr" ~> lets [
        "label">: wrap PG._EdgeLabel $ var "labelStr",
        "vertexIdsSchema">: project PGM._Schema PGM._Schema_vertexIds @@ var "schema"] $
        Eithers.bind (edgeIdAdapter @@ var "cx" @@ var "g" @@ var "schema" @@ var "eidType" @@ var "name"
          @@ (Core.name $ project PGM._AnnotationSchema PGM._AnnotationSchema_edgeId @@ (project PGM._Schema PGM._Schema_annotations @@ var "schema"))
          @@ var "fields")
          ("idAdapter" ~>
            -- Compute out/in id adapters from projection specs
            Eithers.bind (Optionals.match (var "mOutSpec") (right nothing) ("s" ~> Eithers.map (lambda "x" $ just (var "x")) (projectionAdapter @@ var "cx" @@ var "g" @@ var "vidType" @@ var "vertexIdsSchema" @@ var "s" @@ string "out")))
              ("outIdAdapter" ~> Eithers.bind (Optionals.match (var "mInSpec") (right nothing) ("s" ~> Eithers.map (lambda "x" $ just (var "x")) (projectionAdapter @@ var "cx" @@ var "g" @@ var "vidType" @@ var "vertexIdsSchema" @@ var "s" @@ string "in")))
                ("inIdAdapter" ~>
                  -- Compute out/in vertex adapters from projection specs
                  Eithers.bind (Optionals.match (var "mOutSpec") (right nothing) ("s" ~> Eithers.map (lambda "x" $ just (var "x")) (findIncidentVertexAdapter @@ var "cx" @@ var "g" @@ var "schema" @@ var "vidType" @@ var "eidType" @@ var "s")))
                    ("outVertexAdapter" ~> Eithers.bind (Optionals.match (var "mInSpec") (right nothing) ("s" ~> Eithers.map (lambda "x" $ just (var "x")) (findIncidentVertexAdapter @@ var "cx" @@ var "g" @@ var "schema" @@ var "vidType" @@ var "eidType" @@ var "s")))
                      ("inVertexAdapter" ~> lets [
                        "vertexAdapters">: Optionals.givens (list [var "outVertexAdapter", var "inVertexAdapter"])] $
                        -- Compute out/in vertex labels from spec aliases or fall back to parentLabel
                        Eithers.bind (Optionals.match (var "mOutSpec") (right $ var "parentLabel") ("spec" ~> Optionals.match (Pairs.second $ Pairs.second $ var "spec") (left $ Error.errorOther $ Error.otherError $ string "no out-vertex label") (lambda "a" $ right $ wrap PG._VertexLabel (var "a"))))
                          ("outLabel" ~> Eithers.bind (Optionals.match (var "mInSpec") (right $ var "parentLabel") ("spec" ~> Optionals.match (Pairs.second $ Pairs.second $ var "spec") (left $ Error.errorOther $ Error.otherError $ string "no in-vertex label") (lambda "a" $ right $ wrap PG._VertexLabel (var "a"))))
                            ("inLabel" ~>
                              right (edgeCoder @@ var "cx" @@ var "g" @@ var "dir" @@ var "schema" @@ var "source" @@ var "eidType" @@ var "name" @@ var "label"
                                @@ var "outLabel" @@ var "inLabel" @@ var "idAdapter" @@ var "outIdAdapter" @@ var "inIdAdapter" @@ var "propAdapters" @@ var "vertexAdapters")))))))))

-- | Construct a vertex coder from components
constructVertexCoder :: TypedTermDefinition (InferenceContext -> Graph -> PGM.Schema Graph t v e -> Type -> t -> t -> Name -> [FieldType]
  -> [Adapter FieldType (PG.PropertyType t) Field (PG.Property v) e]
  -> Either Error (Adapter Type (PG.ElementTypeTree t) Term (PG.ElementTree v) e))
constructVertexCoder = define "constructVertexCoder" $
  doc "Construct a vertex coder from components" $
  "cx" ~> "g" ~> "schema" ~> "source" ~> "vidType" ~> "eidType" ~> "name" ~> "fields" ~> "propAdapters" ~>
    Eithers.bind (findLabelString @@ var "cx" @@ var "g" @@ var "source" @@ var "name" @@ (Core.name $ project PGM._AnnotationSchema PGM._AnnotationSchema_vertexLabel @@ (project PGM._Schema PGM._Schema_annotations @@ var "schema")))
      ("labelStr" ~> lets [
        "label">: wrap PG._VertexLabel $ var "labelStr"] $
        Eithers.bind (vertexIdAdapter @@ var "cx" @@ var "g" @@ var "schema" @@ var "vidType" @@ var "name"
          @@ (Core.name $ project PGM._AnnotationSchema PGM._AnnotationSchema_vertexId @@ (project PGM._Schema PGM._Schema_annotations @@ var "schema"))
          @@ var "fields")
          ("idAdapter" ~>
            Eithers.bind (findAdjacenEdgeAdapters @@ var "cx" @@ var "g" @@ var "schema" @@ var "vidType" @@ var "eidType" @@ var "label" @@ (inject PG._Direction PG._Direction_out unit) @@ var "fields")
              ("outEdgeAdapters" ~> Eithers.bind (findAdjacenEdgeAdapters @@ var "cx" @@ var "g" @@ var "schema" @@ var "vidType" @@ var "eidType" @@ var "label" @@ (inject PG._Direction PG._Direction_in unit) @@ var "fields")
                ("inEdgeAdapters" ~>
                  right (vertexCoder @@ var "cx" @@ var "g" @@ var "schema" @@ var "source" @@ var "vidType" @@ var "name" @@ var "label"
                    @@ var "idAdapter" @@ var "propAdapters" @@ (Lists.concat2 (var "outEdgeAdapters") (var "inEdgeAdapters")))))))

-- | Create an edge coder given all components
edgeCoder :: TypedTermDefinition (InferenceContext -> Graph -> PG.Direction -> PGM.Schema Graph t v e -> Type -> t -> Name
  -> PG.EdgeLabel -> PG.VertexLabel -> PG.VertexLabel
  -> Y.Maybe (Name, Adapter Type t Term v e) -> Y.Maybe (Name, Adapter Type t Term v e) -> Y.Maybe (Name, Adapter Type t Term v e)
  -> [Adapter FieldType (PG.PropertyType t) Field (PG.Property v) e]
  -> [(Name, Adapter Type (PG.ElementTypeTree t) Term (PG.ElementTree v) e)]
  -> Adapter Type (PG.ElementTypeTree t) Term (PG.ElementTree v) e)
edgeCoder = define "edgeCoder" $
  doc "Create an edge coder given all components" $
  "cx" ~> "g" ~> "dir" ~> "schema" ~> "source" ~> "eidType" ~> "tname" ~> "label" ~> "outLabel" ~> "inLabel" ~>
  "mIdAdapter" ~> "outAdapter" ~> "inAdapter" ~> "propAdapters" ~> "vertexAdapters" ~> lets [
    "et">: record PG._EdgeType [
      PG._EdgeType_label>>: var "label",
      PG._EdgeType_id>>: var "eidType",
      PG._EdgeType_out>>: var "outLabel",
      PG._EdgeType_in>>: var "inLabel",
      PG._EdgeType_properties>>: propertyTypes @@ var "propAdapters"]] $
    Coders.adapter true (var "source")
      (elementTypeTreeEdge @@ var "et" @@ TypedTerm (Terms.list []))
      (Coders.coder
        ("term" ~>
          lets ["deannot">: Strip.deannotateTerm @@ var "term",
                "unwrapped">: match _Term (var "deannot") (Just $ var "deannot") [
                  _Term_optional>>: "mt" ~> Optionals.withDefault (var "deannot") (var "mt")],
                "rec">: match _Term (var "unwrapped") Nothing [
                  _Term_record>>: lambda "r" $ var "r"]] $
          Eithers.bind (checkRecordName @@ var "cx" @@ var "tname" @@ (Core.recordTypeName $ var "rec"))
            ("_chk" ~> lets [
              "fieldsm">: Resolution.fieldMap @@ (Core.recordFields $ var "rec")] $
              Eithers.bind (Optionals.match (var "mIdAdapter") (right $ project PGM._Schema PGM._Schema_defaultEdgeId @@ var "schema") (selectEdgeId @@ var "cx" @@ var "fieldsm"))
                ("edgeId" ~> Eithers.bind (encodeProperties @@ var "cx" @@ var "fieldsm" @@ var "propAdapters")
                  ("props" ~> lets [
                    "getVertexId">: "dirCheck" ~> "adapter" ~>
                      Optionals.match (Logic.ifElse (Equality.equal (var "dir") (var "dirCheck"))
                          nothing
                          (var "adapter")) (right $ project PGM._Schema PGM._Schema_defaultVertexId @@ var "schema") (selectVertexId @@ var "cx" @@ var "fieldsm")] $
                    Eithers.bind (var "getVertexId" @@ (inject PG._Direction PG._Direction_out unit) @@ var "outAdapter")
                      ("outId" ~> Eithers.bind (var "getVertexId" @@ (inject PG._Direction PG._Direction_in unit) @@ var "inAdapter")
                        ("inId" ~>
                          -- Find dependencies from vertex adapters
                          Eithers.bind (Eithers.map (lambda "xs" $ Optionals.givens (var "xs"))
                            (Eithers.mapList
                              ("va" ~> lets [
                                "fname">: Pairs.first $ var "va",
                                "ad">: Pairs.second $ var "va"] $
                                Optionals.match (Maps.lookup (var "fname") (var "fieldsm" :: TypedTerm (M.Map Name Term))) (right nothing) ("fterm" ~> Eithers.map (lambda "x" $ just (var "x"))
                                    (Coders.coderEncode (Coders.adapterCoder $ var "ad") @@ var "fterm")))
                              (var "vertexAdapters")))
                            ("deps" ~>
                              right (elementTreeEdge
                                @@ (record PG._Edge [
                                  PG._Edge_label>>: var "label",
                                  PG._Edge_id>>: var "edgeId",
                                  PG._Edge_out>>: var "outId",
                                  PG._Edge_in>>: var "inId",
                                  PG._Edge_properties>>: var "props"])
                                @@ var "deps"))))))))
        ("_" ~> left (Error.errorOther $ Error.otherError $ string "edge decoding is not yet supported")))

-- | Create an edge id adapter
edgeIdAdapter :: TypedTermDefinition (InferenceContext -> Graph -> PGM.Schema Graph t v e -> t -> Name -> Name -> [FieldType]
  -> Either Error (Y.Maybe (Name, Adapter Type t Term v e)))
edgeIdAdapter = define "edgeIdAdapter" $
  doc "Create an edge id adapter" $
  "cx" ~> "g" ~> "schema" ~> "eidType" ~> "name" ~> "idKey" ~> "fields" ~>
    Eithers.bind (findIdProjectionSpec @@ var "cx" @@ false @@ var "name" @@ var "idKey" @@ var "fields")
      ("mIdSpec" ~> Optionals.match (var "mIdSpec") (right nothing) ("idSpec" ~> Eithers.map (lambda "x" $ just (var "x")) (projectionAdapter @@ var "cx" @@ var "g" @@ var "eidType" @@ (project PGM._Schema PGM._Schema_edgeIds @@ var "schema") @@ var "idSpec" @@ string "id")))

-- | Construct an element adapter for a given type
elementCoder :: TypedTermDefinition (Y.Maybe (PG.Direction, PG.VertexLabel) -> PGM.Schema Graph t v e -> Type -> t -> t -> InferenceContext -> Graph
  -> Either Error (Adapter Type (PG.ElementTypeTree t) Term (PG.ElementTree v) e))
elementCoder = define "elementCoder" $
  doc "Construct an element adapter for a given type, interpreting it either as a vertex specification or an edge specification" $
  "mparent" ~> "schema" ~> "source" ~> "vidType" ~> "eidType" ~> "cx" ~> "g" ~> lets [
    "dir">: Optionals.match (var "mparent") (inject PG._Direction PG._Direction_both unit) (lambda "p" $ Pairs.first (var "p")),
    "parentLabel">: Optionals.match (var "mparent") (wrap PG._VertexLabel $ string "NOLABEL") (lambda "p" $ Pairs.second (var "p"))] $
    match _Type (Strip.deannotateType @@ var "source")
      (Just $ unexpectedE (var "cx") (string "record type") (string "other type")) [
      _Type_optional>>: "ot" ~>
        elementCoder @@ var "mparent" @@ var "schema" @@ var "ot" @@ var "vidType" @@ var "eidType" @@ var "cx" @@ var "g",
      _Type_record>>: "fields" ~> lets [
        "name">: Core.name (string "placeholder"),
        "outVertexKey">: Core.name $ project PGM._AnnotationSchema PGM._AnnotationSchema_outVertex @@ (project PGM._Schema PGM._Schema_annotations @@ var "schema"),
        "outVertexLabelKey">: Core.name $ project PGM._AnnotationSchema PGM._AnnotationSchema_outVertexLabel @@ (project PGM._Schema PGM._Schema_annotations @@ var "schema"),
        "inVertexKey">: Core.name $ project PGM._AnnotationSchema PGM._AnnotationSchema_inVertex @@ (project PGM._Schema PGM._Schema_annotations @@ var "schema"),
        "inVertexLabelKey">: Core.name $ project PGM._AnnotationSchema PGM._AnnotationSchema_inVertexLabel @@ (project PGM._Schema PGM._Schema_annotations @@ var "schema")] $
        Eithers.bind (findProjectionSpec @@ var "cx" @@ var "g" @@ var "name" @@ var "outVertexKey" @@ var "outVertexLabelKey" @@ var "fields")
          ("mOutSpec" ~> Eithers.bind (findProjectionSpec @@ var "cx" @@ var "g" @@ var "name" @@ var "inVertexKey" @@ var "inVertexLabelKey" @@ var "fields")
            ("mInSpec" ~> lets [
              "kind">: Logic.ifElse (hasVertexAdapters @@ var "dir" @@ var "mOutSpec" @@ var "mInSpec")
                (inject PG._ElementKind PG._ElementKind_edge unit)
                (inject PG._ElementKind PG._ElementKind_vertex unit)] $
              Eithers.bind (findPropertySpecs @@ var "cx" @@ var "g" @@ var "schema" @@ var "kind" @@ var "fields")
                ("propSpecs" ~> Eithers.bind (Eithers.mapList (propertyAdapter @@ var "cx" @@ var "g" @@ var "schema") (var "propSpecs"))
                  ("propAdapters" ~>
                    cases PG._ElementKind Nothing [
                      PG._ElementKind_vertex>>: constant $
                        constructVertexCoder @@ var "cx" @@ var "g" @@ var "schema" @@ var "source" @@ var "vidType" @@ var "eidType" @@ var "name" @@ var "fields" @@ var "propAdapters",
                      PG._ElementKind_edge>>: constant $
                        constructEdgeCoder @@ var "cx" @@ var "g" @@ var "parentLabel" @@ var "schema" @@ var "source" @@ var "vidType" @@ var "eidType" @@ var "dir" @@ var "name" @@ var "fields" @@ var "propAdapters" @@ var "mOutSpec" @@ var "mInSpec"]
                    @@ var "kind"))))]

-- | Create an element tree for an edge
elementTreeEdge :: TypedTermDefinition (PG.Edge v -> [PG.ElementTree v] -> PG.ElementTree v)
elementTreeEdge = define "elementTreeEdge" $
  doc "Create an element tree for an edge" $
  "edge" ~> "deps" ~>
    record PG._ElementTree [
      PG._ElementTree_self>>: inject PG._Element PG._Element_edge (var "edge"),
      PG._ElementTree_dependencies>>: var "deps"]

-- | Create an element tree for a vertex
elementTreeVertex :: TypedTermDefinition (PG.Vertex v -> [PG.ElementTree v] -> PG.ElementTree v)
elementTreeVertex = define "elementTreeVertex" $
  doc "Create an element tree for a vertex" $
  "vertex" ~> "deps" ~>
    record PG._ElementTree [
      PG._ElementTree_self>>: inject PG._Element PG._Element_vertex (var "vertex"),
      PG._ElementTree_dependencies>>: var "deps"]

-- | Create an element type tree for an edge type
elementTypeTreeEdge :: TypedTermDefinition (PG.EdgeType t -> [PG.ElementTypeTree t] -> PG.ElementTypeTree t)
elementTypeTreeEdge = define "elementTypeTreeEdge" $
  doc "Create an element type tree for an edge type" $
  "etype" ~> "deps" ~>
    record PG._ElementTypeTree [
      PG._ElementTypeTree_self>>: inject PG._ElementType PG._ElementType_edge (var "etype"),
      PG._ElementTypeTree_dependencies>>: var "deps"]

-- | Create an element type tree for a vertex type
elementTypeTreeVertex :: TypedTermDefinition (PG.VertexType t -> [PG.ElementTypeTree t] -> PG.ElementTypeTree t)
elementTypeTreeVertex = define "elementTypeTreeVertex" $
  doc "Create an element type tree for a vertex type" $
  "vtype" ~> "deps" ~>
    record PG._ElementTypeTree [
      PG._ElementTypeTree_self>>: inject PG._ElementType PG._ElementType_vertex (var "vtype"),
      PG._ElementTypeTree_dependencies>>: var "deps"]

-- | Encode all properties from a field map using property adapters
-- This and vertexCoder use `forall t v.` (no constraint) only to bring the type vars into scope for
-- in-body `:: TypedTerm (M.Map PG.PropertyKey v)` annotations, needed now that the generated
-- `Hydra.Core.Dsl.Lib.Maps` requires the map type to be pinned (the key here is concrete, so no `Ord`). See #467.
encodeProperties :: forall t v e. TypedTermDefinition (InferenceContext -> M.Map Name Term -> [Adapter FieldType (PG.PropertyType t) Field (PG.Property v) e]
  -> Either Error (M.Map PG.PropertyKey v))
encodeProperties = define "encodeProperties" $
  doc "Encode all properties from a field map using property adapters" $
  "cx" ~> "fields" ~> "adapters" ~>
    Eithers.map
      ("props" ~> ((Maps.fromList (Lists.map
        ("prop" ~> pair (project PG._Property PG._Property_key @@ var "prop") (project PG._Property PG._Property_value @@ var "prop"))
        (var "props"))) :: TypedTerm (M.Map PG.PropertyKey v)))
      (Eithers.map (lambda "xs" $ Optionals.givens (var "xs")) (Eithers.mapList (encodeProperty @@ var "cx" @@ var "fields") (var "adapters")))

-- | Encode a single property from a field map using a property adapter
encodeProperty :: TypedTermDefinition (InferenceContext -> M.Map Name Term -> Adapter FieldType (PG.PropertyType t) Field (PG.Property v) e
  -> Either Error (Y.Maybe (PG.Property v)))
encodeProperty = define "encodeProperty" $
  doc "Encode a single property from a field map using a property adapter" $
  "cx" ~> "fields" ~> "adapter" ~> lets [
    "fname">: Core.fieldTypeName $ (Coders.adapterSource $ var "adapter"),
    "ftyp">: Strip.deannotateType @@ (Core.fieldTypeType $ Coders.adapterSource $ var "adapter"),
    "isMaybe">: match _Type (var "ftyp") (Just false) [
      _Type_optional>>: constant true],
    "encodeValue">: "v" ~> Eithers.map (lambda "x" $ just (var "x"))
      (Coders.coderEncode (Coders.adapterCoder $ var "adapter") @@ (Core.field (var "fname") (var "v")))] $
    Optionals.match
      (Maps.lookup (var "fname") (var "fields" :: TypedTerm (M.Map Name Term)))
      -- Field not found in record
      (Logic.ifElse (var "isMaybe")
        (right nothing)
        (err (var "cx") (string "expected field not found in record: " ++ (Core.unName $ var "fname"))))
      -- Field found in record
      ("value" ~>
        Logic.ifElse (var "isMaybe")
          -- Optional field: unwrap TermOptional
          (match _Term (Strip.deannotateTerm @@ var "value") (Just $ var "encodeValue" @@ var "value") [
            _Term_optional>>: "ov" ~>
              Optionals.match (var "ov") (right nothing) (var "encodeValue")])
          -- Required field: encode directly
          (var "encodeValue" @@ var "value"))

-- Helper for error results
err :: TypedTerm InferenceContext -> TypedTerm String -> TypedTerm (Either Error a)
err cx msg = left $ Error.errorOther $ Error.otherError msg

-- | Bridge an ExtractCore function into Result
extractString :: TypedTermDefinition (InferenceContext -> Graph -> Term -> Either Error String)
extractString = define "extractString" $
  doc "Extract a string from a term" $
  "cx" ~> "g" ~> "t" ~>
    ExtractCore.string @@ var "g" @@ var "t"

-- | Find adjacent edge adapters for a given direction
findAdjacenEdgeAdapters :: TypedTermDefinition (InferenceContext -> Graph -> PGM.Schema Graph t v e -> t -> t -> PG.VertexLabel -> PG.Direction -> [FieldType]
  -> Either Error [(PG.Direction, FieldType, PG.EdgeLabel, Adapter Type (PG.ElementTypeTree t) Term (PG.ElementTree v) e)])
findAdjacenEdgeAdapters = define "findAdjacenEdgeAdapters" $
  doc "Find adjacent edge adapters for a given direction" $
  "cx" ~> "g" ~> "schema" ~> "vidType" ~> "eidType" ~> "parentLabel" ~> "dir" ~> "fields" ~>
    Eithers.map (lambda "xs" $ Optionals.givens (var "xs")) (Eithers.mapList
      ("field" ~> lets [
        "key">: Core.name $ cases PG._Direction Nothing [
          PG._Direction_out>>: constant $ project PGM._AnnotationSchema PGM._AnnotationSchema_outEdgeLabel @@ (project PGM._Schema PGM._Schema_annotations @@ var "schema"),
          PG._Direction_in>>: constant $ project PGM._AnnotationSchema PGM._AnnotationSchema_inEdgeLabel @@ (project PGM._Schema PGM._Schema_annotations @@ var "schema")]
          @@ var "dir"] $
        Optionals.match (Annotations.getTypeAnnotation @@ var "key" @@ (Core.fieldTypeType $ var "field")) (right nothing) ("a" ~> Eithers.bind (extractString @@ var "cx" @@ var "g" @@ var "a")
            ("labelStr" ~> Eithers.bind (elementCoder @@ (just (pair (var "dir") (var "parentLabel"))) @@ var "schema" @@ (Core.fieldTypeType $ var "field") @@ var "vidType" @@ var "eidType" @@ var "cx" @@ var "g")
              ("elad" ~> right (just (tuple4 (var "dir") (var "field") (wrap PG._EdgeLabel $ var "labelStr") (var "elad")))))))
      (var "fields"))

-- | Find an id projection spec for a field
findIdProjectionSpec :: TypedTermDefinition (InferenceContext -> Bool -> Name -> Name -> [FieldType]
  -> Either Error (Y.Maybe (FieldType, PGM.ValueSpec, Y.Maybe String)))
findIdProjectionSpec = define "findIdProjectionSpec" $
  doc "Find an id projection spec for a field" $
  "cx" ~> "required" ~> "tname" ~> "idKey" ~> "fields" ~>
    Eithers.bind (findSingleFieldWithAnnotationKey @@ var "cx" @@ var "tname" @@ var "idKey" @@ var "fields")
      ("mid" ~> Optionals.match (var "mid") (Logic.ifElse (var "required")
          (err (var "cx") (string "no " ++ (Core.unName $ var "idKey") ++ string " field"))
          (right nothing)) ("mi" ~> Eithers.map
          ("spec" ~> just (pair (var "mi") (pair (var "spec")
            (Optionals.map ("s" ~> Strings.toUpper (var "s")) nothing))))
          (Optionals.match (Annotations.getTypeAnnotation @@ var "idKey" @@ (Core.fieldTypeType $ var "mi")) (right (inject PGM._ValueSpec PGM._ValueSpec_value unit)) (TermsToElements.decodeValueSpec @@ var "cx" @@ Graph.emptyGraph))))

-- | Find an incident vertex adapter for a projection spec
findIncidentVertexAdapter :: TypedTermDefinition (InferenceContext -> Graph -> PGM.Schema Graph t v e -> t -> t -> (FieldType, PGM.ValueSpec, Y.Maybe String)
  -> Either Error (Name, Adapter Type (PG.ElementTypeTree t) Term (PG.ElementTree v) e))
findIncidentVertexAdapter = define "findIncidentVertexAdapter" $
  doc "Find an incident vertex adapter for a projection spec" $
  "cx" ~> "g" ~> "schema" ~> "vidType" ~> "eidType" ~> "spec" ~> lets [
    "field">: Pairs.first $ var "spec"] $
    Eithers.bind (elementCoder @@ nothing @@ var "schema" @@ (Core.fieldTypeType $ var "field") @@ var "vidType" @@ var "eidType" @@ var "cx" @@ var "g")
      ("adapter" ~> right (pair (Core.fieldTypeName $ var "field") (var "adapter")))

-- | Find a label string from annotations or the type name
findLabelString :: TypedTermDefinition (InferenceContext -> Graph -> Type -> Name -> Name -> Either Error String)
findLabelString = define "findLabelString" $
  doc "Find a label string from annotations or the type name" $
  "cx" ~> "g" ~> "source" ~> "tname" ~> "labelKey" ~>
    Optionals.match (Annotations.getTypeAnnotation @@ var "labelKey" @@ var "source") (right $ Core.unName $ var "tname") (extractString @@ var "cx" @@ var "g")

-- | Find a projection spec for a field
findProjectionSpec :: TypedTermDefinition (InferenceContext -> Graph -> Name -> Name -> Name -> [FieldType]
  -> Either Error (Y.Maybe (FieldType, PGM.ValueSpec, Y.Maybe String)))
findProjectionSpec = define "findProjectionSpec" $
  doc "Find a projection spec for a field" $
  "cx" ~> "g" ~> "tname" ~> "key" ~> "aliasKey" ~> "fields" ~>
    Eithers.bind (findSingleFieldWithAnnotationKey @@ var "cx" @@ var "tname" @@ var "key" @@ var "fields")
      ("mfield" ~> Optionals.match (var "mfield") (right nothing) ("field" ~>
          Optionals.match (Annotations.getTypeAnnotation @@ var "key" @@ (Core.fieldTypeType $ var "field")) (left $ Error.errorOther $ Error.otherError $ string "findProjectionSpec: missing type annotation for key") ("annot" ~>
              Eithers.bind (TermsToElements.decodeValueSpec @@ var "cx" @@ var "g" @@ var "annot")
                ("spec" ~>
                  Eithers.bind (Optionals.match (Annotations.getTypeAnnotation @@ var "aliasKey" @@ (Core.fieldTypeType $ var "field")) (right nothing) ("t" ~> Eithers.map (lambda "x" $ just (var "x")) (extractString @@ var "cx" @@ var "g" @@ var "t")))
                    ("alias" ~> right (just (pair (var "field") (pair (var "spec") (var "alias")))))))))

-- | Find property specs for element fields
findPropertySpecs :: TypedTermDefinition (InferenceContext -> Graph -> PGM.Schema Graph t v e -> PG.ElementKind -> [FieldType]
  -> Either Error [(FieldType, PGM.ValueSpec, Y.Maybe String)])
findPropertySpecs = define "findPropertySpecs" $
  doc "Find property specs for element fields" $
  "cx" ~> "g" ~> "schema" ~> "kind" ~> "fields" ~>
    Eithers.mapList
      ("field" ~> lets [
        "propKeyKey">: Core.name $ project PGM._AnnotationSchema PGM._AnnotationSchema_propertyKey @@ (project PGM._Schema PGM._Schema_annotations @@ var "schema"),
        "propValueKey">: Core.name $ project PGM._AnnotationSchema PGM._AnnotationSchema_propertyValue @@ (project PGM._Schema PGM._Schema_annotations @@ var "schema")] $
        Eithers.bind (Optionals.match (Annotations.getTypeAnnotation @@ var "propKeyKey" @@ (Core.fieldTypeType $ var "field")) (right nothing) ("a" ~> Eithers.map (lambda "x" $ just (var "x")) (extractString @@ var "cx" @@ var "g" @@ var "a")))
          ("alias" ~> Eithers.bind (Optionals.match (Annotations.getTypeAnnotation @@ var "propValueKey" @@ (Core.fieldTypeType $ var "field")) (right (inject PGM._ValueSpec PGM._ValueSpec_value unit)) (TermsToElements.decodeValueSpec @@ var "cx" @@ var "g"))
            ("values" ~> right (pair (var "field") (pair (var "values") (var "alias"))))))
      (Lists.filter
        ("field" ~> lets [
          "annots">: project PGM._Schema PGM._Schema_annotations @@ var "schema",
          "ignoreKey">: Core.name $ project PGM._AnnotationSchema PGM._AnnotationSchema_ignore @@ var "annots",
          "specialKeys">: cases PG._ElementKind Nothing [
            PG._ElementKind_vertex>>: constant $ list [
              Core.name $ project PGM._AnnotationSchema PGM._AnnotationSchema_vertexId @@ var "annots",
              Core.name $ project PGM._AnnotationSchema PGM._AnnotationSchema_outEdgeLabel @@ var "annots",
              Core.name $ project PGM._AnnotationSchema PGM._AnnotationSchema_inEdgeLabel @@ var "annots"],
            PG._ElementKind_edge>>: constant $ list [
              Core.name $ project PGM._AnnotationSchema PGM._AnnotationSchema_edgeId @@ var "annots",
              Core.name $ project PGM._AnnotationSchema PGM._AnnotationSchema_outVertex @@ var "annots",
              Core.name $ project PGM._AnnotationSchema PGM._AnnotationSchema_inVertex @@ var "annots"]]
            @@ var "kind",
          "allKeys">: Lists.concat $ list [list [var "ignoreKey"], var "specialKeys"],
          "hasSpecialAnnotation">: Lists.foldl
            ("b" ~> "k" ~> Logic.or (var "b") (Optionals.isGiven (Annotations.getTypeAnnotation @@ var "k" @@ (Core.fieldTypeType $ var "field"))))
            false
            (var "allKeys"),
          "hasSpecialFieldName">: Lists.foldl
            ("b" ~> "k" ~> Logic.or (var "b") (Equality.equal (Core.fieldTypeName $ var "field") (var "k")))
            false
            (var "specialKeys")] $
          Logic.not (Logic.or (var "hasSpecialAnnotation") (var "hasSpecialFieldName")))
        (var "fields"))

-- | Find a single field with a given annotation key
findSingleFieldWithAnnotationKey :: TypedTermDefinition (InferenceContext -> Name -> Name -> [FieldType]
  -> Either Error (Y.Maybe FieldType))
findSingleFieldWithAnnotationKey = define "findSingleFieldWithAnnotationKey" $
  doc "Find a single field with a given annotation key" $
  "cx" ~> "tname" ~> "key" ~> "fields" ~> lets [
    "matches">: Lists.filter
      ("f" ~> Optionals.isGiven (Annotations.getTypeAnnotation @@ var "key" @@ (Core.fieldTypeType $ var "f")))
      (var "fields")] $
    Logic.ifElse (Ordering.gt (Lists.length $ var "matches") (int32 1))
      (err (var "cx") (string "Multiple fields marked as '" ++ (Core.unName $ var "key") ++ string "' in record type " ++ (Core.unName $ var "tname")))
      (right (Lists.head $ var "matches"))

-- | Determine whether the spec has vertex adapters based on direction and out/in specs
hasVertexAdapters :: TypedTermDefinition (PG.Direction -> Y.Maybe a -> Y.Maybe b -> Bool)
hasVertexAdapters = define "hasVertexAdapters" $
  doc "Determine whether the spec has vertex adapters based on direction and out/in specs" $
  "dir" ~> "mOutSpec" ~> "mInSpec" ~>
    cases PG._Direction Nothing [
      PG._Direction_out>>: constant $ Optionals.isGiven (var "mInSpec"),
      PG._Direction_in>>: constant $ Optionals.isGiven (var "mOutSpec"),
      PG._Direction_both>>: constant $ Logic.and (Optionals.isGiven (var "mOutSpec")) (Optionals.isGiven (var "mInSpec"))]
    @@ var "dir"

-- | Create a projection adapter from a projection spec
projectionAdapter :: TypedTermDefinition (InferenceContext -> Graph -> t -> Coder Term v e -> (FieldType, PGM.ValueSpec, Y.Maybe String) -> String
  -> Either Error (Name, Adapter Type t Term v e))
projectionAdapter = define "projectionAdapter" $
  doc "Create a projection adapter from a projection spec" $
  "cx" ~> "g" ~> "idtype" ~> "coder" ~> "spec" ~> "key" ~> lets [
    "field">: Pairs.first $ var "spec",
    "values">: Pairs.first $ Pairs.second $ var "spec"] $
    Eithers.bind (TermsToElements.parseValueSpec @@ var "cx" @@ var "g" @@ var "values")
      ("traversal" ~> right (pair
        (Core.fieldTypeName $ var "field")
        (Coders.adapter true (Core.fieldTypeType $ var "field") (var "idtype")
          (Coders.coder
            ("typ" ~>
              Eithers.bind (traverseToSingleTerm @@ var "cx" @@ (var "key" ++ string "-projection") @@ (var "traversal" @@ var "cx") @@ var "typ")
                ("t" ~> Coders.coderEncode (var "coder") @@ var "t"))
            ("_" ~> left (Error.errorOther $ Error.otherError $ string "edge '" ++ var "key" ++ string "' decoding is not yet supported"))))))

-- | Create a property adapter from a property spec
propertyAdapter :: TypedTermDefinition (InferenceContext -> Graph -> PGM.Schema Graph t v e -> (FieldType, PGM.ValueSpec, Y.Maybe String)
  -> Either Error (Adapter FieldType (PG.PropertyType t) Field (PG.Property v) e))
propertyAdapter = define "propertyAdapter" $
  doc "Create a property adapter from a property spec" $
  "cx" ~> "g" ~> "schema" ~> "spec" ~> lets [
    "tfield">: Pairs.first $ var "spec",
    "values">: Pairs.first $ Pairs.second $ var "spec",
    "alias">: Pairs.second $ Pairs.second $ var "spec",
    "key">: wrap PG._PropertyKey $ (Optionals.withDefault (Core.unName $ (Core.fieldTypeName $ var "tfield")) (var "alias")),
    "ftyp">: Strip.deannotateType @@ (Core.fieldTypeType $ var "tfield"),
    "isMaybe">: match _Type (var "ftyp") (Just false) [
      _Type_optional>>: constant true]] $
    Eithers.bind (Coders.coderEncode (project PGM._Schema PGM._Schema_propertyTypes @@ var "schema") @@ (Core.fieldTypeType $ var "tfield"))
      ("pt" ~> Eithers.bind (TermsToElements.parseValueSpec @@ var "cx" @@ var "g" @@ var "values")
        ("traversal" ~> right
          (Coders.adapter true (var "tfield")
            (record PG._PropertyType [
              PG._PropertyType_key>>: var "key",
              PG._PropertyType_value>>: var "pt",
              PG._PropertyType_required>>: Logic.not (var "isMaybe")])
            (Coders.coder
              ("dfield" ~>
                Eithers.bind (traverseToSingleTerm @@ var "cx" @@ string "property traversal" @@ (var "traversal" @@ var "cx") @@ (Core.fieldTerm $ var "dfield"))
                  ("result" ~> Eithers.bind (Coders.coderEncode (project PGM._Schema PGM._Schema_propertyValues @@ var "schema") @@ var "result")
                    ("value" ~> right (record PG._Property [
                      PG._Property_key>>: var "key",
                      PG._Property_value>>: var "value"]))))
              ("_" ~> left (Error.errorOther $ Error.otherError $ string "property decoding is not yet supported"))))))

-- | Extract property types from property adapters
propertyTypes :: TypedTermDefinition ([Adapter FieldType (PG.PropertyType t) Field (PG.Property v) e] -> [PG.PropertyType t])
propertyTypes = define "propertyTypes" $
  doc "Extract property types from property adapters" $
  "propAdapters" ~>
    Lists.map
      ("a" ~> record PG._PropertyType [
        PG._PropertyType_key>>: project PG._PropertyType PG._PropertyType_key @@ (Coders.adapterTarget $ var "a"),
        PG._PropertyType_value>>: project PG._PropertyType PG._PropertyType_value @@ (Coders.adapterTarget $ var "a"),
        PG._PropertyType_required>>: project PG._PropertyType PG._PropertyType_required @@ (Coders.adapterTarget $ var "a")])
      (var "propAdapters")

-- | Select an edge id from record fields using an id adapter
selectEdgeId :: TypedTermDefinition (InferenceContext -> M.Map Name Term -> (Name, Adapter Type t Term v e) -> Either Error v)
selectEdgeId = define "selectEdgeId" $
  doc "Select an edge id from record fields using an id adapter" $
  "cx" ~> "fields" ~> "ad" ~> lets [
    "fname">: Pairs.first $ var "ad",
    "adapter">: Pairs.second $ var "ad"] $
    Optionals.match (Maps.lookup (var "fname") (var "fields" :: TypedTerm (M.Map Name Term))) (err (var "cx") (string "no " ++ (Core.unName $ var "fname") ++ string " in record")) ("t" ~> Coders.coderEncode (Coders.adapterCoder $ var "adapter") @@ var "t")

-- | Select a vertex id from record fields using an id adapter
selectVertexId :: TypedTermDefinition (InferenceContext -> M.Map Name Term -> (Name, Adapter Type t Term v e) -> Either Error v)
selectVertexId = define "selectVertexId" $
  doc "Select a vertex id from record fields using an id adapter" $
  "cx" ~> "fields" ~> "ad" ~> lets [
    "fname">: Pairs.first $ var "ad",
    "adapter">: Pairs.second $ var "ad"] $
    Optionals.match (Maps.lookup (var "fname") (var "fields" :: TypedTerm (M.Map Name Term))) (err (var "cx") (string "no " ++ (Core.unName $ var "fname") ++ string " in record")) ("t" ~> Coders.coderEncode (Coders.adapterCoder $ var "adapter") @@ var "t")

-- | Traverse to a single term, failing if zero or multiple terms are found
traverseToSingleTerm :: TypedTermDefinition (InferenceContext -> String -> (Term -> Either Error [Term]) -> Term -> Either Error Term)
traverseToSingleTerm = define "traverseToSingleTerm" $
  doc "Traverse to a single term, failing if zero or multiple terms are found" $
  "cx" ~> "desc" ~> "traversal" ~> "term" ~>
    Eithers.bind (var "traversal" @@ var "term")
      ("terms" ~>
        Logic.ifElse (Lists.isEmpty $ var "terms")
          (err (var "cx") (var "desc" ++ string " did not resolve to a term"))
          (Logic.ifElse (Equality.equal (Lists.length $ var "terms") (int32 1))
            (Optionals.match (Lists.head $ var "terms") (err (var "cx") (var "desc" ++ string " resolved to multiple terms")) (reify right))
            (err (var "cx") (var "desc" ++ string " resolved to multiple terms"))))

unexpectedE :: TypedTerm InferenceContext -> TypedTerm String -> TypedTerm String -> TypedTerm (Either Error a)
unexpectedE cx expected found = err cx (string "Expected " ++ expected ++ string ", found: " ++ found)

-- | Create a vertex coder given all components
vertexCoder :: forall t v e. TypedTermDefinition (InferenceContext -> Graph -> PGM.Schema Graph t v e -> Type -> t -> Name -> PG.VertexLabel
  -> (Name, Adapter Type t Term v e)
  -> [Adapter FieldType (PG.PropertyType t) Field (PG.Property v) e]
  -> [(PG.Direction, FieldType, PG.EdgeLabel, Adapter Type (PG.ElementTypeTree t) Term (PG.ElementTree v) e)]
  -> Adapter Type (PG.ElementTypeTree t) Term (PG.ElementTree v) e)
vertexCoder = define "vertexCoder" $
  doc "Create a vertex coder given all components" $
  "cx" ~> "g" ~> "schema" ~> "source" ~> "vidType" ~> "tname" ~> "vlabel" ~>
  "idAdapter" ~> "propAdapters" ~> "edgeAdapters" ~> lets [
    "vtype">: record PG._VertexType [
      PG._VertexType_label>>: var "vlabel",
      PG._VertexType_id>>: var "vidType",
      PG._VertexType_properties>>: propertyTypes @@ var "propAdapters"],
    "depTypes">: Lists.map
      ("ea" ~> Coders.adapterTarget $ (Pairs.second $ Pairs.second $ Pairs.second $ var "ea"))
      (var "edgeAdapters"),
    "target">: elementTypeTreeVertex @@ var "vtype" @@ var "depTypes"] $
    Coders.adapter true (var "source") (var "target")
      (Coders.coder
        ("term" ~>
          lets ["deannot">: Strip.deannotateTerm @@ var "term",
                -- Unwrap TermOptional if present
                "unwrapped">: match _Term (var "deannot") (Just $ var "deannot") [
                  _Term_optional>>: "mt" ~> Optionals.withDefault (var "deannot") (var "mt")],
                "rec">: match _Term (var "unwrapped") Nothing [
                  _Term_record>>: lambda "r" $ var "r"],
                "fmap">: Resolution.fieldMap @@ (Core.recordFields $ var "rec")] $
          Eithers.bind (selectVertexId @@ var "cx" @@ var "fmap" @@ var "idAdapter")
            ("vid" ~> Eithers.bind (encodeProperties @@ var "cx" @@ var "fmap" @@ var "propAdapters")
              ("props" ~>
                -- Find dependencies from edge adapters
                Eithers.bind (Eithers.map (lambda "xs" $ Lists.concat (var "xs"))
                  (Eithers.mapList
                    ("ea" ~> lets [
                      "eaDir">: Pairs.first $ var "ea",
                      "eaField">: Pairs.first $ Pairs.second $ var "ea",
                      "eaLabel">: Pairs.first $ Pairs.second $ Pairs.second $ var "ea",
                      "eaAdapter">: Pairs.second $ Pairs.second $ Pairs.second $ var "ea"] $
                      Optionals.match (Maps.lookup (Core.fieldTypeName $ var "eaField") (var "fmap")) (right (list ([] :: [TypedTerm (PG.ElementTree v)]))) ("fterm" ~> Eithers.map
                          ("tree" ~>
                            -- fixTree: inspect element tree self
                            cases PG._Element Nothing [
                              PG._Element_vertex>>: "vtx" ~> lets [
                                -- Child is a vertex: create an edge connecting parent to child
                                "otherid">: project PG._Vertex PG._Vertex_id @@ var "vtx",
                                "edgeid">: project PGM._Schema PGM._Schema_defaultEdgeId @@ var "schema",
                                "outId">: cases PG._Direction Nothing [
                                  PG._Direction_out>>: constant $ var "vid",
                                  PG._Direction_in>>: constant $ var "otherid"]
                                  @@ var "eaDir",
                                "inId">: cases PG._Direction Nothing [
                                  PG._Direction_out>>: constant $ var "otherid",
                                  PG._Direction_in>>: constant $ var "vid"]
                                  @@ var "eaDir",
                                "edge">: inject PG._Element PG._Element_edge (record PG._Edge [
                                  PG._Edge_label>>: var "eaLabel",
                                  PG._Edge_id>>: var "edgeid",
                                  PG._Edge_out>>: var "outId",
                                  PG._Edge_in>>: var "inId",
                                  PG._Edge_properties>>: (Maps.empty :: TypedTerm (M.Map PG.PropertyKey v))])] $
                                list [record PG._ElementTree [
                                  PG._ElementTree_self>>: var "edge",
                                  PG._ElementTree_dependencies>>: list [var "tree"]]],
                              PG._Element_edge>>: "edg" ~> lets [
                                -- Child is an edge: fix its out/in vertex id
                                "fixedEdge">: cases PG._Direction Nothing [
                                  PG._Direction_out>>: constant $ record PG._Edge [
                                    PG._Edge_label>>: project PG._Edge PG._Edge_label @@ var "edg",
                                    PG._Edge_id>>: project PG._Edge PG._Edge_id @@ var "edg",
                                    PG._Edge_out>>: var "vid",
                                    PG._Edge_in>>: project PG._Edge PG._Edge_in @@ var "edg",
                                    PG._Edge_properties>>: project PG._Edge PG._Edge_properties @@ var "edg"],
                                  PG._Direction_in>>: constant $ record PG._Edge [
                                    PG._Edge_label>>: project PG._Edge PG._Edge_label @@ var "edg",
                                    PG._Edge_id>>: project PG._Edge PG._Edge_id @@ var "edg",
                                    PG._Edge_out>>: project PG._Edge PG._Edge_out @@ var "edg",
                                    PG._Edge_in>>: var "vid",
                                    PG._Edge_properties>>: project PG._Edge PG._Edge_properties @@ var "edg"]]
                                  @@ var "eaDir"] $
                                list [record PG._ElementTree [
                                  PG._ElementTree_self>>: inject PG._Element PG._Element_edge (var "fixedEdge"),
                                  PG._ElementTree_dependencies>>: project PG._ElementTree PG._ElementTree_dependencies @@ var "tree"]]]
                            @@ (project PG._ElementTree PG._ElementTree_self @@ var "tree"))
                          (Coders.coderEncode (Coders.adapterCoder $ var "eaAdapter") @@ var "fterm")))
                    (var "edgeAdapters")))
                  ("deps" ~>
                    right (elementTreeVertex
                      @@ (record PG._Vertex [
                        PG._Vertex_label>>: var "vlabel",
                        PG._Vertex_id>>: var "vid",
                        PG._Vertex_properties>>: var "props"])
                      @@ var "deps")))))
        ("_" ~> left (Error.errorOther $ Error.otherError $ string "vertex decoding is not yet supported")))

-- | Create a vertex id adapter
vertexIdAdapter :: TypedTermDefinition (InferenceContext -> Graph -> PGM.Schema Graph t v e -> t -> Name -> Name -> [FieldType]
  -> Either Error (Name, Adapter Type t Term v e))
vertexIdAdapter = define "vertexIdAdapter" $
  doc "Create a vertex id adapter" $
  "cx" ~> "g" ~> "schema" ~> "vidType" ~> "name" ~> "idKey" ~> "fields" ~>
    Eithers.bind (findIdProjectionSpec @@ var "cx" @@ true @@ var "name" @@ var "idKey" @@ var "fields")
      ("mIdSpec" ~> Optionals.match (var "mIdSpec") (left $ Error.errorOther $ Error.otherError $ string "vertexIdAdapter: no id projection spec") ("idSpec" ~> projectionAdapter @@ var "cx" @@ var "g" @@ var "vidType" @@ (project PGM._Schema PGM._Schema_vertexIds @@ var "schema") @@ var "idSpec" @@ string "id"))
