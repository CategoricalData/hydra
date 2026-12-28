{-# LANGUAGE ScopedTypeVariables #-}

-- | Term-level definitions for property graph to RDF/SHACL mapping.
-- Includes both instance-level (PG data → RDF triples) and schema-level
-- (GraphSchema → SHACL ShapesGraph) mappings.

module Hydra.Sources.Pg.Rdf.Mappings where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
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
import qualified Hydra.Sources.Pg.Model                as PgModel
import qualified Hydra.Sources.Pg.Rdf.Environment      as PgRdfEnvironment
import qualified Hydra.Sources.Rdf.Syntax              as RdfSyntax
import qualified Hydra.Sources.Rdf.Utils               as RdfUtils
import qualified Hydra.Sources.Shacl.Model             as ShaclModel
import qualified Hydra.Pg.Model                            as PG       -- Generated PG types
import qualified Hydra.Rdf.Syntax               as Rdf      -- Generated RDF types
import qualified Hydra.Rdf.Shacl.Model              as Shacl    -- Generated SHACL types
import qualified Hydra.Pg.Dsl.Model                        as PgDsl    -- Generated PG DSL
import qualified Hydra.Rdf.Dsl.Shacl.Model         as ShaclDsl -- Generated SHACL DSL
import qualified Hydra.Rdf.Dsl.Syntax          as RdfDsl   -- Generated RDF DSL


ns :: ModuleName
ns = ModuleName "hydra.pg.rdf.mappings"

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.lib.sets", ModuleName "hydra.pg.model", ModuleName "hydra.pg.rdf.environment", ModuleName "hydra.rdf.shacl.model", ModuleName "hydra.rdf.syntax", ModuleName "hydra.rdf.utils"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Mappings from property graph schemas to SHACL shapes graphs, and from property graph data to RDF graphs")}
  where
    definitions = [
      toDefinition edgeTypesToPropertyShapes,
      toDefinition encodeEdge,
      toDefinition encodeLazyGraph,
      toDefinition (encodeVertex :: TypedTermDefinition (Graph -> PG.Vertex String -> Rdf.Description)),
      toDefinition graphSchemaToShapesGraph,
      toDefinition propertyTypeToPropertyShape,
      toDefinition vertexTypeToNodeShape]


-- PgRdfEnvironment field accessors (not yet code-generated)
_PgRdfEnvironment :: Name
_PgRdfEnvironment = Name "hydra.pg.rdf.environment.PgRdfEnvironment"

-- | A helper for creating empty SHACL common properties with only constraints specified.
emptyCommonWith :: TypedTerm (S.Set Shacl.CommonConstraint) -> TypedTerm (S.Set Rdf.RdfsClass) -> TypedTerm Shacl.CommonProperties
emptyCommonWith constraints targetClasses = ShaclDsl.commonProperties
  constraints                               -- constraints
  nothing                                   -- deactivated
  (asTerm RdfUtils.emptyLangStrings)        -- message
  ShaclDsl.severityViolation                -- severity
  targetClasses                             -- targetClass
  Sets.empty                                -- targetNode
  Sets.empty                                -- targetObjectsOf
  Sets.empty                                -- targetSubjectsOf

-- | Encode a property graph edge as an RDF description.
-- The out-vertex becomes the subject, the edge label becomes the predicate,
-- and the in-vertex becomes the object. Edge id and properties are discarded.
encodeEdge :: TypedTermDefinition (env -> PG.Edge v -> Rdf.Description)
encodeEdge = define "encodeEdge" $
  doc "Encode a property graph edge as an RDF description" $
  lambda "env" $ lambda "edge" $
    lets [
      "elab">: PgDsl.edgeLabel (var "edge"),
      "eout">: PgDsl.edgeOut (var "edge"),
      "ein">: PgDsl.edgeIn (var "edge"),
      "subj">: RdfDsl.resourceIri (envEncodeVertexId (var "env") @@ var "eout"),
      "obj">: RdfDsl.nodeIri (envEncodeVertexId (var "env") @@ var "ein"),
      "pred">: envEncodeEdgeLabel (var "env") @@ var "elab"
    ] $
    RdfDsl.description
      (asTerm RdfUtils.resourceToNode @@ var "subj")
      (RdfDsl.graph (Sets.singleton (RdfDsl.triple (var "subj") (var "pred") (var "obj"))))

-- | Encode an entire lazy property graph as an RDF graph.
-- Encodes all vertices and edges as descriptions, then merges them into a single graph.
encodeLazyGraph :: TypedTermDefinition (env -> PG.LazyGraph v -> Rdf.Graph)
encodeLazyGraph = define "encodeLazyGraph" $
  doc "Encode a lazy property graph as an RDF graph" $
  lambda "env" $ lambda "lg" $
    lets [
      "vertexDescs">: Lists.map (encodeVertex @@ var "env") (PgDsl.lazyGraphVertices (var "lg")),
      "edgeDescs">: Lists.map (encodeEdge @@ var "env") (PgDsl.lazyGraphEdges (var "lg")),
      "allDescs">: Lists.concat (list [var "vertexDescs", var "edgeDescs"])
    ] $
    asTerm RdfUtils.descriptionsToGraph @@ var "allDescs"

-- | Encode a property graph vertex as an RDF description.
-- The vertex id becomes the subject IRI, the vertex label becomes an rdf:type triple,
-- and each property becomes a triple with the property key as predicate and value as object.
-- The `forall env v.` (no constraint) exists only to bring `v` into scope for an in-body
-- `:: TypedTerm [(PG.PropertyKey, v)]` annotation, needed now that the generated `Hydra.Core.Dsl.Lib.Maps`
-- requires the map type to be pinned (the key here is concrete, so no `Ord`). See #467.
encodeVertex :: forall env v. TypedTermDefinition (env -> PG.Vertex v -> Rdf.Description)
encodeVertex = define "encodeVertex" $
  doc "Encode a property graph vertex as an RDF description" $
  lambda "env" $ lambda "vertex" $
    lets [
      "vlab">: PgDsl.vertexLabel (var "vertex"),
      "vid">: PgDsl.vertexId (var "vertex"),
      "vprops">: PgDsl.vertexProperties (var "vertex"),
      "subj">: RdfDsl.resourceIri (envEncodeVertexId (var "env") @@ var "vid"),
      "rtype">: RdfDsl.nodeIri (envEncodeVertexLabel (var "env") @@ var "vlab"),
      "typeTriple">: RdfDsl.triple (var "subj") (asTerm RdfUtils.rdfIri @@ string "type") (var "rtype"),
      "propTriples">: Lists.map
        (lambda "kv" $
          lets [
            "key">: Pairs.first (var "kv"),
            "val">: Pairs.second (var "kv"),
            "pred">: envEncodePropertyKey (var "env") @@ var "key",
            "obj">: RdfDsl.nodeLiteral (envEncodePropertyValue (var "env") @@ var "val")
          ] $
          RdfDsl.triple (var "subj") (var "pred") (var "obj"))
        ((Maps.toList (var "vprops")) :: TypedTerm [(PG.PropertyKey, v)]),
      "allTriples">: Lists.cons (var "typeTriple") (var "propTriples")
    ] $
    RdfDsl.description
      (asTerm RdfUtils.resourceToNode @@ var "subj")
      (RdfDsl.graph (Sets.fromList (var "allTriples")))

-- | Convert a GraphSchema to a SHACL ShapesGraph.
-- Each VertexType becomes a NodeShape definition with property shapes from
-- both the vertex's property types and outgoing edge types.
graphSchemaToShapesGraph
  :: TypedTermDefinition ((t -> Rdf.Iri) -> (PG.VertexLabel -> Rdf.Iri) -> (PG.EdgeLabel -> Rdf.Iri)
    -> (PG.PropertyKey -> Rdf.Iri) -> PG.GraphSchema t -> Shacl.ShapesGraph)
graphSchemaToShapesGraph = define "graphSchemaToShapesGraph" $
  doc "Convert a property graph schema to a SHACL shapes graph" $
  lambda "encodeType" $ lambda "encodeVertexLabel" $ lambda "encodeEdgeLabel"
    $ lambda "encodeKey" $ lambda "schema" $
    lets [
      "vertexTypes">: Maps.elems (PgDsl.graphSchemaVertices (var "schema")),
      "edgeTypes">: Maps.elems (PgDsl.graphSchemaEdges (var "schema")),
      "defs">: Lists.map
        (lambda "vt" $
          lets [
            "baseDef">: vertexTypeToNodeShape
              @@ var "encodeType" @@ var "encodeVertexLabel" @@ var "encodeKey" @@ var "vt",
            "edgeShapes">: edgeTypesToPropertyShapes
              @@ var "encodeVertexLabel" @@ var "encodeEdgeLabel"
              @@ PgDsl.vertexTypeLabel (var "vt") @@ var "edgeTypes",
            "baseShape">: ShaclDsl.definitionTarget (var "baseDef"),
            "baseNode">:
              match Shacl._Shape (var "baseShape") Nothing [
                Shacl._Shape_node>>: lambda "ns" $ var "ns",
                Shacl._Shape_property>>: lambda "_" $
                  ShaclDsl.nodeShape (emptyCommonWith Sets.empty Sets.empty)],
            "baseCommon">: ShaclDsl.nodeShapeCommon (var "baseNode"),
            "mergedConstraints">: Sets.union
              (ShaclDsl.commonPropertiesConstraints (var "baseCommon"))
              (Sets.fromList (var "edgeShapes")),
            "updatedCommon">: ShaclDsl.commonPropertiesWithConstraints
              (var "baseCommon") (var "mergedConstraints"),
            "updatedShape">: ShaclDsl.shapeNode (ShaclDsl.nodeShape (var "updatedCommon"))
          ] $
          ShaclDsl.definitionWithTarget (var "baseDef") (var "updatedShape"))
        (var "vertexTypes")
    ] $
    ShaclDsl.shapesGraph (Sets.fromList (var "defs"))

envEncodeEdgeLabel :: TypedTerm a -> TypedTerm b
envEncodeEdgeLabel env = project _PgRdfEnvironment (Name "encodeEdgeLabel") @@ env

envEncodePropertyKey :: TypedTerm a -> TypedTerm b
envEncodePropertyKey env = project _PgRdfEnvironment (Name "encodePropertyKey") @@ env

envEncodePropertyValue :: TypedTerm a -> TypedTerm b
envEncodePropertyValue env = project _PgRdfEnvironment (Name "encodePropertyValue") @@ env


-- | Convert a list of edge types into property shape constraints for a given vertex type.
-- For each edge type whose out-vertex label matches the vertex label, produces a
-- CommonConstraint.property entry with sh:path set to the edge label IRI and
-- sh:class set to the in-vertex's class IRI.
edgeTypesToPropertyShapes
  :: TypedTermDefinition ((PG.VertexLabel -> Rdf.Iri) -> (PG.EdgeLabel -> Rdf.Iri) -> PG.VertexLabel
    -> [PG.EdgeType t] -> [Shacl.CommonConstraint])
edgeTypesToPropertyShapes = define "edgeTypesToPropertyShapes" $
  doc "Convert edge types into property shape constraints for a given vertex label" $
  lambda "encodeVertexLabel" $ lambda "encodeEdgeLabel" $ lambda "vertexLabel" $ lambda "edgeTypes" $
    Lists.concat (Lists.map
      (lambda "et" $
        lets [
          "outLabel">: PgDsl.edgeTypeOut (var "et"),
          "matchesVertex">: Equality.equal
            (unwrap PG._VertexLabel @@ var "outLabel")
            (unwrap PG._VertexLabel @@ var "vertexLabel")
        ] $
        lets [
          "edgeShape">: ShaclDsl.commonConstraintProperty (Sets.singleton
            (ShaclDsl.referenceAnonymous (simplePropertyShape
              (emptyCommonWith
                (Sets.singleton (ShaclDsl.commonConstraintClass
                  (Sets.singleton (RdfDsl.rdfsClass (var "encodeVertexLabel" @@ PgDsl.edgeTypeIn (var "et"))))))
                Sets.empty)
              Sets.empty
              (var "encodeEdgeLabel" @@ PgDsl.edgeTypeLabel (var "et")))))
        ] $
        Logic.ifElse (var "matchesVertex")
          (list [var "edgeShape"])
          (TypedTerm (TermList []) :: TypedTerm [Shacl.CommonConstraint]))
      (var "edgeTypes"))

envEncodeVertexId :: TypedTerm a -> TypedTerm b
envEncodeVertexId env = project _PgRdfEnvironment (Name "encodeVertexId") @@ env

envEncodeVertexLabel :: TypedTerm a -> TypedTerm b
envEncodeVertexLabel env = project _PgRdfEnvironment (Name "encodeVertexLabel") @@ env

-- | A helper for creating a SHACL property shape with minimal fields.
simplePropertyShape :: TypedTerm Shacl.CommonProperties -> TypedTerm (S.Set Shacl.PropertyShapeConstraint)
  -> TypedTerm Rdf.Iri -> TypedTerm Shacl.PropertyShape
simplePropertyShape common constraints path = ShaclDsl.propertyShape
  common                                    -- common
  constraints                               -- constraints
  nothing                                   -- defaultValue
  (asTerm RdfUtils.emptyLangStrings)        -- description
  (asTerm RdfUtils.emptyLangStrings)        -- name
  nothing                                   -- order
  path                                      -- path

-- | Convert a PropertyType to a SHACL PropertyShape.
-- The property key becomes the sh:path, and the type becomes a sh:datatype constraint.
-- If the property is required, sh:minCount is set to 1.
propertyTypeToPropertyShape
  :: TypedTermDefinition ((t -> Rdf.Iri) -> (PG.PropertyKey -> Rdf.Iri) -> PG.PropertyType t -> Shacl.PropertyShape)
propertyTypeToPropertyShape = define "propertyTypeToPropertyShape" $
  doc "Convert a property type to a SHACL property shape" $
  lambda "encodeType" $ lambda "encodeKey" $ lambda "pt" $
    lets [
      "key">: PgDsl.propertyTypeKey (var "pt"),
      "path">: var "encodeKey" @@ var "key",
      "required_">: PgDsl.propertyTypeRequired (var "pt"),
      "dtIri">: var "encodeType" @@ PgDsl.propertyTypeValue (var "pt"),
      "constraints">: Sets.singleton (ShaclDsl.commonConstraintDatatype (var "dtIri")),
      "propConstraints">:
        Logic.ifElse (var "required_")
          (Sets.singleton (ShaclDsl.propertyShapeConstraintMinCount (bigint 1)))
          Sets.empty
    ] $
    simplePropertyShape
      (emptyCommonWith (var "constraints") Sets.empty)
      (var "propConstraints")
      (var "path")

-- | Convert a VertexType to a SHACL Definition<Shape>, producing a NodeShape
-- with sh:targetClass set to the vertex label IRI, and property shapes for
-- each property type in the vertex type.
vertexTypeToNodeShape
  :: TypedTermDefinition ((t -> Rdf.Iri) -> (PG.VertexLabel -> Rdf.Iri) -> (PG.PropertyKey -> Rdf.Iri)
    -> PG.VertexType t -> Shacl.Definition Shacl.Shape)
vertexTypeToNodeShape = define "vertexTypeToNodeShape" $
  doc "Convert a vertex type to a SHACL node shape definition" $
  lambda "encodeType" $ lambda "encodeLabel" $ lambda "encodeKey" $ lambda "vt" $
    lets [
      "label">: PgDsl.vertexTypeLabel (var "vt"),
      "labelIri">: var "encodeLabel" @@ var "label",
      "propTypes">: PgDsl.vertexTypeProperties (var "vt"),
      "propShapes">: Lists.map
        (lambda "pt" $
          ShaclDsl.commonConstraintProperty (Sets.singleton
            (ShaclDsl.referenceAnonymous
              (propertyTypeToPropertyShape
                @@ var "encodeType" @@ var "encodeKey" @@ var "pt"))))
        (var "propTypes"),
      "common">: emptyCommonWith
        (Sets.fromList (var "propShapes"))
        (Sets.singleton (RdfDsl.rdfsClass (var "labelIri")))
    ] $
    ShaclDsl.definition
      (var "labelIri")
      (ShaclDsl.shapeNode (ShaclDsl.nodeShape (var "common")))
