{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Pg.SubtypeGraph where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
import Hydra.Core.Overlay.Haskell.Libraries
import qualified Hydra.Core.Dsl.Paths        as Paths
import qualified Hydra.Core.Overlay.Haskell.Dsl.Annotations       as Annotations
import qualified Hydra.Core.Dsl.Ast          as Ast
import qualified Hydra.Core.Overlay.Haskell.Bootstrap         as Bootstrap
import qualified Hydra.Core.Dsl.Errors      as Error
import qualified Hydra.Core.Dsl.Coders       as Coders
import qualified Hydra.Core.Dsl.Util      as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core         as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Graph        as Graph
import qualified Hydra.Core.Dsl.Json.Model         as Json
import qualified Hydra.Core.Dsl.Lib.Chars    as Chars
import qualified Hydra.Core.Dsl.Lib.Eithers  as Eithers
import qualified Hydra.Core.Dsl.Lib.Equality as Equality
import qualified Hydra.Core.Dsl.Lib.Lists    as Lists
import qualified Hydra.Core.Dsl.Lib.Literals as Literals
import qualified Hydra.Core.Dsl.Lib.Logic    as Logic
import qualified Hydra.Core.Dsl.Lib.Maps     as Maps
import qualified Hydra.Core.Dsl.Lib.Math     as Math
import qualified Hydra.Core.Dsl.Lib.Optionals   as Optionals
import qualified Hydra.Core.Dsl.Lib.Pairs    as Pairs
import qualified Hydra.Core.Dsl.Lib.Sets     as Sets
import qualified Hydra.Core.Dsl.Lib.Strings  as Strings
import qualified Hydra.Core.Overlay.Haskell.Dsl.Literals          as Literals
import qualified Hydra.Core.Overlay.Haskell.Dsl.LiteralTypes      as LiteralTypes
import qualified Hydra.Core.Overlay.Haskell.Dsl.Base         as MetaBase
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms        as MetaTerms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types        as MetaTypes
import qualified Hydra.Core.Dsl.Packaging       as Packaging
import qualified Hydra.Core.Dsl.Parsing      as Parsing
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms     as Phantoms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Prims             as Prims
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Tabular           as Tabular
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing      as Testing
import qualified Hydra.Core.Overlay.Haskell.Dsl.Terms             as Terms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Tests             as Tests
import qualified Hydra.Core.Dsl.Topology     as Topology
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types             as Types
import qualified Hydra.Core.Dsl.Typing       as Typing
import qualified Hydra.Core.Dsl.Util         as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants     as Variants
import           Hydra.Sources.Kernel.Types.All
import           Prelude hiding ((++))
import qualified Data.Int                    as I
import qualified Data.List                   as L
import qualified Data.Map                    as M
import qualified Data.Set                    as S
import qualified Data.Maybe                  as Y

import qualified Hydra.Sources.Kernel.Terms.Print.Paths as PrintPaths
import qualified Hydra.Sources.Kernel.Terms.Print.Core as PrintCore

-- Additional imports
import qualified Hydra.Pg.Model as PG
import qualified Hydra.Sources.Pg.Model as PgModel


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.pg.subtypeGraph"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.errors", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.model", ModuleName "hydra.core.paths", ModuleName "hydra.core.print.model", ModuleName "hydra.core.print.paths", ModuleName "hydra.pg.model"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just
              ("The property-graph schema of a type graph (hydra.core.paths.TypeGraph): the subtype-graph"
               <> " analogue of hydra.pg.subtermGraph. Every graph encoded by encodeTermGraph from terms of"
               <> " the types in a schema conforms to the schema derived here from those types."))}
  where
   definitions = [
     toDefinition encodeTypeGraph,
     toDefinition encodeTypeGraphChecked,
     toDefinition encodeTypeNode,
     toDefinition erasedTypeStepText,
     toDefinition isDataLikeType,
     toDefinition isFunctionLikeType,
     toDefinition isUnionType,
     toDefinition mapEntryLabel,
     toDefinition subtypeStepIndexed,
     toDefinition unsupportedPositions]

-- | The path-erased text of a subtype step: the subtype-side analogue of erasedStepText. The key and
--   value steps of a map are named for the components of the entry pair that the term graph inserts
--   between a map and its keys and values (mapEntry, then pairFirst or pairSecond).
erasedTypeStepText :: TypedTermDefinition (SubtypeStep -> String)
erasedTypeStepText = define "erasedTypeStepText" $
  doc "The path-erased text of a subtype step; map keys and values are named for the entry pair's components" $
  "step" ~>
  match _SubtypeStep (var "step") (Just $ PrintPaths.subtypeStep @@ var "step") [
    _SubtypeStep_mapKeys>>: constant $ string "pairFirst",
    _SubtypeStep_mapValues>>: constant $ string "pairSecond",
    _SubtypeStep_recordField>>: "n" ~> Core.unName $ var "n",
    _SubtypeStep_unionField>>: "n" ~> Core.unName $ var "n"]

-- | A type is data-like if it is built only from literal types, unit, and the collection constructors
--   over data-like types. This mirrors isDataLikeTerm on the instance side: a data-like child is folded
--   into a property of its parent.
isDataLikeType :: TypedTermDefinition (Type -> Bool)
isDataLikeType = define "isDataLikeType" $
  doc "Whether a type consists only of literal types, unit and collections thereof" $
  "t" ~>
  match _Type (var "t") (Just false) [
    _Type_annotated>>: "at" ~> isDataLikeType @@ (Core.annotatedTypeBody $ var "at"),
    _Type_either>>: "e" ~> Logic.and
      (isDataLikeType @@ (Core.eitherTypeLeft $ var "e"))
      (isDataLikeType @@ (Core.eitherTypeRight $ var "e")),
    _Type_list>>: "el" ~> isDataLikeType @@ var "el",
    _Type_literal>>: constant true,
    _Type_map>>: "m" ~> Logic.and
      (isDataLikeType @@ (Core.mapTypeKeys $ var "m"))
      (isDataLikeType @@ (Core.mapTypeValues $ var "m")),
    _Type_optional>>: "el" ~> isDataLikeType @@ var "el",
    _Type_pair>>: "p" ~> Logic.and
      (isDataLikeType @@ (Core.pairTypeFirst $ var "p"))
      (isDataLikeType @@ (Core.pairTypeSecond $ var "p")),
    _Type_set>>: "el" ~> isDataLikeType @@ var "el",
    _Type_unit>>: constant true]

-- | Function and universally quantified types are in the computation fragment. Values of these types
--   are not represented structurally (they are quoted values; see #298), so they get no schema elements.
isFunctionLikeType :: TypedTermDefinition (Type -> Bool)
isFunctionLikeType = define "isFunctionLikeType" $
  doc "Whether a type is a function type or a universally quantified type" $
  "t" ~>
  match _Type (var "t") (Just false) [
    _Type_annotated>>: "at" ~> isFunctionLikeType @@ (Core.annotatedTypeBody $ var "at"),
    _Type_forall>>: constant true,
    _Type_function>>: constant true]

-- | Whether a type is a union type (possibly annotated). Fields of a union are optional in a vertex type,
--   because an instance carries exactly one of them.
isUnionType :: TypedTermDefinition (Type -> Bool)
isUnionType = define "isUnionType" $
  doc "Whether a type is a union type" $
  "t" ~>
  match _Type (var "t") (Just false) [
    _Type_annotated>>: "at" ~> isUnionType @@ (Core.annotatedTypeBody $ var "at"),
    _Type_union>>: constant true]

-- | For a map type, the printed type of its entry pair, which the term graph inserts between the map
--   and its keys and values; Nothing for every other type.
mapEntryLabel :: TypedTermDefinition (Type -> Maybe String)
mapEntryLabel = define "mapEntryLabel" $
  doc "The printed entry-pair type of a map type; Nothing for any other type" $
  "t" ~>
  match _Type (var "t") (Just nothing) [
    _Type_annotated>>: "at" ~> mapEntryLabel @@ (Core.annotatedTypeBody $ var "at"),
    _Type_map>>: "m" ~> just (PrintCore.type_ @@ (Core.typePair $ Core.pairType
      (Core.mapTypeKeys $ var "m")
      (Core.mapTypeValues $ var "m")))]

-- | Whether a step carries an index in the term graph (list and set elements). Map entries carry theirs
--   on the synthetic edge from the map to its entry pair.
subtypeStepIndexed :: TypedTermDefinition (SubtypeStep -> Bool)
subtypeStepIndexed = define "subtypeStepIndexed" $
  doc "Whether a subtype step corresponds to an indexed term step (list or set element)" $
  "step" ~>
  match _SubtypeStep (var "step") (Just false) [
    _SubtypeStep_listElement>>: constant true,
    _SubtypeStep_setElement>>: constant true]

-- | Encode one type-graph node into (the property types of its vertex type, the vertex types and edge
--   types contributed below it). This is the type-side image of encodeTermNode and follows the same
--   rules: a data-like child reached by an unindexed step becomes a property type; any other inline child
--   becomes a vertex type with an edge type to it; a reference to a named type becomes an edge type to
--   that type's own vertex type (or a property type if the named type is data-like); attribute links
--   other than a literal type, and function-like children, contribute nothing. A map's keys and values
--   hang off a synthetic entry-pair vertex type, as in the term graph.
encodeTypeNode :: TypedTermDefinition (M.Map Name TypeNode -> String -> TypeNode -> ([PG.PropertyType Type], ([PG.VertexType Type], [PG.EdgeType Type])))
encodeTypeNode = define "encodeTypeNode" $
  doc "Encode one type-graph node into (its property types, descendant vertex types, descendant edge types)" $
  "roots" ~> "owner" ~> "node" ~>
  "ownerType" <~ project _TypeNode _TypeNode_type @@ var "node" $
  "links" <~ project _TypeNode _TypeNode_links @@ var "node" $
  "entry" <~ mapEntryLabel @@ var "ownerType" $
  "effOwner" <~ Optionals.match (var "entry") (var "owner") ("l" ~> var "l") $
  "required" <~ Logic.not (isUnionType @@ var "ownerType") $
  "stringType" <~ Core.typeLiteral Core.literalTypeString $
  "indexProperty" <~ record PG._PropertyType [
    PG._PropertyType_key>>: wrap PG._PropertyKey (string "index"),
    PG._PropertyType_value>>: Core.typeLiteral (Core.literalTypeInteger Core.integerTypeInt32),
    PG._PropertyType_required>>: true] $
  "indexPropsFor" <~ ("step" ~> Logic.ifElse (subtypeStepIndexed @@ var "step")
    (list [var "indexProperty"])
    (list ([] :: [TypedTerm (PG.PropertyType Type)]))) $
  "propFor" <~ ("step" ~> "ty" ~> record PG._PropertyType [
    PG._PropertyType_key>>: wrap PG._PropertyKey (erasedTypeStepText @@ var "step"),
    PG._PropertyType_value>>: var "ty",
    PG._PropertyType_required>>: var "required"]) $
  "edgeFor" <~ ("step" ~> "target" ~> record PG._EdgeType [
    PG._EdgeType_label>>: wrap PG._EdgeLabel (Strings.concat (list [var "effOwner", string ".", erasedTypeStepText @@ var "step"])),
    PG._EdgeType_id>>: var "stringType",
    PG._EdgeType_out>>: wrap PG._VertexLabel (var "effOwner"),
    PG._EdgeType_in>>: wrap PG._VertexLabel (var "target"),
    PG._EdgeType_properties>>: var "indexPropsFor" @@ var "step"]) $
  "noProp" <~ (nothing :: TypedTerm (Maybe (PG.PropertyType Type))) $
  "noVertices" <~ (list ([] :: [TypedTerm (PG.VertexType Type)])) $
  "noEdges" <~ (list ([] :: [TypedTerm (PG.EdgeType Type)])) $
  "nothingHere" <~ pair (var "noProp") (pair (var "noVertices") (var "noEdges")) $
  "perLink" <~ Lists.map
    ("link" ~> match _TypeLink (var "link")
      Nothing
      [
      _TypeLink_attribute>>: "a" ~>
        match _TypeAttributeLink (var "a") (Just $ var "nothingHere") [
          _TypeAttributeLink_literal>>: "lt" ~>
            pair (just (record PG._PropertyType [
                PG._PropertyType_key>>: wrap PG._PropertyKey (string "@literal"),
                PG._PropertyType_value>>: Core.typeLiteral (var "lt"),
                PG._PropertyType_required>>: true]))
              (pair (var "noVertices") (var "noEdges"))],
      _TypeLink_reference>>: "rl" ~> lets [
        "step">: project _TypeReferenceLink _TypeReferenceLink_step @@ var "rl",
        "target">: project _TypeReferenceLink _TypeReferenceLink_target @@ var "rl"]
        $ match _TypeReference (var "target") Nothing [
          _TypeReference_nominal>>: "nr" ~> lets [
            "name">: project _NominalTypeReference _NominalTypeReference_name @@ var "nr",
            "resolved">: Maps.lookup (var "name") (var "roots"),
            "asProperty">: Logic.and
              (Logic.not (subtypeStepIndexed @@ var "step"))
              (Optionals.match (var "resolved") false
                ("rn" ~> isDataLikeType @@ (project _TypeNode _TypeNode_type @@ var "rn")))]
            $ Logic.ifElse (var "asProperty")
              (pair (just (var "propFor" @@ var "step" @@ (Core.typeVariable $ var "name")))
                (pair (var "noVertices") (var "noEdges")))
              (pair (var "noProp") (pair (var "noVertices") (list [var "edgeFor" @@ var "step" @@ (Core.unName $ var "name")]))),
          -- A forall-bound variable occurrence: polymorphic types are outside the entity fragment.
          _TypeReference_variable>>: constant $ var "nothingHere"],
      _TypeLink_subtype>>: "sl" ~> lets [
        "step">: project _SubtypeLink _SubtypeLink_step @@ var "sl",
        "child">: project _SubtypeLink _SubtypeLink_child @@ var "sl",
        "childType">: project _TypeNode _TypeNode_type @@ var "child",
        "childLabel">: PrintCore.type_ @@ var "childType"]
        $ Logic.ifElse (isFunctionLikeType @@ var "childType")
          (var "nothingHere")
          (Logic.ifElse (Logic.and (isDataLikeType @@ var "childType") (Logic.not (subtypeStepIndexed @@ var "step")))
            (pair (just (var "propFor" @@ var "step" @@ var "childType"))
              (pair (var "noVertices") (var "noEdges")))
            (lets [
              "sub">: encodeTypeNode @@ var "roots" @@ var "childLabel" @@ var "child",
              "childVertexType">: record PG._VertexType [
                PG._VertexType_label>>: wrap PG._VertexLabel (var "childLabel"),
                PG._VertexType_id>>: var "stringType",
                PG._VertexType_properties>>: (Pairs.first (var "sub") :: TypedTerm [PG.PropertyType Type])]]
              $ pair (var "noProp")
                  (pair
                    (Lists.concat2 (list [var "childVertexType"]) (Pairs.first (Pairs.second (var "sub"))))
                    (Lists.concat2 (list [var "edgeFor" @@ var "step" @@ var "childLabel"]) (Pairs.second (Pairs.second (var "sub")))))))])
    (var "links") $
  "ownProps" <~ Optionals.mapOptional (reify Pairs.first) (var "perLink") $
  "descendants" <~ Lists.map (reify $ Pairs.second) (var "perLink") $
  "descVertices" <~ Lists.concat (Lists.map (reify Pairs.first) (var "descendants")) $
  "descEdges" <~ Lists.concat (Lists.map (reify Pairs.second) (var "descendants")) $
  Optionals.match (var "entry")
    (pair (var "ownProps") (pair (var "descVertices") (var "descEdges")))
    ("entryLabel" ~> lets [
      "entryVertexType">: record PG._VertexType [
        PG._VertexType_label>>: wrap PG._VertexLabel (var "entryLabel"),
        PG._VertexType_id>>: var "stringType",
        PG._VertexType_properties>>: var "ownProps"],
      "entryEdgeType">: record PG._EdgeType [
        PG._EdgeType_label>>: wrap PG._EdgeLabel (Strings.concat (list [var "owner", string ".mapEntry"])),
        PG._EdgeType_id>>: var "stringType",
        PG._EdgeType_out>>: wrap PG._VertexLabel (var "owner"),
        PG._EdgeType_in>>: wrap PG._VertexLabel (var "entryLabel"),
        PG._EdgeType_properties>>: list [var "indexProperty"]]]
      $ pair (list ([] :: [TypedTerm (PG.PropertyType Type)]))
          (pair
            (Lists.concat2 (list [var "entryVertexType"]) (var "descVertices"))
            (Lists.concat2 (list [var "entryEdgeType"]) (var "descEdges"))))

-- | Derive a property-graph schema from a type graph: a vertex type per root (named type) and per
--   structural vertex type below it, and an edge type per entity-valued position. The values and ids
--   of the schema are Hydra types (ids are strings). Pure and total over an already-built TypeGraph,
--   whose construction (hydra.core.subterms.schemaToTypeGraph) is the fallible step.
encodeTypeGraph :: TypedTermDefinition (TypeGraph -> PG.GraphSchema Type)
encodeTypeGraph = define "encodeTypeGraph" $
  doc ("Derive a property-graph schema from a type graph: the subtype-graph analogue of"
    <> " hydra.pg.subtermGraph.encodeTermGraph") $
  "tg" ~>
  "roots" <~ (project _TypeGraph _TypeGraph_roots @@ var "tg" :: TypedTerm (M.Map Name TypeNode)) $
  "rootResults" <~ Lists.map
    ("nt" ~> lets [
      "name">: Pairs.first (var "nt"),
      "node">: Pairs.second (var "nt"),
      "sub">: encodeTypeNode @@ var "roots" @@ (Core.unName $ var "name") @@ var "node",
      "rootVertexType">: record PG._VertexType [
        PG._VertexType_label>>: wrap PG._VertexLabel (Core.unName $ var "name"),
        PG._VertexType_id>>: Core.typeLiteral Core.literalTypeString,
        PG._VertexType_properties>>: (Pairs.first (var "sub") :: TypedTerm [PG.PropertyType Type])]]
      $ pair (Lists.concat2 (list [var "rootVertexType"]) (Pairs.first (Pairs.second (var "sub"))))
             (Pairs.second (Pairs.second (var "sub"))))
    (Maps.toList (var "roots")) $
  "allVertexTypes" <~ Lists.concat (Lists.map (reify Pairs.first) (var "rootResults")) $
  "allEdgeTypes" <~ Lists.concat (Lists.map (reify Pairs.second) (var "rootResults")) $
  record PG._GraphSchema [
    PG._GraphSchema_vertices>>: Maps.fromList (Lists.map
      ("v" ~> pair (project PG._VertexType PG._VertexType_label @@ var "v") (var "v"))
      (var "allVertexTypes")),
    PG._GraphSchema_edges>>: Maps.fromList (Lists.map
      ("e" ~> pair (project PG._EdgeType PG._EdgeType_label @@ var "e") (var "e"))
      (var "allEdgeTypes"))]

-- | The positions of a type node that encodeTypeGraph does not represent, as printed paths below the given
--   prefix: function and universally quantified types, and occurrences of forall-bound variables. These are
--   in the computation fragment, where values are quoted rather than encoded structurally (see #298).
unsupportedPositions :: TypedTermDefinition (String -> TypeNode -> [String])
unsupportedPositions = define "unsupportedPositions" $
  doc "The printed paths of the positions of a type node that the schema derivation does not represent" $
  "prefix" ~> "node" ~>
  Lists.concat $ Lists.map
    ("link" ~> match _TypeLink (var "link") Nothing [
      _TypeLink_attribute>>: constant $ list ([] :: [TypedTerm String]),
      _TypeLink_reference>>: "rl" ~>
        match _TypeReference (project _TypeReferenceLink _TypeReferenceLink_target @@ var "rl") Nothing [
          _TypeReference_nominal>>: constant $ list ([] :: [TypedTerm String]),
          _TypeReference_variable>>: constant $ list [Strings.concat (list [
            var "prefix", string "/", PrintPaths.subtypeStep @@ (project _TypeReferenceLink _TypeReferenceLink_step @@ var "rl")])]],
      _TypeLink_subtype>>: "sl" ~> lets [
        "here">: Strings.concat (list [
          var "prefix", string "/", PrintPaths.subtypeStep @@ (project _SubtypeLink _SubtypeLink_step @@ var "sl")]),
        "child">: project _SubtypeLink _SubtypeLink_child @@ var "sl"]
        $ Logic.ifElse (isFunctionLikeType @@ (project _TypeNode _TypeNode_type @@ var "child"))
            (list [var "here"])
            (unsupportedPositions @@ var "here" @@ var "child")])
    (project _TypeNode _TypeNode_links @@ var "node")

-- | Like encodeTypeGraph, but fail fast: a type graph with any position that the derivation does not
--   represent (see unsupportedPositions), including a root whose own type is function-like, is an error that lists those positions, instead of the positions
--   being silently dropped from the schema.
encodeTypeGraphChecked :: TypedTermDefinition (TypeGraph -> Either Error (PG.GraphSchema Type))
encodeTypeGraphChecked = define "encodeTypeGraphChecked" $
  doc "Derive a property-graph schema from a type graph, or fail listing the positions that cannot be represented" $
  "tg" ~>
  "unsupported" <~ Lists.concat (Lists.map
    ("nt" ~> Logic.ifElse (isFunctionLikeType @@ (project _TypeNode _TypeNode_type @@ Pairs.second (var "nt")))
      (list [Core.unName $ Pairs.first (var "nt")])
      (unsupportedPositions @@ (Core.unName $ Pairs.first (var "nt")) @@ Pairs.second (var "nt")))
    (Maps.toList (project _TypeGraph _TypeGraph_roots @@ var "tg" :: TypedTerm (M.Map Name TypeNode)))) $
  Logic.ifElse (Lists.isEmpty $ var "unsupported")
    (right $ encodeTypeGraph @@ var "tg")
    (left $ Error.errorOther $ Error.otherError $ Strings.concat2
      (string "type graph has positions that the property-graph schema does not represent: ")
      (Strings.join (string ", ") (var "unsupported")))
