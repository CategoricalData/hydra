{-# LANGUAGE FlexibleContexts #-}

-- | Test cases for hydra.pg.subtypeGraph (the property-graph schema of a type graph).
module Hydra.Sources.Pg.Test.SubtypeGraph where

-- Standard imports for tests
import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                 as Testing
import Hydra.Core.Overlay.Haskell.Dsl.Phantoms                as Phantoms hiding ((++))
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                ((@@))
import Hydra.Sources.Kernel.Types.All
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core          as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Graph         as Graph
import qualified Hydra.Core.Dsl.Lib.Eithers                       as Eithers
import qualified Hydra.Core.Dsl.Lib.Equality                      as Equality
import qualified Hydra.Core.Dsl.Lib.Logic                         as Logic
import qualified Hydra.Core.Dsl.Lib.Lists                         as Lists
import qualified Hydra.Core.Dsl.Lib.Literals                      as Literals
import qualified Hydra.Core.Dsl.Lib.Maps                          as Maps
import qualified Hydra.Core.Dsl.Lib.Optionals                      as Optionals
import qualified Hydra.Core.Dsl.Lib.Strings                       as Strings
import qualified Hydra.Core.Dsl.Lib.Sets                          as Sets
import qualified Hydra.Core.Dsl.Paths                             as Paths
import qualified Data.List                    as L
import qualified Data.Map                     as M

import Hydra.Core.Testing

import qualified Hydra.Sources.Kernel.Terms.Literals as LiteralsModule
import qualified Hydra.Sources.Kernel.Terms.Print.Core as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Print.Paths as PrintPaths
import qualified Hydra.Sources.Kernel.Terms.Subterms as Subterms
import qualified Hydra.Sources.Pg.SubtermGraph as SubtermGraphEncoder
import qualified Hydra.Sources.Pg.SubtypeGraph as SubtypeGraphEncoder

import qualified Hydra.Pg.Model as PG
import qualified Hydra.Sources.Pg.Model as PgModel


ns :: ModuleName
ns = ModuleName "hydra.pg.test.subtypeGraph"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> [ModuleName "hydra.core.graph", ModuleName "hydra.core.lib.eithers", ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.model", ModuleName "hydra.core.paths", ModuleName "hydra.core.subterms", ModuleName "hydra.core.testing", ModuleName "hydra.pg.model", ModuleName "hydra.pg.subtermGraph", ModuleName "hydra.pg.subtypeGraph"],
            moduleMetadata = descriptionMetadata (Just "Test cases for the property-graph schema of a type graph")}
  where
    definitions = [Phantoms.toDefinition allTests]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

allTests :: TypedTermDefinition TestGroup
allTests = define "allTests" $
    Phantoms.doc "Test cases for the SubtypeGraph (type-graph) to property-graph schema derivation" $
    supergroup "subtypeGraph" [
      helperGroup,
      schemaGroup,
      conformanceGroup,
      checkedGroup,
      constructionGroup]

nm :: String -> TypedTerm Name
nm s = Core.name (string s)

int32Type :: TypedTerm Type
int32Type = Core.typeLiteral $ Core.literalTypeInteger Core.integerTypeInt32

fld :: String -> TypedTerm Type -> TypedTerm FieldType
fld n t = Core.fieldType (nm n) t

-- | `Point = record{x: int32, y: int32}`
pointSchema :: TypedTerm (M.Map Name Type)
pointSchema = Maps.fromList (list [
  pair (nm "Point") (Core.typeRecord $ list [fld "x" int32Type, fld "y" int32Type])])

-- | `Point` plus `Line = record{from: Point, to: Point}`: two entity-valued positions
lineSchema :: TypedTerm (M.Map Name Type)
lineSchema = Maps.fromList (list [
  pair (nm "Point") (Core.typeRecord $ list [fld "x" int32Type, fld "y" int32Type]),
  pair (nm "Line") (Core.typeRecord $ list [
    fld "from" (Core.typeVariable $ nm "Point"),
    fld "to" (Core.typeVariable $ nm "Point")])])

-- | `Point` plus `Bag = record{items: list<Point>}`: a structural vertex type for the list
bagSchema :: TypedTerm (M.Map Name Type)
bagSchema = Maps.fromList (list [
  pair (nm "Point") (Core.typeRecord $ list [fld "x" int32Type, fld "y" int32Type]),
  pair (nm "Bag") (Core.typeRecord $ list [
    fld "items" (Core.typeList $ Core.typeVariable $ nm "Point")])])

-- | `Scores = record{values: list<int32>}`: a data-like list folds into a property
scoresSchema :: TypedTerm (M.Map Name Type)
scoresSchema = Maps.fromList (list [
  pair (nm "Scores") (Core.typeRecord $ list [fld "values" (Core.typeList int32Type)])])

pointType :: TypedTerm Type
pointType = Core.typeRecord $ list [fld "x" int32Type, fld "y" int32Type]

lineType :: TypedTerm Type
lineType = Core.typeRecord $ list [
  fld "from" (Core.typeVariable $ nm "Point"),
  fld "to" (Core.typeVariable $ nm "Point")]

int32Term :: Int -> TypedTerm Term
int32Term n = Core.termLiteral $ Core.literalInteger $ Core.integerValueInt32 $ int32 n

pointTerm :: Int -> Int -> TypedTerm Term
pointTerm x y = Core.termRecord $ Core.record (nm "Point") (list [
  Core.field (nm "x") (int32Term x),
  Core.field (nm "y") (int32Term y)])

-- | Data for `lineSchema`: one binding `l = Line{from = Point{1, 2}, to = Point{3, 4}}`. The named types
--   are in schemaTypes, from which graphToTermGraph resolves them (#883).
lineDataGraph :: TypedTerm Graph
lineDataGraph = Graph.graph
    (Maps.fromList (list [pair (nm "l") lineTerm]))
    (Maps.fromList (list [pair (nm "l") (scheme $ Core.typeVariable $ nm "Line")]))
    Maps.empty
    Sets.empty
    Maps.empty
    Maps.empty
    (Maps.fromList (list [
      pair (nm "Point") (scheme pointType),
      pair (nm "Line") (scheme lineType)]))
    Sets.empty
  where
    scheme t = Core.typeScheme (list ([] :: [TypedTerm Name])) t Maps.empty
    lineTerm = Core.termRecord $ Core.record (nm "Line") (list [
      Core.field (nm "from") (pointTerm 1 2),
      Core.field (nm "to") (pointTerm 3 4)])

-- | `Fn = record{f: int32 -> int32}`: a function-typed position, which the derivation does not represent
fnSchema :: TypedTerm (M.Map Name Type)
fnSchema = Maps.fromList (list [
  pair (nm "Fn") (Core.typeRecord $ list [
    fld "f" (Core.typeFunction $ Core.functionType int32Type int32Type)])])

-- | `F = int32 -> int32`: a function-typed NAMED type, whose own children are both int32
fnNamedSchema :: TypedTerm (M.Map Name Type)
fnNamedSchema = Maps.fromList (list [
  pair (nm "F") (Core.typeFunction $ Core.functionType int32Type int32Type)])

-- | Build the type graph for a fixture, assuming the build succeeds (a precondition failure here is a
--   fixture bug, not something under test).
typeGraphOf :: TypedTerm (M.Map Name Type) -> TypedTerm TypeGraph
typeGraphOf s = Eithers.either
  (lambda "e" (Paths.typeGraph Maps.empty))
  (lambda "tg" (var "tg"))
  (Subterms.schemaToTypeGraph @@ s)

-- | Conformance: the property graph that `encodeTermGraph` produces from terms of a schema's types uses
--   only vertex labels and edge labels that `encodeTypeGraph` derives from those types. (The check is on
--   label sets; endpoint labels and property keys are not yet compared.) The vertex count guards against
--   a vacuous pass if the term graph could not be built.
conformanceGroup :: TypedTerm TestGroup
conformanceGroup = subgroup "conformance (encodeTermGraph conforms to encodeTypeGraph)" [
    -- The four label lists, sorted and joined, so a mismatch shows the actual labels in the failure.
    universalCase "line data: instance vertex labels"
      (joinSorted instanceVertexLabels)
      (string "Line,Point,Point"),
    universalCase "line data: schema vertex labels"
      (joinSorted $ Lists.map ("l" ~> unwrap PG._VertexLabel @@ var "l") (Maps.keys schemaVertices))
      (string "Line,Point"),
    universalCase "line data: instance edge labels"
      (joinSorted instanceEdgeLabels)
      (string "Line.from,Line.to"),
    universalCase "line data: schema edge labels"
      (joinSorted $ Lists.map ("l" ~> unwrap PG._EdgeLabel @@ var "l") (Maps.keys schemaEdges))
      (string "Line.from,Line.to"),
    universalCase "line data: three vertices (the Line and its two Points)"
      (Literals.printInt32 $ Lists.length $ Maps.elems instanceVertices)
      (Literals.printInt32 $ int32 3),
    universalCase "line data: no vertex label outside the schema's vertex types (by string)"
      (Literals.printInt32 $ Lists.length $ Lists.filter
        ("l" ~> Logic.not (Lists.member (var "l") (Lists.map ("k" ~> unwrap PG._VertexLabel @@ var "k") (Maps.keys schemaVertices))))
        instanceVertexLabels)
      (Literals.printInt32 $ int32 0),
    universalCase "line data: no vertex label outside the schema's vertex types"
      (Literals.printInt32 $ Lists.length $ Lists.filter
        ("l" ~> Logic.not (Maps.member (wrap PG._VertexLabel $ var "l") schemaVertices))
        instanceVertexLabels)
      (Literals.printInt32 $ int32 0),
    universalCase "line data: every edge's endpoints carry the labels of its edge type"
      (Literals.printInt32 $ Lists.length $ Lists.filter
        ("e" ~> Optionals.match
          (Maps.lookup (wrap PG._EdgeLabel $ unwrap PG._EdgeLabel @@ (project PG._Edge PG._Edge_label @@ var "e")) schemaEdges)
          true
          ("et" ~> Logic.not $ Logic.and
            (Equality.equal
              (vertexLabelOf $ project PG._Edge PG._Edge_out @@ var "e")
              (unwrap PG._VertexLabel @@ (project PG._EdgeType PG._EdgeType_out @@ var "et")))
            (Equality.equal
              (vertexLabelOf $ project PG._Edge PG._Edge_in @@ var "e")
              (unwrap PG._VertexLabel @@ (project PG._EdgeType PG._EdgeType_in @@ var "et")))))
        (Maps.elems instanceEdges))
      (Literals.printInt32 $ int32 0),
    universalCase "line data: every plain property key of a vertex is a property type of its vertex type"
      (Literals.printInt32 $ Lists.length $ Lists.concat $ Lists.map
        ("v" ~> Lists.filter
          ("k" ~> Logic.and
            (Equality.equal (Lists.length $ Strings.splitOn (string "@") (var "k")) (int32 1))
            (Logic.not $ Lists.member (var "k") $ Optionals.match
              (Maps.lookup (project PG._Vertex PG._Vertex_label @@ var "v") schemaVertices)
              (list ([] :: [TypedTerm String]))
              ("vt" ~> Lists.map
                ("pt" ~> unwrap PG._PropertyKey @@ (project PG._PropertyType PG._PropertyType_key @@ var "pt"))
                (project PG._VertexType PG._VertexType_properties @@ var "vt"))))
          (Lists.map ("pk" ~> unwrap PG._PropertyKey @@ var "pk")
            (Maps.keys (project PG._Vertex PG._Vertex_properties @@ var "v" :: TypedTerm (M.Map PG.PropertyKey Term)))))
        (Maps.elems instanceVertices))
      (Literals.printInt32 $ int32 0),
    universalCase "line data: two edges"
      (Literals.printInt32 $ Lists.length $ Maps.elems instanceEdges)
      (Literals.printInt32 $ int32 2),
    universalCase "line data: no edge label outside the schema's edge types"
      (Literals.printInt32 $ Lists.length $ Lists.filter
        ("l" ~> Logic.not (Maps.member (wrap PG._EdgeLabel $ var "l") schemaEdges))
        instanceEdgeLabels)
      (Literals.printInt32 $ int32 0)]
  where
    joinSorted xs = Strings.join (string ",") (Lists.sort xs)
    -- The label of the instance vertex with the given id; the empty string if there is none.
    vertexLabelOf vid = Optionals.match (Maps.lookup vid instanceVertices) (string "")
      ("v" ~> unwrap PG._VertexLabel @@ (project PG._Vertex PG._Vertex_label @@ var "v"))
    termGraph = Eithers.either
      (lambda "e" (Paths.termGraph Maps.empty))
      (lambda "tg" (var "tg"))
      (Subterms.graphToTermGraph @@ lineDataGraph)
    instanceGraph = SubtermGraphEncoder.encodeTermGraph @@ termGraph
    instanceVertices = (project PG._Graph PG._Graph_vertices @@ instanceGraph) :: TypedTerm (M.Map Term (PG.Vertex Term))
    instanceEdges = (project PG._Graph PG._Graph_edges @@ instanceGraph) :: TypedTerm (M.Map Term (PG.Edge Term))
    instanceVertexLabels = Lists.map
      ("v" ~> unwrap PG._VertexLabel @@ (project PG._Vertex PG._Vertex_label @@ var "v"))
      (Maps.elems instanceVertices)
    instanceEdgeLabels = Lists.map
      ("e" ~> unwrap PG._EdgeLabel @@ (project PG._Edge PG._Edge_label @@ var "e"))
      (Maps.elems instanceEdges)
    schema = SubtypeGraphEncoder.encodeTypeGraph @@ (typeGraphOf lineSchema)
    schemaVertices = (project PG._GraphSchema PG._GraphSchema_vertices @@ schema) :: TypedTerm (M.Map PG.VertexLabel (PG.VertexType Type))
    schemaEdges = (project PG._GraphSchema PG._GraphSchema_edges @@ schema) :: TypedTerm (M.Map PG.EdgeLabel (PG.EdgeType Type))

-- | The fail-fast derivation: a position that is not represented is an error, not a silent omission.
checkedGroup :: TypedTerm TestGroup
checkedGroup = subgroup "encodeTypeGraphChecked" [
    universalCase "a function-typed field is rejected"
      (verdict fnSchema)
      (string "left"),
    universalCase "a function-typed named type is rejected"
      (verdict fnNamedSchema)
      (string "left"),
    universalCase "a schema of records and named references is accepted"
      (verdict lineSchema)
      (string "right")]
  where
    verdict s = Eithers.either
      (lambda "e" (string "left"))
      (lambda "g" (string "right"))
      (SubtypeGraphEncoder.encodeTypeGraphChecked @@ (typeGraphOf s))

helperGroup :: TypedTerm TestGroup
helperGroup = subgroup "helpers" [
    universalCase "erasedTypeStepText (map keys are the entry pair's first component)"
      (SubtypeGraphEncoder.erasedTypeStepText @@ Paths.subtypeStepMapKeys)
      (string "pairFirst"),
    universalCase "erasedTypeStepText (recordField keeps the field name)"
      (SubtypeGraphEncoder.erasedTypeStepText @@ (Paths.subtypeStepRecordField $ nm "age"))
      (string "age"),
    universalCase "isDataLikeType (list of int32)"
      (Literals.printBoolean $ SubtypeGraphEncoder.isDataLikeType @@ (Core.typeList int32Type))
      (string "true"),
    universalCase "isDataLikeType (list of a named type)"
      (Literals.printBoolean $ SubtypeGraphEncoder.isDataLikeType @@ (Core.typeList $ Core.typeVariable $ nm "Point"))
      (string "false")]

-- | End-to-end: build a type graph via the real `schemaToTypeGraph`, derive the schema, and check
--   the number of vertex types, edge types and the properties of a vertex type. Counts are printed
--   before comparing, since universalCase compares strings.
schemaGroup :: TypedTerm TestGroup
schemaGroup = subgroup "end-to-end (schemaToTypeGraph -> encodeTypeGraph)" [
    universalCase "point: one vertex type"
      (count $ vertexTypes pointSchema)
      (Literals.printInt32 $ int32 1),
    universalCase "point: no edge types"
      (count $ edgeTypes pointSchema)
      (Literals.printInt32 $ int32 0),
    universalCase "point: two property types"
      (Literals.printInt32 $ Lists.length $ propertyTypesOf pointSchema "Point")
      (Literals.printInt32 $ int32 2),
    universalCase "line: two vertex types (Line, Point)"
      (count $ vertexTypes lineSchema)
      (Literals.printInt32 $ int32 2),
    universalCase "line: two edge types (Line.from, Line.to)"
      (count $ edgeTypes lineSchema)
      (Literals.printInt32 $ int32 2),
    universalCase "bag: three vertex types (Bag, list<Point>, Point)"
      (count $ vertexTypes bagSchema)
      (Literals.printInt32 $ int32 3),
    universalCase "bag: two edge types (Bag.items, list<Point>.listElement)"
      (count $ edgeTypes bagSchema)
      (Literals.printInt32 $ int32 2),
    universalCase "scores: a data-like list is a property, not a vertex type"
      (count $ vertexTypes scoresSchema)
      (Literals.printInt32 $ int32 1),
    universalCase "scores: the list is one property type"
      (Literals.printInt32 $ Lists.length $ propertyTypesOf scoresSchema "Scores")
      (Literals.printInt32 $ int32 1)]
  where
    schemaOf s = SubtypeGraphEncoder.encodeTypeGraph @@ (typeGraphOf s)
    vertexTypes s = Maps.elems ((project PG._GraphSchema PG._GraphSchema_vertices @@ schemaOf s) :: TypedTerm (M.Map PG.VertexLabel (PG.VertexType Type)))
    edgeTypes s = Maps.elems ((project PG._GraphSchema PG._GraphSchema_edges @@ schemaOf s) :: TypedTerm (M.Map PG.EdgeLabel (PG.EdgeType Type)))
    count xs = Literals.printInt32 $ Lists.length xs
    propertyTypesOf s label = Lists.concat $ Lists.map
      ("v" ~> Logic.ifElse
        (Equality.equal (unwrap PG._VertexLabel @@ (project PG._VertexType PG._VertexType_label @@ var "v")) (string label))
        (project PG._VertexType PG._VertexType_properties @@ var "v")
        (list ([] :: [TypedTerm (PG.PropertyType Type)])))
      (vertexTypes s)

-- | A type graph is closed: `schemaToTypeGraph` rejects a reference to a name that is neither declared in the
--   schema nor bound by an enclosing forall, so every nominal reference has a vertex type in the derived schema.
constructionGroup :: TypedTerm TestGroup
constructionGroup = subgroup "type graph construction (schemaToTypeGraph)" [
    universalCase "a reference to an undeclared type name is rejected"
      (verdict undeclaredSchema)
      (string "left"),
    universalCase "a schema whose references are all declared is accepted"
      (verdict lineSchema)
      (string "right")]
  where
    verdict s = Eithers.either
      (lambda "e" (string "left"))
      (lambda "g" (string "right"))
      (Subterms.schemaToTypeGraph @@ s)
    undeclaredSchema = Maps.fromList (list [
      pair (nm "Bad") (Core.typeRecord $ list [fld "p" (Core.typeVariable $ nm "Missing")])])
