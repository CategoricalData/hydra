{-# LANGUAGE FlexibleContexts #-}

-- | Test cases for hydra.pg.subtermGraph (the property-graph encoding of a term graph).
module Hydra.Sources.Pg.Test.SubtermGraph where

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
import qualified Hydra.Core.Dsl.Lib.Lists                         as Lists
import qualified Hydra.Core.Dsl.Lib.Equality                      as Equality
import qualified Hydra.Core.Dsl.Lib.Optionals                      as Optionals
import qualified Hydra.Core.Dsl.Lib.Literals                      as Literals
import qualified Hydra.Core.Dsl.Lib.Maps                          as Maps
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

import qualified Hydra.Pg.Model as PG
import qualified Hydra.Sources.Pg.Model as PgModel


ns :: ModuleName
ns = ModuleName "hydra.pg.test.subtermGraph"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> [ModuleName "hydra.core.graph", ModuleName "hydra.core.lib.eithers", ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.model", ModuleName "hydra.core.paths", ModuleName "hydra.core.print.model", ModuleName "hydra.core.subterms", ModuleName "hydra.core.testing", ModuleName "hydra.pg.model", ModuleName "hydra.pg.subtermGraph"],
            moduleMetadata = descriptionMetadata (Just "Test cases for the property-graph encoding of a term graph")}
  where
    definitions = [Phantoms.toDefinition allTests]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

allTests :: TypedTermDefinition TestGroup
allTests = define "allTests" $
    Phantoms.doc "Test cases for the SubtermGraph (term-graph) to property-graph encoding" $
    supergroup "subtermGraph" [
      helperGroup,
      endToEndGroup,
      propertyGroup]

nm :: String -> TypedTerm Name
nm s = Core.name (string s)

intScheme :: TypedTerm TypeScheme
intScheme = Core.typeScheme (list ([] :: [TypedTerm Name])) (Core.typeLiteral $ Core.literalTypeInteger Core.integerTypeInt32) Maps.empty

int32Term :: Int -> TypedTerm Term
int32Term n = Core.termLiteral $ Core.literalInteger $ Core.integerValueInt32 $ int32 n

-- | A minimal typed graph with one binding: `x = 42` (a literal). No references, no attributes
--   beyond the literal's own.
literalOnlyGraph :: TypedTerm Graph
literalOnlyGraph = Graph.graph
    (Maps.fromList (list [pair (nm "x") (int32Term 42)]))
    (Maps.fromList (list [pair (nm "x") intScheme]))
    Maps.empty
    Sets.empty
    Maps.empty
    Maps.empty
    Maps.empty
    Sets.empty

-- | A typed graph with two bindings: `x = 42` and `y = [x]` (a one-element list containing a
--   variable reference to the graph binding `x`). The reference is nested inside a container
--   rather than being y's bare top-level term: a root binding whose ENTIRE term is a bare
--   variable produces no reference link at all (graphToTermGraph's reference links are emitted
--   by the PARENT of a variable occurrence, via Rewriting.subtermsWithSteps over the parent's
--   children - a root term has no parent in this traversal, so a bare-variable root is a
--   degenerate case outside what this encoding can observe, not a bug in the encoder itself).
referenceGraph :: TypedTerm Graph
referenceGraph = Graph.graph
    (Maps.fromList (list [
      pair (nm "x") (int32Term 42),
      pair (nm "y") (Core.termList $ list [Core.termVariable $ nm "x"])]))
    (Maps.fromList (list [
      pair (nm "x") intScheme,
      pair (nm "y") (Core.typeScheme (list ([] :: [TypedTerm Name])) (Core.typeList $ Core.typeLiteral $ Core.literalTypeInteger Core.integerTypeInt32) Maps.empty)]))
    Maps.empty
    Sets.empty
    Maps.empty
    Maps.empty
    Maps.empty
    Sets.empty

-- | A typed graph with `x = 42` and two roots that each hold a reference to it at the same path:
--   `y = [x]` and `z = [x]`. Guards edge-id uniqueness across roots.
twoReferrerGraph :: TypedTerm Graph
twoReferrerGraph = Graph.graph
    (Maps.fromList (list [
      pair (nm "x") (int32Term 42),
      pair (nm "y") (Core.termList $ list [Core.termVariable $ nm "x"]),
      pair (nm "z") (Core.termList $ list [Core.termVariable $ nm "x"])]))
    (Maps.fromList (list [
      pair (nm "x") intScheme,
      pair (nm "y") listScheme,
      pair (nm "z") listScheme]))
    Maps.empty
    Sets.empty
    Maps.empty
    Maps.empty
    Maps.empty
    Sets.empty
  where
    listScheme = Core.typeScheme (list ([] :: [TypedTerm Name])) (Core.typeList $ Core.typeLiteral $ Core.literalTypeInteger Core.integerTypeInt32) Maps.empty

-- | A typed graph with one binding, `n = [[1]]`: a list whose only element is a data-like list. Steps with
--   an index are never folded into properties, so both inner levels get vertices and edges.
nestedListGraph :: TypedTerm Graph
nestedListGraph = Graph.graph
    (Maps.fromList (list [pair (nm "n") (Core.termList $ list [Core.termList $ list [int32Term 1]])]))
    (Maps.fromList (list [pair (nm "n") (Core.typeScheme (list ([] :: [TypedTerm Name]))
      (Core.typeList $ Core.typeList $ Core.typeLiteral $ Core.literalTypeInteger Core.integerTypeInt32) Maps.empty)]))
    Maps.empty
    Sets.empty
    Maps.empty
    Maps.empty
    Maps.empty
    Sets.empty

-- | Build the term graph for a fixture, assuming the build succeeds (a precondition failure here is
--   a fixture bug, not something under test).
termGraphOf :: TypedTerm Graph -> TypedTerm TermGraph
termGraphOf g = Eithers.either
  (lambda "e" (Paths.termGraph Maps.empty))
  (lambda "tg" (var "tg"))
  (Subterms.graphToTermGraph @@ g)

-- | Unit-level tests for the small, hand-predictable helper functions. universalCase compares
--   printed strings (UniversalTestCase.actual/expected are both String), so a Term-typed result
--   is printed via PrintCore.term rather than compared directly.
helperGroup :: TypedTerm TestGroup
helperGroup = subgroup "helpers" [
    universalCase "termNodeIdTerm (root, empty path)"
      (PrintCore.term @@ (SubtermGraphEncoder.termNodeIdTerm @@ (Paths.termNodeId (nm "x") (Paths.subtermPath (list ([] :: [TypedTerm SubtermStep]))))))
      (PrintCore.term @@ (Core.termLiteral $ Core.literalString (string "x"))),
    universalCase "termAttributeLinkTag (literal)"
      (SubtermGraphEncoder.termAttributeLinkTag @@ (Paths.termAttributeLinkLiteral (Core.literalInteger $ Core.integerValueInt32 $ int32 1)))
      (string "literal"),
    universalCase "erasedStepText (listElement drops its index)"
      (SubtermGraphEncoder.erasedStepText @@ (Paths.subtermStepListElement $ int32 7))
      (string "listElement"),
    universalCase "erasedStepText (recordField keeps the field name)"
      (SubtermGraphEncoder.erasedStepText @@ (Paths.subtermStepRecordField $ nm "age"))
      (string "age"),
    universalCase "termAttributeLinkTag (every variant, in the order of the specification table)"
      (Strings.join (string ",") $ Lists.map
        ("a" ~> SubtermGraphEncoder.termAttributeLinkTag @@ var "a")
        allAttributeLinks)
      (string "casesTypeName,injectTypeName,lambdaDomainGiven,lambdaParameter,letBindingTypeSchemeGiven,literal,projectFieldName,projectTypeName,recordTypeName,typeApplicationType,typeLambdaParameter,unwrapTypeName,wrapTypeName"),
    universalCase "termAttributeLinkValue (a type name is a string literal of the name)"
      (PrintCore.term @@ (SubtermGraphEncoder.termAttributeLinkValue @@ (Paths.termAttributeLinkRecordTypeName $ nm "Point")))
      (PrintCore.term @@ (Core.termLiteral $ Core.literalString (string "Point"))),
    universalCase "termAttributeLinkValue (a given lambda domain is the printed type)"
      (PrintCore.term @@ (SubtermGraphEncoder.termAttributeLinkValue @@ (Paths.termAttributeLinkLambdaDomainGiven someType)))
      (PrintCore.term @@ (Core.termLiteral $ Core.literalString (PrintCore.type_ @@ someType))),
    universalCase "termAttributeLinkValue (a let binding's type scheme is '<name>: <type scheme>')"
      (PrintCore.term @@ (SubtermGraphEncoder.termAttributeLinkValue @@ (Paths.termAttributeLinkLetBindingTypeSchemeGiven $ pair (nm "x") someScheme)))
      (PrintCore.term @@ (Core.termLiteral $ Core.literalString
        (Strings.concat (list [string "x", string ": ", PrintCore.typeScheme @@ someScheme])))),
    universalCase "termAttributeLinkValue (a literal is the literal itself)"
      (PrintCore.term @@ (SubtermGraphEncoder.termAttributeLinkValue @@ (Paths.termAttributeLinkLiteral $ Core.literalInteger $ Core.integerValueInt32 $ int32 1)))
      (PrintCore.term @@ int32Term 1)]
  where
    someType = Core.typeLiteral $ Core.literalTypeInteger Core.integerTypeInt32
    someScheme = Core.typeScheme (list ([] :: [TypedTerm Name])) someType Maps.empty
    allAttributeLinks = list [
      Paths.termAttributeLinkCasesTypeName $ nm "T",
      Paths.termAttributeLinkInjectTypeName $ nm "T",
      Paths.termAttributeLinkLambdaDomainGiven someType,
      Paths.termAttributeLinkLambdaParameter $ nm "p",
      Paths.termAttributeLinkLetBindingTypeSchemeGiven $ pair (nm "x") someScheme,
      Paths.termAttributeLinkLiteral $ Core.literalString (string "s"),
      Paths.termAttributeLinkProjectFieldName $ nm "f",
      Paths.termAttributeLinkProjectTypeName $ nm "T",
      Paths.termAttributeLinkRecordTypeName $ nm "T",
      Paths.termAttributeLinkTypeApplicationType someType,
      Paths.termAttributeLinkTypeLambdaParameter $ nm "a",
      Paths.termAttributeLinkUnwrapTypeName $ nm "T",
      Paths.termAttributeLinkWrapTypeName $ nm "T"]

-- | End-to-end: build a term graph via the real `graphToTermGraph`, then encode it, and check the
--   resulting property graph's shape (vertex/edge counts), rather than a fully hand-predicted
--   structure - the exact intermediate TermGraph shape is not hand-predictable (per #716's own
--   documented experience with golden captures), but these counts are. Counts are printed via
--   Literals.printInt32 before comparing, since universalCase requires String on both sides (an
--   Int32-vs-Int32 comparison is just as much a mismatch at the kernel inference level as a
--   Term-vs-String one - matching Haskell types on both sides is not sufficient).
endToEndGroup :: TypedTerm TestGroup
endToEndGroup = subgroup "end-to-end (graphToTermGraph -> encodeTermGraph)" [
    universalCase "literal-only graph: one vertex"
      (Literals.printInt32 $ vertexCount literalOnlyGraph)
      (Literals.printInt32 $ int32 1),
    universalCase "literal-only graph: zero edges"
      (Literals.printInt32 $ edgeCount literalOnlyGraph)
      (Literals.printInt32 $ int32 0),
    universalCase "reference graph: two vertices (x and y)"
      (Literals.printInt32 $ vertexCount referenceGraph)
      (Literals.printInt32 $ int32 2),
    universalCase "reference graph: one edge (y references x)"
      (Literals.printInt32 $ edgeCount referenceGraph)
      (Literals.printInt32 $ int32 1),
    universalCase "two roots referencing x at the same path: two distinct edges"
      (Literals.printInt32 $ edgeCount twoReferrerGraph)
      (Literals.printInt32 $ int32 2),
    universalCase "reference edge label is qualified by the out-label and carries no index"
      (Strings.join (string ",") $ edgeLabels referenceGraph)
      (string "list int32.listElement"),
    universalCase "nested list: three vertices (indexed steps are not folded)"
      (Literals.printInt32 $ vertexCount nestedListGraph)
      (Literals.printInt32 $ int32 3),
    universalCase "nested list: two containment edges"
      (Literals.printInt32 $ edgeCount nestedListGraph)
      (Literals.printInt32 $ int32 2)]
  where
    edgeLabels g = Lists.map
      ("e" ~> unwrap PG._EdgeLabel @@ (project PG._Edge PG._Edge_label @@ var "e"))
      (Maps.elems ((project PG._Graph PG._Graph_edges @@ pgOf g) :: TypedTerm (M.Map Term (PG.Edge Term))))
    pgOf g = SubtermGraphEncoder.encodeTermGraph @@ (termGraphOf g)
    vertexCount g = Lists.length (Maps.elems ((project PG._Graph PG._Graph_vertices @@ pgOf g) :: TypedTerm (M.Map Term (PG.Vertex Term))))
    edgeCount g = Lists.length (Maps.elems ((project PG._Graph PG._Graph_edges @@ pgOf g) :: TypedTerm (M.Map Term (PG.Edge Term))))

int32Type :: TypedTerm Type
int32Type = Core.typeLiteral $ Core.literalTypeInteger Core.integerTypeInt32

fld :: String -> TypedTerm Type -> TypedTerm FieldType
fld n t = Core.fieldType (nm n) t

pointType :: TypedTerm Type
pointType = Core.typeRecord $ list [fld "x" int32Type, fld "y" int32Type]

lineType :: TypedTerm Type
lineType = Core.typeRecord $ list [
  fld "from" (Core.typeVariable $ nm "Point"),
  fld "to" (Core.typeVariable $ nm "Point")]

pointTerm :: Int -> Int -> TypedTerm Term
pointTerm x y = Core.termRecord $ Core.record (nm "Point") (list [
  Core.field (nm "x") (int32Term x),
  Core.field (nm "y") (int32Term y)])

-- | Data for the `Point`/`Line` schema: one binding `l = Line{from = Point{1, 2}, to = Point{3, 4}}`. The named
--   types are in schemaTypes, from which graphToTermGraph resolves them (#883).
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

-- | The property keys and values of the vertices of the line data: the attribute keys carry the `@` prefix and
--   a leaf child reached by an unindexed step is folded whole under the bare step text.
propertyGroup :: TypedTerm TestGroup
propertyGroup = subgroup "properties and attributes of line data" [
    universalCase "a Point vertex has exactly the properties @recordTypeName, x and y"
      (Strings.join (string "|") $ Lists.map ("v" ~> propertyKeysOf (var "v")) (verticesLabelled "Point"))
      (string "@recordTypeName,x,y|@recordTypeName,x,y"),
    universalCase "the Line vertex has exactly the property @recordTypeName"
      (Strings.join (string "|") $ Lists.map ("v" ~> propertyKeysOf (var "v")) (verticesLabelled "Line"))
      (string "@recordTypeName"),
    universalCase "the @recordTypeName of a vertex is the name of its record type, as a string"
      (Strings.join (string ",") $ Lists.map ("v" ~> propertyPrinted "@recordTypeName" (var "v")) (verticesLabelled "Point"))
      (Strings.join (string ",") $ list [
        PrintCore.term @@ (Core.termLiteral $ Core.literalString (string "Point")),
        PrintCore.term @@ (Core.termLiteral $ Core.literalString (string "Point"))]),
    universalCase "a leaf field is folded, whole, under the bare field name"
      (Strings.join (string ",") $ Lists.sort $ Lists.map ("v" ~> propertyPrinted "x" (var "v")) (verticesLabelled "Point"))
      (Strings.join (string ",") $ list [PrintCore.term @@ int32Term 1, PrintCore.term @@ int32Term 3])]
  where
    vertices = (project PG._Graph PG._Graph_vertices @@ (SubtermGraphEncoder.encodeTermGraph @@ (termGraphOf lineDataGraph)))
      :: TypedTerm (M.Map Term (PG.Vertex Term))
    verticesLabelled label = Lists.filter
      ("v" ~> Equality.equal (unwrap PG._VertexLabel @@ (project PG._Vertex PG._Vertex_label @@ var "v")) (string label))
      (Maps.elems vertices)
    propsOf v = (project PG._Vertex PG._Vertex_properties @@ v) :: TypedTerm (M.Map PG.PropertyKey Term)
    propertyKeysOf v = Strings.join (string ",") $ Lists.sort $
      Lists.map ("k" ~> unwrap PG._PropertyKey @@ var "k") (Maps.keys (propsOf v))
    propertyPrinted key v = Optionals.match
      (Maps.lookup (wrap PG._PropertyKey (string key)) (propsOf v))
      (string "")
      ("t" ~> PrintCore.term @@ var "t")
