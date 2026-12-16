{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Graphviz.Coder where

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
import qualified Hydra.Sources.Kernel.Terms.Serialization  as Serialization
import qualified Hydra.Sources.Kernel.Terms.Subterms       as Subterms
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
import qualified Hydra.Pg.Graphviz.Dot as Dot
import qualified Hydra.Sources.Graphviz.Dot as DotSyntax


ns :: ModuleName
ns = ModuleName "hydra.pg.graphviz.coder"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.lib.eithers", ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.model", ModuleName "hydra.core.names", ModuleName "hydra.core.packaging", ModuleName "hydra.core.paths", ModuleName "hydra.core.print.paths", ModuleName "hydra.core.rewriting", ModuleName "hydra.core.subterms", ModuleName "hydra.pg.graphviz.dot"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Functions for converting Hydra terms to Graphviz DOT graphs")}
  where
    definitions = [
      toDefinition collectLetRefs,
      toDefinition graphToSubtermDotGraph,
      toDefinition graphToSubtermDotStmts,
      toDefinition labelAttr,
      toDefinition labelAttrs,
      toDefinition nodeStyleElement,
      toDefinition nodeStylePrimitive,
      toDefinition nodeStyleSimple,
      toDefinition nodeStyleVariable,
      toDefinition standardNamespaces,
      toDefinition termLabel,
      toDefinition termToDotGraph,
      toDefinition termToDotStmts,
      toDefinition toEdgeStmt,
      toDefinition toNodeId,
      toDefinition toNodeOrSubgraph]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

-- | Walk a term-graph node's inline tree, collecting each let-reference to another binding as a
--   (target binding name, printed occurrence path) pair. Reference links carry the target; subterm links
--   recurse into the child (extending the path by the link's step). Attribute links contribute nothing.
collectLetRefs :: TypedTermDefinition (SubtermPath -> TermNode -> [(Name, String)])
collectLetRefs = define "collectLetRefs" $
  doc "Collect (target binding, printed path) for every let-reference in a term node's tree" $
  "path" ~> "node" ~>
  "steps" <~ (unwrap _SubtermPath @@ var "path") $
  Lists.concat (Lists.map
    ("link" ~> match _TermLink (var "link")
      (Just $ list ([] :: [TypedTerm (Name, String)])) [
      _TermLink_reference>>: "rl" ~>
        match _TermReference (project _TermReferenceLink _TermReferenceLink_target @@ var "rl")
          (Just $ list ([] :: [TypedTerm (Name, String)])) [
          _TermReference_let>>: "lv" ~> list [pair
            (project _LetVariableReference _LetVariableReference_variable @@ var "lv")
            (PrintPaths.subtermPath @@ (Paths.subtermPath $ Lists.concat2 (var "steps")
              (list [project _TermReferenceLink _TermReferenceLink_step @@ var "rl"])))]],
      _TermLink_subterm>>: "sl" ~>
        collectLetRefs
          @@ (Paths.subtermPath $ Lists.concat2 (var "steps") (list [project _SubtermLink _SubtermLink_step @@ var "sl"]))
          @@ (project _SubtermLink _SubtermLink_child @@ var "sl")])
    (project _TermNode _TermNode_links @@ var "node"))

-- | Convert a typed graph to a subterm-style (link-view) DOT graph
graphToSubtermDotGraph :: TypedTermDefinition (Graph -> Dot.Graph)
graphToSubtermDotGraph = define "graphToSubtermDotGraph" $
  doc "Convert a typed graph to a subterm-style (link-view) DOT graph" $
  "graph" ~>
    record Dot._Graph [
      Dot._Graph_strict>>: false,
      Dot._Graph_directed>>: true,
      Dot._Graph_id>>: nothing,
      Dot._Graph_statements>>: graphToSubtermDotStmts @@ standardNamespaces @@ var "graph"]

-- | Convert a typed graph to binding-level (cross-reference) DOT statements over the term graph.
--   The graph is built into a term graph (Hydra.Core.Subterms.graphToTermGraph); each root binding becomes a
--   DOT node (labelled by its compacted, uniquified name), and each let-reference from one binding's tree
--   to another binding becomes a DOT edge labelled by the occurrence path. Node labelling lives here in
--   the coder, not in the builder. A build failure (an untyped or ill-formed graph) yields no statements.
graphToSubtermDotStmts :: TypedTermDefinition (M.Map ModuleName String -> Graph -> [Dot.Stmt])
graphToSubtermDotStmts = define "graphToSubtermDotStmts" $
  doc "Convert a typed graph to binding-level DOT statements over the term graph" $
  "namespaces" ~> "graph" ~>
    Eithers.either
      (constant $ list ([] :: [TypedTerm Dot.Stmt]))
      ("tg" ~> lets [
        "roots">: project _TermGraph _TermGraph_roots @@ var "tg",
        "names">: Maps.keys (var "roots" :: TypedTerm (M.Map Name TermNode)),
        -- Assign a unique DOT label to each binding name (labelling is the coder's job).
        "labelsVisited">: Lists.foldl
          ("acc" ~> "name" ~> lets [
            "accLabels">: ((Pairs.first $ var "acc") :: TypedTerm (M.Map Name String)),
            "accVisited">: ((Pairs.second $ var "acc") :: TypedTerm (S.Set String)),
            "raw">: Names.compactName @@ var "namespaces" @@ var "name",
            "uniq">: Names.chooseUniqueLabel @@ var "accVisited" @@ var "raw"]
            $ pair
                (Maps.insert (var "name" :: TypedTerm Name) (var "uniq") (var "accLabels"))
                (Sets.insert (var "uniq" :: TypedTerm String) (var "accVisited")))
          (pair (Maps.empty :: TypedTerm (M.Map Name String)) (Sets.empty :: TypedTerm (S.Set String)))
          (var "names"),
        "labels">: ((Pairs.first $ var "labelsVisited") :: TypedTerm (M.Map Name String)),
        "labelOf">: "name" ~> Optionals.withDefault (Core.unName $ var "name") (Maps.lookup (var "name" :: TypedTerm Name) (var "labels")),
        "nodeStmt">: "name" ~>
          inject Dot._Stmt Dot._Stmt_node (record Dot._NodeStmt [
            Dot._NodeStmt_id>>: toNodeId @@ wrap Dot._Id (var "labelOf" @@ var "name"),
            Dot._NodeStmt_attributes>>: just $ wrap Dot._AttrList (list [list [labelAttr @@ (var "labelOf" @@ var "name")]])]),
        -- One DOT edge per let-reference (to another binding) found by walking a root's node tree.
        "edgeStmtsForRoot">: "nm" ~> "node" ~> lets [
          "srcLabel">: var "labelOf" @@ var "nm"]
          $ Lists.map
            ("nt" ~> toEdgeStmt @@ wrap Dot._Id (var "srcLabel")
                @@ wrap Dot._Id (var "labelOf" @@ (Pairs.first $ var "nt"))
                @@ (just $ wrap Dot._AttrList (list [list [labelAttr @@ (Pairs.second $ var "nt")]])))
            (collectLetRefs @@ (Paths.subtermPath $ list ([] :: [TypedTerm SubtermStep])) @@ var "node")]
        $ Lists.concat2
            (Lists.map (var "nodeStmt") (var "names"))
            (Lists.concat (Lists.map ("nt" ~> var "edgeStmtsForRoot" @@ (Pairs.first $ var "nt") @@ (Pairs.second $ var "nt"))
              (Maps.toList (var "roots" :: TypedTerm (M.Map Name TermNode))))))
      (Subterms.graphToTermGraph @@ var "graph")

-- | Create a label attribute equality pair
labelAttr :: TypedTermDefinition (String -> Dot.EqualityPair)
labelAttr = define "labelAttr" $
  doc "Create a DOT label attribute" $
  "lab" ~>
    record Dot._EqualityPair [
      Dot._EqualityPair_left>>: wrap Dot._Id (string "label"),
      Dot._EqualityPair_right>>: wrap Dot._Id (var "lab")]

-- | Create label attributes with style
labelAttrs :: TypedTermDefinition (String -> String -> Dot.AttrList)
labelAttrs = define "labelAttrs" $
  doc "Create DOT label attributes with a node style" $
  "style" ~> "lab" ~> lets [
    "styleAttrs">:
      Logic.ifElse (Equality.equal (var "style") (asTerm nodeStyleSimple))
        (list ([] :: [TypedTerm Dot.EqualityPair]))
        (Logic.ifElse (Equality.equal (var "style") (asTerm nodeStyleElement))
          (list [
            record Dot._EqualityPair [Dot._EqualityPair_left>>: wrap Dot._Id (string "style"), Dot._EqualityPair_right>>: wrap Dot._Id (string "filled")],
            record Dot._EqualityPair [Dot._EqualityPair_left>>: wrap Dot._Id (string "fillcolor"), Dot._EqualityPair_right>>: wrap Dot._Id (string "lightyellow")]])
          (Logic.ifElse (Equality.equal (var "style") (asTerm nodeStyleVariable))
            (list [
              record Dot._EqualityPair [Dot._EqualityPair_left>>: wrap Dot._Id (string "style"), Dot._EqualityPair_right>>: wrap Dot._Id (string "filled")],
              record Dot._EqualityPair [Dot._EqualityPair_left>>: wrap Dot._Id (string "fillcolor"), Dot._EqualityPair_right>>: wrap Dot._Id (string "lightcyan")]])
            (list [
              record Dot._EqualityPair [Dot._EqualityPair_left>>: wrap Dot._Id (string "style"), Dot._EqualityPair_right>>: wrap Dot._Id (string "filled")],
              record Dot._EqualityPair [Dot._EqualityPair_left>>: wrap Dot._Id (string "fillcolor"), Dot._EqualityPair_right>>: wrap Dot._Id (string "linen")]])))]
    $ wrap Dot._AttrList (list [Lists.concat2 (list [labelAttr @@ var "lab"]) (var "styleAttrs")])

-- NodeStyle is represented as a string constant, as there is no custom type definition in the target schema.
-- We use string tags to distinguish styles: "simple", "element", "variable", "primitive"

nodeStyleElement :: TypedTermDefinition String
nodeStyleElement = define "nodeStyleElement" $
  doc "The 'element' node style" $
  string "element"

nodeStylePrimitive :: TypedTermDefinition String
nodeStylePrimitive = define "nodeStylePrimitive" $
  doc "The 'primitive' node style" $
  string "primitive"

nodeStyleSimple :: TypedTermDefinition String
nodeStyleSimple = define "nodeStyleSimple" $
  doc "The 'simple' node style" $
  string "simple"

nodeStyleVariable :: TypedTermDefinition String
nodeStyleVariable = define "nodeStyleVariable" $
  doc "The 'variable' node style" $
  string "variable"

-- | Construct the standard namespaces map from the standard libraries
standardNamespaces :: TypedTermDefinition (M.Map ModuleName String)
standardNamespaces = define "standardNamespaces" $
  doc "Construct a map from namespace to prefix for all standard libraries" $
  Phantoms.map $ M.fromList [(wrap _ModuleName (string (unModuleName ns_)), string (libraryPrefix lib)) | lib <- standardLibraries, let ns_ = libraryName lib]

-- | Compute the label and style for a term
termLabel :: TypedTermDefinition (Bool -> M.Map ModuleName String -> Term -> (String, String))
termLabel = define "termLabel" $
  doc "Compute a label and node style for a term" $
  "compact" ~> "namespaces" ~> "term" ~> lets [
    "simpleLabel">: "lab" ~> pair (var "lab") nodeStyleSimple] $
    cases _Term (Just $ var "simpleLabel" @@ string "?") [
      _Term_annotated>>: constant $ var "simpleLabel" @@ string "@{}",
      _Term_application>>: constant $ var "simpleLabel" @@ (Logic.ifElse (var "compact") (string "$") (string "apply")),
      _Term_lambda>>: constant $ var "simpleLabel" @@ (Logic.ifElse (var "compact") (string "\x03BB") (string "lambda")),
      _Term_project>>: "proj" ~>
        var "simpleLabel" @@ Strings.concat (list [
          string "{",
          Names.compactName @@ var "namespaces" @@ (project _Projection _Projection_typeName @@ var "proj"),
          string "}.",
          Core.unName (project _Projection _Projection_fieldName @@ var "proj")]),
      _Term_cases>>: "cs" ~>
        var "simpleLabel" @@ Strings.concat (list [
          string "cases_{",
          Names.compactName @@ var "namespaces" @@ (project _CaseStatement _CaseStatement_typeName @@ var "cs"),
          string "}"]),
      _Term_unwrap>>: "name" ~>
        var "simpleLabel" @@ Strings.concat (list [
          string "unwrap_{",
          Names.compactName @@ var "namespaces" @@ var "name",
          string "}"]),
      _Term_let>>: constant $ var "simpleLabel" @@ string "let",
      _Term_list>>: constant $ var "simpleLabel" @@ (Logic.ifElse (var "compact") (string "[]") (string "list")),
      _Term_literal>>: "l" ~>
        var "simpleLabel" @@ (cases _Literal (Just $ string "?") [
          _Literal_binary>>: "s" ~> Literals.binaryToBase64 (var "s"),
          _Literal_boolean>>: "b" ~> Literals.printBoolean (var "b"),
          _Literal_integer>>: "i" ~>
            cases _IntegerValue (Just $ string "?") [
              _IntegerValue_bigint>>: "v" ~> Literals.printBigint (var "v"),
              _IntegerValue_int8>>: "v" ~> Literals.printInt8 (var "v"),
              _IntegerValue_int16>>: "v" ~> Literals.printInt16 (var "v"),
              _IntegerValue_int32>>: "v" ~> Literals.printInt32 (var "v"),
              _IntegerValue_int64>>: "v" ~> Literals.printInt64 (var "v"),
              _IntegerValue_uint8>>: "v" ~> Literals.printUint8 (var "v"),
              _IntegerValue_uint16>>: "v" ~> Literals.printUint16 (var "v"),
              _IntegerValue_uint32>>: "v" ~> Literals.printUint32 (var "v"),
              _IntegerValue_uint64>>: "v" ~> Literals.printUint64 (var "v")]
              @@ var "i",
          _Literal_float>>: "f" ~>
            cases _FloatValue (Just $ string "?") [
              _FloatValue_float32>>: "v" ~> Literals.printFloat32 (var "v"),
              _FloatValue_float64>>: "v" ~> Literals.printFloat64 (var "v")]
              @@ var "f",
          _Literal_string>>: "s" ~> var "s"]
          @@ var "l"),
      _Term_map>>: constant $ var "simpleLabel" @@ (Logic.ifElse (var "compact") (string "<,>") (string "map")),
      _Term_optional>>: constant $ var "simpleLabel" @@ (Logic.ifElse (var "compact") (string "opt") (string "optional")),
      _Term_record>>: "rec" ~>
        var "simpleLabel" @@ Strings.concat2 (string "\x2227") (Names.compactName @@ var "namespaces" @@ (project _Record _Record_typeName @@ var "rec")),
      _Term_typeLambda>>: constant $ var "simpleLabel" @@ string "tyabs",
      _Term_typeApplication>>: constant $ var "simpleLabel" @@ string "tyapp",
      _Term_inject>>: "inj" ~>
        var "simpleLabel" @@ Strings.concat2 (string "\x22BB") (Names.compactName @@ var "namespaces" @@ (project _Injection _Injection_typeName @@ var "inj")),
      _Term_variable>>: "name" ~>
        var "simpleLabel" @@ (Names.compactName @@ var "namespaces" @@ var "name"),
      _Term_wrap>>: "wt" ~>
        var "simpleLabel" @@ Strings.concat (list [
          string "(",
          Names.compactName @@ var "namespaces" @@ (project _WrappedTerm _WrappedTerm_typeName @@ var "wt"),
          string ")"])]
      @@ var "term"

-- | Convert a term to a full DOT graph
termToDotGraph :: TypedTermDefinition (Term -> Dot.Graph)
termToDotGraph = define "termToDotGraph" $
  doc "Convert a term to a full DOT graph" $
  "term" ~>
    record Dot._Graph [
      Dot._Graph_strict>>: false,
      Dot._Graph_directed>>: true,
      Dot._Graph_id>>: nothing,
      Dot._Graph_statements>>: termToDotStmts @@ standardNamespaces @@ var "term"]

-- | Convert a term to full DOT statements with structural detail
termToDotStmts :: TypedTermDefinition (M.Map ModuleName String -> Term -> [Dot.Stmt])
termToDotStmts = define "termToDotStmts" $
  doc "Convert a term to full DOT statements showing term structure" $
  "namespaces" ~> "term" ~> lets [
    -- encode is the main recursive helper
    -- Parameters: mlabstyle isElement ids mparent stmtsVisited accessorTerm
    -- stmtsVisited is a pair of (stmts, visited)
    -- accessorTerm is a pair of (accessor, term)
    -- Returns a pair of (stmts, visited)
    "encode">: lambdas ["mlabstyle", "isElement", "ids", "mparent", "stmtsVisited", "accessorTerm"] $ lets [
      "accessor">: Pairs.first $ var "accessorTerm",
      "currentTerm">: Pairs.second $ var "accessorTerm",
      "stmts">: Pairs.first $ var "stmtsVisited",
      "visited">: Pairs.second $ var "stmtsVisited",
      -- Compute term label and style
      "termLS">: termLabel @@ true @@ var "namespaces" @@ var "currentTerm",
      "rawLabel">: Pairs.first $ var "termLS",
      "termNodeStyle">: Pairs.second $ var "termLS",
      -- labelOf: compute unique label and style for a term
      "labelOf">: "vis" ~> "t" ~> lets [
        "tls">: termLabel @@ true @@ var "namespaces" @@ var "t",
        "l">: Pairs.first $ var "tls",
        "s">: Pairs.second $ var "tls"]
        $ pair (Names.chooseUniqueLabel @@ var "vis" @@ var "l") (var "s"),
      -- Determine actual label and style
      "labstyle">: Optionals.match (var "mlabstyle") (var "labelOf" @@ var "visited" @@ var "currentTerm") ("ls" ~> var "ls"),
      "label">: Pairs.first $ var "labstyle",
      "style">: Pairs.second $ var "labstyle",
      "nodeStyle">: Logic.ifElse (var "isElement") (asTerm nodeStyleElement) (var "termNodeStyle"),
      "selfId">: wrap Dot._Id (var "label"),
      "selfVisited">: (Sets.insert (var "label") (var "visited") :: TypedTerm (S.Set String)),
      -- Node statement for this term
      "nodeStmt">: inject Dot._Stmt Dot._Stmt_node (record Dot._NodeStmt [
        Dot._NodeStmt_id>>: toNodeId @@ var "selfId",
        Dot._NodeStmt_attributes>>: just $ labelAttrs @@ var "nodeStyle" @@ var "rawLabel"]),
      -- Edge to parent (accessor edge)
      "toAccessorEdgeStmt">: lambdas ["acc", "sty", "i1", "i2"] $
        toEdgeStmt @@ var "i1" @@ var "i2" @@
          (just (labelAttrs @@ var "sty" @@ (PrintPaths.subtermStep @@ var "acc"))),
      "edgeAttrs">: "lab" ~>
        wrap Dot._AttrList (list [list [record Dot._EqualityPair [Dot._EqualityPair_left>>: wrap Dot._Id (string "label"), Dot._EqualityPair_right>>: wrap Dot._Id (var "lab")]]]),
      "parentStmt">: Optionals.match (var "mparent") (list ([] :: [TypedTerm Dot.Stmt])) ("parent" ~> list [var "toAccessorEdgeStmt" @@ var "accessor" @@ var "style" @@ var "parent" @@ var "selfId"]),
      "selfStmts">: Lists.concat (list [var "stmts", list [var "nodeStmt"], var "parentStmt"]),
      -- Default case: fold over subterms
      "dflt">: Lists.foldl
        (var "encode" @@ nothing @@ false @@ var "ids" @@ just (var "selfId"))
        (pair (var "selfStmts") (var "selfVisited"))
        (Rewriting.subtermsWithSteps @@ var "currentTerm")]
      -- Main case dispatch on the current term
      $ cases _Term (Just $ var "dflt") [
          _Term_lambda>>: "lam" ~> lets [
            "v">: Core.lambdaParameter $ var "lam",
            "body">: Core.lambdaBody $ var "lam",
            "vstr">: Core.unName (var "v"),
            "varLabel">: Names.chooseUniqueLabel @@ var "selfVisited" @@ var "vstr",
            "varId">: wrap Dot._Id (var "varLabel"),
            "visited1">: (Sets.insert (var "varLabel") (var "selfVisited") :: TypedTerm (S.Set String)),
            "ids1">: (Maps.insert (var "v") (var "varId") (var "ids") :: TypedTerm (M.Map Name Dot.Id)),
            "varNodeStmt">: inject Dot._Stmt Dot._Stmt_node (record Dot._NodeStmt [
              Dot._NodeStmt_id>>: toNodeId @@ var "varId",
              Dot._NodeStmt_attributes>>: just $ labelAttrs @@ nodeStyleVariable @@ var "vstr"]),
            "varEdgeStmt">: inject Dot._Stmt Dot._Stmt_edge (record Dot._EdgeStmt [
              Dot._EdgeStmt_left>>: toNodeOrSubgraph @@ var "selfId",
              Dot._EdgeStmt_right>>: list [toNodeOrSubgraph @@ var "varId"],
              Dot._EdgeStmt_attributes>>: just $ var "edgeAttrs" @@ string "var"])]
            $ var "encode" @@ nothing @@ false @@ var "ids1" @@ just (var "selfId")
                @@ pair (Lists.concat (list [var "selfStmts", list [var "varNodeStmt", var "varEdgeStmt"]])) (var "visited1")
                @@ pair Paths.subtermStepLambdaBody (var "body"),
          _Term_let>>: "letExpr" ~> lets [
            "bindings">: Core.letBindings $ var "letExpr",
            "env">: Core.letBody $ var "letExpr",
            -- First pass: compute ids and visited for all binding names
            "addBindingIds">: lambdas ["idsVis", "binding"] $ lets [
              "curIds">: Pairs.first $ var "idsVis",
              "curVis">: Pairs.second $ var "idsVis",
              "bname">: Core.bindingName $ var "binding",
              "bterm">: Core.bindingTerm $ var "binding",
              "bls">: var "labelOf" @@ var "curVis" @@ var "bterm",
              "blab">: Pairs.first $ var "bls"]
              $ pair (Maps.insert (var "bname") (wrap Dot._Id (var "blab")) (var "curIds") :: TypedTerm (M.Map Name Dot.Id))
                     (Sets.insert (var "blab") (var "curVis") :: TypedTerm (S.Set String)),
            "idsVis1">: Lists.foldl (var "addBindingIds") (pair (var "ids") (var "visited")) (var "bindings"),
            "ids1">: Pairs.first $ var "idsVis1",
            -- Second pass: encode each binding term
            "addBindingTerm">: lambdas ["stVis", "binding"] $ lets [
              "bname">: Core.bindingName $ var "binding",
              "bterm">: Core.bindingTerm $ var "binding",
              "blab">: unwrap Dot._Id @@ (Optionals.withDefault (wrap Dot._Id (string "?")) (Maps.lookup (var "bname") (var "ids1" :: TypedTerm (M.Map Name Dot.Id))))]
              $ var "encode"
                  @@ just (pair (var "blab") nodeStyleElement) @@ true @@ var "ids1" @@ just (var "selfId")
                  @@ var "stVis"
                  @@ pair (Paths.subtermStepLetBinding (var "bname")) (var "bterm"),
            "stmts1">: Lists.foldl (var "addBindingTerm") (pair (var "selfStmts") (var "selfVisited")) (var "bindings")]
            -- Encode the let body
            $ var "encode" @@ nothing @@ false @@ var "ids1" @@ just (var "selfId")
                @@ var "stmts1"
                @@ pair Paths.subtermStepLetBody (var "env"),
          _Term_variable>>: "name" ~>
            Optionals.match (Maps.lookup (var "name") (var "ids" :: TypedTerm (M.Map Name Dot.Id))) (var "dflt") ("i" ~> pair
                (Lists.concat2 (var "stmts") (list [var "toAccessorEdgeStmt" @@ var "accessor" @@ var "style" @@ (Optionals.withDefault (var "selfId") (var "mparent")) @@ var "i"]))
                (var "visited"))]
        @@ var "currentTerm"]
    $ Pairs.first $ var "encode"
        @@ nothing @@ false @@ (Maps.empty :: TypedTerm (M.Map Name Dot.Id)) @@ nothing
        @@ pair (list ([] :: [TypedTerm Dot.Stmt])) (Sets.empty :: TypedTerm (S.Set String))
        @@ pair Paths.subtermStepAnnotatedBody (var "term")

-- | Create an edge statement
toEdgeStmt :: TypedTermDefinition (Dot.Id -> Dot.Id -> Maybe Dot.AttrList -> Dot.Stmt)
toEdgeStmt = define "toEdgeStmt" $
  doc "Create a DOT edge statement" $
  "i1" ~> "i2" ~> "attrs" ~>
    inject Dot._Stmt Dot._Stmt_edge (record Dot._EdgeStmt [
      Dot._EdgeStmt_left>>: toNodeOrSubgraph @@ var "i1",
      Dot._EdgeStmt_right>>: list [toNodeOrSubgraph @@ var "i2"],
      Dot._EdgeStmt_attributes>>: var "attrs"])

-- | Create a node ID from a DOT Id
toNodeId :: TypedTermDefinition (Dot.Id -> Dot.NodeId)
toNodeId = define "toNodeId" $
  doc "Create a DOT NodeId from an Id" $
  "i" ~> record Dot._NodeId [Dot._NodeId_id>>: var "i", Dot._NodeId_port>>: nothing]

-- | Create a NodeOrSubgraph from an Id
toNodeOrSubgraph :: TypedTermDefinition (Dot.Id -> Dot.NodeOrSubgraph)
toNodeOrSubgraph = define "toNodeOrSubgraph" $
  doc "Create a DOT NodeOrSubgraph from an Id" $
  "i" ~> inject Dot._NodeOrSubgraph Dot._NodeOrSubgraph_node (toNodeId @@ var "i")
