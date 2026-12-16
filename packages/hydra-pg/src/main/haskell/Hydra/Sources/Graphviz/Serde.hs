{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Graphviz.Serde where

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
import Hydra.Core.Ast
import qualified Hydra.Pg.Graphviz.Dot as Dot
import qualified Hydra.Sources.Graphviz.Dot as DotSyntax


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.pg.graphviz.serde"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.serialization", ModuleName "hydra.pg.graphviz.dot"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Serialization functions for converting Graphviz DOT AST to abstract expressions")}
  where
    definitions = [
      toDefinition attrListToExpr,
      toDefinition attrStmtToExpr,
      toDefinition attrTypeToExpr,
      toDefinition compassPtToExpr,
      toDefinition edgeStmtToExpr,
      toDefinition equalityPairToExpr,
      toDefinition graphToExpr,
      toDefinition idToExpr,
      toDefinition nodeIdToExpr,
      toDefinition nodeOrSubgraphToExpr,
      toDefinition nodeStmtToExpr,
      toDefinition portToExpr,
      toDefinition stmtToExpr,
      toDefinition subgraphIdToExpr,
      toDefinition subgraphToExpr]


attrListToExpr :: TypedTermDefinition (Dot.AttrList -> Expr)
attrListToExpr = define "attrListToExpr" $
  doc "Convert an attribute list to an expression" $
  lambda "al" $
    Serialization.spaceSep @@ (Lists.map
      (lambda "alist" $
        Serialization.brackets @@ Serialization.squareBrackets @@ Serialization.inlineStyle @@
          (Serialization.commaSep @@ Serialization.inlineStyle @@ (Lists.map (asTerm equalityPairToExpr) (var "alist"))))
      (unwrap Dot._AttrList @@ var "al"))

attrStmtToExpr :: TypedTermDefinition (Dot.AttrStmt -> Expr)
attrStmtToExpr = define "attrStmtToExpr" $
  doc "Convert an attribute statement to an expression" $
  lambda "as" $ lets [
    "t">: project Dot._AttrStmt Dot._AttrStmt_type @@ var "as",
    "attr">: project Dot._AttrStmt Dot._AttrStmt_attributes @@ var "as"] $
    Serialization.spaceSep @@ list [attrTypeToExpr @@ var "t", attrListToExpr @@ var "attr"]

attrTypeToExpr :: TypedTermDefinition (Dot.AttrType -> Expr)
attrTypeToExpr = define "attrTypeToExpr" $
  doc "Convert an attribute type to an expression" $
  lambda "t" $
    match Dot._AttrType (var "t") Nothing [
      Dot._AttrType_graph>>: constant $ Serialization.cst @@ string "graph",
      Dot._AttrType_node>>: constant $ Serialization.cst @@ string "node",
      Dot._AttrType_edge>>: constant $ Serialization.cst @@ string "edge"]

compassPtToExpr :: TypedTermDefinition (Dot.CompassPt -> Expr)
compassPtToExpr = define "compassPtToExpr" $
  doc "Convert a compass point to an expression" $
  lambda "p" $
    match Dot._CompassPt (var "p") Nothing [
      Dot._CompassPt_n>>: constant $ Serialization.cst @@ string "n",
      Dot._CompassPt_ne>>: constant $ Serialization.cst @@ string "ne",
      Dot._CompassPt_e>>: constant $ Serialization.cst @@ string "e",
      Dot._CompassPt_se>>: constant $ Serialization.cst @@ string "se",
      Dot._CompassPt_s>>: constant $ Serialization.cst @@ string "s",
      Dot._CompassPt_sw>>: constant $ Serialization.cst @@ string "sw",
      Dot._CompassPt_w>>: constant $ Serialization.cst @@ string "w",
      Dot._CompassPt_nw>>: constant $ Serialization.cst @@ string "nw",
      Dot._CompassPt_c>>: constant $ Serialization.cst @@ string "c",
      Dot._CompassPt_none>>: constant $ Serialization.cst @@ string "none"]

edgeStmtToExpr :: TypedTermDefinition (Bool -> Dot.EdgeStmt -> Expr)
edgeStmtToExpr = define "edgeStmtToExpr" $
  doc "Convert an edge statement to an expression" $
  lambda "directed" $ lambda "es" $ lets [
    "l">: project Dot._EdgeStmt Dot._EdgeStmt_left @@ var "es",
    "r">: project Dot._EdgeStmt Dot._EdgeStmt_right @@ var "es",
    "attr">: project Dot._EdgeStmt Dot._EdgeStmt_attributes @@ var "es",
    "arrow">: Logic.ifElse (var "directed") (string "->") (string "--"),
    "rhsParts">: Lists.concat (Lists.map
      (lambda "n" $ list [Serialization.cst @@ var "arrow", nodeOrSubgraphToExpr @@ var "directed" @@ var "n"])
      (var "r")),
    "attrParts">: Optionals.match (var "attr") (list ([] :: [TypedTerm Expr])) (lambda "a" $ list [attrListToExpr @@ var "a"])] $
    Serialization.spaceSep @@ (Lists.concat $ list [
      list [nodeOrSubgraphToExpr @@ var "directed" @@ var "l"],
      var "rhsParts",
      var "attrParts"])

equalityPairToExpr :: TypedTermDefinition (Dot.EqualityPair -> Expr)
equalityPairToExpr = define "equalityPairToExpr" $
  doc "Convert an equality pair to an expression" $
  lambda "eq" $ lets [
    "l">: project Dot._EqualityPair Dot._EqualityPair_left @@ var "eq",
    "r">: project Dot._EqualityPair Dot._EqualityPair_right @@ var "eq"] $
    Serialization.spaceSep @@ list [idToExpr @@ var "l", Serialization.cst @@ string "=", idToExpr @@ var "r"]

graphToExpr :: TypedTermDefinition (Dot.Graph -> Expr)
graphToExpr = define "graphToExpr" $
  doc "Convert a graph to an expression" $
  lambda "g" $ lets [
    "strict">: project Dot._Graph Dot._Graph_strict @@ var "g",
    "directed">: project Dot._Graph Dot._Graph_directed @@ var "g",
    "stmts">: project Dot._Graph Dot._Graph_statements @@ var "g",
    "graphKeyword">: Logic.ifElse (var "directed") (string "digraph") (string "graph"),
    "graphExpr">: Logic.ifElse (var "strict")
      (Serialization.spaceSep @@ list [Serialization.cst @@ string "strict", Serialization.cst @@ var "graphKeyword"])
      (Serialization.cst @@ var "graphKeyword"),
    "body">: Serialization.brackets @@ Serialization.curlyBraces @@ Serialization.fullBlockStyle @@
      (Serialization.symbolSep @@ string ";" @@ Serialization.fullBlockStyle @@
        (Lists.map (stmtToExpr @@ var "directed") (var "stmts")))] $
    Serialization.spaceSep @@ list [var "graphExpr", var "body"]

idToExpr :: TypedTermDefinition (Dot.Id -> Expr)
idToExpr = define "idToExpr" $
  doc "Convert an identifier to an expression" $
  lambda "i" $ Serialization.cst @@
    (Strings.concat $ list [string "\"", unwrap Dot._Id @@ var "i", string "\""])

nodeIdToExpr :: TypedTermDefinition (Dot.NodeId -> Expr)
nodeIdToExpr = define "nodeIdToExpr" $
  doc "Convert a node identifier to an expression" $
  lambda "nid" $ lets [
    "i">: project Dot._NodeId Dot._NodeId_id @@ var "nid",
    "mp">: project Dot._NodeId Dot._NodeId_port @@ var "nid"] $
    Serialization.noSep @@ (Optionals.givens $ list [
      Optionals.given (idToExpr @@ var "i"),
      Optionals.map (asTerm portToExpr) (var "mp")])

nodeOrSubgraphToExpr :: TypedTermDefinition (Bool -> Dot.NodeOrSubgraph -> Expr)
nodeOrSubgraphToExpr = define "nodeOrSubgraphToExpr" $
  doc "Convert a node or subgraph to an expression" $
  lambda "directed" $ lambda "ns" $
    match Dot._NodeOrSubgraph (var "ns") Nothing [
      Dot._NodeOrSubgraph_node>>: lambda "n" $ nodeIdToExpr @@ var "n",
      Dot._NodeOrSubgraph_subgraph>>: lambda "sg" $ subgraphToExpr @@ var "directed" @@ var "sg"]

nodeStmtToExpr :: TypedTermDefinition (Dot.NodeStmt -> Expr)
nodeStmtToExpr = define "nodeStmtToExpr" $
  doc "Convert a node statement to an expression" $
  lambda "ns" $ lets [
    "i">: project Dot._NodeStmt Dot._NodeStmt_id @@ var "ns",
    "attr">: project Dot._NodeStmt Dot._NodeStmt_attributes @@ var "ns"] $
    Serialization.spaceSep @@ (Optionals.givens $ list [
      Optionals.given (nodeIdToExpr @@ var "i"),
      Optionals.map (asTerm attrListToExpr) (var "attr")])

portToExpr :: TypedTermDefinition (Dot.Port -> Expr)
portToExpr = define "portToExpr" $
  doc "Convert a port to an expression" $
  lambda "p" $ lets [
    "mi">: project Dot._Port Dot._Port_id @@ var "p",
    "mp">: project Dot._Port Dot._Port_position @@ var "p",
    "pre">: Optionals.match (var "mi") (list ([] :: [TypedTerm Expr])) (lambda "i" $ list [Serialization.cst @@ string ":", idToExpr @@ var "i"]),
    "suf">: Optionals.match (var "mp") (list ([] :: [TypedTerm Expr])) (lambda "cp" $ list [Serialization.cst @@ string ":", compassPtToExpr @@ var "cp"])] $
    Serialization.noSep @@ (Lists.concat $ list [var "pre", var "suf"])

stmtToExpr :: TypedTermDefinition (Bool -> Dot.Stmt -> Expr)
stmtToExpr = define "stmtToExpr" $
  doc "Convert a statement to an expression" $
  lambda "directed" $ lambda "s" $
    match Dot._Stmt (var "s") Nothing [
      Dot._Stmt_node>>: lambda "n" $ nodeStmtToExpr @@ var "n",
      Dot._Stmt_edge>>: lambda "e" $ edgeStmtToExpr @@ var "directed" @@ var "e",
      Dot._Stmt_attr>>: lambda "a" $ attrStmtToExpr @@ var "a",
      Dot._Stmt_equals>>: lambda "eq" $ equalityPairToExpr @@ var "eq",
      Dot._Stmt_subgraph>>: lambda "sg" $ subgraphToExpr @@ var "directed" @@ var "sg"]

subgraphIdToExpr :: TypedTermDefinition (Dot.SubgraphId -> Expr)
subgraphIdToExpr = define "subgraphIdToExpr" $
  doc "Convert a subgraph identifier to an expression" $
  lambda "sid" $
    Serialization.spaceSep @@ (Optionals.givens $ list [
      Optionals.given (Serialization.cst @@ string "subgraph"),
      Optionals.map (asTerm idToExpr) (unwrap Dot._SubgraphId @@ var "sid")])

subgraphToExpr :: TypedTermDefinition (Bool -> Dot.Subgraph -> Expr)
subgraphToExpr = define "subgraphToExpr" $
  doc "Convert a subgraph to an expression" $
  lambda "directed" $ lambda "sg" $ lets [
    "mid">: project Dot._Subgraph Dot._Subgraph_subgraphId @@ var "sg",
    "stmts">: project Dot._Subgraph Dot._Subgraph_statements @@ var "sg",
    "body">: Serialization.brackets @@ Serialization.curlyBraces @@ Serialization.inlineStyle @@
      (Serialization.spaceSep @@ (Lists.map (stmtToExpr @@ var "directed") (var "stmts")))] $
    Serialization.spaceSep @@ (Optionals.givens $ list [
      Optionals.map (asTerm subgraphIdToExpr) (var "mid"),
      Optionals.given (var "body")])
