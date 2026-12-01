{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Kernel.Terms.Rewriting where

-- Standard imports for kernel terms modules
import Hydra.Kernel hiding (
  applyInsideTypeLambdasAndAnnotations,
  foldOverTerm,
  foldOverType,
  foldTermWithGraphAndPath,
  mapBeneathTypeAnnotations,
  rewriteAndFoldTerm,
  rewriteAndFoldTermWithGraph,
  rewriteAndFoldTermWithGraphAndPath,
  rewriteAndFoldTermWithPath,
  rewriteTerm,
  rewriteTermM,
  rewriteTermWithContext,
  rewriteTermWithContextM,
  rewriteTermWithGraph,
  rewriteType,
  rewriteTypeM,
  subterms,
  subtermsWithSteps,
  subtypes,
  subtypesWithSteps,
  wrapTermToRecord,
  wrapTypeToRecord)
import Hydra.Core.Overlay.Haskell.Libraries
import qualified Hydra.Core.Dsl.Paths        as Paths
import qualified Hydra.Core.Overlay.Haskell.Dsl.Annotations       as Annotations
import qualified Hydra.Core.Dsl.Ast          as Ast
import qualified Hydra.Core.Overlay.Haskell.Bootstrap         as Bootstrap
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

import qualified Hydra.Sources.Kernel.Terms.Constants as Constants
import qualified Hydra.Sources.Kernel.Terms.Scoping as Scoping


ns :: ModuleName
ns = ModuleName "hydra.core.rewriting"

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModuleName ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([Constants.ns, Scoping.ns] L.++ kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Core rewrite and fold combinators for terms and types")}
  where
   definitions = [
     toDefinition applyInsideTypeLambdasAndAnnotations,
     toDefinition foldOverTerm,
     toDefinition foldOverType,
     toDefinition foldTermWithGraphAndPath,
     toDefinition mapBeneathTypeAnnotations,
     toDefinition rewriteAndFoldTerm,
     toDefinition rewriteAndFoldTermWithGraph,
     toDefinition rewriteAndFoldTermWithGraphAndPath,
     toDefinition rewriteAndFoldTermWithPath,
     toDefinition rewriteTerm,
     toDefinition rewriteTermM,
     toDefinition rewriteTermWithContext,
     toDefinition rewriteTermWithContextM,
     toDefinition rewriteTermWithGraph,
     toDefinition rewriteType,
     toDefinition rewriteTypeM,
     toDefinition subterms,
     toDefinition subtermsWithSteps,
     toDefinition subtypes,
     toDefinition subtypesWithSteps,
     toDefinition wrapTermToRecord,
     toDefinition wrapTypeToRecord]

applyInsideTypeLambdasAndAnnotations :: TypedTermDefinition ((Term -> Term) -> Term -> Term)
applyInsideTypeLambdasAndAnnotations = define "applyInsideTypeLambdasAndAnnotations" $
  doc "Apply a term-level function inside any leading type lambdas" $
  "f" ~> "term0" ~> match _Term (var "term0")
    (Just $ var "f" @@ var "term0") [
    _Term_annotated>>: "at" ~> Core.termAnnotated $ Core.annotatedTermWithBody (var "at")
      (applyInsideTypeLambdasAndAnnotations @@ var "f" @@ (Core.annotatedTermBody $ var "at")),
    _Term_typeLambda>>: "tl" ~> Core.termTypeLambda $ Core.typeLambdaWithBody (var "tl")
      (applyInsideTypeLambdasAndAnnotations @@ var "f" @@ (Core.typeLambdaBody $ var "tl"))]

foldOverTerm :: TypedTermDefinition (TraversalOrder -> (x -> Term -> x) -> x -> Term -> x)
foldOverTerm = define "foldOverTerm" $
  doc "Fold over a term, traversing its subterms in the specified order" $
  "order" ~> "fld" ~> "b0" ~> "term" ~> match _TraversalOrder (var "order") Nothing [
    _TraversalOrder_pre>>: constant (Phantoms.fold (foldOverTerm @@ var "order" @@ var "fld")
      @@ (var "fld" @@ var "b0" @@ var "term")
      @@ (subterms @@ var "term")),
    _TraversalOrder_post>>: constant (var "fld"
      @@ (Phantoms.fold (foldOverTerm @@ var "order" @@ var "fld")
        @@ (var "b0")
        @@ (subterms @@ var "term"))
      @@ var "term")]

foldOverType :: TypedTermDefinition (TraversalOrder -> (x -> Type -> x) -> x -> Type -> x)
foldOverType = define "foldOverType" $
  doc "Fold over a type, traversing its subtypes in the specified order" $
  "order" ~> "fld" ~> "b0" ~> "typ" ~> match _TraversalOrder (var "order") Nothing [
    _TraversalOrder_pre>>: constant (Phantoms.fold (foldOverType @@ var "order" @@ var "fld")
      @@ (var "fld" @@ var "b0" @@ var "typ")
      @@ (subtypes @@ var "typ")),
    _TraversalOrder_post>>: constant (var "fld"
      @@ (Phantoms.fold (foldOverType @@ var "order" @@ var "fld")
        @@ (var "b0")
        @@ (subtypes @@ var "typ"))
      @@ var "typ")]


foldTermWithGraphAndPath :: TypedTermDefinition (
  ((a -> Term -> a) -> [SubtermStep] -> Graph -> a -> Term -> a)
  -> Graph -> a -> Term -> a)
foldTermWithGraphAndPath = define "foldTermWithGraphAndPath" $
  doc ("Fold over a term to produce a value, with both Graph and accessor path tracked."
    <> " Like rewriteAndFoldTermWithGraphAndPath, but only folds without rewriting."
    <> " The Graph is automatically updated when descending into lambdas, lets, and type lambdas.") $
  "f" ~> "cx0" ~> "val0" ~> "term0" ~>
  -- Wrap the user's fold function to also return the original term unchanged
  "wrapper" <~ ("recurse" ~> "path" ~> "cx" ~> "val" ~> "term" ~>
    "recurseForUser" <~ ("valIn" ~> "subterm" ~>
      "r" <~ var "recurse" @@ var "valIn" @@ var "subterm" $
      Pairs.first $ var "r") $
    pair (var "f" @@ var "recurseForUser" @@ var "path" @@ var "cx" @@ var "val" @@ var "term") (var "term")) $
  "result" <~ rewriteAndFoldTermWithGraphAndPath @@ var "wrapper" @@ var "cx0" @@ var "val0" @@ var "term0" $
  Pairs.first $ var "result"

mapBeneathTypeAnnotations :: TypedTermDefinition ((Type -> Type) -> Type -> Type)
mapBeneathTypeAnnotations = define "mapBeneathTypeAnnotations" $
  doc "Apply a transformation to the first type beneath a chain of annotations" $
  "f" ~> "t" ~> match _Type (var "t")
    (Just $ var "f" @@ var "t") [
    _Type_annotated>>: "at" ~> Core.typeAnnotated $ Core.annotatedType
      (mapBeneathTypeAnnotations @@ var "f" @@ (Core.annotatedTypeBody $ var "at"))
      (Core.annotatedTypeAnnotation $ var "at")]

rewriteAndFoldTerm :: TypedTermDefinition (((a -> Term -> (a, Term)) -> a -> Term -> (a, Term)) -> a -> Term -> (a, Term))
rewriteAndFoldTerm = define "rewriteAndFoldTerm" $
  doc "Rewrite a term, and at the same time, fold a function over it, accumulating a value" $
  "f" ~> "term0" ~>
  "fsub" <~ ("recurse" ~> "val0" ~> "term0" ~>
    "forSingle" <~ ("rec" ~> "cons" ~> "val" ~> "term" ~>
      "r" <~ var "rec" @@ var "val" @@ var "term" $
      pair (Pairs.first $ var "r") (var "cons" @@ (Pairs.second $ var "r"))) $
    "forMany" <~ ("rec" ~> "cons" ~> "val" ~> "els" ~>
      "rr" <~ Lists.foldl
        ("r" ~> "el" ~>
          "r2" <~ var "rec" @@ (Pairs.first $ var "r") @@ var "el" $
          pair (Pairs.first $ var "r2") (Lists.cons (Pairs.second $ var "r2") (Pairs.second $ var "r")))
        (pair (var "val") (list ([] :: [TypedTerm Term])))
        (var "els") $
      pair (Pairs.first $ var "rr") (var "cons" @@ (Lists.reverse $ Pairs.second $ var "rr"))) $
    "forField" <~ ("val" ~> "field" ~>
      "r" <~ var "recurse" @@ var "val" @@ Core.fieldTerm (var "field") $
      pair (Pairs.first $ var "r") (Core.field (Core.fieldName $ var "field") (Pairs.second $ var "r"))) $
    "forFields" <~ var "forMany" @@ var "forField" @@ ("x" ~> var "x") $
    "forCaseAlternative" <~ ("val" ~> "alt" ~>
      "r" <~ var "recurse" @@ var "val" @@ Core.caseAlternativeHandler (var "alt") $
      pair (Pairs.first $ var "r") (Core.caseAlternative (Core.caseAlternativeName $ var "alt") (Pairs.second $ var "r"))) $
    "forCaseAlternatives" <~ var "forMany" @@ var "forCaseAlternative" @@ ("x" ~> var "x") $
    "forPair" <~ ("val" ~> "kv" ~>
      "rk" <~ var "recurse" @@ var "val" @@ (Pairs.first $ var "kv") $
      "rv" <~ var "recurse" @@ (Pairs.first $ var "rk") @@ (Pairs.second $ var "kv") $
      pair
        (Pairs.first $ var "rv")
        (pair (Pairs.second $ var "rk") (Pairs.second $ var "rv"))) $
    "forBinding" <~ ("val" ~> "binding" ~>
      "r" <~ var "recurse" @@ var "val" @@ Core.bindingTerm (var "binding") $
      pair
        (Pairs.first $ var "r")
        (Core.binding
          (Core.bindingName $ var "binding")
          (Pairs.second $ var "r")
          (Core.bindingTypeScheme $ var "binding"))) $
    "dflt" <~ pair (var "val0") (var "term0") $
    match _Term (var "term0")
      (Just $ var "dflt") [
      _Term_annotated>>: "at" ~> var "forSingle"
        @@ var "recurse"
        @@ ("t" ~> Core.termAnnotated $ Core.annotatedTerm (var "t") (Core.annotatedTermAnnotation $ var "at"))
        @@ var "val0"
        @@ (Core.annotatedTermBody $ var "at"),
      _Term_application>>: "a" ~>
        "rlhs" <~ var "recurse" @@ var "val0" @@ (Core.applicationFunction $ var "a") $
        "rrhs" <~ var "recurse" @@ (Pairs.first $ var "rlhs") @@ (Core.applicationArgument $ var "a") $
        pair
          (Pairs.first $ var "rrhs")
          (Core.termApplication $ Core.application
            (Pairs.second $ var "rlhs")
            (Pairs.second $ var "rrhs")),
      _Term_cases>>: "cs" ~>
        "rmd" <~ Optionals.map (var "recurse" @@ var "val0") (Core.caseStatementDefault $ var "cs") $
        "val1" <~ optCases (var "rmd")
          (var "val0")
          (reify Pairs.first) $
        "rcases" <~ var "forCaseAlternatives" @@ var "val1" @@ (Core.caseStatementCases $ var "cs") $
        pair
          (Pairs.first $ var "rcases")
          (Core.termCases $ Core.caseStatement
            (Core.caseStatementTypeName $ var "cs")
            (Optionals.map (reify Pairs.second) (var "rmd"))
            (Pairs.second $ var "rcases")),
      _Term_either>>: "e" ~> Eithers.either
        ("l" ~>
          "rl" <~ var "recurse" @@ var "val0" @@ var "l" $
          pair (Pairs.first $ var "rl") (Core.termEither $ left $ Pairs.second $ var "rl"))
        ("r" ~>
          "rr" <~ var "recurse" @@ var "val0" @@ var "r" $
          pair (Pairs.first $ var "rr") (Core.termEither $ right $ Pairs.second $ var "rr"))
        (var "e"),
      _Term_lambda>>: "l" ~>
        "rl" <~ var "recurse" @@ var "val0" @@ (Core.lambdaBody $ var "l") $
        pair
          (Pairs.first $ var "rl")
          (Core.termLambda $ Core.lambda
            (Core.lambdaParameter $ var "l")
            (Core.lambdaDomain $ var "l")
            (Pairs.second $ var "rl")),
      _Term_let>>: "l" ~>
        "renv" <~ var "recurse" @@ var "val0" @@ (Core.letBody $ var "l") $
        var "forMany" @@ var "forBinding"
          @@ ("bins" ~> Core.termLet $ Core.let_ (var "bins") (Pairs.second $ var "renv"))
          @@ Pairs.first (var "renv") @@ (Core.letBindings $ var "l"),
      _Term_list>>: "els" ~> var "forMany" @@ var "recurse" @@ (reify Core.termList) @@ var "val0" @@ var "els",
      _Term_map>>: "m" ~> var "forMany" @@ var "forPair"
        @@ ("pairs" ~> Core.termMap $ Maps.fromList $ var "pairs") @@ var "val0" @@ Maps.toList (var "m" :: TypedTerm (M.Map Term Term)),
      _Term_optional>>: "mt" ~> optCases (var "mt")
        (var "dflt")
        ("t" ~> var "forSingle"
          @@ var "recurse"
          @@ ("t1" ~> Core.termOptional $ just $ var "t1")
          @@ var "val0"
          @@ var "t"),
      _Term_pair>>: "p" ~>
        "rf" <~ var "recurse" @@ var "val0" @@ (Pairs.first $ var "p") $
        "rs" <~ var "recurse" @@ (Pairs.first $ var "rf") @@ (Pairs.second $ var "p") $
        pair (Pairs.first $ var "rs") (Core.termPair $ pair (Pairs.second $ var "rf") (Pairs.second $ var "rs")),
      _Term_project>>: "p" ~> pair (var "val0") (Core.termProject $ var "p"),
      _Term_record>>: "r" ~> var "forMany"
        @@ var "forField"
        @@ ("fields" ~> Core.termRecord $ Core.record (Core.recordTypeName $ var "r") (var "fields"))
        @@ var "val0"
        @@ Core.recordFields (var "r" ),
      _Term_set>>: "els" ~> var "forMany"
        @@ var "recurse"
        @@ ("e" ~> Core.termSet $ Sets.fromList $ var "e")
        @@ var "val0"
        @@ (Sets.toList (var "els" :: TypedTerm (S.Set Term))),
      _Term_typeApplication>>: "ta" ~> var "forSingle"
        @@ var "recurse"
        @@ ("t" ~> Core.termTypeApplication $ Core.typeApplicationTerm (var "t") (Core.typeApplicationTermType $ var "ta"))
        @@ var "val0"
        @@ (Core.typeApplicationTermBody $ var "ta"),
      _Term_typeLambda>>: "tl" ~> var "forSingle"
        @@ var "recurse"
        @@ ("t" ~> Core.termTypeLambda $ Core.typeLambda (Core.typeLambdaParameter $ var "tl") (var "t"))
        @@ var "val0"
        @@ (Core.typeLambdaBody $ var "tl"),
      _Term_inject>>: "inj" ~> var "forSingle"
        @@ var "recurse"
        @@ ("t" ~> Core.termInject $ Core.injection
          (Core.injectionTypeName $ var "inj")
          (Core.field (Core.fieldName $ Core.injectionField $ var "inj") (var "t")))
        @@ var "val0"
        @@ (Core.fieldTerm $ Core.injectionField $ var "inj"),
      _Term_unwrap>>: "n" ~> pair (var "val0") (Core.termUnwrap $ var "n"),
      _Term_wrap>>: "wt" ~> var "forSingle"
        @@ var "recurse"
        @@ ("t" ~> Core.termWrap $ Core.wrappedTerm (Core.wrappedTermTypeName $ var "wt") (var "t"))
        @@ var "val0"
        @@ (Core.wrappedTermBody $ var "wt")]) $
  "recurse" <~ var "f" @@ (var "fsub" @@ var "recurse") $
  var "recurse" @@ var "term0"

rewriteAndFoldTermWithGraph :: TypedTermDefinition (((a -> Term -> (a, Term)) -> Graph -> a -> Term -> (a, Term)) -> Graph -> a -> Term -> (a, Term))
rewriteAndFoldTermWithGraph = define "rewriteAndFoldTermWithGraph" $
  doc ("Rewrite a term while folding to produce a value, with Graph updated as we descend into subterms."
    <> " Combines the features of rewriteAndFoldTerm and rewriteTermWithGraph."
    <> " The user function f receives a recurse function that handles subterm traversal and Graph management.") $
  "f" ~> "cx0" ~> "val0" ~> "term0" ~>
  "wrapper" <~ ("lowLevelRecurse" ~> "valAndCx" ~> "term" ~>
    "val" <~ Pairs.first (var "valAndCx") $
    "cx" <~ Pairs.second (var "valAndCx") $
    "cx1" <~ (match _Term (var "term")
      (Just $ var "cx") [
      _Term_lambda>>: "l" ~> Scoping.extendGraphForLambda @@ var "cx" @@ var "l",
      _Term_let>>: "l" ~> Scoping.extendGraphForLet @@ constant (constant nothing) @@ var "cx" @@ var "l",
      _Term_typeLambda>>: "tl" ~> Scoping.extendGraphForTypeLambda @@ var "cx" @@ var "tl"]) $
    "recurseForUser" <~ ("newVal" ~> "subterm" ~>
      "result" <~ var "lowLevelRecurse" @@ pair (var "newVal") (var "cx1") @@ var "subterm" $
      pair (Pairs.first $ Pairs.first $ var "result") (Pairs.second $ var "result")) $
    "fResult" <~ var "f" @@ var "recurseForUser" @@ var "cx1" @@ var "val" @@ var "term" $
    pair (pair (Pairs.first $ var "fResult") (var "cx")) (Pairs.second $ var "fResult")) $
  "result" <~ rewriteAndFoldTerm @@ var "wrapper" @@ pair (var "val0") (var "cx0") @@ var "term0" $
  pair (Pairs.first $ Pairs.first $ var "result") (Pairs.second $ var "result")

rewriteAndFoldTermWithGraphAndPath :: TypedTermDefinition (
  ((a -> Term -> (a, Term)) -> [SubtermStep] -> Graph -> a -> Term -> (a, Term))
  -> Graph -> a -> Term -> (a, Term))
rewriteAndFoldTermWithGraphAndPath = define "rewriteAndFoldTermWithGraphAndPath" $
  doc ("Rewrite a term while folding to produce a value, with both Graph and accessor path tracked."
    <> " The path is a list of SubtermSteps representing the position from the root to the current term."
    <> " Combines the features of rewriteAndFoldTermWithPath and Graph tracking."
    <> " The Graph is automatically updated when descending into lambdas, lets, and type lambdas.") $
  "f" ~> "cx0" ~> "val0" ~> "term0" ~>
  "wrapper" <~ ("recurse" ~> "path" ~> "cxAndVal" ~> "term" ~>
    "cx" <~ Pairs.first (var "cxAndVal") $
    "val" <~ Pairs.second (var "cxAndVal") $
    "cx1" <~ (match _Term (var "term")
      (Just $ var "cx") [
      _Term_lambda>>: "l" ~> Scoping.extendGraphForLambda @@ var "cx" @@ var "l",
      _Term_let>>: "l" ~> Scoping.extendGraphForLet @@ constant (constant nothing) @@ var "cx" @@ var "l",
      _Term_typeLambda>>: "tl" ~> Scoping.extendGraphForTypeLambda @@ var "cx" @@ var "tl"]) $
    "recurseForUser" <~ ("valIn" ~> "termIn" ~>
      "result" <~ var "recurse" @@ var "path" @@ pair (var "cx1") (var "valIn") @@ var "termIn" $
      pair (Pairs.second $ Pairs.first $ var "result") (Pairs.second $ var "result")) $
    "fResult" <~ var "f" @@ var "recurseForUser" @@ var "path" @@ var "cx1" @@ var "val" @@ var "term" $
    pair (pair (var "cx") (Pairs.first $ var "fResult")) (Pairs.second $ var "fResult")) $
  "result" <~ rewriteAndFoldTermWithPath @@ var "wrapper" @@ pair (var "cx0") (var "val0") @@ var "term0" $
  pair (Pairs.second $ Pairs.first $ var "result") (Pairs.second $ var "result")

-- | Rewrite a term with path tracking, and fold a function over it.
-- The path is the list of accessors from the root to the current term.
-- The function f receives: (recurse path acc term -> (acc', term')) -> path -> acc -> term -> (acc', term')
rewriteAndFoldTermWithPath :: TypedTermDefinition ((([SubtermStep] -> a -> Term -> (a, Term)) -> [SubtermStep] -> a -> Term -> (a, Term)) -> a -> Term -> (a, Term))
rewriteAndFoldTermWithPath = define "rewriteAndFoldTermWithPath" $
  doc "Rewrite a term with path tracking, and fold a function over it, accumulating a value. The path is a list of SubtermSteps from root to current position." $
  "f" ~> "term0" ~>
  "fsub" <~ ("recurse" ~> "path" ~> "val0" ~> "term0" ~>
    -- Helper to recurse into a single subterm with a given accessor
    "forSingleWithAccessor" <~ ("rec" ~> "cons" ~> "accessor" ~> "val" ~> "term" ~>
      "r" <~ var "rec" @@ Lists.concat2 (var "path") (list [var "accessor"]) @@ var "val" @@ var "term" $
      pair (Pairs.first $ var "r") (var "cons" @@ (Pairs.second $ var "r"))) $
    -- Helper to recurse into multiple subterms, each with its own accessor
    "forManyWithAccessors" <~ ("rec" ~> "cons" ~> "val" ~> "accessorTermPairs" ~>
      "rr" <~ Lists.foldl
        ("r" ~> "atp" ~>
          "r2" <~ var "rec"
            @@ Lists.concat2 (var "path") (list [Pairs.first $ var "atp"])
            @@ (Pairs.first $ var "r")
            @@ (Pairs.second $ var "atp") $
          pair (Pairs.first $ var "r2") (Lists.cons (Pairs.second $ var "r2") (Pairs.second $ var "r")))
        (pair (var "val") (list ([] :: [TypedTerm Term])))
        (var "accessorTermPairs") $
      pair (Pairs.first $ var "rr") (var "cons" @@ (Lists.reverse $ Pairs.second $ var "rr"))) $
    -- Helper for record/case fields with accessors
    "forFieldWithAccessor" <~ ("mkAccessor" ~> "val" ~> "field" ~>
      "r" <~ var "recurse"
        @@ Lists.concat2 (var "path") (list [var "mkAccessor" @@ (Core.fieldName $ var "field")])
        @@ var "val"
        @@ Core.fieldTerm (var "field") $
      pair (Pairs.first $ var "r") (Core.field (Core.fieldName $ var "field") (Pairs.second $ var "r"))) $
    "forFieldsWithAccessor" <~ ("mkAccessor" ~> var "forManyWithAccessors" @@
      ("path1" ~> "val1" ~> "field1" ~> var "forFieldWithAccessor" @@ var "mkAccessor" @@ var "val1" @@ var "field1")
      @@ ("x" ~> var "x")) $
    -- Helper for map key/value pairs
    "forPairWithAccessors" <~ ("keyAccessor" ~> "valAccessor" ~> "val" ~> "kv" ~>
      "rk" <~ var "recurse"
        @@ Lists.concat2 (var "path") (list [var "keyAccessor"])
        @@ var "val"
        @@ (Pairs.first $ var "kv") $
      "rv" <~ var "recurse"
        @@ Lists.concat2 (var "path") (list [var "valAccessor"])
        @@ (Pairs.first $ var "rk")
        @@ (Pairs.second $ var "kv") $
      pair
        (Pairs.first $ var "rv")
        (pair (Pairs.second $ var "rk") (Pairs.second $ var "rv"))) $
    -- Helper for let bindings
    "forBindingWithAccessor" <~ ("val" ~> "binding" ~>
      "r" <~ var "recurse"
        @@ Lists.concat2 (var "path") (list [Paths.subtermStepLetBinding $ Core.bindingName $ var "binding"])
        @@ var "val"
        @@ Core.bindingTerm (var "binding") $
      pair
        (Pairs.first $ var "r")
        (Core.binding
          (Core.bindingName $ var "binding")
          (Pairs.second $ var "r")
          (Core.bindingTypeScheme $ var "binding"))) $
    "dflt" <~ pair (var "val0") (var "term0") $
    match _Term (var "term0")
      (Just $ var "dflt") [
      _Term_annotated>>: "at" ~> var "forSingleWithAccessor"
        @@ var "recurse"
        @@ ("t" ~> Core.termAnnotated $ Core.annotatedTerm (var "t") (Core.annotatedTermAnnotation $ var "at"))
        @@ Paths.subtermStepAnnotatedBody
        @@ var "val0"
        @@ (Core.annotatedTermBody $ var "at"),
      _Term_application>>: "a" ~>
        "rlhs" <~ var "recurse"
          @@ Lists.concat2 (var "path") (list [Paths.subtermStepApplicationFunction])
          @@ var "val0"
          @@ (Core.applicationFunction $ var "a") $
        "rrhs" <~ var "recurse"
          @@ Lists.concat2 (var "path") (list [Paths.subtermStepApplicationArgument])
          @@ (Pairs.first $ var "rlhs")
          @@ (Core.applicationArgument $ var "a") $
        pair
          (Pairs.first $ var "rrhs")
          (Core.termApplication $ Core.application
            (Pairs.second $ var "rlhs")
            (Pairs.second $ var "rrhs")),
      _Term_cases>>: "cs" ~>
        "rmd" <~ Optionals.map
          ("def" ~> var "recurse"
            @@ Lists.concat2 (var "path") (list [Paths.subtermStepCasesDefault])
            @@ var "val0"
            @@ var "def")
          (Core.caseStatementDefault $ var "cs") $
        "val1" <~ optCases (var "rmd")
          (var "val0")
          (reify Pairs.first) $
        "rcases" <~ var "forManyWithAccessors"
          @@ var "recurse"
          @@ ("x" ~> var "x")
          @@ var "val1"
          @@ Lists.map
            ("f" ~> pair
              (Paths.subtermStepCasesCase $ Core.caseAlternativeName $ var "f")
              (Core.caseAlternativeHandler $ var "f"))
            (Core.caseStatementCases $ var "cs") $
        pair
          (Pairs.first $ var "rcases")
          (Core.termCases $ Core.caseStatement
            (Core.caseStatementTypeName $ var "cs")
            (Optionals.map (reify Pairs.second) (var "rmd"))
            (Lists.map
              ("ft" ~> Core.caseAlternative
                (Pairs.first $ var "ft")
                (Pairs.second $ var "ft"))
              (Lists.zip
                (Lists.map (reify Core.caseAlternativeName) (Core.caseStatementCases $ var "cs"))
                (Pairs.second $ var "rcases")))),
      _Term_either>>: "e" ~> Eithers.either
        ("l" ~>
          "rl" <~ var "recurse"
            @@ Lists.concat2 (var "path") (list [Paths.subtermStepEitherLeft])
            @@ var "val0"
            @@ var "l" $
          pair (Pairs.first $ var "rl") (Core.termEither $ left $ Pairs.second $ var "rl"))
        ("r" ~>
          "rr" <~ var "recurse"
            @@ Lists.concat2 (var "path") (list [Paths.subtermStepEitherRight])
            @@ var "val0"
            @@ var "r" $
          pair (Pairs.first $ var "rr") (Core.termEither $ right $ Pairs.second $ var "rr"))
        (var "e"),
      _Term_lambda>>: "l" ~>
        "rl" <~ var "recurse"
          @@ Lists.concat2 (var "path") (list [Paths.subtermStepLambdaBody])
          @@ var "val0"
          @@ (Core.lambdaBody $ var "l") $
        pair
          (Pairs.first $ var "rl")
          (Core.termLambda $ Core.lambda
            (Core.lambdaParameter $ var "l")
            (Core.lambdaDomain $ var "l")
            (Pairs.second $ var "rl")),
      _Term_let>>: "l" ~>
        "renv" <~ var "recurse"
          @@ Lists.concat2 (var "path") (list [Paths.subtermStepLetBody])
          @@ var "val0"
          @@ (Core.letBody $ var "l") $
        "rbindings" <~ Lists.foldl
          ("r" ~> "binding" ~>
            "rb" <~ var "forBindingWithAccessor" @@ (Pairs.first $ var "r") @@ var "binding" $
            pair (Pairs.first $ var "rb") (Lists.cons (Pairs.second $ var "rb") (Pairs.second $ var "r")))
          (pair (Pairs.first $ var "renv") (list ([] :: [TypedTerm Binding])))
          (Core.letBindings $ var "l") $
        pair
          (Pairs.first $ var "rbindings")
          (Core.termLet $ Core.let_ (Lists.reverse $ Pairs.second $ var "rbindings") (Pairs.second $ var "renv")),
      _Term_list>>: "els" ~>
        "idx" <~ int32 0 $
        "rr" <~ Lists.foldl
          ("r" ~> "el" ~>
            "r2" <~ var "recurse"
              @@ Lists.concat2 (var "path") (list [Paths.subtermStepListElement $ Pairs.first $ var "r"])
              @@ (Pairs.first $ Pairs.second $ var "r")
              @@ var "el" $
            pair
              (Math.add (Pairs.first $ var "r") (int32 1))
              (pair (Pairs.first $ var "r2") (Lists.cons (Pairs.second $ var "r2") (Pairs.second $ Pairs.second $ var "r"))))
          (pair (var "idx") (pair (var "val0") (list ([] :: [TypedTerm Term]))))
          (var "els") $
        pair (Pairs.first $ Pairs.second $ var "rr") (Core.termList $ Lists.reverse $ Pairs.second $ Pairs.second $ var "rr"),
      _Term_map>>: "m" ~>
        "idx" <~ int32 0 $
        "rr" <~ Lists.foldl
          ("r" ~> "kv" ~>
            "rk" <~ var "recurse"
              @@ Lists.concat2 (var "path") (list [Paths.subtermStepMapEntry $ Pairs.first $ var "r", Paths.subtermStepPairFirst])
              @@ (Pairs.first $ Pairs.second $ var "r")
              @@ (Pairs.first $ var "kv") $
            "rv" <~ var "recurse"
              @@ Lists.concat2 (var "path") (list [Paths.subtermStepMapEntry $ Pairs.first $ var "r", Paths.subtermStepPairSecond])
              @@ (Pairs.first $ var "rk")
              @@ (Pairs.second $ var "kv") $
            pair
              (Math.add (Pairs.first $ var "r") (int32 1))
              (pair
                (Pairs.first $ var "rv")
                (Lists.cons (pair (Pairs.second $ var "rk") (Pairs.second $ var "rv")) (Pairs.second $ Pairs.second $ var "r"))))
          (pair (var "idx") (pair (var "val0") (list ([] :: [TypedTerm (Term, Term)]))))
          (Maps.toList (var "m" :: TypedTerm (M.Map Term Term))) $
        pair (Pairs.first $ Pairs.second $ var "rr") (Core.termMap $ Maps.fromList $ Lists.reverse $ Pairs.second $ Pairs.second $ var "rr"),
      _Term_optional>>: "mt" ~> optCases (var "mt")
        (var "dflt")
        ("t" ~> var "forSingleWithAccessor"
          @@ var "recurse"
          @@ ("t1" ~> Core.termOptional $ just $ var "t1")
          @@ Paths.subtermStepOptionalGiven
          @@ var "val0"
          @@ var "t"),
      _Term_pair>>: "p" ~>
        "rf" <~ var "recurse"
          @@ Lists.concat2 (var "path") (list [Paths.subtermStepPairFirst])
          @@ var "val0"
          @@ (Pairs.first $ var "p") $
        "rs" <~ var "recurse"
          @@ Lists.concat2 (var "path") (list [Paths.subtermStepPairSecond])
          @@ (Pairs.first $ var "rf")
          @@ (Pairs.second $ var "p") $
        pair (Pairs.first $ var "rs") (Core.termPair $ pair (Pairs.second $ var "rf") (Pairs.second $ var "rs")),
      _Term_project>>: "p" ~> pair (var "val0") (Core.termProject $ var "p"),
      _Term_record>>: "r" ~>
        "rfields" <~ var "forManyWithAccessors"
          @@ var "recurse"
          @@ ("x" ~> var "x")
          @@ var "val0"
          @@ Lists.map
            ("f" ~> pair
              (Paths.subtermStepRecordField $ Core.fieldName $ var "f")
              (Core.fieldTerm $ var "f"))
            (Core.recordFields $ var "r") $
        pair
          (Pairs.first $ var "rfields")
          (Core.termRecord $ Core.record
            (Core.recordTypeName $ var "r")
            (Lists.map
              ("ft" ~> Core.field (Pairs.first $ var "ft") (Pairs.second $ var "ft"))
              (Lists.zip
                (Lists.map (reify Core.fieldName) (Core.recordFields $ var "r"))
                (Pairs.second $ var "rfields")))),
      _Term_set>>: "els" ~>
        "idx" <~ int32 0 $
        "rr" <~ Lists.foldl
          ("r" ~> "el" ~>
            "r2" <~ var "recurse"
              @@ Lists.concat2 (var "path") (list [Paths.subtermStepSetElement $ Pairs.first $ var "r"])
              @@ (Pairs.first $ Pairs.second $ var "r")
              @@ var "el" $
            pair
              (Math.add (Pairs.first $ var "r") (int32 1))
              (pair (Pairs.first $ var "r2") (Lists.cons (Pairs.second $ var "r2") (Pairs.second $ Pairs.second $ var "r"))))
          (pair (var "idx") (pair (var "val0") (list ([] :: [TypedTerm Term]))))
          (Sets.toList (var "els" :: TypedTerm (S.Set Term))) $
        pair (Pairs.first $ Pairs.second $ var "rr") (Core.termSet $ Sets.fromList $ Lists.reverse $ Pairs.second $ Pairs.second $ var "rr"),
      _Term_typeApplication>>: "ta" ~> var "forSingleWithAccessor"
        @@ var "recurse"
        @@ ("t" ~> Core.termTypeApplication $ Core.typeApplicationTerm (var "t") (Core.typeApplicationTermType $ var "ta"))
        @@ Paths.subtermStepTypeApplicationBody
        @@ var "val0"
        @@ (Core.typeApplicationTermBody $ var "ta"),
      _Term_typeLambda>>: "tl" ~> var "forSingleWithAccessor"
        @@ var "recurse"
        @@ ("t" ~> Core.termTypeLambda $ Core.typeLambda (Core.typeLambdaParameter $ var "tl") (var "t"))
        @@ Paths.subtermStepTypeLambdaBody
        @@ var "val0"
        @@ (Core.typeLambdaBody $ var "tl"),
      _Term_inject>>: "inj" ~> var "forSingleWithAccessor"
        @@ var "recurse"
        @@ ("t" ~> Core.termInject $ Core.injection
          (Core.injectionTypeName $ var "inj")
          (Core.field (Core.fieldName $ Core.injectionField $ var "inj") (var "t")))
        @@ (Paths.subtermStepInjectField $ Core.fieldName $ Core.injectionField $ var "inj")
        @@ var "val0"
        @@ (Core.fieldTerm $ Core.injectionField $ var "inj"),
      _Term_unwrap>>: "n" ~> pair (var "val0") (Core.termUnwrap $ var "n"),
      _Term_wrap>>: "wt" ~> var "forSingleWithAccessor"
        @@ var "recurse"
        @@ ("t" ~> Core.termWrap $ Core.wrappedTerm (Core.wrappedTermTypeName $ var "wt") (var "t"))
        @@ Paths.subtermStepWrapBody
        @@ var "val0"
        @@ (Core.wrappedTermBody $ var "wt")]) $
  "recurse" <~ var "f" @@ (var "fsub" @@ var "recurse") $
  var "recurse" @@ list ([] :: [TypedTerm SubtermStep]) @@ var "term0"

rewriteTerm :: TypedTermDefinition (((Term -> Term) -> Term -> Term) -> Term -> Term)
rewriteTerm = define "rewriteTerm" $
  doc "Rewrite a term with a custom transformation function. The function receives a recursive walker and the current term and decides whether to recurse, replace, or both." $
  "f" ~> "term0" ~>
  "fsub" <~ ("recurse" ~> "term" ~>
    "forField" <~ ("f" ~> Core.fieldWithTerm (var "f") (var "recurse" @@ (Core.fieldTerm $ var "f"))) $
    "forCaseAlternative" <~ ("a" ~> Core.caseAlternativeWithHandler (var "a") (var "recurse" @@ (Core.caseAlternativeHandler $ var "a"))) $
    "forLet" <~ ("lt" ~>
      "mapBinding" <~ ("b" ~> Core.binding
        (Core.bindingName $ var "b")
        (var "recurse" @@ (Core.bindingTerm $ var "b"))
        (Core.bindingTypeScheme $ var "b")) $
      Core.let_
        (Lists.map (var "mapBinding") (Core.letBindings $ var "lt"))
        (var "recurse" @@ (Core.letBody $ var "lt"))) $
    "forMap" <~ ("m" ~>
      "forPair" <~ ("p" ~> pair (var "recurse" @@ (Pairs.first $ var "p")) (var "recurse" @@ (Pairs.second $ var "p"))) $
      (Maps.fromList (Lists.map (var "forPair") (Maps.toList (var "m" :: TypedTerm (M.Map Term Term)))) :: TypedTerm (M.Map Term Term))) $
    match _Term (var "term") Nothing [
      _Term_annotated>>: "at" ~> Core.termAnnotated $ Core.annotatedTerm
        (var "recurse" @@ (Core.annotatedTermBody $ var "at"))
        (Core.annotatedTermAnnotation $ var "at"),
      _Term_application>>: "a" ~> Core.termApplication $ Core.application
        (var "recurse" @@ (Core.applicationFunction $ var "a"))
        (var "recurse" @@ (Core.applicationArgument $ var "a")),
      _Term_cases>>: "cs" ~> Core.termCases $ Core.caseStatement
        (Core.caseStatementTypeName $ var "cs")
        (Optionals.map (var "recurse") (Core.caseStatementDefault $ var "cs"))
        (Lists.map (var "forCaseAlternative") (Core.caseStatementCases $ var "cs")),
      _Term_either>>: "e" ~> Core.termEither $ Eithers.either
        ("l" ~> left $ var "recurse" @@ var "l")
        ("r" ~> right $ var "recurse" @@ var "r")
        (var "e"),
      _Term_lambda>>: "l" ~> Core.termLambda $ Core.lambda
        (Core.lambdaParameter $ var "l")
        (Core.lambdaDomain $ var "l")
        (var "recurse" @@ (Core.lambdaBody $ var "l")),
      _Term_let>>: "lt" ~> Core.termLet $ var "forLet" @@ var "lt",
      _Term_list>>: "els" ~> Core.termList $ Lists.map (var "recurse") (var "els"),
      _Term_literal>>: "v" ~> Core.termLiteral $ var "v",
      _Term_map>>: "m" ~> Core.termMap $ var "forMap" @@ var "m",
      _Term_optional>>: "m" ~> Core.termOptional $ Optionals.map (var "recurse") (var "m"),
      _Term_pair>>: "p" ~> Core.termPair $ pair
        (var "recurse" @@ (Pairs.first $ var "p"))
        (var "recurse" @@ (Pairs.second $ var "p")),
      _Term_project>>: "p" ~> Core.termProject $ var "p",
      _Term_record>>: "r" ~> Core.termRecord $ Core.record
        (Core.recordTypeName $ var "r")
        (Lists.map (var "forField") (Core.recordFields $ var "r")),
      _Term_set>>: "s" ~> Core.termSet $ Sets.fromList $ Lists.map (var "recurse") $ Sets.toList (var "s" :: TypedTerm (S.Set Term)),
      _Term_typeApplication>>: "tt" ~> Core.termTypeApplication $ Core.typeApplicationTerm
        (var "recurse" @@ (Core.typeApplicationTermBody $ var "tt"))
        (Core.typeApplicationTermType $ var "tt"),
      _Term_typeLambda>>: "ta" ~> Core.termTypeLambda $ Core.typeLambda
        (Core.typeLambdaParameter $ var "ta")
        (var "recurse" @@ (Core.typeLambdaBody $ var "ta")),
      _Term_inject>>: "i" ~> Core.termInject $ Core.injection
        (Core.injectionTypeName $ var "i")
        (var "forField" @@ (Core.injectionField $ var "i")),
      _Term_unit>>: constant Core.termUnit,
      _Term_unwrap>>: "n" ~> Core.termUnwrap $ var "n",
      _Term_variable>>: "v" ~> Core.termVariable $ var "v",
      _Term_wrap>>: "wt" ~> Core.termWrap $ Core.wrappedTerm
        (Core.wrappedTermTypeName $ var "wt")
        (var "recurse" @@ (Core.wrappedTermBody $ var "wt"))]) $
  "recurse" <~ var "f" @@ (var "fsub" @@ var "recurse") $
  var "recurse" @@ var "term0"

rewriteTermM :: TypedTermDefinition (((Term -> Prelude.Either e Term) -> Term -> Prelude.Either e Term) -> Term -> Prelude.Either e Term)
rewriteTermM = define "rewriteTermM" $
  doc "Either-based term rewriting with custom transformation function" $
  "f" ~> "term0" ~>
  "fsub" <~ ("recurse" ~> "term" ~>
    "forField" <~ ("field" ~>
      "t" <<~ var "recurse" @@ Core.fieldTerm (var "field") $
      right $ Core.fieldWithTerm (var "field") (var "t")) $
    "forCaseAlternative" <~ ("alt" ~>
      "t" <<~ var "recurse" @@ Core.caseAlternativeHandler (var "alt") $
      right $ Core.caseAlternativeWithHandler (var "alt") (var "t")) $
    "forPair" <~ ("kv" ~>
      "k" <<~ var "recurse" @@ (Pairs.first $ var "kv") $
      "v" <<~ var "recurse" @@ (Pairs.second $ var "kv") $
      right $ pair (var "k") (var "v")) $
    "mapBinding" <~ ("b" ~>
      "v" <<~ var "recurse" @@ (Core.bindingTerm $ var "b") $
      right $ Core.binding (Core.bindingName $ var "b") (var "v") (Core.bindingTypeScheme $ var "b")) $
    match _Term (var "term") Nothing [
      _Term_annotated>>: "at" ~>
        "ex" <<~ var "recurse" @@ Core.annotatedTermBody (var "at") $
        right $ Core.termAnnotated $ Core.annotatedTerm (var "ex") (Core.annotatedTermAnnotation $ var "at"),
      _Term_application>>: "app" ~>
        "lhs" <<~ var "recurse" @@ Core.applicationFunction (var "app") $
        "rhs" <<~ var "recurse" @@ Core.applicationArgument (var "app") $
        right $ Core.termApplication $ Core.application (var "lhs") (var "rhs"),
      _Term_cases>>: "cs" ~>
        "n" <~ Core.caseStatementTypeName (var "cs") $
        "def" <~ Core.caseStatementDefault (var "cs") $
        "csCases" <~ Core.caseStatementCases (var "cs") $
        "rdef" <<~ Optionals.match (var "def") (right nothing) ("t" ~> Eithers.map (reify just) $ var "recurse" @@ var "t") $
        Eithers.map
          ("rcases" ~> Core.termCases $
            Core.caseStatement (var "n") (var "rdef") (var "rcases"))
          (Eithers.mapList (var "forCaseAlternative") (var "csCases")),
      _Term_either>>: "e" ~>
        "re" <<~ Eithers.either
          ("l" ~> Eithers.map (reify left) $ var "recurse" @@ var "l")
          ("r" ~> Eithers.map (reify right) $ var "recurse" @@ var "r")
          (var "e") $
        right $ Core.termEither $ var "re",
      _Term_lambda>>: "l" ~>
        "v" <~ Core.lambdaParameter (var "l") $
        "d" <~ Core.lambdaDomain (var "l") $
        "body" <~ Core.lambdaBody (var "l") $
        "rbody" <<~ var "recurse" @@ var "body" $
        right $ Core.termLambda $ Core.lambda (var "v") (var "d") (var "rbody"),
      _Term_let>>: "lt" ~>
        "bindings" <~ Core.letBindings (var "lt") $
        "env" <~ Core.letBody (var "lt") $
        "rbindings" <<~ Eithers.mapList (var "mapBinding") (var "bindings") $
        "renv" <<~ var "recurse" @@ var "env" $
        right $ Core.termLet $ Core.let_ (var "rbindings") (var "renv"),
      _Term_list>>: "els" ~>
        "rels" <<~ Eithers.mapList (var "recurse") (var "els") $
        right $ Core.termList $ var "rels",
      _Term_literal>>: "v" ~> right $ Core.termLiteral $ var "v",
      _Term_map>>: "m" ~>
        "pairs" <<~ Eithers.mapList (var "forPair") (Maps.toList (var "m" :: TypedTerm (M.Map Term Term))) $
        right $ Core.termMap $ Maps.fromList $ var "pairs",
      _Term_optional>>: "m" ~>
        "rm" <<~ Eithers.mapOptional (var "recurse") (var "m") $
        right $ Core.termOptional $ var "rm",
      _Term_pair>>: "p" ~>
        "rf" <<~ var "recurse" @@ (Pairs.first $ var "p") $
        "rs" <<~ var "recurse" @@ (Pairs.second $ var "p") $
        right $ Core.termPair $ pair (var "rf") (var "rs"),
      _Term_project>>: "p" ~> right $ Core.termProject $ var "p",
      _Term_record>>: "r" ~>
        "n" <~ Core.recordTypeName (var "r") $
        "fields" <~ Core.recordFields (var "r") $
        Eithers.map
          ("rfields" ~> Core.termRecord $ Core.record (var "n") (var "rfields"))
          (Eithers.mapList (var "forField") (var "fields")),
      _Term_set>>: "s" ~>
        "rlist" <<~ Eithers.mapList (var "recurse") (Sets.toList (var "s" :: TypedTerm (S.Set Term))) $
        right $ Core.termSet $ Sets.fromList $ var "rlist",
      _Term_typeApplication>>: "tt" ~>
        "t" <<~ var "recurse" @@ Core.typeApplicationTermBody (var "tt") $
        right $ Core.termTypeApplication $ Core.typeApplicationTerm (var "t") (Core.typeApplicationTermType (var "tt")),
      _Term_typeLambda>>: "tl" ~>
        "v" <~ Core.typeLambdaParameter (var "tl") $
        "body" <~ Core.typeLambdaBody (var "tl") $
        "rbody" <<~ var "recurse" @@ var "body" $
        right $ Core.termTypeLambda $ Core.typeLambda (var "v") (var "rbody"),
      _Term_inject>>: "i" ~>
        "n" <~ Core.injectionTypeName (var "i") $
        "field" <~ Core.injectionField (var "i") $
        Eithers.map
          ("rfield" ~> Core.termInject $ Core.injection (var "n") (var "rfield"))
          (var "forField" @@ var "field"),
      _Term_unit>>: constant $ right $ Core.termUnit,
      _Term_unwrap>>: "n" ~> right $ Core.termUnwrap $ var "n",
      _Term_variable>>: "v" ~> right $ Core.termVariable $ var "v",
      _Term_wrap>>: "wt" ~>
        "name" <~ Core.wrappedTermTypeName (var "wt") $
        "t" <~ Core.wrappedTermBody (var "wt") $
        "rt" <<~ var "recurse" @@ var "t" $
        right $ Core.termWrap $ Core.wrappedTerm (var "name") (var "rt")]) $
  "recurse" <~ var "f" @@ (var "fsub" @@ var "recurse") $
  var "recurse" @@ var "term0"

rewriteTermWithContext :: TypedTermDefinition (((a -> Term -> Term) -> a -> Term -> Term) -> a -> Term -> Term)
rewriteTermWithContext = define "rewriteTermWithContext" $
  doc ("A variant of rewriteTerm which allows a context (e.g. a TypeContext)"
    <> " to be passed down to all subterms during rewriting") $
  "f" ~> "cx0" ~> "term0" ~>
  "forSubterms" <~ ("recurse0" ~> "cx" ~> "term" ~>
    "recurse" <~ var "recurse0" @@ var "cx" $
    "forField" <~ ("field" ~> Core.fieldWithTerm (var "field") (var "recurse" @@ (Core.fieldTerm $ var "field"))) $
    "forCaseAlternative" <~ ("alt" ~> Core.caseAlternativeWithHandler (var "alt") (var "recurse" @@ (Core.caseAlternativeHandler $ var "alt"))) $
    "forLet" <~ ("lt" ~>
      "mapBinding" <~ ("b" ~> Core.binding
        (Core.bindingName $ var "b")
        (var "recurse" @@ (Core.bindingTerm $ var "b"))
        (Core.bindingTypeScheme $ var "b")) $
      Core.let_
        (Lists.map (var "mapBinding") (Core.letBindings $ var "lt"))
        (var "recurse" @@ (Core.letBody $ var "lt"))) $
    "forMap" <~ ("m" ~>
      "forPair" <~ ("p" ~> pair (var "recurse" @@ (Pairs.first $ var "p")) (var "recurse" @@ (Pairs.second $ var "p"))) $
      (Maps.fromList (Lists.map (var "forPair") (Maps.toList (var "m" :: TypedTerm (M.Map Term Term)))) :: TypedTerm (M.Map Term Term))) $
    match _Term (var "term") Nothing [
      _Term_annotated>>: "at" ~> Core.termAnnotated $ Core.annotatedTerm
        (var "recurse" @@ (Core.annotatedTermBody $ var "at"))
        (Core.annotatedTermAnnotation $ var "at"),
      _Term_application>>: "a" ~> Core.termApplication $ Core.application
        (var "recurse" @@ (Core.applicationFunction $ var "a"))
        (var "recurse" @@ (Core.applicationArgument $ var "a")),
      _Term_cases>>: "cs" ~> Core.termCases $ Core.caseStatement
        (Core.caseStatementTypeName $ var "cs")
        (Optionals.map (var "recurse") (Core.caseStatementDefault $ var "cs"))
        (Lists.map (var "forCaseAlternative") (Core.caseStatementCases $ var "cs")),
      _Term_either>>: "e" ~> Core.termEither $ Eithers.either
        ("l" ~> left $ var "recurse" @@ var "l")
        ("r" ~> right $ var "recurse" @@ var "r")
        (var "e"),
      _Term_lambda>>: "l" ~> Core.termLambda $ Core.lambda
        (Core.lambdaParameter $ var "l")
        (Core.lambdaDomain $ var "l")
        (var "recurse" @@ (Core.lambdaBody $ var "l")),
      _Term_let>>: "lt" ~> Core.termLet $ var "forLet" @@ var "lt",
      _Term_list>>: "els" ~> Core.termList $ Lists.map (var "recurse") (var "els"),
      _Term_literal>>: "v" ~> Core.termLiteral $ var "v",
      _Term_map>>: "m" ~> Core.termMap $ var "forMap" @@ var "m",
      _Term_optional>>: "m" ~> Core.termOptional $ Optionals.map (var "recurse") (var "m"),
      _Term_pair>>: "p" ~> Core.termPair $ pair
        (var "recurse" @@ (Pairs.first $ var "p"))
        (var "recurse" @@ (Pairs.second $ var "p")),
      _Term_project>>: "p" ~> Core.termProject $ var "p",
      _Term_record>>: "r" ~> Core.termRecord $ Core.record
        (Core.recordTypeName $ var "r")
        (Lists.map (var "forField") (Core.recordFields $ var "r")),
      _Term_set>>: "s" ~> Core.termSet $ Sets.fromList $ Lists.map (var "recurse") $ Sets.toList (var "s" :: TypedTerm (S.Set Term)),
      _Term_typeApplication>>: "tt" ~> Core.termTypeApplication $ Core.typeApplicationTerm
        (var "recurse" @@ (Core.typeApplicationTermBody $ var "tt"))
        (Core.typeApplicationTermType $ var "tt"),
      _Term_typeLambda>>: "ta" ~> Core.termTypeLambda $ Core.typeLambda
        (Core.typeLambdaParameter $ var "ta")
        (var "recurse" @@ (Core.typeLambdaBody $ var "ta")),
      _Term_inject>>: "i" ~> Core.termInject $ Core.injection
        (Core.injectionTypeName $ var "i")
        (var "forField" @@ (Core.injectionField $ var "i")),
      _Term_unit>>: constant Core.termUnit,
      _Term_unwrap>>: "n" ~> Core.termUnwrap $ var "n",
      _Term_variable>>: "v" ~> Core.termVariable $ var "v",
      _Term_wrap>>: "wt" ~> Core.termWrap $ Core.wrappedTerm
        (Core.wrappedTermTypeName $ var "wt")
        (var "recurse" @@ (Core.wrappedTermBody $ var "wt"))]) $
  "rewrite" <~ ("cx" ~> "term" ~> var "f" @@ (var "forSubterms" @@ var "rewrite") @@ var "cx" @@ var "term") $
  var "rewrite" @@ var "cx0" @@ var "term0"

rewriteTermWithContextM :: TypedTermDefinition (((a -> Term -> Prelude.Either e Term) -> a -> Term -> Prelude.Either e Term) -> a -> Term -> Prelude.Either e Term)
rewriteTermWithContextM = define "rewriteTermWithContextM" $
  doc ("Either-based variant of rewriteTermWithContextM which allows a context (e.g. a TypeContext)"
    <> " to be passed down to all subterms during rewriting") $
  "f" ~> "cx0" ~> "term0" ~>
  "forSubterms" <~ ("recurse0" ~> "cx" ~> "term" ~>
    "recurse" <~ var "recurse0" @@ var "cx" $
    "forField" <~ ("field" ~>
      "t" <<~ var "recurse" @@ Core.fieldTerm (var "field") $
      right $ Core.fieldWithTerm (var "field") (var "t")) $
    "forCaseAlternative" <~ ("alt" ~>
      "t" <<~ var "recurse" @@ Core.caseAlternativeHandler (var "alt") $
      right $ Core.caseAlternativeWithHandler (var "alt") (var "t")) $
    "forPair" <~ ("kv" ~>
      "k" <<~ var "recurse" @@ (Pairs.first $ var "kv") $
      "v" <<~ var "recurse" @@ (Pairs.second $ var "kv") $
      right $ pair (var "k") (var "v")) $
    "mapBinding" <~ ("b" ~>
      "v" <<~ var "recurse" @@ (Core.bindingTerm $ var "b") $
      right $ Core.binding (Core.bindingName $ var "b") (var "v") (Core.bindingTypeScheme $ var "b")) $
    match _Term (var "term") Nothing [
      _Term_annotated>>: "at" ~>
        "ex" <<~ var "recurse" @@ Core.annotatedTermBody (var "at") $
        right $ Core.termAnnotated $ Core.annotatedTerm (var "ex") (Core.annotatedTermAnnotation $ var "at"),
      _Term_application>>: "app" ~>
        "lhs" <<~ var "recurse" @@ Core.applicationFunction (var "app") $
        "rhs" <<~ var "recurse" @@ Core.applicationArgument (var "app") $
        right $ Core.termApplication $ Core.application (var "lhs") (var "rhs"),
      _Term_cases>>: "cs" ~>
        "n" <~ Core.caseStatementTypeName (var "cs") $
        "def" <~ Core.caseStatementDefault (var "cs") $
        "csCases" <~ Core.caseStatementCases (var "cs") $
        "rdef" <<~ Optionals.match (var "def") (right nothing) ("t" ~> Eithers.map (reify just) $ var "recurse" @@ var "t") $
        Eithers.map
          ("rcases" ~> Core.termCases $
            Core.caseStatement (var "n") (var "rdef") (var "rcases"))
          (Eithers.mapList (var "forCaseAlternative") (var "csCases")),
      _Term_either>>: "e" ~>
        "re" <<~ Eithers.either
          ("l" ~> Eithers.map (reify left) $ var "recurse" @@ var "l")
          ("r" ~> Eithers.map (reify right) $ var "recurse" @@ var "r")
          (var "e") $
        right $ Core.termEither $ var "re",
      _Term_lambda>>: "l" ~>
        "v" <~ Core.lambdaParameter (var "l") $
        "d" <~ Core.lambdaDomain (var "l") $
        "body" <~ Core.lambdaBody (var "l") $
        "rbody" <<~ var "recurse" @@ var "body" $
        right $ Core.termLambda $ Core.lambda (var "v") (var "d") (var "rbody"),
      _Term_let>>: "lt" ~>
        "bindings" <~ Core.letBindings (var "lt") $
        "body" <~ Core.letBody (var "lt") $
        "rbindings" <<~ Eithers.mapList (var "mapBinding") (var "bindings") $
        "rbody" <<~ var "recurse" @@ var "body" $
        right $ Core.termLet $ Core.let_ (var "rbindings") (var "rbody"),
      _Term_list>>: "els" ~>
        "rels" <<~ Eithers.mapList (var "recurse") (var "els") $
        right $ Core.termList $ var "rels",
      _Term_literal>>: "v" ~> right $ Core.termLiteral $ var "v",
      _Term_map>>: "m" ~>
        "pairs" <<~ Eithers.mapList (var "forPair") (Maps.toList (var "m" :: TypedTerm (M.Map Term Term))) $
        right $ Core.termMap $ Maps.fromList $ var "pairs",
      _Term_optional>>: "m" ~>
        "rm" <<~ Eithers.mapOptional (var "recurse") (var "m") $
        right $ Core.termOptional $ var "rm",
      _Term_pair>>: "p" ~>
        "rfirst" <<~ var "recurse" @@ Pairs.first (var "p") $
        "rsecond" <<~ var "recurse" @@ Pairs.second (var "p") $
        right $ Core.termPair $ pair (var "rfirst") (var "rsecond"),
      _Term_project>>: "p" ~> right $ Core.termProject $ var "p",
      _Term_record>>: "r" ~>
        "n" <~ Core.recordTypeName (var "r") $
        "fields" <~ Core.recordFields (var "r") $
        Eithers.map
          ("rfields" ~> Core.termRecord $ Core.record (var "n") (var "rfields"))
          (Eithers.mapList (var "forField") (var "fields")),
      _Term_set>>: "s" ~>
        "rlist" <<~ Eithers.mapList (var "recurse") (Sets.toList (var "s" :: TypedTerm (S.Set Term))) $
        right $ Core.termSet $ Sets.fromList $ var "rlist",
      _Term_typeApplication>>: "tt" ~>
        "t" <<~ var "recurse" @@ Core.typeApplicationTermBody (var "tt") $
        right $ Core.termTypeApplication $ Core.typeApplicationTerm (var "t") (Core.typeApplicationTermType (var "tt")),
      _Term_typeLambda>>: "tl" ~>
        "v" <~ Core.typeLambdaParameter (var "tl") $
        "body" <~ Core.typeLambdaBody (var "tl") $
        "rbody" <<~ var "recurse" @@ var "body" $
        right $ Core.termTypeLambda $ Core.typeLambda (var "v") (var "rbody"),
      _Term_inject>>: "i" ~>
        "n" <~ Core.injectionTypeName (var "i") $
        "field" <~ Core.injectionField (var "i") $
        Eithers.map
          ("rfield" ~> Core.termInject $ Core.injection (var "n") (var "rfield"))
          (var "forField" @@ var "field"),
      _Term_unit>>: constant $ right Core.termUnit,
      _Term_unwrap>>: "n" ~> right $ Core.termUnwrap $ var "n",
      _Term_variable>>: "v" ~> right $ Core.termVariable $ var "v",
      _Term_wrap>>: "wt" ~>
        "name" <~ Core.wrappedTermTypeName (var "wt") $
        "t" <~ Core.wrappedTermBody (var "wt") $
        "rt" <<~ var "recurse" @@ var "t" $
        right $ Core.termWrap $ Core.wrappedTerm (var "name") (var "rt")]) $

  "rewrite" <~ ("cx" ~> "term" ~> var "f" @@ (var "forSubterms" @@ var "rewrite") @@ var "cx" @@ var "term") $
  var "rewrite" @@ var "cx0" @@ var "term0"

rewriteTermWithGraph :: TypedTermDefinition (((Term -> Term) -> Graph -> Term -> Term) -> Graph -> Term -> Term)
rewriteTermWithGraph = define "rewriteTermWithGraph" $
  doc "Rewrite a term with the help of a Graph which is updated as we descend into subterms" $
  "f" ~> "cx0" ~> "term0" ~>
  "f2" <~ ("recurse" ~> "cx" ~> "term" ~>
    "recurse1" <~ ("term" ~> var "recurse" @@ var "cx" @@ var "term") $
    match _Term (var "term") (Just $ var "f" @@ var "recurse1" @@ var "cx" @@ var "term") [
      _Term_lambda>>: "l" ~>
        "cx1" <~ Scoping.extendGraphForLambda @@ var "cx" @@ var "l" $
        "recurse2" <~ ("term" ~> var "recurse" @@ var "cx1" @@ var "term") $
        var "f" @@ var "recurse2" @@ var "cx1" @@ var "term",
      _Term_let>>: "l" ~>
        "cx1" <~ Scoping.extendGraphForLet @@ constant (constant nothing) @@ var "cx" @@ var "l" $
        "recurse2" <~ ("term" ~> var "recurse" @@ var "cx1" @@ var "term") $
        var "f" @@ var "recurse2" @@ var "cx1" @@ var "term",
      _Term_typeLambda>>: "tl" ~>
        "cx1" <~ Scoping.extendGraphForTypeLambda @@ var "cx" @@ var "tl" $
        "recurse2" <~ ("term" ~> var "recurse" @@ var "cx1" @@ var "term") $
        var "f" @@ var "recurse2" @@ var "cx1" @@ var "term"]) $
  "rewrite" <~ ("cx" ~> "term" ~> var "f2" @@ (var "rewrite") @@ var "cx" @@ var "term") $
  var "rewrite" @@ var "cx0" @@ var "term0"

rewriteType :: TypedTermDefinition (((Type -> Type) -> Type -> Type) -> Type -> Type)
rewriteType = define "rewriteType" $
  doc "Rewrite a type with a custom transformation function. The function receives a recursive walker and the current type and decides whether to recurse, replace, or both." $
  "f" ~> "typ0" ~>
  "fsub" <~ ("recurse" ~> "typ" ~>
    "forField" <~ ("field" ~> Core.fieldTypeWithType (var "field") (var "recurse" @@ (Core.fieldTypeType $ var "field"))) $
    match _Type (var "typ") Nothing [
      _Type_annotated>>: "at" ~> Core.typeAnnotated $ Core.annotatedType
        (var "recurse" @@ (Core.annotatedTypeBody $ var "at"))
        (Core.annotatedTypeAnnotation $ var "at"),
      _Type_application>>: "app" ~> Core.typeApplication $ Core.applicationType
        (var "recurse" @@ (Core.applicationTypeFunction $ var "app"))
        (var "recurse" @@ (Core.applicationTypeArgument $ var "app")),
      _Type_effect>>: "t" ~> Core.typeEffect $ var "recurse" @@ var "t",
      _Type_either>>: "et" ~> Core.typeEither $ Core.eitherType
        (var "recurse" @@ (Core.eitherTypeLeft $ var "et"))
        (var "recurse" @@ (Core.eitherTypeRight $ var "et")),
      _Type_pair>>: "pt" ~> Core.typePair $ Core.pairType
        (var "recurse" @@ (Core.pairTypeFirst $ var "pt"))
        (var "recurse" @@ (Core.pairTypeSecond $ var "pt")),
      _Type_function>>: "fun" ~> Core.typeFunction $ Core.functionType
        (var "recurse" @@ (Core.functionTypeDomain $ var "fun"))
        (var "recurse" @@ (Core.functionTypeCodomain $ var "fun")),
      _Type_forall>>: "lt" ~> Core.typeForall $ Core.forallType
        (Core.forallTypeParameter $ var "lt")
        (var "recurse" @@ (Core.forallTypeBody $ var "lt")),
      _Type_list>>: "t" ~> Core.typeList $ var "recurse" @@ var "t",
      _Type_literal>>: "lt" ~> Core.typeLiteral $ var "lt",
      _Type_map>>: "mt" ~> Core.typeMap $ Core.mapType
        (var "recurse" @@ (Core.mapTypeKeys $ var "mt"))
        (var "recurse" @@ (Core.mapTypeValues $ var "mt")),
      _Type_optional>>: "t" ~> Core.typeOptional $ var "recurse" @@ var "t",
      _Type_record>>: "rt" ~> Core.typeRecord $
        Lists.map (var "forField") (var "rt"),
      _Type_set>>: "t" ~> Core.typeSet $ var "recurse" @@ var "t",
      _Type_union>>: "rt" ~> Core.typeUnion $
        Lists.map (var "forField") (var "rt"),
      _Type_unit>>: constant Core.typeUnit,
      _Type_variable>>: "v" ~> Core.typeVariable $ var "v",
      _Type_void>>: constant Core.typeVoid,
      _Type_wrap>>: "wt" ~> Core.typeWrap $
        var "recurse" @@ var "wt"]) $
  "recurse" <~ var "f" @@ (var "fsub" @@ var "recurse") $
  var "recurse" @@ var "typ0"

rewriteTypeM :: TypedTermDefinition (((Type -> Prelude.Either e Type) -> Type -> Prelude.Either e Type) -> Type -> Prelude.Either e Type)
rewriteTypeM = define "rewriteTypeM" $
  doc "Either-based type rewriting" $
  "f" ~> "typ0" ~>
  "fsub" <~ ("recurse" ~> "typ" ~> match _Type (var "typ") Nothing [
    _Type_annotated>>: "at" ~>
      "t" <<~ var "recurse" @@ (Core.annotatedTypeBody $ var "at") $
      right $ Core.typeAnnotated $ Core.annotatedType (var "t") (Core.annotatedTypeAnnotation $ var "at"),
    _Type_application>>: "at" ~>
      "lhs" <<~ var "recurse" @@ (Core.applicationTypeFunction $ var "at") $
      "rhs" <<~ var "recurse" @@ (Core.applicationTypeArgument $ var "at") $
      right $ Core.typeApplication $ Core.applicationType (var "lhs") (var "rhs"),
    _Type_effect>>: "t" ~>
      "rt" <<~ var "recurse" @@ var "t" $
      right $ Core.typeEffect $ var "rt",
    _Type_either>>: "et" ~>
      "left" <<~ var "recurse" @@ (Core.eitherTypeLeft $ var "et") $
      "right" <<~ var "recurse" @@ (Core.eitherTypeRight $ var "et") $
      right $ Core.typeEither $ Core.eitherType (var "left") (var "right"),
    _Type_pair>>: "pt" ~>
      "pairFirst" <<~ var "recurse" @@ (Core.pairTypeFirst $ var "pt") $
      "pairSecond" <<~ var "recurse" @@ (Core.pairTypeSecond $ var "pt") $
      right $ Core.typePair $ Core.pairType (var "pairFirst") (var "pairSecond"),
    _Type_function>>: "ft" ~>
      "dom" <<~ var "recurse" @@ (Core.functionTypeDomain $ var "ft") $
      "cod" <<~ var "recurse" @@ (Core.functionTypeCodomain $ var "ft") $
      right $ Core.typeFunction $ Core.functionType (var "dom") (var "cod"),
    _Type_forall>>: "ft" ~>
      "b" <<~ var "recurse" @@ (Core.forallTypeBody $ var "ft") $
      right $ Core.typeForall $ Core.forallType (Core.forallTypeParameter $ var "ft") (var "b"),
    _Type_list>>: "t" ~>
      "rt" <<~ var "recurse" @@ var "t" $
      right $ Core.typeList $ var "rt",
    _Type_literal>>: "lt" ~> right $ Core.typeLiteral $ var "lt",
    _Type_map>>: "mt" ~>
      "kt" <<~ var "recurse" @@ (Core.mapTypeKeys $ var "mt") $
      "vt" <<~ var "recurse" @@ (Core.mapTypeValues $ var "mt") $
      right $ Core.typeMap $ Core.mapType (var "kt") (var "vt"),
    _Type_optional>>: "t" ~>
      "rt" <<~ var "recurse" @@ var "t" $
      right $ Core.typeOptional $ var "rt",
    _Type_record>>: "rt" ~>
      "forField" <~ ("f" ~>
        "t" <<~ var "recurse" @@ (Core.fieldTypeType $ var "f") $
        right $ Core.fieldTypeWithType (var "f") (var "t")) $
      "rfields" <<~ Eithers.mapList (var "forField") (var "rt") $
      right $ Core.typeRecord $ var "rfields",
    _Type_set>>: "t" ~>
      "rt" <<~ var "recurse" @@ var "t" $
      right $ Core.typeSet $ var "rt",
    _Type_union>>: "rt" ~>
      "forField" <~ ("f" ~>
        "t" <<~ var "recurse" @@ (Core.fieldTypeType $ var "f") $
        right $ Core.fieldTypeWithType (var "f") (var "t")) $
      "rfields" <<~ Eithers.mapList (var "forField") (var "rt") $
      right $ Core.typeUnion $ var "rfields",
    _Type_unit>>: constant $ right $ Core.typeUnit,
    _Type_variable>>: "v" ~> right $ Core.typeVariable $ var "v",
    _Type_void>>: constant $ right $ Core.typeVoid,
    _Type_wrap>>: "wt" ~>
      "t" <<~ var "recurse" @@ var "wt" $
      right $ Core.typeWrap $ var "t"]) $
  "recurse" <~ var "f" @@ (var "fsub" @@ var "recurse") $
  var "recurse" @@ var "typ0"

subterms :: TypedTermDefinition (Term -> [Term])
subterms = define "subterms" $
  doc "Find the children of a given term" $
  "t0" ~> match _Term (var "t0") Nothing [
    _Term_annotated>>: "at" ~> list [Core.annotatedTermBody $ var "at"],
    _Term_application>>: "p" ~> list [
      Core.applicationFunction $ var "p",
      Core.applicationArgument $ var "p"],
    _Term_cases>>: "cs" ~> Lists.concat2
      (Optionals.match (Core.caseStatementDefault $ var "cs") (list ([] :: [TypedTerm Term])) ("t" ~> list [var "t"]))
      (Lists.map (reify Core.caseAlternativeHandler) (Core.caseStatementCases $ var "cs")),
    _Term_either>>: "e" ~> Eithers.either
      ("l" ~> list [var "l"])
      ("r" ~> list [var "r"])
      (var "e"),
    _Term_lambda>>: "l" ~> list [Core.lambdaBody $ var "l"],
    _Term_let>>: "lt" ~> Lists.cons
      (Core.letBody $ var "lt")
      (Lists.map (reify Core.bindingTerm) (Core.letBindings $ var "lt")),
    _Term_list>>: "l" ~> var "l",
    _Term_literal>>: constant $ list ([] :: [TypedTerm Term]),
    _Term_map>>: "m" ~> Lists.concat $ Lists.map
      ("p" ~> list [Pairs.first $ var "p", Pairs.second $ var "p"])
      (Maps.toList (var "m" :: TypedTerm (M.Map Term Term))),
    _Term_optional>>: "m" ~> Optionals.match (var "m") (list ([] :: [TypedTerm Term])) ("t" ~> list [var "t"]),
    _Term_pair>>: "p" ~> list [Pairs.first $ var "p", Pairs.second $ var "p"],
    _Term_project>>: constant $ list ([] :: [TypedTerm Term]),
    _Term_record>>: "rt" ~> Lists.map (reify Core.fieldTerm) (Core.recordFields $ var "rt"),
    _Term_set>>: "l" ~> Sets.toList (var "l" :: TypedTerm (S.Set Term)),
    _Term_typeApplication>>: "ta" ~> list [Core.typeApplicationTermBody $ var "ta"],
    _Term_typeLambda>>: "ta" ~> list [Core.typeLambdaBody $ var "ta"],
    _Term_inject>>: "ut" ~> list [Core.fieldTerm $ (Core.injectionField $ var "ut")],
    _Term_unit>>: constant $ list ([] :: [TypedTerm Term]),
    _Term_unwrap>>: constant $ list ([] :: [TypedTerm Term]),
    _Term_variable>>: constant $ list ([] :: [TypedTerm Term]),
    _Term_wrap>>: "n" ~> list [Core.wrappedTermBody $ var "n"]]

subtermsWithSteps :: TypedTermDefinition (Term -> [(SubtermStep, Term)])
subtermsWithSteps = define "subtermsWithSteps" $
  doc "Find the children of a given term" $
  "t0" ~> match _Term (var "t0") Nothing [
    _Term_annotated>>: "at" ~> single Paths.subtermStepAnnotatedBody $ Core.annotatedTermBody $ var "at",
    _Term_application>>: "p" ~> list [
      result Paths.subtermStepApplicationFunction $ Core.applicationFunction $ var "p",
      result Paths.subtermStepApplicationArgument $ Core.applicationArgument $ var "p"],
    _Term_cases>>: "cs" ~> Lists.concat2
      (Optionals.match (Core.caseStatementDefault $ var "cs") none ("t" ~> single Paths.subtermStepCasesDefault $ var "t"))
      (Lists.map
        ("f" ~> result (Paths.subtermStepCasesCase $ Core.caseAlternativeName $ var "f") $ Core.caseAlternativeHandler $ var "f")
        (Core.caseStatementCases $ var "cs")),
    _Term_either>>: "e" ~> Eithers.either
      ("l" ~> single Paths.subtermStepEitherLeft $ var "l")
      ("r" ~> single Paths.subtermStepEitherRight $ var "r")
      (var "e"),
    _Term_lambda>>: "l" ~> single Paths.subtermStepLambdaBody $ Core.lambdaBody $ var "l",
    _Term_let>>: "lt" ~> Lists.cons
      (result Paths.subtermStepLetBody $ Core.letBody $ var "lt")
      (Lists.map
        ("b" ~> result (Paths.subtermStepLetBinding $ Core.bindingName $ var "b") $ Core.bindingTerm $ var "b")
        (Core.letBindings $ var "lt")),
    _Term_list>>: "l" ~> indexed Paths.subtermStepListElement $ var "l",
    _Term_literal>>: constant none,
    -- Each entry is reached by a single mapEntry step, as a constructed pair (k, v); its key and value
    -- are then children of that pair via pairFirst/pairSecond.
    _Term_map>>: "m" ~> Lists.map
      ("ip" ~> result (Paths.subtermStepMapEntry $ Pairs.first $ var "ip")
        (Core.termPair $ pair (Pairs.first $ Pairs.second $ var "ip") (Pairs.second $ Pairs.second $ var "ip")))
      (withIndices $ Maps.toList (var "m" :: TypedTerm (M.Map Term Term))),
    _Term_optional>>: "m" ~> Optionals.match (var "m") none ("t" ~> single Paths.subtermStepOptionalGiven $ var "t"),
    _Term_pair>>: "p" ~> list [
      result Paths.subtermStepPairFirst $ Pairs.first $ var "p",
      result Paths.subtermStepPairSecond $ Pairs.second $ var "p"],
    _Term_project>>: constant none,
    _Term_record>>: "rt" ~> Lists.map
      ("f" ~> result (Paths.subtermStepRecordField $ Core.fieldName $ var "f") $ Core.fieldTerm $ var "f")
      (Core.recordFields $ var "rt"),
    _Term_set>>: "s" ~> indexed Paths.subtermStepSetElement $ Sets.toList (var "s" :: TypedTerm (S.Set Term)),
    _Term_typeApplication>>: "ta" ~>
      single Paths.subtermStepTypeApplicationBody $
      Core.typeApplicationTermBody $ var "ta",
    _Term_typeLambda>>: "ta" ~>
      single Paths.subtermStepTypeLambdaBody $
      Core.typeLambdaBody $ var "ta",
    _Term_inject>>: "ut" ~>
      single (Paths.subtermStepInjectField $ Core.fieldName $ Core.injectionField $ var "ut") $
      Core.fieldTerm $ (Core.injectionField $ var "ut"),
    _Term_unit>>: constant none,
    _Term_unwrap>>: constant none,
    _Term_variable>>: constant none,
    _Term_wrap>>: "n" ~> single Paths.subtermStepWrapBody $ Core.wrappedTermBody $ var "n"]
  where
    none = list ([] :: [TypedTerm (SubtermStep, Term)])
    single step term = list [result step term]
    result step term = pair step term
    -- Pair each element with its zero-based position, e.g. [a, b] ~> [(0, a), (1, b)]
    withIndices els = Lists.reverse $ Pairs.second $ Lists.foldl
      ("r" ~> "el" ~>
        "idx" <~ Pairs.first (var "r") $
        pair (Math.add (var "idx") (int32 1)) (Lists.cons (pair (var "idx") (var "el")) (Pairs.second $ var "r")))
      (pair (int32 0) (list ([] :: [TypedTerm (I.Int32, Term)])))
      els
    indexed step els = Lists.map ("ip" ~> result (step $ Pairs.first $ var "ip") (Pairs.second $ var "ip")) (withIndices els)

subtypes :: TypedTermDefinition (Type -> [Type])
subtypes = define "subtypes" $
  doc "Find the children of a given type expression" $
  "typ" ~> match _Type (var "typ") Nothing [
    _Type_annotated>>: "at" ~> list [Core.annotatedTypeBody $ var "at"],
    _Type_application>>: "at" ~> list [
      Core.applicationTypeFunction $ var "at",
      Core.applicationTypeArgument $ var "at"],
    _Type_effect>>: "et" ~> list [var "et"],
    _Type_either>>: "et" ~> list [
      Core.eitherTypeLeft $ var "et",
      Core.eitherTypeRight $ var "et"],
    _Type_pair>>: "pt" ~> list [
      Core.pairTypeFirst $ var "pt",
      Core.pairTypeSecond $ var "pt"],
    _Type_function>>: "ft" ~> list [
      Core.functionTypeDomain $ var "ft",
      Core.functionTypeCodomain $ var "ft"],
    _Type_forall>>: "lt" ~> list [Core.forallTypeBody $ var "lt"],
    _Type_list>>: "lt" ~> list [var "lt"],
    _Type_literal>>: constant $ list ([] :: [TypedTerm Type]),
    _Type_map>>: "mt" ~> list [
      Core.mapTypeKeys $ var "mt",
      Core.mapTypeValues $ var "mt"],
    _Type_optional>>: "ot" ~> list [var "ot"],
    _Type_record>>: "rt" ~> Lists.map (reify Core.fieldTypeType) (var "rt"),
    _Type_set>>: "st" ~> list [var "st"],
    _Type_union>>: "rt" ~> Lists.map (reify Core.fieldTypeType) (var "rt"),
    _Type_unit>>: constant $ list ([] :: [TypedTerm Type]),
    _Type_variable>>: constant $ list ([] :: [TypedTerm Type]),
    _Type_void>>: constant $ list ([] :: [TypedTerm Type]),
    _Type_wrap>>: "nt" ~> list [var "nt"]]

subtypesWithSteps :: TypedTermDefinition (Type -> [(SubtypeStep, Type)])
subtypesWithSteps = define "subtypesWithSteps" $
  doc "Find the children of a given type expression, each paired with the step by which it is reached" $
  "typ" ~> match _Type (var "typ") Nothing [
    _Type_annotated>>: "at" ~> single Paths.subtypeStepAnnotatedBody $ Core.annotatedTypeBody $ var "at",
    _Type_application>>: "at" ~> list [
      result Paths.subtypeStepApplicationFunction $ Core.applicationTypeFunction $ var "at",
      result Paths.subtypeStepApplicationArgument $ Core.applicationTypeArgument $ var "at"],
    _Type_effect>>: "et" ~> single Paths.subtypeStepEffectValue $ var "et",
    _Type_either>>: "et" ~> list [
      result Paths.subtypeStepEitherLeft $ Core.eitherTypeLeft $ var "et",
      result Paths.subtypeStepEitherRight $ Core.eitherTypeRight $ var "et"],
    _Type_forall>>: "lt" ~> single Paths.subtypeStepForallBody $ Core.forallTypeBody $ var "lt",
    _Type_function>>: "ft" ~> list [
      result Paths.subtypeStepFunctionDomain $ Core.functionTypeDomain $ var "ft",
      result Paths.subtypeStepFunctionCodomain $ Core.functionTypeCodomain $ var "ft"],
    _Type_list>>: "lt" ~> single Paths.subtypeStepListElement $ var "lt",
    _Type_literal>>: constant none,
    _Type_map>>: "mt" ~> list [
      result Paths.subtypeStepMapKeys $ Core.mapTypeKeys $ var "mt",
      result Paths.subtypeStepMapValues $ Core.mapTypeValues $ var "mt"],
    _Type_optional>>: "ot" ~> single Paths.subtypeStepOptionalElement $ var "ot",
    _Type_pair>>: "pt" ~> list [
      result Paths.subtypeStepPairFirst $ Core.pairTypeFirst $ var "pt",
      result Paths.subtypeStepPairSecond $ Core.pairTypeSecond $ var "pt"],
    _Type_record>>: "rt" ~> Lists.map
      ("f" ~> result (Paths.subtypeStepRecordField $ Core.fieldTypeName $ var "f") $ Core.fieldTypeType $ var "f")
      (var "rt"),
    _Type_set>>: "st" ~> single Paths.subtypeStepSetElement $ var "st",
    _Type_union>>: "rt" ~> Lists.map
      ("f" ~> result (Paths.subtypeStepUnionField $ Core.fieldTypeName $ var "f") $ Core.fieldTypeType $ var "f")
      (var "rt"),
    _Type_unit>>: constant none,
    _Type_variable>>: constant none,
    _Type_void>>: constant none,
    _Type_wrap>>: "nt" ~> single Paths.subtypeStepWrapBody $ var "nt"]
  where
    none = list ([] :: [TypedTerm (SubtypeStep, Type)])
    single step ty = list [result step ty]
    result step ty = pair step ty

wrapTermToRecord :: TypedTermDefinition (Name -> Term -> Term)
wrapTermToRecord = define "wrapTermToRecord" $
  doc ("Convert a wrapped (newtype) term to an equivalent single-field record term,"
    <> " for target languages without a newtype concept") $
  "tname" ~> "body" ~> Core.termRecord $ Core.record (var "tname") (list [
    Core.field (Core.name $ asTerm Constants.fieldNameValue) (var "body")])

wrapTypeToRecord :: TypedTermDefinition (Type -> Type)
wrapTypeToRecord = define "wrapTypeToRecord" $
  doc ("Convert a wrapped (newtype) type to an equivalent single-field record type,"
    <> " for target languages without a newtype concept") $
  "t" ~> Core.typeRecord $ list [
    Core.fieldType (Core.name $ asTerm Constants.fieldNameValue) (var "t")]
