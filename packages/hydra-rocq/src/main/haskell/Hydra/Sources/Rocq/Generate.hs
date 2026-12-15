{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Rocq code generation driver: per-module pipeline, sentence producers,
-- and cross-module pre-passes. This is the DSL port of the previously
-- hand-written `Hydra.Rocq.Generate` in `heads/haskell/`. Anything that
-- needs IO (writing files, creating directories) stays in `heads/`.

module Hydra.Sources.Rocq.Generate where

import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Overlay.Haskell.AsTerm (asTerm)
import Hydra.Core.Overlay.Haskell.Libraries
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                   as Phantoms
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
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core                       as Core
import qualified Hydra.Rocq.Dsl.Syntax                      as CSyntax
import qualified Hydra.Core.Dsl.Packaging                       as Packaging
import qualified Hydra.Sources.Kernel.Terms.Formatting     as Formatting
import qualified Hydra.Sources.Kernel.Terms.Scoping         as Scoping
import qualified Hydra.Sources.Rocq.Syntax                  as RocqSyntax
import qualified Hydra.Sources.Rocq.Coder                   as RocqCoderSource
import qualified Hydra.Sources.Rocq.Environment             as RocqEnvironmentSource
import qualified Hydra.Sources.Rocq.Language                as RocqLanguage
import qualified Hydra.Sources.Rocq.Serde                   as RocqSerdeSource
import qualified Hydra.Sources.Rocq.Utils                   as RocqUtils
import qualified Hydra.Sources.Kernel.Terms.Serialization  as Serialization
import           Prelude hiding ((++))
import qualified Data.Int                                  as I
import qualified Data.Map                                  as M
import qualified Data.Set                                  as S

import Hydra.Core.Ast
import qualified Hydra.Rocq.Syntax as C
import qualified Hydra.Rocq.Environment as CE


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.rocq.generate"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> [
              Formatting.ns, ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists",
              ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps",
              ModuleName "hydra.core.lib.math", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.ordering",
              ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.lib.strings",
              ModuleName "hydra.core.model", ModuleName "hydra.core.packaging",
              Scoping.ns, Serialization.ns,
              RocqCoderSource.ns, RocqEnvironmentSource.ns, RocqSerdeSource.ns, RocqSyntax.ns, RocqUtils.ns],
            moduleMetadata = descriptionMetadata (Just "Rocq code generation driver — pre-passes, sentence producers, and per-module pipeline")}
  where
    definitions = [
      toDefinition buildAxiomOnlyContent,
      toDefinition buildFullModule,
      toDefinition dependencyImports,
      toDefinition encodeMutualGroupText,
      toDefinition encodeTermGroupSingleton,
      toDefinition generateArgumentsDecls,
      toDefinition generateTypeGroup,
      toDefinition generateTypeSentence,
      toDefinition globalAmbiguousNames,
      toDefinition globalConstructorCounts,
      toDefinition globalFieldMapping,
      toDefinition globalSanitizedAccessors,
      toDefinition implicitArgsLine,
      toDefinition makeAccessorDefs,
      toDefinition makeConstructor,
      toDefinition makeInductiveBody,
      toDefinition makeOneAccessor,
      toDefinition makeProdType,
      toDefinition makeProdVal,
      toDefinition makeProjectionExprs,
      toDefinition makeReturnType,
      toDefinition makeTypeBinder,
      toDefinition mkTypeBinders,
      toDefinition moduleToRocq,
      toDefinition namespaceToPath,
      toDefinition renderRequireImports,
      toDefinition renderSentences,
      toDefinition replaceBundle]

-- | Assemble the full textual body of an axiom-only module. Emits the
-- standard imports header, dependency imports, then one `Axiom` sentence
-- per type definition and one per term definition with a declared scheme.
-- Axiom-only modules bypass term encoding entirely to avoid Rocq
-- type-checking memory blowups on heavily polymorphic modules like
-- `hydra.core.hoisting` and `hydra.core.inference`.
buildAxiomOnlyContent :: TypedTermDefinition (CE.RocqEnvironment
                                       -> String
                                       -> String
                                       -> [(String, Type)]
                                       -> [(String, Term, [Name], Maybe Type)]
                                       -> Module
                                       -> String)
buildAxiomOnlyContent = define "buildAxiomOnlyContent" $
  doc "Render an axiom-only Rocq module: imports + dependency imports + Axiom declarations" $
  lambdas ["env", "desc", "nsStr", "typeDefs", "termDefs", "mod_"] $
  "typeOfType" <~ (Core.typeVariable (wrap _Name (string "Type"))) $
  "typeAxioms" <~ Lists.map
    ("nt" ~> RocqCoderSource.encodeAxiomDefinitionPair @@ var "env" @@
      pair (Pairs.first $ var "nt") (var "typeOfType"))
    (var "typeDefs") $
  "termAxioms" <~ (Optionals.givens $ Lists.map
    ("td" ~>
      "name" <~ (Pairs.first $ var "td") $
      "tvars" <~ (Pairs.first $ Pairs.second $ Pairs.second $ var "td") $
      "mty" <~ (Pairs.second $ Pairs.second $ Pairs.second $ var "td") $
      Optionals.match (var "mty") (Phantoms.nothing :: TypedTerm (Maybe C.Sentence)) ("schemeTy" ~>
          -- Re-wrap the TypeScheme's forall binders around the body type so
          -- the emitted axiom has well-scoped type variables:
          -- `Axiom f : forall (t0 : Type) (t1 : Type), <body>`.
          "wrapped" <~ Lists.foldr
            (lambdas ["v", "t"] $ Core.typeForall
              (Core.forallType (var "v") (var "t")))
            (var "schemeTy")
            (var "tvars") $
          Phantoms.just $ RocqCoderSource.encodeAxiomDefinitionPair @@ var "env" @@
            pair (var "name") (var "wrapped")))
    (var "termDefs")) $
  "deps" <~ (RocqUtils.moduleDependencyNames @@ var "mod_") $
  "depSentences" <~ (dependencyImports @@ var "deps") $
  "allSentences" <~ (Lists.cons (asTerm RocqCoderSource.standardImports)
    (Lists.concat2 (var "depSentences")
      (Lists.concat2 (var "typeAxioms") (var "termAxioms")))) $
  "doc_" <~ (CSyntax.document (var "allSentences")) $
  "body" <~ (Serialization.printExpr @@
    (Serialization.parenthesize @@ (RocqSerdeSource.documentToExpr @@ var "doc_"))) $
  Strings.concat (list [var "desc", var "body", string "\n"])

-- | Assemble the source for a full (non-axiom) Rocq module. Walks the type
-- and term definitions through SCC sorting and term-level transforms,
-- produces sentences + per-mutual-group text, and joins the pieces with
-- the standard header and discovered dependency imports. Returns the file
-- content keyed by its relative output path.
buildFullModule :: TypedTermDefinition (CE.RocqEnvironment
                                  -> M.Map (String, String) String
                                  -> Module
                                  -> String
                                  -> String
                                  -> String
                                  -> [(String, Type)]
                                  -> [(String, (Term, ([Name], Maybe Type)))]
                                  -> M.Map String String)
buildFullModule = define "buildFullModule" $
  doc "Assemble the full (non-axiom) Rocq source for a module" $
  lambdas ["env", "fieldMap", "mod_", "nsStr", "path", "desc", "typeDefs", "termDefs"] $
  -- Convert nested-pair termDefs to (name, term) pairs for SCC sorting.
  "termDefsForSort" <~ Lists.map
    ("td" ~> pair (Pairs.first $ var "td") (Pairs.first $ Pairs.second $ var "td"))
    (var "termDefs") $
  "termDefMap" <~ (Maps.fromList (Lists.map
    ("td" ~> pair (Pairs.first $ var "td") (Pairs.second $ var "td"))
    (var "termDefs")) :: TypedTerm (M.Map String (Term, ([Name], Maybe Type)))) $
  "termGroups" <~ (RocqUtils.sortTermDefsSCC @@ var "termDefsForSort") $
  -- Enrich each SCC member with its (term, vars, mType), normalize inner
  -- type lambdas, and rewrite field names.
  "termGroups2" <~ Lists.map
    ("cg" ~>
      "cyc" <~ Pairs.first (var "cg") $
      "grp" <~ Pairs.second (var "cg") $
      "enriched" <~ Optionals.givens (Lists.map
        ("nt" ~>
          "nm" <~ Pairs.first (var "nt") $
          "t" <~ Pairs.second (var "nt") $
          Optionals.map
            ("rec" ~>
              "body2" <~ (RocqUtils.normalizeInnerTypeLambdas @@
                (RocqUtils.rewriteTermFields @@ var "fieldMap" @@ var "t")) $
              -- rec :: (Term, ([Name], Maybe Type)) — we already recomputed the
              -- body via `t`, so we only care about the type-var list and the
              -- optional type scheme from rec.
              "rest" <~ Pairs.second (var "rec") $
              "vs" <~ Pairs.first (var "rest") $
              "mty" <~ Pairs.second (var "rest") $
              pair (var "nm") (pair (var "body2") (pair (var "vs") (var "mty"))))
            (Maps.lookup (var "nm") (var "termDefMap" :: TypedTerm (M.Map String (Term, ([Name], Maybe Type))))))
        (var "grp")) $
      pair (var "cyc") (var "enriched"))
    (var "termGroups") $
  -- Type sentences via the already-ported generateTypeGroup.
  "typeGroups" <~ (RocqUtils.sortTypeDefsSCC @@ var "typeDefs") $
  "typeSentences" <~ (Lists.concat $ Lists.map
    ("g" ~> generateTypeGroup @@ var "env" @@ var "g")
    (var "typeGroups")) $
  -- Render term output parts: singletons produce AST sentences (wrapped in
  -- a Document) plus an implicit-Arguments line; cyclic groups produce raw
  -- bundling text via encodeMutualGroupText.
  "termRenderedParts" <~ Lists.concat (Lists.map
    ("cg" ~>
      "cyc" <~ Pairs.first (var "cg") $
      "grp" <~ Pairs.second (var "cg") $
      Logic.ifElse (var "cyc")
        (list [encodeMutualGroupText @@ var "env" @@ var "grp"])
        (Lists.map
          ("td" ~>
            "sentences" <~ (encodeTermGroupSingleton @@ var "env" @@ var "td") $
            "nm" <~ Pairs.first (var "td") $
            "body" <~ Pairs.first (Pairs.second (var "td")) $
            "tv" <~ Pairs.first (Pairs.second (Pairs.second (var "td"))) $
            "schemeVarNames" <~ ((Sets.fromList $ Lists.map
              ("n" ~> unwrap _Name @@ var "n") (var "tv")) :: TypedTerm (S.Set String)) $
            "body2" <~ (RocqUtils.reorderLetBindings @@
              (RocqUtils.eraseUnboundTypeVarDomains @@ var "schemeVarNames" @@ var "body")) $
            "binders" <~ (mkTypeBinders @@ var "body2" @@ var "tv") $
            "allTypeVarNames" <~ Pairs.first (var "binders") $
            "rendered" <~ (renderSentences @@ var "sentences") $
            "argsLine" <~ Logic.ifElse (Lists.isEmpty $ var "allTypeVarNames")
              (string "")
              (Strings.concat (list [
                string "\nArguments ",
                var "nm",
                string " ",
                Strings.join (string " ")
                  (Lists.map ("v" ~> Strings.concat (list [string "{", var "v", string "}"]))
                    (var "allTypeVarNames")),
                string "."])) $
            Strings.concat (list [var "rendered", var "argsLine", string "\n"]))
          (var "grp")))
    (var "termGroups2")) $
  -- Discover cross-module namespace dependencies via the already-ported
  -- walkers.
  "allQualifiedNamesFromTypes" <~ ((Sets.unions $ Lists.map
    ("nt" ~> RocqUtils.collectQualifiedNamesInType @@ Pairs.second (var "nt"))
    (var "typeDefs")) :: TypedTerm (S.Set String)) $
  "allQualifiedNamesFromTerms" <~ ((Sets.unions $ Lists.map
    ("td" ~> RocqUtils.collectQualifiedNamesInTerm @@
      (Pairs.first (Pairs.second (var "td"))))
    (var "termDefs")) :: TypedTerm (S.Set String)) $
  "allQualifiedNamesFromTermTypes" <~ ((Sets.unions $ Optionals.givens $ Lists.map
    ("td" ~>
      "mty" <~ Pairs.second (Pairs.second (Pairs.second (var "td"))) $
      Optionals.map
        ("ty" ~> lets [
          "ep">: RocqUtils.extractTypeParams @@ var "ty",
          "bodyTy">: Pairs.second (var "ep")] $
          RocqUtils.collectQualifiedNamesInType @@ var "bodyTy")
        (var "mty"))
    (var "termDefs")) :: TypedTerm (S.Set String)) $
  "allQualifiedNames" <~ ((Sets.union (var "allQualifiedNamesFromTypes")
    (Sets.union (var "allQualifiedNamesFromTerms") (var "allQualifiedNamesFromTermTypes"))) :: TypedTerm (S.Set String)) $
  "nsSet" <~ ((Sets.fromList $ Lists.map
    ("q" ~> RocqUtils.extractQualifiedNamespace @@ var "q")
    (Sets.toList (var "allQualifiedNames" :: TypedTerm (S.Set String)))) :: TypedTerm (S.Set String)) $
  -- Keep only namespaces that aren't the current one and have no strict
  -- suffix present in the set (avoid importing both `hydra.foo` and
  -- `hydra.foo.bar` redundantly).
  "strStartsWith" <~ ("pref" ~> "s" ~>
    Logic.and
      (Ordering.gte (Strings.length $ var "s") (Strings.length $ var "pref"))
      (Equality.equal
        (Strings.fromList $ Lists.take (Strings.length $ var "pref") (Strings.toList $ var "s"))
        (var "pref"))) $
  "hasStrictSuffix" <~ ("nsC" ~> "otherList" ~>
    Optionals.isGiven $ Lists.find
      ("other" ~> Logic.and
        (Logic.not (Equality.equal (var "other") (var "nsC")))
        (var "strStartsWith" @@
          (Strings.concat (list [var "nsC", string "."])) @@
          (var "other")))
      (var "otherList")) $
  -- A namespace outside hydra.* is required only when the module declares
  -- it as a dependency (and, being in nsSet, uses it).
  "declaredDeps" <~ Lists.map
    ("dep" ~> Packaging.unModuleName (Packaging.moduleDependencyModule (var "dep")))
    (Packaging.moduleDependencies (var "mod_")) $
  "referencedNs" <~ ((Lists.distinct :: TypedTerm [String] -> TypedTerm [String]) $ Lists.filter
    ("nsC" ~> Logic.and
      (Logic.not (Equality.equal (var "nsC") (var "nsStr")))
      (Logic.and
        (Logic.or
          (var "strStartsWith" @@ string "hydra." @@ var "nsC")
          ((Lists.member :: TypedTerm String -> TypedTerm [String] -> TypedTerm Bool) (var "nsC") (var "declaredDeps")))
        (Logic.not (var "hasStrictSuffix" @@ var "nsC" @@ (Sets.toList (var "nsSet" :: TypedTerm (S.Set String)))))))
    (Sets.toList (var "nsSet" :: TypedTerm (S.Set String)))) $
  "depSentences" <~ (dependencyImports @@ var "referencedNs") $
  -- Assemble the final output: header + imports + type sentences + term
  -- parts + Arguments declarations for parameterized types.
  "importText" <~ (renderRequireImports @@ var "depSentences") $
  "typeSentencesText" <~ (renderSentences @@ var "typeSentences") $
  "allTermText" <~ (Strings.concat $ var "termRenderedParts") $
  "typeArgsDecls" <~ (generateArgumentsDecls @@ var "typeDefs") $
  "content" <~ Strings.concat (list [
    var "desc",
    var "importText",
    string "\n",
    var "typeSentencesText",
    string "\n",
    var "allTermText",
    var "typeArgsDecls",
    string "\n"]) $
  (Maps.fromList (list [pair (var "path") (var "content")]) :: TypedTerm (M.Map String String))

-- | Produce the list of Rocq `Require Import` sentences for a list of
-- dependency namespace strings. Returns an empty list when the input is
-- empty, otherwise a single `Sentence` containing all deps under one
-- `RequireImport` node with the comment "Module dependencies".
dependencyImports :: TypedTermDefinition ([String] -> [C.Sentence])
dependencyImports = define "dependencyImports" $
  doc "Emit a Require Import sentence for the given dependency namespaces; empty list yields no sentence" $
  lambda "deps" $
    Logic.ifElse (Lists.isEmpty $ var "deps")
      (list ([] :: [TypedTerm C.Sentence]))
      (list [CSyntax.sentence
        (Phantoms.just $ CSyntax.comment (string "Module dependencies"))
        (CSyntax.sentenceContentRequireImport $ CSyntax.requireImport
          (Phantoms.nothing :: TypedTerm (Maybe C.Qualid))
          (boolean True)
          (Phantoms.just CSyntax.importQualificationImport)
          (Lists.map (lambda "d" $ RocqCoderSource.rocqQualid @@ var "d") (var "deps")))])

-- | Produce the raw Rocq text for a mutually recursive group of term
-- definitions, bundling them via `hydra_fix` over a nested product type.
-- Each (name, body, typeVars, mType) entry is fed into the bundle; the
-- surrounding `letBlock` binds each name to its corresponding projection.
encodeMutualGroupText :: TypedTermDefinition (CE.RocqEnvironment -> [(String, (Term, ([Name], Maybe Type)))] -> String)
encodeMutualGroupText = define "encodeMutualGroupText" $
  doc "Render a mutually recursive term group as a hydra_fix bundle plus projection Definitions" $
  lambdas ["env", "group"] $
  -- Collect scheme vars across the entire group so each body's unbound-var
  -- erasure uses the union.
  "groupSchemeVars" <~ ((Sets.fromList $ Lists.concat $ Lists.map
    ("td" ~>
      "rest1" <~ Pairs.second (var "td") $
      "rest2" <~ Pairs.second (var "rest1") $
      "tv" <~ Pairs.first (var "rest2") $
      Lists.map ("n" ~> unwrap _Name @@ var "n") (var "tv"))
    (var "group")) :: TypedTerm (S.Set String)) $
  -- For each entry, produce (name, typeText, bodyText).
  "funInfos" <~ (Lists.map
    ("td" ~>
      "name" <~ Pairs.first (var "td") $
      "rest1" <~ Pairs.second (var "td") $
      "body" <~ Pairs.first (var "rest1") $
      "rest2" <~ Pairs.second (var "rest1") $
      "mType" <~ Pairs.second (var "rest2") $
      "body2" <~ (RocqUtils.reorderLetBindings @@
        (RocqUtils.eraseUnboundTypeVarDomains @@ var "groupSchemeVars" @@ var "body")) $
      "rocqBody" <~ (RocqCoderSource.encodeTerm @@ var "env" @@ var "body2") $
      "bodyText" <~ (Serialization.printExpr @@
        (Serialization.parenthesize @@ (RocqSerdeSource.termToExpr @@ var "rocqBody"))) $
      "typeText" <~ Optionals.match (var "mType") (string "_") ("ty" ~>
          "ep" <~ (RocqUtils.extractTypeParams @@ var "ty") $
          "bodyTy" <~ Pairs.second (var "ep") $
          Serialization.printExpr @@
            (Serialization.parenthesize @@
              (RocqSerdeSource.typeToExpr @@
                (CSyntax.type_ $ RocqCoderSource.encodeType @@ var "env" @@ var "bodyTy")))) $
      pair (var "name") (pair (var "typeText") (var "bodyText")))
    (var "group")) $
  -- Collect type variable binders across the whole group.
  "allTypeVarNames" <~ ((Lists.distinct :: TypedTerm [String] -> TypedTerm [String]) $ Lists.concat $ Lists.map
    ("td" ~>
      "rest1" <~ Pairs.second (var "td") $
      "b" <~ Pairs.first (var "rest1") $
      "rest2" <~ Pairs.second (var "rest1") $
      "tv" <~ Pairs.first (var "rest2") $
      "binders" <~ (mkTypeBinders @@ var "b" @@ var "tv") $
      Pairs.first (var "binders"))
    (var "group")) $
  "names" <~ Lists.map ("fi" ~> Pairs.first (var "fi")) (var "funInfos") $
  "bundleName" <~ Strings.concat (list [
    Strings.join (string "_") (Lists.take (int32 2) (var "names")),
    string "_bundle"]) $
  "n" <~ Lists.length (var "funInfos") $
  "types" <~ Lists.map
    ("fi" ~> Pairs.first $ Pairs.second $ var "fi")
    (var "funInfos") $
  "productType" <~ (makeProdType @@ var "types") $
  "projExprs" <~ (makeProjectionExprs @@ var "n" @@ string "bundle_") $
  -- Assemble the inner let-block: name1 := proj1 in\n    let name2 := proj2 in\n    ... in\n
  "letParts" <~ Lists.map
    ("np" ~> lets [
      "nm">: Pairs.first $ Pairs.first $ var "np",
      "proj">: Pairs.second $ var "np"] $
      Strings.concat (list [var "nm", string " := ", var "proj"]))
    (Lists.zip (var "funInfos") (var "projExprs")) $
  "letBlock" <~ Logic.ifElse (Lists.isEmpty $ var "letParts")
    (string "")
    (Strings.concat (list [
      string "let ",
      Strings.join (string " in\n    let ") (var "letParts"),
      string " in\n    "])) $
  -- Product value: (pair body1 (pair body2 ...))
  "bodies" <~ Lists.map
    ("fi" ~> Pairs.second $ Pairs.second $ var "fi")
    (var "funInfos") $
  "prodVal" <~ (makeProdVal @@ var "bodies") $
  -- Type binder text for the bundle Definition header.
  "typBindText" <~ Logic.ifElse (Lists.isEmpty $ var "allTypeVarNames")
    (string "")
    (Strings.concat (list [
      string " ",
      Strings.join (string " ")
        (Lists.map ("v" ~> Strings.concat (list [string "(", var "v", string " : Type)"]))
          (var "allTypeVarNames"))])) $
  "bundleArgsLine" <~ (implicitArgsLine @@ var "bundleName" @@ var "allTypeVarNames") $
  "bundleDef" <~ Strings.concat (list [
    string "Definition ",
    var "bundleName",
    var "typBindText",
    string " :=\n  hydra_fix (fun (bundle_ : ",
    var "productType",
    string ") =>\n    ",
    var "letBlock",
    var "prodVal",
    string ").\n",
    var "bundleArgsLine"]) $
  -- Projection Definitions: one per function in the group.
  "indexed" <~ (Lists.zip
    (Math.range (int32 0) (var "n"))
    (var "funInfos")) $
  "projDefs" <~ Strings.concat (Lists.map
    ("iFi" ~>
      "i" <~ Pairs.first (var "iFi") $
      "fi" <~ Pairs.second (var "iFi") $
      "nm" <~ Pairs.first (var "fi") $
      "t" <~ Pairs.first (Pairs.second (var "fi")) $
      "projText0" <~ Optionals.withDefault (string "") (Maps.lookup (var "i")
        (Maps.fromList $ Lists.zip
          (Math.range (int32 0) (var "n"))
          (var "projExprs"))) $
      "projText" <~ (replaceBundle @@ var "projText0" @@ var "bundleName") $
      "argsDef" <~ (implicitArgsLine @@ var "nm" @@ var "allTypeVarNames") $
      Strings.concat (list [
        string "Definition ",
        var "nm",
        var "typBindText",
        string " : ",
        var "t",
        string " :=\n  ",
        var "projText",
        string ".\n",
        var "argsDef"]))
    (var "indexed")) $
  Strings.concat (list [var "bundleDef", string "\n", var "projDefs"])

-- | Encode a single acyclic term definition as a Rocq `Definition` sentence.
-- The body is first passed through `reorderLetBindings` and
-- `eraseUnboundTypeVarDomains` so that only scheme-bound type variables
-- remain as Rocq definition parameters.
encodeTermGroupSingleton :: TypedTermDefinition (CE.RocqEnvironment -> (String, (Term, ([Name], Maybe Type))) -> [C.Sentence])
encodeTermGroupSingleton = define "encodeTermGroupSingleton" $
  doc "Encode a non-cyclic term definition as a Rocq Definition sentence" $
  lambdas ["env", "td"] $
  "name" <~ Pairs.first (var "td") $
  "rest1" <~ Pairs.second (var "td") $
  "body" <~ Pairs.first (var "rest1") $
  "rest2" <~ Pairs.second (var "rest1") $
  "typeVars" <~ Pairs.first (var "rest2") $
  "mType" <~ Pairs.second (var "rest2") $
  "schemeVarNames" <~ ((Sets.fromList $ Lists.map ("n" ~> unwrap _Name @@ var "n") (var "typeVars")) :: TypedTerm (S.Set String)) $
  "body2" <~ (RocqUtils.reorderLetBindings @@
    (RocqUtils.eraseUnboundTypeVarDomains @@ var "schemeVarNames" @@ var "body")) $
  "rocqBody" <~ (RocqCoderSource.encodeTerm @@ var "env" @@ var "body2") $
  "binders" <~ (mkTypeBinders @@ var "body2" @@ var "typeVars") $
  "typeBinders" <~ Pairs.second (var "binders") $
  "returnType" <~ Optionals.match (var "mType") (Phantoms.nothing :: TypedTerm (Maybe C.Type)) ("ty" ~>
      "ep" <~ (RocqUtils.extractTypeParams @@ var "ty") $
      "bodyTy" <~ Pairs.second (var "ep") $
      Phantoms.just $ CSyntax.type_ $ RocqCoderSource.encodeType @@ var "env" @@ var "bodyTy") $
  list [CSyntax.sentence
    (Phantoms.nothing :: TypedTerm (Maybe C.Comment))
    (CSyntax.sentenceContentDefinition $ CSyntax.definition
      (Phantoms.nothing :: TypedTerm (Maybe C.Locality))
      (RocqCoderSource.rocqIdent @@ var "name")
      (var "typeBinders")
      (var "returnType")
      (var "rocqBody"))]

-- | Emit the Arguments declarations that follow the type definitions.
-- Only parameterized types produce output; for each one we mark every
-- type parameter implicit on `Build_T`, on each field accessor, and on
-- each union constructor. Returns the Rocq source fragment (or empty
-- string if there are no parameterized types), leading with a newline.
generateArgumentsDecls :: TypedTermDefinition ([(String, Type)] -> String)
generateArgumentsDecls = define "generateArgumentsDecls" $
  doc "Produce Arguments {p} declarations for every parameterized type's constructor and field accessors" $
  "typeDefs" ~>
  -- Build the implicit-all text "{p1} {p2} ..." for a list of parameter names.
  "implicitAll" <~ ("params" ~>
    Strings.join (string " ") $ Lists.map
      ("p" ~> Strings.concat (list [string "{", var "p", string "}"]))
      (var "params")) $
  -- Emit all lines contributed by a single (name, params, bodyTy) triple.
  "linesFor" <~ ("triple" ~>
    "name" <~ (Pairs.first $ var "triple") $
    "params" <~ (Pairs.first $ Pairs.second $ var "triple") $
    "bodyTy" <~ (Pairs.second $ Pairs.second $ var "triple") $
    "impAll" <~ (var "implicitAll" @@ var "params") $
    match _Type (var "bodyTy") (Just $ list ([] :: [TypedTerm String])) [
      _Type_union>>: "fields" ~> Lists.map
        ("ft" ~> Strings.concat (list [
          string "Arguments ",
          var "name",
          string "_",
          Formatting.capitalize @@ (unwrap _Name @@ (Core.fieldTypeName $ var "ft")),
          string " ",
          var "impAll",
          string "."]))
        (var "fields"),
      _Type_record>>: "fields" ~>
        Logic.ifElse (Lists.isEmpty $ var "fields")
          (list ([] :: [TypedTerm String]))
          (lets [
            "constrLine">: Strings.concat (list [
              string "Arguments Build_",
              var "name",
              string " ",
              var "impAll",
              string "."]),
            "fieldLines">: Lists.map
              ("ft" ~> Strings.concat (list [
                string "Arguments ",
                Formatting.decapitalize @@ var "name",
                string "_",
                RocqUtils.sanitize @@ (RocqUtils.localName @@ (unwrap _Name @@ (Core.fieldTypeName $ var "ft"))),
                string " ",
                var "impAll",
                string "."]))
              (var "fields")] $
            Lists.cons (var "constrLine") (var "fieldLines"))]) $
  -- For each (name, ty), peel forall binders and only emit lines when there
  -- are actual type parameters to make implicit.
  "triples" <~ (Optionals.givens $ Lists.map
    ("nt" ~>
      "name" <~ (Pairs.first $ var "nt") $
      "ty" <~ (Pairs.second $ var "nt") $
      "ep" <~ (RocqUtils.extractTypeParams @@ var "ty") $
      "params" <~ (Pairs.first $ var "ep") $
      "bodyTy" <~ (Pairs.second $ var "ep") $
      Logic.ifElse (Lists.isEmpty $ var "params")
        (Phantoms.nothing :: TypedTerm (Maybe (String, ([String], Type))))
        (Phantoms.just $ pair (var "name") (pair (var "params") (var "bodyTy"))))
    (var "typeDefs")) $
  "allLines" <~ (Lists.concat $ Lists.map (var "linesFor") (var "triples")) $
  Logic.ifElse (Lists.isEmpty $ var "allLines")
    (string "")
    (Strings.concat (list [
      string "\n",
      Strings.join (string "\n") (var "allLines"),
      string "\n"]))

-- | Emit sentences for an SCC group of type definitions. Non-cyclic
-- singletons delegate to `generateTypeSentence`. Cyclic groups produce a
-- single `Inductive ... with ...` block plus accessor Definitions for any
-- record members; positivity-violating fields are replaced with `unit`.
generateTypeGroup :: TypedTermDefinition (CE.RocqEnvironment -> (Bool, [(String, Type)]) -> [C.Sentence])
generateTypeGroup = define "generateTypeGroup" $
  doc "Emit Rocq sentences for a type-definition SCC group, handling mutual recursion and positivity" $
  lambdas ["env", "group"] $
  "cyclic" <~ (Pairs.first $ var "group") $
  "defs" <~ (Pairs.second $ var "group") $
  Logic.ifElse
    (Logic.and (Logic.not $ var "cyclic") (Equality.equal (Lists.length $ var "defs") (int32 1)))
    -- Non-cyclic singleton: delegate.
    (Optionals.withDefault (list ([] :: [TypedTerm C.Sentence])) (Optionals.map
      (lambda "d" $
        generateTypeSentence @@ var "env" @@ (Pairs.first $ var "d") @@ (Pairs.second $ var "d"))
      (Lists.head $ var "defs")))
    -- Mutual group (possibly with positivity sanitization).
    (lets [
      "groupNames">: ((Sets.fromList $ Lists.map (lambda "d" $ Pairs.first $ var "d") (var "defs")) :: TypedTerm (S.Set String)),
      "hasPositivity">: RocqUtils.hasPositivityIssue @@ var "groupNames" @@ var "defs",
      "sanitizedGroup">: Logic.ifElse (var "hasPositivity")
        (Lists.map
          (lambda "d" $ pair
            (Pairs.first $ var "d")
            (RocqUtils.sanitizePositivity @@ var "groupNames" @@ (Pairs.second $ var "d")))
          (var "defs"))
        (var "defs"),
      "bodies">: Lists.concat $ Lists.map
        (lambda "d" $ makeInductiveBody
          @@ var "env"
          @@ (Pairs.first $ var "d")
          @@ (Pairs.second $ var "d"))
        (var "sanitizedGroup"),
      "accessors">: Lists.concat $ Lists.map
        (lambda "d" $ makeAccessorDefs @@ var "d")
        (var "sanitizedGroup"),
      "inductiveSent">: Logic.ifElse (Lists.isEmpty $ var "bodies")
        (list ([] :: [TypedTerm C.Sentence]))
        (list [CSyntax.sentence
          (Phantoms.nothing :: TypedTerm (Maybe C.Comment))
          (CSyntax.sentenceContentInductive $ CSyntax.inductiveDefinition
            (Phantoms.nothing :: TypedTerm (Maybe C.Locality))
            (boolean False)
            (var "bodies"))])] $
      Lists.concat2 (var "inductiveSent") (var "accessors"))

-- | Emit sentences for a single (non-mutual) type definition. Records
-- become Rocq `Record`s with prefixed field names; unions become `Inductive`s;
-- other types become `Definition` aliases. Returns a list of sentences
-- so that future extensions can emit multiple related sentences at once.
generateTypeSentence :: TypedTermDefinition (CE.RocqEnvironment -> String -> Type -> [C.Sentence])
generateTypeSentence = define "generateTypeSentence" $
  doc "Generate the Rocq sentence(s) for a non-cyclic type definition" $
  lambdas ["env", "name", "ty"] $
  "extracted" <~ (RocqUtils.extractTypeParams @@ var "ty") $
  "params" <~ (Pairs.first $ var "extracted") $
  "bodyTy" <~ (Pairs.second $ var "extracted") $
  "paramBinders" <~ Lists.map
    ("p" ~> CSyntax.binderType $ CSyntax.typeBinders
      (list [RocqCoderSource.rocqName @@ var "p"])
      (CSyntax.type_ $ RocqCoderSource.rocqTermQualid @@ string "Type"))
    (var "params") $
  "mkDef" <~ ("n" ~> "binders" ~> "body" ~>
    CSyntax.sentence
      (Phantoms.nothing :: TypedTerm (Maybe C.Comment))
      (CSyntax.sentenceContentDefinition $ CSyntax.definition
        (Phantoms.nothing :: TypedTerm (Maybe C.Locality))
        (RocqCoderSource.rocqIdent @@ var "n")
        (var "binders")
        (Phantoms.just $ CSyntax.type_ $ RocqCoderSource.rocqTermQualid @@ string "Type")
        (var "body"))) $
  match _Type (var "bodyTy") (Just $
    list [var "mkDef" @@ var "name" @@ var "paramBinders"
            @@ (RocqCoderSource.encodeType @@ var "env" @@ var "bodyTy")]) [
    _Type_union>>: "fields" ~> lets [
        "body">: CSyntax.inductiveBody
          (RocqCoderSource.rocqIdent @@ var "name")
          (var "paramBinders")
          (Phantoms.just $ CSyntax.type_ $ RocqCoderSource.rocqTermQualid @@ string "Type")
          (Lists.map
            (lambda "ft" $ makeConstructor @@ var "env" @@ var "name" @@ var "params" @@ var "ft")
            (var "fields")),
        "indDef">: CSyntax.inductiveDefinition
          (Phantoms.nothing :: TypedTerm (Maybe C.Locality))
          (boolean False)
          (list [var "body"])] $
        list [CSyntax.sentence
          (Phantoms.nothing :: TypedTerm (Maybe C.Comment))
          (CSyntax.sentenceContentInductive $ var "indDef")],
    _Type_record>>: "fields" ~>
      Logic.ifElse (Lists.isEmpty $ var "fields")
        (list [var "mkDef" @@ var "name" @@ var "paramBinders"
                @@ (RocqCoderSource.rocqTermQualid @@ string "unit")])
        (list [CSyntax.sentence
          (Phantoms.nothing :: TypedTerm (Maybe C.Comment))
          (CSyntax.sentenceContentRecord $ CSyntax.recordDefinition
            (Phantoms.nothing :: TypedTerm (Maybe C.Locality))
            (RocqCoderSource.rocqIdent @@ var "name")
            (var "paramBinders")
            (Phantoms.just CSyntax.sortType)
            (CSyntax.recordBody
              (Phantoms.just $ RocqCoderSource.rocqIdent @@ Strings.concat (list [string "Build_", var "name"]))
              (Lists.map
                (lambda "ft" $ lets [
                  "fn">: RocqUtils.sanitize @@ (RocqUtils.localName @@ (unwrap _Name @@ (Core.fieldTypeName $ var "ft"))),
                  "prefixedFn">: Strings.concat (list [
                    Formatting.decapitalize @@ var "name",
                    string "_",
                    var "fn"]),
                  "ftRocq">: RocqCoderSource.encodeType @@ var "env" @@ (Core.fieldTypeType $ var "ft")] $
                  CSyntax.recordField
                    (RocqCoderSource.rocqIdent @@ var "prefixedFn")
                    (CSyntax.type_ $ var "ftRocq"))
                (var "fields"))))])]

-- | Build the global set of local names that appear in more than one
-- module. References to such names must remain fully qualified so that
-- Rocq's module system resolves the right definition.
globalAmbiguousNames :: TypedTermDefinition ([Module] -> S.Set String)
globalAmbiguousNames = define "globalAmbiguousNames" $
  doc "Collect local names that occur in more than one module's type or term definitions" $
  lambda "modules" $ lets [
    "allNames">: Lists.concat $ Lists.map
      ("m" ~> lets [
        "nsStr">: Packaging.unModuleName (Packaging.moduleName $ var "m"),
        "fromDef">: lambda "def_" $ match _Definition (var "def_")
          (Just (Phantoms.nothing :: TypedTerm (Maybe (String, String)))) [
            _Definition_type>>: "td" ~> Phantoms.just $ pair
              (RocqUtils.localName @@ (unwrap _Name @@ (Packaging.typeDefinitionName $ var "td")))
              (var "nsStr"),
            _Definition_term>>: "td" ~> Phantoms.just $ pair
              (RocqUtils.localName @@ (unwrap _Name @@ (Packaging.termDefinitionName $ var "td")))
              (var "nsStr")]] $
        Optionals.givens $ Lists.map (var "fromDef") (Packaging.moduleDefinitions $ var "m"))
      (var "modules"),
    -- Group by local name, collecting the set of namespaces each name appears in.
    "nameToNs">: Lists.foldl
      ("acc" ~> "np" ~>
        "n" <~ Pairs.first (var "np") $
        "nsVal" <~ Pairs.second (var "np") $
        "existing" <~ Optionals.withDefault
          (Sets.empty :: TypedTerm (S.Set String))
          (Maps.lookup (var "n") (var "acc" :: TypedTerm (M.Map String (S.Set String)))) $
        Maps.insert (var "n") (Sets.insert (var "nsVal") (var "existing" :: TypedTerm (S.Set String))) (var "acc" :: TypedTerm (M.Map String (S.Set String))))
      (Maps.empty :: TypedTerm (M.Map String (S.Set String)))
      (var "allNames")] $
    -- A name is ambiguous iff it appears in >= 2 distinct namespaces.
    (Sets.fromList $ Optionals.givens $ Lists.map
      ("entry" ~> Logic.ifElse
        (Ordering.gte (Lists.length $ Sets.toList $ (Pairs.second $ var "entry" :: TypedTerm (S.Set String))) (int32 2))
        (Phantoms.just $ Pairs.first $ var "entry")
        (Phantoms.nothing :: TypedTerm (Maybe String)))
      (Maps.toList (var "nameToNs" :: TypedTerm (M.Map String (S.Set String)))) :: TypedTerm (S.Set String))

-- | Build the global map from each union-type name to its constructor count.
-- Used by the encoder's match-exhaustiveness decision.
globalConstructorCounts :: TypedTermDefinition ([Module] -> M.Map String I.Int32)
globalConstructorCounts = define "globalConstructorCounts" $
  doc "Collect all type definitions from every module and run buildConstructorCounts over them" $
  lambda "modules" $ lets [
    "allTypeDefs">: Lists.concat $ Lists.map
      ("m" ~> Optionals.givens $ Lists.map
        ("def_" ~> match _Definition (var "def_") (Just (Phantoms.nothing :: TypedTerm (Maybe (String, Type)))) [
          _Definition_type>>: "td" ~> Phantoms.just $ pair
            (RocqUtils.localName @@ (unwrap _Name @@ (Packaging.typeDefinitionName $ var "td")))
            (Core.typeSchemeBody $ Packaging.typeDefinitionBody $ var "td")])
        (Packaging.moduleDefinitions $ var "m"))
      (var "modules")] $
    RocqUtils.buildConstructorCounts @@ var "allTypeDefs"

-- | Build the global (qualifiedTypeName, rawFieldName) -> prefixedFieldName
-- map across all modules in the kernel universe.
globalFieldMapping :: TypedTermDefinition ([Module] -> M.Map (String, String) String)
globalFieldMapping = define "globalFieldMapping" $
  doc "Delegate to RocqUtils.buildFieldMapping across all supplied modules" $
  lambda "modules" $ RocqUtils.buildFieldMapping @@ var "modules"

-- | Build the global set of sanitized field accessor names across every
-- module. Accessors listed here came from record fields that were replaced
-- with `unit` to satisfy Rocq's strict positivity constraint. The encoder
-- replaces their call sites with `hydra_unreachable`.
globalSanitizedAccessors :: TypedTermDefinition ([Module] -> S.Set String)
globalSanitizedAccessors = define "globalSanitizedAccessors" $
  doc "Collect sanitized accessor names by SCC-sorting every module's type defs and folding collectSanitizedAccessors" $
  lambda "modules" $ lets [
    "allTypeGroups">: Lists.concat $ Lists.map
      ("m" ~> lets [
        "typeDefs">: Optionals.givens $ Lists.map
          ("def_" ~> match _Definition (var "def_") (Just (Phantoms.nothing :: TypedTerm (Maybe (String, Type)))) [
            _Definition_type>>: "td" ~> Phantoms.just $ pair
              (RocqUtils.localName @@ (unwrap _Name @@ (Packaging.typeDefinitionName $ var "td")))
              (Core.typeSchemeBody $ Packaging.typeDefinitionBody $ var "td")])
          (Packaging.moduleDefinitions $ var "m")] $
        RocqUtils.sortTypeDefsSCC @@ var "typeDefs")
      (var "modules")] $
    RocqUtils.collectSanitizedAccessors @@ var "allTypeGroups"

-- | Emit the "Arguments name {v1} {v2} ...\n" line for a definition with
-- implicit type variable binders. Returns empty string when there are no
-- type variables.
implicitArgsLine :: TypedTermDefinition (String -> [String] -> String)
implicitArgsLine = define "implicitArgsLine" $
  doc "Emit an Arguments line marking every type parameter of a definition as implicit" $
  lambdas ["name", "typeVarNames"] $
    Logic.ifElse (Lists.isEmpty $ var "typeVarNames")
      (string "")
      (Strings.concat (list [
        string "Arguments ",
        var "name",
        string " ",
        Strings.join (string " ")
          (Lists.map ("v" ~> Strings.concat (list [string "{", var "v", string "}"]))
            (var "typeVarNames")),
        string ".\n"]))

-- | Emit field-accessor Definitions for every field of a record type.
-- Non-record types produce an empty list. Used inside mutual inductive
-- groups where records can't use `Record` syntax, so explicit accessors
-- are generated as separate Definitions.
makeAccessorDefs :: TypedTermDefinition ((String, Type) -> [C.Sentence])
makeAccessorDefs = define "makeAccessorDefs" $
  doc "Build one Definition per record field, pattern-matching on Build_T" $
  lambda "nt" $
  "name" <~ (Pairs.first $ var "nt") $
  "ty" <~ (Pairs.second $ var "nt") $
  "extracted" <~ (RocqUtils.extractTypeParams @@ var "ty") $
  "bodyTy" <~ (Pairs.second $ var "extracted") $
  match _Type (var "bodyTy") (Just $ list ([] :: [TypedTerm C.Sentence])) [
    _Type_record>>: "fields" ~>
      Logic.ifElse (Lists.isEmpty $ var "fields")
        (list ([] :: [TypedTerm C.Sentence]))
        (lets [
          "nFields">: Lists.length $ var "fields",
          "fieldVars">: Lists.map
            (lambda "i" $ Strings.concat (list [string "f", Literals.printInt32 $ var "i"]))
            (Math.range (int32 0) (var "nFields")),
          "constrPat">: CSyntax.pattern10_Qualid
            (RocqCoderSource.rocqQualid @@ Strings.concat (list [string "Build_", var "name"]))
            (Lists.map
              (lambda "v" $ CSyntax.pattern1
                (CSyntax.pattern0Qualid $ RocqCoderSource.rocqQualid @@ var "v")
                (Phantoms.nothing :: TypedTerm (Maybe C.ScopeKey)))
              (var "fieldVars")),
          "indexed">: Lists.zip
            (Math.range (int32 0) (var "nFields"))
            (var "fields")] $
          Lists.map (lambda "ift" $ makeOneAccessor
            @@ var "name"
            @@ var "constrPat"
            @@ var "fieldVars"
            @@ (Pairs.first $ var "ift")
            @@ (Pairs.second $ var "ift"))
            (var "indexed"))]

-- | Build one Rocq constructor for a union field: a curried arrow of its
-- field types (just the return type if the field carries `unit`).
makeConstructor :: TypedTermDefinition (CE.RocqEnvironment -> String -> [String] -> FieldType -> C.Constructor)
makeConstructor = define "makeConstructor" $
  doc "Build a Rocq Constructor from a union field (prepended with the type name and capitalized field name)" $
  lambdas ["env", "typeName", "params", "ft"] $
  "fn" <~ (unwrap _Name @@ (Core.fieldTypeName $ var "ft")) $
  "constrName" <~ Strings.concat (list [var "typeName", string "_", Formatting.capitalize @@ var "fn"]) $
  "fieldTy" <~ (Core.fieldTypeType $ var "ft") $
  "argType" <~ (RocqCoderSource.encodeType @@ var "env" @@ var "fieldTy") $
  "returnType" <~ (makeReturnType @@ var "typeName" @@ var "params") $
  CSyntax.constructor
    (RocqCoderSource.rocqIdent @@ var "constrName")
    (list ([] :: [TypedTerm C.Binder]))
    (Phantoms.just $ CSyntax.type_ $ RocqCoderSource.rocqArrow @@ var "argType" @@ var "returnType")

-- | Build an Inductive body for a type in a mutual group: either a
-- sum-type (`TypeUnion`) with one Rocq Constructor per field, or a product
-- (`TypeRecord`) with a single `Build_T` constructor whose arrow chain
-- threads the field types to the return type.
makeInductiveBody :: TypedTermDefinition (CE.RocqEnvironment -> String -> Type -> [C.InductiveBody])
makeInductiveBody = define "makeInductiveBody" $
  doc "Build an Inductive body for a union or record type in a mutual group" $
  lambdas ["env", "name", "ty"] $
  "extracted" <~ (RocqUtils.extractTypeParams @@ var "ty") $
  "params" <~ (Pairs.first $ var "extracted") $
  "bodyTy" <~ (Pairs.second $ var "extracted") $
  "paramBinders" <~ Lists.map
    ("p" ~> CSyntax.binderType $ CSyntax.typeBinders
      (list [RocqCoderSource.rocqName @@ var "p"])
      (CSyntax.type_ $ RocqCoderSource.rocqTermQualid @@ string "Type"))
    (var "params") $
  match _Type (var "bodyTy") (Just $ list ([] :: [TypedTerm C.InductiveBody])) [
    _Type_union>>: "fields" ~>
      list [CSyntax.inductiveBody
        (RocqCoderSource.rocqIdent @@ var "name")
        (var "paramBinders")
        (Phantoms.just $ CSyntax.type_ $ RocqCoderSource.rocqTermQualid @@ string "Type")
        (Lists.map
          (lambda "ft" $ makeConstructor @@ var "env" @@ var "name" @@ var "params" @@ var "ft")
          (var "fields"))],
    _Type_record>>: "fields" ~>
      Logic.ifElse (Lists.isEmpty $ var "fields")
        (list [CSyntax.inductiveBody
          (RocqCoderSource.rocqIdent @@ var "name")
          (var "paramBinders")
          (Phantoms.just $ CSyntax.type_ $ RocqCoderSource.rocqTermQualid @@ string "Type")
          (list [CSyntax.constructor
            (RocqCoderSource.rocqIdent @@ Strings.concat (list [string "Build_", var "name"]))
            (list ([] :: [TypedTerm C.Binder]))
            (Phantoms.just $ CSyntax.type_ $ makeReturnType @@ var "name" @@ var "params")])])
        -- Non-empty record: Build_T with an arrow-chain of field types.
        (lets [
          "constrType">: Lists.foldr
            ("ft" ~> "acc" ~>
              RocqCoderSource.rocqArrow
                @@ (RocqCoderSource.encodeType @@ var "env" @@ (Core.fieldTypeType $ var "ft"))
                @@ var "acc")
            (makeReturnType @@ var "name" @@ var "params")
            (var "fields")] $
          list [CSyntax.inductiveBody
            (RocqCoderSource.rocqIdent @@ var "name")
            (var "paramBinders")
            (Phantoms.just $ CSyntax.type_ $ RocqCoderSource.rocqTermQualid @@ string "Type")
            (list [CSyntax.constructor
              (RocqCoderSource.rocqIdent @@ Strings.concat (list [string "Build_", var "name"]))
              (list ([] :: [TypedTerm C.Binder]))
              (Phantoms.just $ CSyntax.type_ $ var "constrType")])])]

-- | Build one field-accessor Definition sentence for a field at the given
-- index of a record inductive body. The accessor pattern-matches on the
-- `Build_T` constructor and returns the indexed projection variable.
makeOneAccessor :: TypedTermDefinition (String -> C.Pattern10_Qualid -> [String] -> I.Int32 -> FieldType -> C.Sentence)
makeOneAccessor = define "makeOneAccessor" $
  doc "Emit a Definition for a record field accessor, keyed by the Build_T pattern" $
  lambdas ["typeName", "constrPat", "fieldVars", "idx", "ft"] $
  "fn" <~ (RocqUtils.sanitize @@ (RocqUtils.localName @@ (unwrap _Name @@ (Core.fieldTypeName $ var "ft")))) $
  "prefixedFn" <~ Strings.concat (list [
    Formatting.decapitalize @@ var "typeName",
    string "_",
    var "fn"]) $
  "returnExpr" <~ (RocqCoderSource.rocqTermQualid @@
    (Optionals.withDefault (string "") (Maps.lookup (var "idx")
      (Maps.fromList $ Lists.zip
        (Math.range (int32 0) (Lists.length $ var "fieldVars"))
        (var "fieldVars"))))) $
  "matchExpr" <~ (inject C._Term C._Term_term100 $
    CSyntax.term100Term10 $
      CSyntax.term10OneTerm $
        CSyntax.oneTermTerm1 $
          CSyntax.term1Term0 $
            CSyntax.term0Match $ CSyntax.match
              (list [CSyntax.caseItem
                (CSyntax.term100Term10 $ CSyntax.term10OneTerm $
                  CSyntax.oneTermExplicit $ CSyntax.qualidAnnotated
                    (RocqCoderSource.rocqQualid @@ string "r_")
                    (Phantoms.nothing :: TypedTerm (Maybe C.UnivAnnot)))
                (Phantoms.nothing :: TypedTerm (Maybe C.Name))
                (Phantoms.nothing :: TypedTerm (Maybe C.Pattern))])
              (Phantoms.nothing :: TypedTerm (Maybe C.Term100))
              (boolean False)
              (list [CSyntax.equation
                (list [list [inject C._Pattern C._Pattern_pattern (CSyntax.pattern10Qualiid $ var "constrPat")]])
                (var "returnExpr")])) $
  CSyntax.sentence
    (Phantoms.nothing :: TypedTerm (Maybe C.Comment))
    (CSyntax.sentenceContentDefinition $ CSyntax.definition
      (Phantoms.nothing :: TypedTerm (Maybe C.Locality))
      (RocqCoderSource.rocqIdent @@ var "prefixedFn")
      (list [CSyntax.binderType $ CSyntax.typeBinders
        (list [RocqCoderSource.rocqName @@ string "r_"])
        (CSyntax.type_ $ RocqCoderSource.rocqTermQualid @@ var "typeName")])
      (Phantoms.nothing :: TypedTerm (Maybe C.Type))
      (var "matchExpr"))

-- | Build a nested Rocq product-type textual expression from a list of type
-- text fragments. `[t]` -> `"t"`; `[t1, t2, ...]` -> `"prod (t1) (prod (...))"`.
-- Empty list defaults to `"unit"`.
makeProdType :: TypedTermDefinition ([String] -> String)
makeProdType = define "makeProdType" $
  doc "Emit nested `prod (T1) (prod ...)` textual type expression" $
  lambda "ts" $
    Optionals.withDefault (string "unit") (Optionals.map
      (lambda "p" $
        Logic.ifElse (Equality.equal (Lists.length $ var "ts") (int32 1))
          (Pairs.first $ var "p")
          (Strings.concat (list [
            string "prod (",
            Pairs.first $ var "p",
            string ") (",
            makeProdType @@ (Pairs.second $ var "p"),
            string ")"])))
      (Lists.uncons $ var "ts"))

-- | Build a nested Rocq pair-value textual expression.
-- `[b]` -> `"b"`; multi -> `"(pair (b1) ((pair (b2) (...))))"`.
-- Empty list defaults to `"tt"`.
makeProdVal :: TypedTermDefinition ([String] -> String)
makeProdVal = define "makeProdVal" $
  doc "Emit a nested `(pair (b1) (...))` textual value expression" $
  lambda "bs" $
    Optionals.withDefault (string "tt") (Optionals.map
      (lambda "p" $
        Logic.ifElse (Equality.equal (Lists.length $ var "bs") (int32 1))
          (Pairs.first $ var "p")
          (Strings.concat (list [
            string "(pair (",
            Pairs.first $ var "p",
            string ") (",
            makeProdVal @@ (Pairs.second $ var "p"),
            string "))"])))
      (Lists.uncons $ var "bs"))

-- | Build n projection expressions for a given bundle variable name.
-- n = 0: []; n = 1: [var]; n > 1: for each index 0..n-1, emit
-- `(fst v)`, `(fst (snd v))`, ..., `(snd (... (snd v)))`.
makeProjectionExprs :: TypedTermDefinition (I.Int32 -> String -> [String])
makeProjectionExprs = define "makeProjectionExprs" $
  doc "Emit the n projection expressions extracting each member of a nested pair bundle" $
  lambdas ["n", "bvar"] $
  "snds" <~ ("k" ~> "v" ~>
    Logic.ifElse (Equality.equal (var "k") (int32 0))
      (var "v")
      (var "snds" @@ (Math.sub (var "k") (int32 1)) @@
        (Strings.concat (list [string "(snd ", var "v", string ")"])))) $
  "mkProj" <~ ("i" ~> "total" ~> "v" ~>
    Logic.ifElse (Equality.equal (var "i") (int32 0))
      (Strings.concat (list [string "(fst ", var "v", string ")"]))
      (Logic.ifElse (Equality.equal (var "i") (Math.sub (var "total") (int32 1)))
        (var "snds" @@ var "i" @@ var "v")
        (Strings.concat (list [string "(fst ", var "snds" @@ var "i" @@ var "v", string ")"])))) $
    Logic.ifElse (Ordering.lte (var "n") (int32 0))
      (list ([] :: [TypedTerm String]))
      (Logic.ifElse (Equality.equal (var "n") (int32 1))
        (list [var "bvar"])
        (Lists.map
          ("i" ~> var "mkProj" @@ var "i" @@ var "n" @@ var "bvar")
          (Math.range (int32 0) (var "n"))))

-- | Build the return-type Rocq term for a type definition with the given
-- name and parameter-name list. Zero-param: just a qualified reference;
-- otherwise apply the type to each parameter name.
makeReturnType :: TypedTermDefinition (String -> [String] -> C.Term)
makeReturnType = define "makeReturnType" $
  doc "Return-type Rocq term: `TypeName` or `TypeName p1 p2 ...`" $
  lambdas ["typeName", "params"] $
    Logic.ifElse (Lists.isEmpty $ var "params")
      (RocqCoderSource.rocqTermQualid @@ var "typeName")
      (RocqCoderSource.rocqTermApp
        @@ (RocqCoderSource.rocqTermQualid @@ var "typeName")
        @@ (Lists.map (lambda "p" $ RocqCoderSource.rocqTermQualid @@ var "p") (var "params")))

-- | Build a single Rocq TypeBinder for a type parameter name.
makeTypeBinder :: TypedTermDefinition (String -> C.Binder)
makeTypeBinder = define "makeTypeBinder" $
  doc "Build a Rocq `(p : Type)` binder for a type parameter" $
  lambda "p" $ CSyntax.binderType $ CSyntax.typeBinders
    (list [RocqCoderSource.rocqName @@ var "p"])
    (CSyntax.type_ $ RocqCoderSource.rocqTermQualid @@ string "Type")

-- | Compute the full list of type-variable names and corresponding Rocq
-- binders for a term definition: union of the explicit scheme variables
-- with any `t0`/`t1`-like variables discovered in the body (only when the
-- scheme already has type parameters — monomorphic functions never hoist).
mkTypeBinders :: TypedTermDefinition (Term -> [Name] -> ([String], [C.Binder]))
mkTypeBinders = define "mkTypeBinders" $
  doc "Collect type-variable names and the Rocq binders needed for a term definition" $
  lambdas ["body", "typeVars"] $
  "schemeVarNames" <~ ((Sets.fromList $ Lists.map
    ("n" ~> unwrap _Name @@ var "n") (var "typeVars")) :: TypedTerm (S.Set String)) $
  "innerTypeVars" <~ Logic.ifElse (Lists.isEmpty $ var "typeVars")
    (Sets.empty :: TypedTerm (S.Set String))
    (RocqUtils.collectFreeTypeVars @@ var "body") $
  "explicit" <~ (Lists.map ("n" ~> unwrap _Name @@ var "n") (var "typeVars")) $
  "extras" <~ (Lists.filter
    ("nm" ~> Logic.not (Sets.member (var "nm") (var "schemeVarNames" :: TypedTerm (S.Set String))))
    (Sets.toList (var "innerTypeVars" :: TypedTerm (S.Set String)))) $
  "allTypeVarNames" <~ ((Lists.distinct :: TypedTerm [String] -> TypedTerm [String])
    (Lists.concat2 (var "explicit") (var "extras"))) $
  "binders" <~ Lists.map (lambda "v" $ makeTypeBinder @@ var "v") (var "allTypeVarNames") $
  pair (var "allTypeVarNames") (var "binders")

-- | Standard coder entry point: given the cross-module pre-pass results
-- and a single adapted module, produce the map from output file path to
-- generated Rocq source text. `moduleToRocq` either delegates to
-- `buildFullModule` or (for modules that exceed Rocq's practical
-- type-checking limits) emits an axiom-only stub via
-- `buildAxiomOnlyContent`.
moduleToRocq :: TypedTermDefinition (M.Map (String, String) String
                              -> M.Map String I.Int32
                              -> S.Set String
                              -> S.Set String
                              -> Module
                              -> [Definition]
                              -> M.Map String String)
moduleToRocq = define "moduleToRocq" $
  doc "Top-level driver: dispatch a module to either full-emission or axiom-only emission, producing (path, content) pairs" $
  lambdas ["fieldMap", "constrCounts", "ambiguousNames", "globalSanitizedAcc", "mod_", "defs"] $
  "nsStr" <~ (Packaging.unModuleName (Packaging.moduleName $ var "mod_")) $
  "path" <~ (namespaceToPath @@ var "nsStr") $
  "desc" <~ Optionals.match ((Optionals.bind (Packaging.moduleMetadata (var "mod_")) ("em" ~> Packaging.entityMetadataDescription (var "em")))) (string "") ("d" ~> Strings.concat (list [string "(* ", var "d", string " *)\n\n"])) $
  -- Modules known to blow up Rocq's type-checker; emit axiom stubs instead.
  "axiomOnlyModules" <~ (list [string "hydra.core.hoisting", string "hydra.core.inference"]) $
  "isAxiomOnly" <~ ((Lists.member :: TypedTerm String -> TypedTerm [String] -> TypedTerm Bool)
    (var "nsStr") (var "axiomOnlyModules")) $
  -- Extract type and term definitions from the adapted definition list.
  "typeDefs" <~ Optionals.givens (Lists.map
    ("def_" ~> match _Definition (var "def_") (Just (Phantoms.nothing :: TypedTerm (Maybe (String, Type)))) [
      _Definition_type>>: "td" ~> Phantoms.just $ pair
        (RocqUtils.localName @@ (unwrap _Name @@ (Packaging.typeDefinitionName $ var "td")))
        (Core.typeSchemeBody $ Packaging.typeDefinitionBody $ var "td")])
    (var "defs")) $
  "termDefs" <~ Optionals.givens (Lists.map
    ("def_" ~> match _Definition (var "def_")
      (Just (Phantoms.nothing :: TypedTerm (Maybe (String, (Term, ([Name], Maybe Type)))))) [
      _Definition_term>>: "td" ~>
        "msig" <~ (Packaging.termDefinitionSignature $ var "td") $
        "mts" <~ Optionals.map (asTerm Scoping.termSignatureToTypeScheme) (var "msig") $
        "vs" <~ Optionals.match (var "mts") (list ([] :: [TypedTerm Name])) ("ts" ~> Core.typeSchemeVariables $ var "ts") $
        "mty" <~ Optionals.map ("ts" ~> Core.typeSchemeBody $ var "ts") (var "mts") $
        Phantoms.just $ pair
          (RocqUtils.localName @@ (unwrap _Name @@ (Packaging.termDefinitionName $ var "td")))
          (pair
            (Packaging.termDefinitionBody $ var "td")
            (pair (var "vs") (var "mty")))])
    (var "defs")) $
  -- Local definition names (both type and term), used to extend the
  -- ambiguous-names set so that cross-module references to those names
  -- stay fully qualified.
  "localDefNames" <~ ((Sets.fromList $ Lists.concat2
    (Lists.map (lambda "nt" $ Pairs.first $ var "nt") (var "typeDefs"))
    (Lists.map (lambda "td" $ Pairs.first $ var "td") (var "termDefs"))) :: TypedTerm (S.Set String)) $
  "moduleAmbig" <~ ((Sets.union (var "ambiguousNames") (var "localDefNames")) :: TypedTerm (S.Set String)) $
  -- Construct the RocqEnvironment record that threads through every encoder.
  "env" <~ (record CE._RocqEnvironment [
    CE._RocqEnvironment_currentNamespace>>: var "nsStr",
    CE._RocqEnvironment_constructorCounts>>: var "constrCounts",
    CE._RocqEnvironment_ambiguousNames>>: var "moduleAmbig",
    CE._RocqEnvironment_sanitizedAccessors>>: var "globalSanitizedAcc"]) $
  Logic.ifElse (var "isAxiomOnly")
    (Maps.fromList (list [pair
      (var "path")
      (buildAxiomOnlyContent @@ var "env" @@ var "desc" @@ var "nsStr"
         @@ var "typeDefs" @@ var "termDefs" @@ var "mod_")]))
    (buildFullModule @@ var "env" @@ var "fieldMap" @@ var "mod_"
       @@ var "nsStr" @@ var "path" @@ var "desc" @@ var "typeDefs" @@ var "termDefs")






-- | Convert a dot-separated Hydra namespace into a relative file path,
-- using `/` as the directory separator and appending `.v`. For example,
-- `"hydra.core.print.model"` becomes `"hydra/print/core.v"`. The last dotted
-- segment becomes the file name; earlier segments become directories.
namespaceToPath :: TypedTermDefinition (String -> String)
namespaceToPath = define "namespaceToPath" $
  doc "Convert a Hydra namespace string (e.g. hydra.core.print.model) into a relative .v file path" $
  lambda "ns" $ lets [
    "parts">: Strings.splitOn (string ".") (var "ns"),
    "dirParts">: Optionals.withDefault (list ([] :: [TypedTerm String])) (Lists.init (var "parts")),
    "fileName">: Strings.concat (list [Optionals.withDefault (var "ns") (Lists.last (var "parts")), string ".v"])] $
    Logic.ifElse (Lists.isEmpty (var "dirParts"))
      (var "fileName")
      (Strings.concat (list [
        Strings.join (string "/") (var "dirParts"),
        string "/",
        var "fileName"]))

-- | Render the Require Import block: the standard imports followed by any
-- user-supplied dependency import sentences.
renderRequireImports :: TypedTermDefinition ([C.Sentence] -> String)
renderRequireImports = define "renderRequireImports" $
  doc "Pretty-print the standard-imports sentence followed by additional dependency imports" $
  lambda "depSentences" $
    renderSentences @@
      (Lists.cons (asTerm RocqCoderSource.standardImports) (var "depSentences"))

-- | Render a list of Rocq sentences as a textual Document via the Serde
-- layer, parenthesising and pretty-printing the resulting expression.
renderSentences :: TypedTermDefinition ([C.Sentence] -> String)
renderSentences = define "renderSentences" $
  doc "Pretty-print a Document containing the given Rocq sentences" $
  lambda "sentences" $
    Serialization.printExpr @@
      (Serialization.parenthesize @@
        (RocqSerdeSource.documentToExpr @@ (CSyntax.document $ var "sentences")))

-- | Replace every occurrence of the literal `"bundle_"` in a string with a
-- given replacement. Implemented by splitting on the sentinel and
-- intercalating with the replacement.
replaceBundle :: TypedTermDefinition (String -> String -> String)
replaceBundle = define "replaceBundle" $
  doc "Replace literal `bundle_` with the given replacement string" $
  lambdas ["s", "bname"] $
    Strings.join (var "bname") (Strings.splitOn (string "bundle_") (var "s"))
