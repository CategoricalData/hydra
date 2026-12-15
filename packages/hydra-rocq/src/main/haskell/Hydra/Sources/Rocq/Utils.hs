{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Pure helper functions for the Rocq code generator. These were previously
-- hand-written Haskell in `heads/haskell/.../Hydra/Rocq/Generate.hs`; this
-- module promotes them to DSL form so that the host-side Generate.hs shrinks
-- to an IO / per-module driver. See issue #337.

module Hydra.Sources.Rocq.Utils where

import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                   as Phantoms
import qualified Hydra.Core.Dsl.Lib.Eithers                as Eithers
import qualified Hydra.Core.Dsl.Lib.Equality               as Equality
import qualified Hydra.Core.Dsl.Lib.Ordering as Ordering
import qualified Hydra.Core.Dsl.Lib.Lists                  as Lists
import qualified Hydra.Core.Dsl.Lib.Logic                  as Logic
import qualified Hydra.Core.Dsl.Lib.Maps                   as Maps
import qualified Hydra.Core.Dsl.Lib.Math                   as Math
import qualified Hydra.Core.Dsl.Lib.Optionals                 as Optionals
import qualified Hydra.Core.Dsl.Lib.Pairs                  as Pairs
import qualified Hydra.Core.Dsl.Lib.Sets                   as Sets
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core                       as Core
import qualified Hydra.Core.Dsl.Packaging                       as Packaging
import qualified Hydra.Sources.Kernel.Terms.Formatting     as Formatting
import qualified Hydra.Sources.Kernel.Terms.Rewriting      as Rewriting
import qualified Hydra.Sources.Kernel.Terms.Sorting        as Sorting
import qualified Hydra.Sources.Kernel.Terms.Variables      as Variables
import qualified Hydra.Sources.Rocq.Language                as RocqLanguage
import           Prelude hiding ((++))
import qualified Data.Int                                  as I
import qualified Data.Map                                  as M
import qualified Data.Set                                  as S


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.rocq.utils"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> [
              Formatting.ns, ModuleName "hydra.core.lib.eithers", ModuleName "hydra.core.lib.equality",
              ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps",
              ModuleName "hydra.core.lib.math", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.ordering",
              ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.lib.strings",
              ModuleName "hydra.core.model", ModuleName "hydra.core.packaging",
              Rewriting.ns, Sorting.ns, Variables.ns, RocqLanguage.ns],
            moduleMetadata = descriptionMetadata (Just "Pure helpers for the Rocq code generator")}
  where
    definitions = [
      toDefinition buildConstructorCounts,
      toDefinition buildFieldMapping,
      toDefinition collectFreeTypeVars,
      toDefinition collectFreeTypeVarsInType,
      toDefinition collectFreeTypeVarsInTypeScheme,
      toDefinition collectLetBindings,
      toDefinition collectQualifiedNamesInTerm,
      toDefinition collectQualifiedNamesInType,
      toDefinition collectQualifiedNamesInTypeScheme,
      toDefinition collectSanitizedAccessors,
      toDefinition encodeMutualLetGroup,
      toDefinition eraseUnboundTypeVarDomains,
      toDefinition extractQualifiedNamespace,
      toDefinition extractTypeParams,
      toDefinition fieldCausesPositivityIssue,
      toDefinition hasPositivityIssue,
      toDefinition hasUnboundTypeVar,
      toDefinition isTypeLambdaTerm,
      toDefinition isTypeVarLike,
      toDefinition localName,
      toDefinition localNameRaw,
      toDefinition moduleDependencyNames,
      toDefinition normalizeInnerTypeLambdas,
      toDefinition processLetSCCs,
      toDefinition qualifiedFromName,
      toDefinition rebuildLets,
      toDefinition rebuildMutualLets,
      toDefinition reorderLetBindings,
      toDefinition rewriteTermFields,
      toDefinition sanitize,
      toDefinition sanitizePositivity,
      toDefinition sortTermDefsSCC,
      toDefinition sortTypeDefsSCC,
      toDefinition stripHydraFix,
      toDefinition targetsPolyName,
      toDefinition termRefs,
      toDefinition typeContainsGroupRef,
      toDefinition typeRefs,
      toDefinition typeToTerm]

-- | Build a map from union-type name to the number of its constructors. Used
-- by the encoder's union-eliminator to decide whether a match is exhaustive.
buildConstructorCounts :: TypedTermDefinition ([(String, Type)] -> M.Map String I.Int32)
buildConstructorCounts = define "buildConstructorCounts" $
  doc "Build a map from each union-type definition's name to its constructor count" $
  lambda "defs" $ (Maps.fromList $ Lists.concat $
    Lists.map (lambda "nt" $ lets [
      "name">: Pairs.first (var "nt"),
      "ty">: Pairs.second (var "nt"),
      "extracted">: extractTypeParams @@ var "ty",
      "bodyTy">: Pairs.second (var "extracted")] $
      match _Type (var "bodyTy") (Just $ list ([] :: [TypedTerm (String, I.Int32)])) [
        _Type_union>>: "fields" ~>
          list [pair (var "name") (Lists.length $ var "fields")]])
    (var "defs") :: TypedTerm (M.Map String I.Int32))

-- | Build a map from (qualifiedTypeName, bareFieldName) to a prefixed field
-- name like `typeName_fieldName`. Used to disambiguate Rocq record accessor
-- names across a multi-module kernel where plain Hydra field names collide.
buildFieldMapping :: TypedTermDefinition ([Module] -> M.Map (String, String) String)
buildFieldMapping = define "buildFieldMapping" $
  doc "Build a map keyed by (qualifiedTypeName, rawFieldName) producing the prefixed Rocq accessor name" $
  lambda "modules" $ (Maps.fromList $ Lists.concat $
    Lists.map (lambda "m" $ Lists.concat $
      Lists.map (lambda "def_" $
        match _Definition (var "def_") (Just $ list ([] :: [TypedTerm ((String, String), String)])) [
          _Definition_type>>: "td" ~> lets [
            "qname">: unwrap _Name @@ (Packaging.typeDefinitionName $ var "td"),
            "tname">: localName @@ var "qname",
            "ty">: Core.typeSchemeBody (Packaging.typeDefinitionBody $ var "td"),
            "extracted">: extractTypeParams @@ var "ty",
            "bodyTy">: Pairs.second (var "extracted")] $
            match _Type (var "bodyTy") (Just $ list ([] :: [TypedTerm ((String, String), String)])) [
              _Type_record>>: "fields" ~> Lists.map (lambda "ft" $ lets [
                "rawFn">: localNameRaw @@ (unwrap _Name @@ (Core.fieldTypeName $ var "ft")),
                "fn">: sanitize @@ var "rawFn",
                "prefixed">: Strings.concat (list [
                  Formatting.decapitalize @@ var "tname",
                  string "_",
                  var "fn"])] $
                pair (pair (var "qname") (var "rawFn")) (var "prefixed")) (var "fields")]])
        (Packaging.moduleDefinitions $ var "m"))
      (var "modules") :: TypedTerm (M.Map (String, String) String))

-- | Collect all free type-variable-like names referenced inside a Term,
-- recursing through lambda domains, type applications, let binding type
-- schemes, etc. Binding occurrences remove the bound name from the result
-- (both type lambdas and term lambdas whose parameter looks like `t<n>`).
collectFreeTypeVars :: TypedTermDefinition (Term -> S.Set String)
collectFreeTypeVars = define "collectFreeTypeVars" $
  doc "Collect the set of free type-variable-like names (t0, t1, ...) referenced anywhere inside a Term" $
  lambda "tm" $ match _Term (var "tm") (Just (Sets.empty :: TypedTerm (S.Set String))) [
    _Term_annotated>>: "at" ~>
      collectFreeTypeVars @@ (Core.annotatedTermBody $ var "at"),
    _Term_application>>: "app" ~> Sets.union
      (collectFreeTypeVars @@ (Core.applicationFunction $ var "app"))
      (collectFreeTypeVars @@ (Core.applicationArgument $ var "app")),
    _Term_cases>>: "cs" ~> Sets.union
      (Optionals.match (Core.caseStatementDefault $ var "cs") (Sets.empty :: TypedTerm (S.Set String)) (lambda "d" $ collectFreeTypeVars @@ var "d"))
      (Sets.unions $ Lists.map
        (lambda "f" $ collectFreeTypeVars @@ (Core.caseAlternativeHandler $ var "f"))
        (Core.caseStatementCases $ var "cs")),
    _Term_either>>: "e" ~> Eithers.either
      (lambda "l" $ collectFreeTypeVars @@ var "l")
      (lambda "r" $ collectFreeTypeVars @@ var "r")
      (var "e"),
    _Term_inject>>: "inj" ~>
      collectFreeTypeVars @@ (Core.fieldTerm $ Core.injectionField $ var "inj"),
    _Term_lambda>>: "lam" ~> lets [
      "paramName">: unwrap _Name @@ (Core.lambdaParameter $ var "lam"),
      "domVars">: Optionals.match (Core.lambdaDomain $ var "lam") (Sets.empty :: TypedTerm (S.Set String)) (lambda "dty" $ collectFreeTypeVarsInType @@ var "dty"),
      "bodyVars">: collectFreeTypeVars @@ (Core.lambdaBody $ var "lam"),
      "allVars">: (Sets.union (var "domVars") (var "bodyVars") :: TypedTerm (S.Set String))] $
      Logic.ifElse (isTypeVarLike @@ var "paramName")
        (Sets.delete (var "paramName" :: TypedTerm String) (var "allVars"))
        (var "allVars"),
    _Term_let>>: "lt" ~> lets [
      "bindVars">: (Sets.unions $ Lists.map
        (lambda "b" $ Sets.union
          (collectFreeTypeVars @@ (Core.bindingTerm $ var "b"))
          (Optionals.match (Core.bindingTypeScheme $ var "b") (Sets.empty :: TypedTerm (S.Set String)) (lambda "sch" $ collectFreeTypeVarsInTypeScheme @@ var "sch")))
        (Core.letBindings $ var "lt") :: TypedTerm (S.Set String))] $
      (Sets.union (var "bindVars") (collectFreeTypeVars @@ (Core.letBody $ var "lt")) :: TypedTerm (S.Set String)),
    _Term_list>>: "xs" ~> (Sets.unions $
      Lists.map (lambda "el" $ collectFreeTypeVars @@ var "el") (var "xs") :: TypedTerm (S.Set String)),
    _Term_optional>>: "mt" ~> Optionals.match (var "mt") (Sets.empty :: TypedTerm (S.Set String)) (lambda "el" $ collectFreeTypeVars @@ var "el"),
    _Term_pair>>: "p" ~> (Sets.union
      (collectFreeTypeVars @@ Pairs.first (var "p"))
      (collectFreeTypeVars @@ Pairs.second (var "p")) :: TypedTerm (S.Set String)),
    _Term_record>>: "r" ~> (Sets.unions $
      Lists.map
        (lambda "f" $ collectFreeTypeVars @@ (Core.fieldTerm $ var "f"))
        (Core.recordFields $ var "r") :: TypedTerm (S.Set String)),
    _Term_set>>: "s" ~> (Sets.unions $
      Lists.map (lambda "el" $ collectFreeTypeVars @@ var "el") (Sets.toList (var "s" :: TypedTerm (S.Set Term))) :: TypedTerm (S.Set String)),
    _Term_typeApplication>>: "ta" ~>
      collectFreeTypeVars @@ (Core.typeApplicationTermBody $ var "ta"),
    _Term_typeLambda>>: "tl" ~>
      Sets.delete (unwrap _Name @@ (Core.typeLambdaParameter $ var "tl"))
        (collectFreeTypeVars @@ (Core.typeLambdaBody $ var "tl")),
    _Term_wrap>>: "wt" ~>
      collectFreeTypeVars @@ (Core.wrappedTermBody $ var "wt")]

-- | Collect free type-variable-like names (e.g. `t0`, `t1`) from a Type.
-- Used by the inner-term transformations to detect type parameters that
-- escape their binders and must be rebound at a higher forall.
collectFreeTypeVarsInType :: TypedTermDefinition (Type -> S.Set String)
collectFreeTypeVarsInType = define "collectFreeTypeVarsInType" $
  doc "Collect names of type-variable-like references (t0, t1, ...) inside a Type" $
  lambda "ty" $ match _Type (var "ty") (Just (Sets.empty :: TypedTerm (S.Set String))) [
    _Type_annotated>>: "at" ~>
      collectFreeTypeVarsInType @@ (Core.annotatedTypeBody $ var "at"),
    _Type_application>>: "app" ~> Sets.union
      (collectFreeTypeVarsInType @@ (Core.applicationTypeFunction $ var "app"))
      (collectFreeTypeVarsInType @@ (Core.applicationTypeArgument $ var "app")),
    _Type_forall>>: "ft" ~>
      collectFreeTypeVarsInType @@ (Core.forallTypeBody $ var "ft"),
    _Type_function>>: "ft" ~> Sets.union
      (collectFreeTypeVarsInType @@ (Core.functionTypeDomain $ var "ft"))
      (collectFreeTypeVarsInType @@ (Core.functionTypeCodomain $ var "ft")),
    _Type_list>>: "t" ~> collectFreeTypeVarsInType @@ var "t",
    _Type_map>>: "mt" ~> Sets.union
      (collectFreeTypeVarsInType @@ (Core.mapTypeKeys $ var "mt"))
      (collectFreeTypeVarsInType @@ (Core.mapTypeValues $ var "mt")),
    _Type_optional>>: "t" ~> collectFreeTypeVarsInType @@ var "t",
    _Type_pair>>: "pt" ~> Sets.union
      (collectFreeTypeVarsInType @@ (Core.pairTypeFirst $ var "pt"))
      (collectFreeTypeVarsInType @@ (Core.pairTypeSecond $ var "pt")),
    _Type_record>>: "fields" ~> (Sets.unions $
      Lists.map (lambda "f" $ collectFreeTypeVarsInType @@ (Core.fieldTypeType $ var "f")) (var "fields") :: TypedTerm (S.Set String)),
    _Type_set>>: "t" ~> collectFreeTypeVarsInType @@ var "t",
    _Type_union>>: "fields" ~> (Sets.unions $
      Lists.map (lambda "f" $ collectFreeTypeVarsInType @@ (Core.fieldTypeType $ var "f")) (var "fields") :: TypedTerm (S.Set String)),
    _Type_variable>>: "n" ~> lets [
      "nm">: unwrap _Name @@ var "n"] $
      Logic.ifElse (isTypeVarLike @@ var "nm")
        (Sets.singleton (var "nm"))
        (Sets.empty :: TypedTerm (S.Set String)),
    _Type_wrap>>: "wt" ~> collectFreeTypeVarsInType @@ var "wt"]

-- | Collect free type-variable-like names from a TypeScheme: both the
-- explicitly quantified variables (if they look like `t0`) and any such
-- references inside the body type.
collectFreeTypeVarsInTypeScheme :: TypedTermDefinition (TypeScheme -> S.Set String)
collectFreeTypeVarsInTypeScheme = define "collectFreeTypeVarsInTypeScheme" $
  doc "Collect type-variable-like names declared or referenced by a TypeScheme" $
  lambda "ts" $ lets [
    "explicit">: (Sets.fromList $ Lists.map (lambda "n" $ unwrap _Name @@ var "n") $
      Lists.filter (lambda "n" $ isTypeVarLike @@ (unwrap _Name @@ var "n"))
        (Core.typeSchemeVariables $ var "ts") :: TypedTerm (S.Set String))] $
    Sets.union (var "explicit") (collectFreeTypeVarsInType @@ (Core.typeSchemeBody $ var "ts"))

-- | Peel off consecutive TermLet wrappers from a term, returning the flat
-- list of all their bindings (in source order) and the final innermost body.
-- Hydra emits nested single-binding lets where Haskell's mutual let would
-- have appeared, and this helper recovers the flat binding group so that
-- SCC-based reordering can be applied to it.
collectLetBindings :: TypedTermDefinition (Term -> ([Binding], Term))
collectLetBindings = define "collectLetBindings" $
  doc "Flatten consecutive TermLet wrappers into (bindings, innermostBody)" $
  lambda "tm" $ match _Term (var "tm") (Just $ pair (list ([] :: [TypedTerm Binding])) (var "tm")) [
    _Term_let>>: "lt" ~> lets [
      "rest">: collectLetBindings @@ (Core.letBody $ var "lt")] $
      pair
        (Lists.concat2 (Core.letBindings $ var "lt") (Pairs.first $ var "rest"))
        (Pairs.second $ var "rest")]

-- | Walk a Hydra Term and collect every qualified Name occurrence. Also
-- recurses into type annotations and type applications so that qualified
-- type-level references are picked up.
collectQualifiedNamesInTerm :: TypedTermDefinition (Term -> S.Set String)
collectQualifiedNamesInTerm = define "collectQualifiedNamesInTerm" $
  doc "Collect the set of qualified Name strings that a Hydra Term references" $
  lambda "tm" $ match _Term (var "tm") (Just (Sets.empty :: TypedTerm (S.Set String))) [
    _Term_annotated>>: "at" ~>
      collectQualifiedNamesInTerm @@ (Core.annotatedTermBody $ var "at"),
    _Term_application>>: "app" ~> Sets.union
      (collectQualifiedNamesInTerm @@ (Core.applicationFunction $ var "app"))
      (collectQualifiedNamesInTerm @@ (Core.applicationArgument $ var "app")),
    _Term_cases>>: "cs" ~> Sets.union
      (qualifiedFromName @@ (Core.caseStatementTypeName $ var "cs"))
      (Sets.union
        (Sets.unions $ Lists.map
          (lambda "f" $ collectQualifiedNamesInTerm @@ (Core.caseAlternativeHandler $ var "f"))
          (Core.caseStatementCases $ var "cs"))
        (Optionals.match (Core.caseStatementDefault $ var "cs") (Sets.empty :: TypedTerm (S.Set String)) (lambda "d" $ collectQualifiedNamesInTerm @@ var "d"))),
    _Term_either>>: "e" ~> Eithers.either
      (lambda "l" $ collectQualifiedNamesInTerm @@ var "l")
      (lambda "r" $ collectQualifiedNamesInTerm @@ var "r")
      (var "e"),
    _Term_inject>>: "inj" ~> Sets.union
      (qualifiedFromName @@ (Core.injectionTypeName $ var "inj"))
      (collectQualifiedNamesInTerm @@ (Core.fieldTerm $ Core.injectionField $ var "inj")),
    _Term_lambda>>: "lam" ~> Sets.union
      (Optionals.match (Core.lambdaDomain $ var "lam") (Sets.empty :: TypedTerm (S.Set String)) (lambda "domTy" $ collectQualifiedNamesInType @@ var "domTy"))
      (collectQualifiedNamesInTerm @@ (Core.lambdaBody $ var "lam")),
    _Term_let>>: "lt" ~> Sets.union
      (Sets.unions $ Lists.map
        (lambda "b" $ collectQualifiedNamesInTerm @@ (Core.bindingTerm $ var "b"))
        (Core.letBindings $ var "lt"))
      (collectQualifiedNamesInTerm @@ (Core.letBody $ var "lt")),
    _Term_list>>: "xs" ~> (Sets.unions $
      Lists.map (lambda "el" $ collectQualifiedNamesInTerm @@ var "el") (var "xs") :: TypedTerm (S.Set String)),
    _Term_optional>>: "mt" ~> Optionals.match (var "mt") (Sets.empty :: TypedTerm (S.Set String)) (lambda "el" $ collectQualifiedNamesInTerm @@ var "el"),
    _Term_pair>>: "p" ~> Sets.union
      (collectQualifiedNamesInTerm @@ Pairs.first (var "p"))
      (collectQualifiedNamesInTerm @@ Pairs.second (var "p")),
    _Term_record>>: "r" ~> Sets.union
      (qualifiedFromName @@ (Core.recordTypeName $ var "r"))
      (Sets.unions $ Lists.map
        (lambda "f" $ collectQualifiedNamesInTerm @@ (Core.fieldTerm $ var "f"))
        (Core.recordFields $ var "r")),
    _Term_typeApplication>>: "ta" ~> Sets.union
      (collectQualifiedNamesInTerm @@ (Core.typeApplicationTermBody $ var "ta"))
      (collectQualifiedNamesInType @@ (Core.typeApplicationTermType $ var "ta")),
    _Term_typeLambda>>: "tl" ~>
      collectQualifiedNamesInTerm @@ (Core.typeLambdaBody $ var "tl"),
    _Term_variable>>: "n" ~> qualifiedFromName @@ var "n",
    _Term_wrap>>: "wt" ~>
      collectQualifiedNamesInTerm @@ (Core.wrappedTermBody $ var "wt")]

-- | Walk a Hydra Type and collect every qualified Name occurrence (a
-- cross-module reference).
collectQualifiedNamesInType :: TypedTermDefinition (Type -> S.Set String)
collectQualifiedNamesInType = define "collectQualifiedNamesInType" $
  doc "Collect the set of qualified Name strings that a Hydra Type references" $
  lambda "ty" $ match _Type (var "ty") (Just (Sets.empty :: TypedTerm (S.Set String))) [
    _Type_annotated>>: "at" ~>
      collectQualifiedNamesInType @@ (Core.annotatedTypeBody $ var "at"),
    _Type_application>>: "app" ~> Sets.union
      (collectQualifiedNamesInType @@ (Core.applicationTypeFunction $ var "app"))
      (collectQualifiedNamesInType @@ (Core.applicationTypeArgument $ var "app")),
    _Type_either>>: "et" ~> Sets.union
      (collectQualifiedNamesInType @@ (Core.eitherTypeLeft $ var "et"))
      (collectQualifiedNamesInType @@ (Core.eitherTypeRight $ var "et")),
    _Type_forall>>: "ft" ~>
      collectQualifiedNamesInType @@ (Core.forallTypeBody $ var "ft"),
    _Type_function>>: "ft" ~> Sets.union
      (collectQualifiedNamesInType @@ (Core.functionTypeDomain $ var "ft"))
      (collectQualifiedNamesInType @@ (Core.functionTypeCodomain $ var "ft")),
    _Type_list>>: "t" ~> collectQualifiedNamesInType @@ var "t",
    _Type_map>>: "mt" ~> Sets.union
      (collectQualifiedNamesInType @@ (Core.mapTypeKeys $ var "mt"))
      (collectQualifiedNamesInType @@ (Core.mapTypeValues $ var "mt")),
    _Type_optional>>: "t" ~> collectQualifiedNamesInType @@ var "t",
    _Type_pair>>: "pt" ~> Sets.union
      (collectQualifiedNamesInType @@ (Core.pairTypeFirst $ var "pt"))
      (collectQualifiedNamesInType @@ (Core.pairTypeSecond $ var "pt")),
    _Type_record>>: "fields" ~> (Sets.unions $
      Lists.map (lambda "f" $ collectQualifiedNamesInType @@ (Core.fieldTypeType $ var "f")) (var "fields") :: TypedTerm (S.Set String)),
    _Type_set>>: "t" ~> collectQualifiedNamesInType @@ var "t",
    _Type_union>>: "fields" ~> (Sets.unions $
      Lists.map (lambda "f" $ collectQualifiedNamesInType @@ (Core.fieldTypeType $ var "f")) (var "fields") :: TypedTerm (S.Set String)),
    _Type_variable>>: "n" ~> qualifiedFromName @@ var "n",
    _Type_wrap>>: "wt" ~> collectQualifiedNamesInType @@ var "wt"]

-- | Walk a Hydra TypeScheme, collecting qualified Names from its body type.
collectQualifiedNamesInTypeScheme :: TypedTermDefinition (TypeScheme -> S.Set String)
collectQualifiedNamesInTypeScheme = define "collectQualifiedNamesInTypeScheme" $
  doc "Collect qualified Name strings from a TypeScheme's body, after stripping forall binders" $
  lambda "ts" $ lets [
    "extracted">: extractTypeParams @@ (Core.typeSchemeBody $ var "ts"),
    "body">: Pairs.second (var "extracted")] $
    collectQualifiedNamesInType @@ var "body"

-- | Collect the names of accessor functions generated for fields that were
-- sanitized away due to positivity issues. These names look like
-- `typeName_fieldName` (with the type name decapitalized and the field name
-- sanitized against Rocq reserved words). The Rocq encoder replaces references
-- to these accessors with `hydra_unreachable`.
collectSanitizedAccessors :: TypedTermDefinition ([(Bool, [(String, Type)])] -> S.Set String)
collectSanitizedAccessors = define "collectSanitizedAccessors" $
  doc "Return the set of decapitalized, sanitized accessor names whose fields were replaced with unit due to positivity issues" $
  lambda "typeGroups" $ (Sets.fromList $ Lists.concat $
    Lists.map (lambda "group" $ lets [
      "defs">: Pairs.second (var "group"),
      "groupNames">: (Sets.fromList $ Lists.map (lambda "nt" $ Pairs.first (var "nt")) (var "defs") :: TypedTerm (S.Set String))] $
      Logic.ifElse (hasPositivityIssue @@ var "groupNames" @@ var "defs")
        (Lists.concat $ Lists.map (lambda "nt" $ lets [
          "typeName">: Pairs.first (var "nt"),
          "ty">: Pairs.second (var "nt"),
          "extracted">: extractTypeParams @@ var "ty",
          "bodyTy">: Pairs.second (var "extracted")] $
          match _Type (var "bodyTy") (Just $ list ([] :: [TypedTerm String])) [
            _Type_record>>: "fields" ~>
              Optionals.givens $ Lists.map (lambda "f" $
                Logic.ifElse (fieldCausesPositivityIssue @@ var "groupNames" @@ (Core.fieldTypeType $ var "f"))
                  (Phantoms.just $ Strings.concat (list [
                    Formatting.decapitalize @@ var "typeName",
                    string "_",
                    sanitize @@ (localName @@ (unwrap _Name @@ (Core.fieldTypeName $ var "f")))]))
                  (Phantoms.nothing :: TypedTerm (Maybe String)))
                (var "fields")]) (var "defs"))
        (list ([] :: [TypedTerm String])))
      (var "typeGroups") :: TypedTerm (S.Set String))

-- | Encode a mutually recursive group of let bindings via hydra_fix bundling.
-- For a group of `n` bindings, emits a single outer let binding
-- `hydra_mutual_bundle_` whose value is a `hydra_fix` over a nested pair of
-- the bindings' (stripped) terms, followed by `n` projection lets that
-- restore access to each individual binding name. See the hand-written
-- original in `heads/haskell/.../Hydra/Rocq/Generate.hs` for the emitted
-- Rocq shape.
encodeMutualLetGroup :: TypedTermDefinition ([Binding] -> Term -> Term)
encodeMutualLetGroup = define "encodeMutualLetGroup" $
  doc "Wrap a mutually recursive binding group in a hydra_fix nested-pair bundle with per-name projection lets" $
  lambdas ["grp", "body"] $
  "n" <~ Lists.length (var "grp") $
  "bundleName" <~ (wrap _Name (string "hydra_mutual_bundle_")) $
  "bundleInner" <~ (wrap _Name (string "hydra_mutual_b_")) $
  "innerBundleVar" <~ (Core.termVariable $ var "bundleInner") $
  "outerBundleVar" <~ (Core.termVariable $ var "bundleName") $
  -- appVar fname v = TermApplication (TermVariable fname) v
  "appVar" <~ ("fname" ~> "v" ~> Core.termApplication $ Core.application
    (Core.termVariable $ wrap _Name (var "fname"))
    (var "v")) $
  -- nestedSecond k v: apply pairs.second k times to v
  "nestedSecond" <~ ("k" ~> "v" ~>
    Logic.ifElse (Equality.equal (var "k") (int32 0))
      (var "v")
      (var "appVar" @@ (string "pairs.second") @@
        (var "nestedSecond" @@ (Math.sub (var "k") (int32 1)) @@ var "v"))) $
  -- mkProj bvar i: projection expression for the i-th of n bindings
  "mkProj" <~ ("bvar" ~> "i" ~>
    Logic.ifElse (Equality.equal (var "i") (Math.sub (var "n") (int32 1)))
      (var "nestedSecond" @@ var "i" @@ var "bvar")
      (var "appVar" @@ (string "pairs.first") @@
        (var "nestedSecond" @@ var "i" @@ var "bvar"))) $
  -- Build projection bindings for a given bundle variable
  "mkProjBindings" <~ ("bvar" ~>
    Lists.map ("ib" ~>
      "i" <~ Pairs.first (var "ib") $
      "b" <~ Pairs.second (var "ib") $
      Core.binding
        (Core.bindingName $ var "b")
        (var "mkProj" @@ var "bvar" @@ var "i")
        (Core.bindingTypeScheme $ var "b"))
      (Lists.zip
        (Math.range (int32 0) (var "n"))
        (var "grp"))) $
  "innerProjBindings" <~ (var "mkProjBindings" @@ var "innerBundleVar") $
  "outerProjBindings" <~ (var "mkProjBindings" @@ var "outerBundleVar") $
  -- Strip per-binding hydra_fix wrappers (they're replaced by the bundle's fixpoint)
  "strippedBindings" <~ Lists.map
    ("b" ~> Core.binding
      (Core.bindingName $ var "b")
      (stripHydraFix @@ (Core.bindingName $ var "b") @@ (Core.bindingTerm $ var "b"))
      (Core.bindingTypeScheme $ var "b"))
    (var "grp") $
  -- Build a nested pair from the stripped binding terms
  "mkPair" <~ ("ts" ~>
    Optionals.withDefault (Core.termVariable $ wrap _Name (string "tt")) (Optionals.map
      (lambda "p" $
        Logic.ifElse (Equality.equal (Lists.length (var "ts")) (int32 1))
          (Pairs.first (var "p"))
          (Core.termPair $ pair
            (Pairs.first (var "p"))
            (var "mkPair" @@ (Pairs.second (var "p")))))
      (Lists.uncons (var "ts")))) $
  "pairExpr" <~ (var "mkPair" @@
    Lists.map ("b" ~> Core.bindingTerm $ var "b") (var "strippedBindings")) $
  "fixBody" <~ (rebuildLets @@ var "innerProjBindings" @@ var "pairExpr") $
  "fixTerm" <~ (Core.termApplication $ Core.application
    (Core.termVariable $ wrap _Name (string "hydra_fix"))
    (Core.termLambda $ Core.lambda (var "bundleInner")
      (Phantoms.nothing :: TypedTerm (Maybe Type))
      (var "fixBody"))) $
  "bundleBinding" <~ Core.binding (var "bundleName") (var "fixTerm")
    (Phantoms.nothing :: TypedTerm (Maybe TypeScheme)) $
  Core.termLet $ Core.let_
    (list [var "bundleBinding"])
    (rebuildLets @@ var "outerProjBindings" @@ var "body")

-- | Erase lambda domain types that reference type-variable-like names not
-- present in the current bound set. These spurious domains are artifacts of
-- Hydra's generic type inference; erasing them lets Rocq reinfer a concrete
-- domain. Term lambdas whose domain is `TypeVariable "Type"` introduce a
-- fresh type binder and extend the bound set before recursing into the body.
eraseUnboundTypeVarDomains :: TypedTermDefinition (S.Set String -> Term -> Term)
eraseUnboundTypeVarDomains = define "eraseUnboundTypeVarDomains" $
  doc "Erase lambda domain annotations referencing unbound type variables; recurse under new type binders" $
  "initialBound" ~> "term0" ~>
  "eraseIfUnbound" <~ ("bound" ~> "mdom" ~>
    Optionals.match (var "mdom") (Phantoms.nothing :: TypedTerm (Maybe Type)) ("ty" ~> Logic.ifElse (hasUnboundTypeVar @@ var "bound" @@ var "ty")
        (Phantoms.nothing :: TypedTerm (Maybe Type))
        (Phantoms.just $ var "ty"))) $
  "f" <~ ("recurse" ~> "bound" ~> "term" ~>
    match _Term (var "term") (Just $ var "recurse" @@ var "bound" @@ var "term") [
      _Term_lambda>>: "lam" ~>
        "paramName" <~ (unwrap _Name @@ (Core.lambdaParameter $ var "lam")) $
        "dom" <~ (Core.lambdaDomain $ var "lam") $
        "isTypeParam" <~ Optionals.match (var "dom") (boolean False) ("d" ~> match _Type (var "d") (Just (boolean False)) [
            _Type_variable>>: "v" ~>
              Equality.equal (unwrap _Name @@ var "v") (string "Type")]) $
        "bound2" <~ Logic.ifElse
          (Logic.and (var "isTypeParam") (isTypeVarLike @@ var "paramName"))
          (Sets.insert (var "paramName" :: TypedTerm String) (var "bound"))
          (var "bound") $
        Core.termLambda $ Core.lambda
          (Core.lambdaParameter $ var "lam")
          (var "eraseIfUnbound" @@ var "bound" @@ var "dom")
          (var "f" @@ var "recurse" @@ var "bound2" @@ (Core.lambdaBody $ var "lam"))]) $
  Rewriting.rewriteTermWithContext @@ var "f" @@ var "initialBound" @@ var "term0"

-- | Extract the qualified-namespace part of a Hydra Name string.
-- `"hydra.core.model.Term_Literal"` -> `"hydra.core.model"`.
-- `"hydra.core.lib.strings.concat"` -> `"hydra.core.lib.strings"`.
-- Names without at least one dot are returned unchanged.
extractQualifiedNamespace :: TypedTermDefinition (String -> String)
extractQualifiedNamespace = define "extractQualifiedNamespace" $
  doc "Extract the namespace (everything except the last dot-separated component) from a qualified Hydra name" $
  lambda "s" $ lets [
    "parts">: Strings.splitOn (string ".") (var "s")] $
    Logic.ifElse (Ordering.gte (Lists.length (var "parts")) (int32 2))
      (Strings.join (string ".") (Optionals.withDefault (list ([] :: [TypedTerm String])) (Lists.init (var "parts"))))
      (var "s")

-- | Extract the leading forall-bound parameter names from a type, returning
-- the remaining body.
extractTypeParams :: TypedTermDefinition (Type -> ([String], Type))
extractTypeParams = define "extractTypeParams" $
  doc "Peel off leading forall binders, returning the list of parameter names and the inner body type" $
  lambda "ty" $ match _Type (var "ty") (Just (pair (list ([] :: [TypedTerm String])) (var "ty"))) [
    _Type_forall>>: "ft" ~> lets [
      "param">: unwrap _Name @@ (Core.forallTypeParameter $ var "ft"),
      "rest">: extractTypeParams @@ (Core.forallTypeBody $ var "ft")] $
      pair (Lists.cons (var "param") (Pairs.first $ var "rest")) (Pairs.second $ var "rest"),
    _Type_annotated>>: "at" ~>
      extractTypeParams @@ (Core.annotatedTypeBody $ var "at")]

-- | Does a field's type cause a strict-positivity violation with respect to
-- the given group? A violation occurs when any group member appears in the
-- domain of a function type, recursively descending through annotations,
-- foralls, wrappers, and function codomains.
fieldCausesPositivityIssue :: TypedTermDefinition (S.Set String -> Type -> Bool)
fieldCausesPositivityIssue = define "fieldCausesPositivityIssue" $
  doc "Return True if the field type contains a function whose domain mentions a group member" $
  lambdas ["groupNames", "fty"] $ match _Type (var "fty") (Just (boolean False)) [
    _Type_function>>: "ft" ~> Logic.or
      (typeContainsGroupRef @@ var "groupNames" @@ (Core.functionTypeDomain $ var "ft"))
      (fieldCausesPositivityIssue @@ var "groupNames" @@ (Core.functionTypeCodomain $ var "ft")),
    _Type_annotated>>: "at" ~>
      fieldCausesPositivityIssue @@ var "groupNames" @@ (Core.annotatedTypeBody $ var "at"),
    _Type_forall>>: "ft" ~>
      fieldCausesPositivityIssue @@ var "groupNames" @@ (Core.forallTypeBody $ var "ft"),
    _Type_wrap>>: "wt" ~>
      fieldCausesPositivityIssue @@ var "groupNames" @@ var "wt"]

-- | Does a mutual group of type definitions contain any field that causes a
-- strict-positivity violation?
hasPositivityIssue :: TypedTermDefinition (S.Set String -> [(String, Type)] -> Bool)
hasPositivityIssue = define "hasPositivityIssue" $
  doc "Return True if any definition in the group has a record/union field whose type causes a positivity violation" $
  lambdas ["groupNames", "defs"] $
    Lists.foldl
      (lambdas ["acc", "nt"] $ Logic.or (var "acc") $ lets [
        "ty">: Pairs.second (var "nt"),
        "extracted">: extractTypeParams @@ var "ty",
        "bodyTy">: Pairs.second (var "extracted")] $
        match _Type (var "bodyTy") (Just (boolean False)) [
          _Type_record>>: "fields" ~>
            Lists.foldl
              (lambdas ["acc2", "f"] $ Logic.or (var "acc2")
                (fieldCausesPositivityIssue @@ var "groupNames" @@ (Core.fieldTypeType $ var "f")))
              (boolean False)
              (var "fields"),
          _Type_union>>: "fields" ~>
            Lists.foldl
              (lambdas ["acc2", "f"] $ Logic.or (var "acc2")
                (fieldCausesPositivityIssue @@ var "groupNames" @@ (Core.fieldTypeType $ var "f")))
              (boolean False)
              (var "fields")])
      (boolean False)
      (var "defs")

-- | Does a Type reference any type-variable-like name (e.g. `t0`) that is
-- NOT in the given set of bound type variables?
hasUnboundTypeVar :: TypedTermDefinition (S.Set String -> Type -> Bool)
hasUnboundTypeVar = define "hasUnboundTypeVar" $
  doc "Return True if the type mentions a t<digits> variable not present in the given set" $
  lambdas ["bound", "ty"] $ match _Type (var "ty") (Just (boolean False)) [
    _Type_annotated>>: "at" ~>
      hasUnboundTypeVar @@ var "bound" @@ (Core.annotatedTypeBody $ var "at"),
    _Type_application>>: "app" ~> Logic.or
      (hasUnboundTypeVar @@ var "bound" @@ (Core.applicationTypeFunction $ var "app"))
      (hasUnboundTypeVar @@ var "bound" @@ (Core.applicationTypeArgument $ var "app")),
    _Type_function>>: "ft" ~> Logic.or
      (hasUnboundTypeVar @@ var "bound" @@ (Core.functionTypeDomain $ var "ft"))
      (hasUnboundTypeVar @@ var "bound" @@ (Core.functionTypeCodomain $ var "ft")),
    _Type_list>>: "t" ~> hasUnboundTypeVar @@ var "bound" @@ var "t",
    _Type_map>>: "mt" ~> Logic.or
      (hasUnboundTypeVar @@ var "bound" @@ (Core.mapTypeKeys $ var "mt"))
      (hasUnboundTypeVar @@ var "bound" @@ (Core.mapTypeValues $ var "mt")),
    _Type_optional>>: "t" ~> hasUnboundTypeVar @@ var "bound" @@ var "t",
    _Type_pair>>: "pt" ~> Logic.or
      (hasUnboundTypeVar @@ var "bound" @@ (Core.pairTypeFirst $ var "pt"))
      (hasUnboundTypeVar @@ var "bound" @@ (Core.pairTypeSecond $ var "pt")),
    _Type_set>>: "t" ~> hasUnboundTypeVar @@ var "bound" @@ var "t",
    _Type_variable>>: "n" ~> lets [
      "nm">: unwrap _Name @@ var "n"] $
      Logic.and (isTypeVarLike @@ var "nm")
                (Logic.not (Sets.member (var "nm" :: TypedTerm String) (var "bound")))]

-- | Is this Term a TermTypeLambda (after peeling TermAnnotated wrappers)?
-- Used to detect let-bindings whose body starts with a type lambda so that
-- the binding gets converted into a polymorphic value at Rocq emission time.
isTypeLambdaTerm :: TypedTermDefinition (Term -> Bool)
isTypeLambdaTerm = define "isTypeLambdaTerm" $
  doc "Return True if a Term (possibly under TermAnnotated wrappers) is a TermTypeLambda" $
  lambda "tm" $ match _Term (var "tm") (Just (boolean False)) [
    _Term_annotated>>: "at" ~>
      isTypeLambdaTerm @@ (Core.annotatedTermBody $ var "at"),
    _Term_typeLambda>>: constant (boolean True)]

-- | Does a name look like a Hydra-generated type variable (`t0`, `t1`, ...)?
isTypeVarLike :: TypedTermDefinition (String -> Bool)
isTypeVarLike = define "isTypeVarLike" $
  doc "Return True if the string is of the form `t<digits>` with at least one digit" $
  lambda "s" $ lets [
    "chars">: Strings.toList (var "s")] $
    Optionals.withDefault (boolean False) (Optionals.map
      (lambda "p" $ lets [
        "firstCh">: Pairs.first (var "p"),
        "rest">: Pairs.second (var "p")] $
        Logic.ifElse (Logic.not (Equality.equal (var "firstCh") (int32 116)))
          (boolean False)
          (Logic.and (Logic.not (Lists.isEmpty (var "rest")))
                    (Lists.foldl
                      (lambdas ["acc", "c"] $ Logic.and (var "acc")
                        (Logic.and (Ordering.gte (var "c") (int32 48))
                                   (Ordering.lte (var "c") (int32 57))))
                      (boolean True)
                      (var "rest"))))
      (Lists.uncons (var "chars")))

-- | Take the last dot-separated segment of a qualified Hydra name and sanitise
-- it against Rocq's stripped-reserved-words list.
localName :: TypedTermDefinition (String -> String)
localName = define "localName" $
  doc "Return the last dot-separated segment of a qualified Hydra name, sanitised via `sanitize`" $
  lambda "s" $ lets [
    "parts">: Strings.splitOn (string ".") (var "s"),
    "raw">: Optionals.withDefault (var "s") (Lists.last (var "parts"))] $
    sanitize @@ var "raw"

-- | Take the last dot-separated segment of a qualified Hydra name, without
-- sanitizing it against Rocq reserved words. Used when the raw field name is
-- needed as a map key; contrast with `localName` which sanitizes.
localNameRaw :: TypedTermDefinition (String -> String)
localNameRaw = define "localNameRaw" $
  doc "Return the last dot-separated segment of a qualified Hydra name, unsanitized" $
  lambda "s" $ lets [
    "parts">: Strings.splitOn (string ".") (var "s")] $
    Optionals.withDefault (var "s") (Lists.last (var "parts"))

-- | Collect the dependency namespaces of a Hydra Module, minus the module's
-- own namespace, deduplicated while preserving first-occurrence order.
moduleDependencyNames :: TypedTermDefinition (Module -> [String])
moduleDependencyNames = define "moduleDependencyNames" $
  doc "Return the deduplicated list of dependency namespace strings for a Module, excluding its own namespace" $
  lambda "m" $ lets [
    "allDeps">: Lists.map (lambda "dep" $ Packaging.unModuleName (Packaging.moduleDependencyModule (var "dep"))) (Packaging.moduleDependencies (var "m")),
    "ownNs">: Packaging.unModuleName (Packaging.moduleName (var "m")),
    "filtered">: Lists.filter (lambda "s" $ Logic.not (Equality.equal (var "s") (var "ownNs"))) (var "allDeps")] $
    (Lists.distinct :: TypedTerm [String] -> TypedTerm [String]) (var "filtered")

-- | Normalize inner TermTypeLambda nodes inside a term, rewriting them as
-- regular term lambdas whose domain is `Type`. At each TermLet node, any
-- binding whose term starts with a TermTypeLambda is recorded in a
-- poly-names context and its bindingType cleared. Subsequent type
-- applications targeting those names get rewritten into term applications
-- (with `typeToTerm` producing the type argument); other type applications
-- are erased since their targets are treated as implicitly polymorphic.
-- The outer TermTypeLambda chain (matching the definition's `typeVars`) is
-- stripped and rebuilt around the transformed body so it stays intact.
normalizeInnerTypeLambdas :: TypedTermDefinition (Term -> Term)
normalizeInnerTypeLambdas = define "normalizeInnerTypeLambdas" $
  doc "Rewrite inner TermTypeLambda nodes and type applications so that polymorphic helpers work under Rocq's erasure-based encoding" $
  "term" ~>
  -- Strip outer TermTypeLambda chain: returns (params, innerBody).
  "stripTypeLambdas" <~ ("tm" ~>
    match _Term (var "tm") (Just $ pair (list ([] :: [TypedTerm String])) (var "tm")) [
      _Term_typeLambda>>: "tl" ~>
        "rest" <~ (var "stripTypeLambdas" @@ (Core.typeLambdaBody $ var "tl")) $
        pair
          (Lists.cons (unwrap _Name @@ (Core.typeLambdaParameter $ var "tl"))
                      (Pairs.first $ var "rest"))
          (Pairs.second $ var "rest")]) $
  -- Rebuild a TermTypeLambda chain from a list of param names wrapped around body.
  "rebuildTypeLambdas" <~ ("params" ~> "body" ~>
    Lists.foldr
      ("p" ~> "acc" ~> Core.termTypeLambda $ Core.typeLambda (wrap _Name (var "p")) (var "acc"))
      (var "body")
      (var "params")) $
  -- Custom rewriter: threads the set of "poly-converted" let-bound names.
  "f" <~ ("recurse" ~> "polyNames" ~> "tm" ~>
    match _Term (var "tm") (Just $ var "recurse" @@ var "polyNames" @@ var "tm") [
      _Term_let>>: "lt" ~>
        -- Newly converted names: bindings whose term is (transitively) a TermTypeLambda.
        "newPoly" <~ (Sets.fromList (Optionals.givens $ Lists.map
          ("b" ~> Logic.ifElse (isTypeLambdaTerm @@ (Core.bindingTerm $ var "b"))
            (Phantoms.just $ unwrap _Name @@ (Core.bindingName $ var "b"))
            (Phantoms.nothing :: TypedTerm (Maybe String)))
          (Core.letBindings $ var "lt")) :: TypedTerm (S.Set String)) $
        "polyNames2" <~ (Sets.union (var "polyNames") (var "newPoly") :: TypedTerm (S.Set String)) $
        Core.termLet $ Core.let_
          (Lists.map ("b" ~> Core.binding
            (Core.bindingName $ var "b")
            (var "f" @@ var "recurse" @@ var "polyNames2" @@ (Core.bindingTerm $ var "b"))
            (Logic.ifElse (isTypeLambdaTerm @@ (Core.bindingTerm $ var "b"))
              (Phantoms.nothing :: TypedTerm (Maybe TypeScheme))
              (Core.bindingTypeScheme $ var "b")))
            (Core.letBindings $ var "lt"))
          (var "f" @@ var "recurse" @@ var "polyNames2" @@ (Core.letBody $ var "lt")),
      _Term_typeLambda>>: "tl" ~>
        -- Inner type lambda (outer chain has already been stripped): convert to a
        -- plain term lambda over the "Type" type variable, then reprocess.
        var "f" @@ var "recurse" @@ var "polyNames" @@ (Core.termLambda $ Core.lambda
          (Core.typeLambdaParameter $ var "tl")
          (Phantoms.just $ Core.typeVariable (wrap _Name (string "Type")))
          (Core.typeLambdaBody $ var "tl")),
      _Term_typeApplication>>: "ta" ~>
        "body" <~ (Core.typeApplicationTermBody $ var "ta") $
        "ttype" <~ (Core.typeApplicationTermType $ var "ta") $
        Logic.ifElse (targetsPolyName @@ var "polyNames" @@ var "body")
          -- Poly target: reify the type argument as a term application.
          (var "f" @@ var "recurse" @@ var "polyNames" @@ (Core.termApplication $ Core.application
            (var "body") (typeToTerm @@ var "ttype")))
          -- Non-poly target (library / imported): erase the type application entirely.
          (var "f" @@ var "recurse" @@ var "polyNames" @@ var "body")]) $
  -- Entry point: strip outer chain, transform body with empty polyNames, rebuild chain.
  "stripped" <~ var "stripTypeLambdas" @@ var "term" $
  "outerParams" <~ Pairs.first (var "stripped") $
  "body0" <~ Pairs.second (var "stripped") $
  Logic.ifElse (Lists.isEmpty (var "outerParams"))
    (var "term")
    (var "rebuildTypeLambdas" @@ var "outerParams" @@
      (Rewriting.rewriteTermWithContext @@ var "f" @@ (Sets.empty :: TypedTerm (S.Set String)) @@ var "body0"))

-- | Group a list of bindings into SCC components in dependency order,
-- using topological sort over a graph whose edges are the free variables of
-- each binding's term intersected with the set of local binding names.
-- Qualified names like `hydra.foo.bar.f` are additionally matched by their
-- unqualified local part so that references inside a binding term pick up
-- the corresponding local binding even when written without a qualifier.
--
-- Note: the DSL `Sorting.topologicalSortNodes` walks vertices in map-key
-- order (alphabetical), so independent siblings come out in alphabetical
-- rather than source order. This differs from `Data.Graph.stronglyConnComp`
-- (which preserved source order) but is semantically equivalent for Rocq's
-- sequential `let ... in`, and the common test suite still compiles 128/132
-- `.v` files — matching the pre-refactor baseline exactly.
processLetSCCs :: TypedTermDefinition ([Binding] -> [[Binding]])
processLetSCCs = define "processLetSCCs" $
  doc "Sort bindings into SCC groups using free-var analysis and local-name matching" $
  lambda "bindings" $ lets [
    "getName">: lambda "b" $ unwrap _Name @@ (Core.bindingName $ var "b"),
    "names">: (Sets.fromList $ Lists.map (var "getName") (var "bindings") :: TypedTerm (S.Set String)),
    "localNames">: (Sets.fromList $ Lists.map
      (lambda "b" $ localNameRaw @@ (var "getName" @@ var "b"))
      (var "bindings") :: TypedTerm (S.Set String)),
    "allNames">: (Sets.union (var "names") (var "localNames") :: TypedTerm (S.Set String)),
    "depVars">: lambda "b" $ lets [
      "varsName">: Variables.freeVariablesInTerm @@ (Core.bindingTerm $ var "b"),
      "vars">: (Sets.fromList $ Lists.map (lambda "n" $ unwrap _Name @@ var "n") (Sets.toList (var "varsName" :: TypedTerm (S.Set Name))) :: TypedTerm (S.Set String)),
      "localVars">: (Sets.fromList $ Lists.map
        (lambda "v" $ localNameRaw @@ var "v")
        (Sets.toList (var "vars" :: TypedTerm (S.Set String))) :: TypedTerm (S.Set String))] $
      (Sets.toList $ Sets.intersection (var "allNames") (Sets.union (var "vars") (var "localVars")) :: TypedTerm [String])] $
    (Sorting.topologicalSortNodes
      @@ var "getName"
      @@ (var "depVars" :: TypedTerm (Binding -> [String]))
      @@ var "bindings")

-- | Return a singleton set containing the given Name's raw string iff it is
-- qualified (has at least two dot-separated parts); empty set otherwise.
qualifiedFromName :: TypedTermDefinition (Name -> S.Set String)
qualifiedFromName = define "qualifiedFromName" $
  doc "Wrap a Hydra Name as a singleton set of its raw string, iff it is a qualified reference" $
  lambda "n" $ lets [
    "raw">: unwrap _Name @@ var "n",
    "parts">: Strings.splitOn (string ".") (var "raw")] $
    Logic.ifElse (Ordering.gte (Lists.length (var "parts")) (int32 2))
      (Sets.singleton (var "raw"))
      (Sets.empty :: TypedTerm (S.Set String))

-- | Wrap each binding in its own nested TermLet, producing a sequence of
-- single-binding lets terminating in `body`.
rebuildLets :: TypedTermDefinition ([Binding] -> Term -> Term)
rebuildLets = define "rebuildLets" $
  doc "Build a chain of single-binding TermLet wrappers around the given body" $
  lambdas ["bindings", "body"] $
    Lists.foldr
      ("b" ~> "acc" ~> Core.termLet $ Core.let_ (list [var "b"]) (var "acc"))
      (var "body")
      (var "bindings")

-- | Rebuild a let sequence from a list of SCC groups: each acyclic singleton
-- becomes a plain TermLet, each cyclic group is wrapped via
-- `encodeMutualLetGroup`, and groups are nested in dependency order.
rebuildMutualLets :: TypedTermDefinition ([[Binding]] -> Term -> Term)
rebuildMutualLets = define "rebuildMutualLets" $
  doc "Rebuild a chain of TermLet/hydra_fix wrappers from SCC-sorted binding groups" $
  lambdas ["groups", "body"] $
    Lists.foldr
      ("grp" ~> "acc" ~> Logic.ifElse
        (Equality.equal (Lists.length (var "grp")) (int32 1))
        (Core.termLet $ Core.let_ (var "grp") (var "acc"))
        (encodeMutualLetGroup @@ var "grp" @@ var "acc"))
      (var "body")
      (var "groups")

-- | Reorder let bindings within a term so that dependencies precede
-- dependents, matching Rocq's sequential `let ... in`. At each TermLet node
-- the full chain of nested lets is flattened, grouped into SCCs by
-- free-variable analysis, and rebuilt. Mutually recursive groups get
-- encoded via `encodeMutualLetGroup`.
reorderLetBindings :: TypedTermDefinition (Term -> Term)
reorderLetBindings = define "reorderLetBindings" $
  doc "Topologically reorder let bindings and pair-encode mutually recursive groups" $
  "term0" ~>
  "f" <~ ("recurse" ~> "tm" ~>
    match _Term (var "tm") (Just $ var "recurse" @@ var "tm") [
      _Term_let>>: constant $
        "flat" <~ (collectLetBindings @@ var "tm") $
        "allBindings" <~ Pairs.first (var "flat") $
        "innerBody" <~ Pairs.second (var "flat") $
        "groups" <~ (processLetSCCs @@ var "allBindings") $
        "groups2" <~ Lists.map
          ("grp" ~> Lists.map
            ("b" ~> Core.binding
              (Core.bindingName $ var "b")
              (reorderLetBindings @@ (Core.bindingTerm $ var "b"))
              (Core.bindingTypeScheme $ var "b"))
            (var "grp"))
          (var "groups") $
        rebuildMutualLets @@ var "groups2" @@ (reorderLetBindings @@ var "innerBody")]) $
  Rewriting.rewriteTerm @@ var "f" @@ var "term0"

-- | Rewrite all TermProject nodes in a term, replacing each field name with
-- its prefixed form from the supplied mapping. Leaves unmapped projections
-- untouched. Recurses over all subterms via `Rewriting.rewriteTerm`.
rewriteTermFields :: TypedTermDefinition (M.Map (String, String) String -> Term -> Term)
rewriteTermFields = define "rewriteTermFields" $
  doc "Replace field names in TermProject nodes using the given (typeName, rawFieldName) -> prefixedName map" $
  lambdas ["fm", "term0"] $ lets [
    "rewrite">: lambdas ["recurse", "term"] $
      match _Term (var "term") (Just $ var "recurse" @@ var "term") [
        _Term_project>>: "p" ~> lets [
          "tname">: unwrap _Name @@ (Core.projectionTypeName $ var "p"),
          "rawFn">: localNameRaw @@ (unwrap _Name @@ (Core.projectionFieldName $ var "p")),
          "key">: pair (var "tname") (var "rawFn"),
          "newFname">: Optionals.withDefault (Core.projectionFieldName $ var "p")
            (Optionals.map (lambda "s" $ wrap _Name (var "s")) (Maps.lookup (var "key" :: TypedTerm (String, String)) (var "fm")))] $
          Core.termProject $ Core.projection
            (Core.projectionTypeName $ var "p")
            (var "newFname")]] $
    Rewriting.rewriteTerm @@ var "rewrite" @@ var "term0"

-- | Sanitise a name that appears in a stripped-local reference position: if it
-- collides with a Rocq reserved word, append an underscore.
sanitize :: TypedTermDefinition (String -> String)
sanitize = define "sanitize" $
  doc "Escape a stripped local name against Rocq's stripped reserved-words set" $
  lambda "s" $ Formatting.escapeWithUnderscore @@ RocqLanguage.rocqStrippedReservedWords @@ var "s"

-- | Replace positivity-violating fields with `unit`, re-wrapping any forall
-- binders. Used to allow otherwise mutually recursive Rocq Inductive groups to
-- type-check. The generated accessor becomes a dummy that callers replace
-- with `hydra_unreachable`; see `collectSanitizedAccessors`.
sanitizePositivity :: TypedTermDefinition (S.Set String -> Type -> Type)
sanitizePositivity = define "sanitizePositivity" $
  doc "Rewrite a Type, replacing offending record/union fields with TypeUnit and restoring forall binders" $
  lambdas ["groupNames", "ty"] $ lets [
    "extracted">: extractTypeParams @@ var "ty",
    "params">: Pairs.first (var "extracted"),
    "bodyTy">: Pairs.second (var "extracted"),
    "sanitizeField">: lambda "f" $
      Logic.ifElse (fieldCausesPositivityIssue @@ var "groupNames" @@ (Core.fieldTypeType $ var "f"))
        (Core.fieldType (Core.fieldTypeName $ var "f") (Core.typeUnit))
        (var "f"),
    "sanitized">: match _Type (var "bodyTy") (Just (var "bodyTy")) [
      _Type_record>>: "fields" ~>
        Core.typeRecord (Lists.map (var "sanitizeField") (var "fields")),
      _Type_union>>: "fields" ~>
        Core.typeUnion (Lists.map (var "sanitizeField") (var "fields"))]] $
    Lists.foldr
      (lambdas ["p", "t"] $ Core.typeForall (Core.forallType (wrap _Name (var "p")) (var "t")))
      (var "sanitized")
      (var "params")

-- | Sort a list of (name, Term) pairs into SCC groups, flagging each group
-- as cyclic or acyclic. Acyclic singletons become `Definition`; cyclic
-- groups get emitted via the `hydra_fix` bundling pipeline.
sortTermDefsSCC :: TypedTermDefinition ([(String, Term)] -> [(Bool, [(String, Term)])])
sortTermDefsSCC = define "sortTermDefsSCC" $
  doc "Group term definitions into SCC components with a cyclic/acyclic flag" $
  lambda "defs" $ lets [
    "localNames">: (Sets.fromList $ Lists.map (lambda "d" $ Pairs.first $ var "d") (var "defs") :: TypedTerm (S.Set String)),
    "depsOf">: lambda "d" $ Sets.toList $ termRefs @@ var "localNames" @@ (Pairs.second $ var "d"),
    "comps">: Sorting.topologicalSortNodes
      @@ (lambda "d" $ Pairs.first $ var "d")
      @@ (var "depsOf" :: TypedTerm ((String, Term) -> [String]))
      @@ (var "defs")] $
    Lists.map (lambda "grp" $
      Logic.ifElse (Ordering.gte (Lists.length $ var "grp") (int32 2))
        (pair (boolean True) (var "grp"))
        (Optionals.withDefault (pair (boolean False) (var "grp")) (Optionals.map
          (lambda "d" $ lets [
            "name">: Pairs.first $ var "d",
            "deps">: termRefs @@ var "localNames" @@ (Pairs.second $ var "d")] $
            pair (Sets.member (var "name" :: TypedTerm String) (var "deps")) (var "grp"))
          (Lists.head (var "grp")))))
      (var "comps")




-- | Sort a list of (name, Type) pairs into SCC groups, flagging each group
-- with a Bool indicating whether it is cyclic (mutually recursive, including
-- self-loops). Acyclic singletons produce Rocq `Inductive`/`Definition`/
-- `Record` sentences; cyclic groups produce `Inductive ... with ...` blocks.
sortTypeDefsSCC :: TypedTermDefinition ([(String, Type)] -> [(Bool, [(String, Type)])])
sortTypeDefsSCC = define "sortTypeDefsSCC" $
  doc "Group type definitions into SCC components with a cyclic/acyclic flag" $
  lambda "defs" $ lets [
    "localNames">: (Sets.fromList $ Lists.map (lambda "d" $ Pairs.first $ var "d") (var "defs") :: TypedTerm (S.Set String)),
    "depsOf">: lambda "d" $ Sets.toList $ typeRefs @@ var "localNames" @@ (Pairs.second $ var "d"),
    "comps">: Sorting.topologicalSortNodes
      @@ (lambda "d" $ Pairs.first $ var "d")
      @@ (var "depsOf" :: TypedTerm ((String, Type) -> [String]))
      @@ (var "defs")] $
    Lists.map (lambda "grp" $
      Logic.ifElse (Ordering.gte (Lists.length $ var "grp") (int32 2))
        (pair (boolean True) (var "grp"))
        -- Singleton: cyclic iff it references itself.
        (Optionals.withDefault (pair (boolean False) (var "grp")) (Optionals.map
          (lambda "d" $ lets [
            "name">: Pairs.first $ var "d",
            "deps">: typeRefs @@ var "localNames" @@ (Pairs.second $ var "d")] $
            pair (Sets.member (var "name" :: TypedTerm String) (var "deps")) (var "grp"))
          (Lists.head (var "grp")))))
      (var "comps")

-- | If a term is `hydra_fix (fun innerName => body)`, return `body` with
-- free occurrences of `innerName` substituted by `bName`. Otherwise return
-- the term unchanged. Used while bundling a mutually recursive group so
-- that the outer bundle's fixpoint replaces the per-binding wrappers.
stripHydraFix :: TypedTermDefinition (Name -> Term -> Term)
stripHydraFix = define "stripHydraFix" $
  doc "Strip an outer hydra_fix lambda wrapper, substituting the inner self-reference for the binding name" $
  lambdas ["bName", "tm"] $ match _Term (var "tm") (Just $ var "tm") [
    _Term_application>>: "app" ~> lets [
      "fn">: Core.applicationFunction $ var "app",
      "arg">: Core.applicationArgument $ var "app"] $
      match _Term (var "fn") (Just $ var "tm") [
        _Term_variable>>: "v" ~>
          Logic.ifElse (Equality.equal (unwrap _Name @@ var "v") (string "hydra_fix"))
            (match _Term (var "arg") (Just $ var "tm") [
              _Term_lambda>>: "lam" ~>
                Variables.substituteVariable
                  @@ (Core.lambdaParameter $ var "lam")
                  @@ var "bName"
                  @@ (Core.lambdaBody $ var "lam")])
            (var "tm")]]

-- | Does a type application's ultimate target (after peeling TermAnnotated
-- and nested TermTypeApplication wrappers) resolve to a variable in the
-- given poly-names set?
targetsPolyName :: TypedTermDefinition (S.Set String -> Term -> Bool)
targetsPolyName = define "targetsPolyName" $
  doc "Return True if the innermost target of a (possibly nested) type application is a poly-converted local name" $
  lambdas ["polyNames", "tm"] $ match _Term (var "tm") (Just (boolean False)) [
    _Term_variable>>: "v" ~>
      Sets.member (unwrap _Name @@ var "v" :: TypedTerm String) (var "polyNames"),
    _Term_typeApplication>>: "ta" ~>
      targetsPolyName @@ var "polyNames" @@ (Core.typeApplicationTermBody $ var "ta"),
    _Term_annotated>>: "at" ~>
      targetsPolyName @@ var "polyNames" @@ (Core.annotatedTermBody $ var "at")]

-- | Walk a Term collecting local name references, filtered by a provided set
-- of locally-defined names.
termRefs :: TypedTermDefinition (S.Set String -> Term -> S.Set String)
termRefs = define "termRefs" $
  doc "Walk a Term and collect the local names it references, intersected with the given locally-defined names" $
  lambdas ["locals", "tm"] $ match _Term (var "tm") (Just (Sets.empty :: TypedTerm (S.Set String))) [
    _Term_annotated>>: "at" ~>
      termRefs @@ var "locals" @@ (Core.annotatedTermBody $ var "at"),
    _Term_application>>: "app" ~> Sets.union
      (termRefs @@ var "locals" @@ (Core.applicationFunction $ var "app"))
      (termRefs @@ var "locals" @@ (Core.applicationArgument $ var "app")),
    _Term_cases>>: "cs" ~> Sets.union
      (Sets.unions $ Lists.map
        (lambda "f" $ termRefs @@ var "locals" @@ (Core.caseAlternativeHandler $ var "f"))
        (Core.caseStatementCases $ var "cs"))
      (Optionals.match (Core.caseStatementDefault $ var "cs") (Sets.empty :: TypedTerm (S.Set String)) (lambda "d" $ termRefs @@ var "locals" @@ var "d")),
    _Term_either>>: "e" ~> Eithers.either
      (lambda "l" $ termRefs @@ var "locals" @@ var "l")
      (lambda "r" $ termRefs @@ var "locals" @@ var "r")
      (var "e"),
    _Term_inject>>: "inj" ~>
      termRefs @@ var "locals" @@ (Core.fieldTerm $ Core.injectionField $ var "inj"),
    _Term_lambda>>: "lam" ~>
      termRefs @@ var "locals" @@ (Core.lambdaBody $ var "lam"),
    _Term_let>>: "lt" ~> Sets.union
      (Sets.unions $ Lists.map
        (lambda "b" $ termRefs @@ var "locals" @@ (Core.bindingTerm $ var "b"))
        (Core.letBindings $ var "lt"))
      (termRefs @@ var "locals" @@ (Core.letBody $ var "lt")),
    _Term_list>>: "xs" ~> (Sets.unions $
      Lists.map (lambda "el" $ termRefs @@ var "locals" @@ var "el") (var "xs") :: TypedTerm (S.Set String)),
    _Term_optional>>: "mt" ~> Optionals.match (var "mt") (Sets.empty :: TypedTerm (S.Set String)) (lambda "el" $ termRefs @@ var "locals" @@ var "el"),
    _Term_pair>>: "p" ~> Sets.union
      (termRefs @@ var "locals" @@ Pairs.first (var "p"))
      (termRefs @@ var "locals" @@ Pairs.second (var "p")),
    _Term_record>>: "r" ~> (Sets.unions $
      Lists.map
        (lambda "f" $ termRefs @@ var "locals" @@ (Core.fieldTerm $ var "f"))
        (Core.recordFields $ var "r") :: TypedTerm (S.Set String)),
    _Term_typeApplication>>: "ta" ~>
      termRefs @@ var "locals" @@ (Core.typeApplicationTermBody $ var "ta"),
    _Term_typeLambda>>: "tl" ~>
      termRefs @@ var "locals" @@ (Core.typeLambdaBody $ var "tl"),
    _Term_variable>>: "n" ~> lets [
      "local">: localName @@ (unwrap _Name @@ var "n")] $
      Logic.ifElse (Sets.member (var "local" :: TypedTerm String) (var "locals"))
        (Sets.singleton (var "local"))
        (Sets.empty :: TypedTerm (S.Set String)),
    _Term_wrap>>: "wt" ~>
      termRefs @@ var "locals" @@ (Core.wrappedTermBody $ var "wt")]

-- | Does a Type reference any type variable whose sanitized local name
-- belongs to the given set of group names? Used by the mutual-inductive
-- positivity analysis.
typeContainsGroupRef :: TypedTermDefinition (S.Set String -> Type -> Bool)
typeContainsGroupRef = define "typeContainsGroupRef" $
  doc "Return True if the Type mentions any type variable whose local name is in the given set" $
  lambdas ["groupNames", "ty"] $ match _Type (var "ty") (Just (boolean False)) [
    _Type_annotated>>: "at" ~>
      typeContainsGroupRef @@ var "groupNames" @@ (Core.annotatedTypeBody $ var "at"),
    _Type_application>>: "app" ~> Logic.or
      (typeContainsGroupRef @@ var "groupNames" @@ (Core.applicationTypeFunction $ var "app"))
      (typeContainsGroupRef @@ var "groupNames" @@ (Core.applicationTypeArgument $ var "app")),
    _Type_either>>: "et" ~> Logic.or
      (typeContainsGroupRef @@ var "groupNames" @@ (Core.eitherTypeLeft $ var "et"))
      (typeContainsGroupRef @@ var "groupNames" @@ (Core.eitherTypeRight $ var "et")),
    _Type_forall>>: "ft" ~>
      typeContainsGroupRef @@ var "groupNames" @@ (Core.forallTypeBody $ var "ft"),
    _Type_function>>: "ft" ~> Logic.or
      (typeContainsGroupRef @@ var "groupNames" @@ (Core.functionTypeDomain $ var "ft"))
      (typeContainsGroupRef @@ var "groupNames" @@ (Core.functionTypeCodomain $ var "ft")),
    _Type_list>>: "t" ~> typeContainsGroupRef @@ var "groupNames" @@ var "t",
    _Type_map>>: "mt" ~> Logic.or
      (typeContainsGroupRef @@ var "groupNames" @@ (Core.mapTypeKeys $ var "mt"))
      (typeContainsGroupRef @@ var "groupNames" @@ (Core.mapTypeValues $ var "mt")),
    _Type_optional>>: "t" ~> typeContainsGroupRef @@ var "groupNames" @@ var "t",
    _Type_pair>>: "pt" ~> Logic.or
      (typeContainsGroupRef @@ var "groupNames" @@ (Core.pairTypeFirst $ var "pt"))
      (typeContainsGroupRef @@ var "groupNames" @@ (Core.pairTypeSecond $ var "pt")),
    _Type_set>>: "t" ~> typeContainsGroupRef @@ var "groupNames" @@ var "t",
    _Type_variable>>: "n" ~>
      Sets.member (localName @@ (unwrap _Name @@ var "n")) (var "groupNames"),
    _Type_wrap>>: "wt" ~> typeContainsGroupRef @@ var "groupNames" @@ var "wt"]

-- | Extract the set of local type names (sanitised-local forms) that a Hydra
-- Type refers to, filtered by a provided set of locally-defined names. Used to
-- build the dependency graph for SCC-based mutual-recursion detection in type
-- definitions.
typeRefs :: TypedTermDefinition (S.Set String -> Type -> S.Set String)
typeRefs = define "typeRefs" $
  doc "Walk a Type and collect the local names it references, intersected with the given locally-defined names" $
  lambdas ["locals", "ty"] $ match _Type (var "ty") (Just (Sets.empty :: TypedTerm (S.Set String))) [
    _Type_annotated>>: "at" ~>
      typeRefs @@ var "locals" @@ (Core.annotatedTypeBody $ var "at"),
    _Type_application>>: "app" ~> Sets.union
      (typeRefs @@ var "locals" @@ (Core.applicationTypeFunction $ var "app"))
      (typeRefs @@ var "locals" @@ (Core.applicationTypeArgument $ var "app")),
    _Type_either>>: "et" ~> Sets.union
      (typeRefs @@ var "locals" @@ (Core.eitherTypeLeft $ var "et"))
      (typeRefs @@ var "locals" @@ (Core.eitherTypeRight $ var "et")),
    _Type_forall>>: "ft" ~>
      typeRefs @@ var "locals" @@ (Core.forallTypeBody $ var "ft"),
    _Type_function>>: "ft" ~> Sets.union
      (typeRefs @@ var "locals" @@ (Core.functionTypeDomain $ var "ft"))
      (typeRefs @@ var "locals" @@ (Core.functionTypeCodomain $ var "ft")),
    _Type_list>>: "t" ~> typeRefs @@ var "locals" @@ var "t",
    _Type_map>>: "mt" ~> Sets.union
      (typeRefs @@ var "locals" @@ (Core.mapTypeKeys $ var "mt"))
      (typeRefs @@ var "locals" @@ (Core.mapTypeValues $ var "mt")),
    _Type_optional>>: "t" ~> typeRefs @@ var "locals" @@ var "t",
    _Type_pair>>: "pt" ~> Sets.union
      (typeRefs @@ var "locals" @@ (Core.pairTypeFirst $ var "pt"))
      (typeRefs @@ var "locals" @@ (Core.pairTypeSecond $ var "pt")),
    _Type_record>>: "fields" ~> (Sets.unions $
      Lists.map (lambda "f" $ typeRefs @@ var "locals" @@ (Core.fieldTypeType $ var "f")) (var "fields") :: TypedTerm (S.Set String)),
    _Type_set>>: "t" ~> typeRefs @@ var "locals" @@ var "t",
    _Type_union>>: "fields" ~> (Sets.unions $
      Lists.map (lambda "f" $ typeRefs @@ var "locals" @@ (Core.fieldTypeType $ var "f")) (var "fields") :: TypedTerm (S.Set String)),
    _Type_variable>>: "n" ~> lets [
      "local">: localName @@ (unwrap _Name @@ var "n")] $
      Logic.ifElse (Sets.member (var "local" :: TypedTerm String) (var "locals"))
        (Sets.singleton (var "local"))
        (Sets.empty :: TypedTerm (S.Set String)),
    _Type_wrap>>: "wt" ~> typeRefs @@ var "locals" @@ var "wt"]

-- | Convert a Hydra Type into a Term that can be passed as an explicit type
-- argument in Rocq. For aggregate types (records, unions, functions),
-- function types used as type args, and literal/unit, falls back to the
-- `unit` variable, since these are rarely used as explicit type parameters.
-- TypeForall binders are stripped; TypeAnnotated passes through.
typeToTerm :: TypedTermDefinition (Type -> Term)
typeToTerm = define "typeToTerm" $
  doc "Convert a Hydra Type to a placeholder Term for use as an explicit Rocq type argument. Rocq-builtin type constructors are marked with a `Rocq.` prefix so the encoder can emit them raw without going through sanitizeVar, which would clash with user-level lambda parameters of the same name (e.g. `list` -> `list_`)." $
  lambda "ty" $ match _Type (var "ty") (Just $ Core.termVariable (wrap _Name (string "Rocq.unit"))) [
    _Type_variable>>: "v" ~> Core.termVariable $ var "v",
    _Type_list>>: "t" ~> Core.termApplication $ Core.application
      (Core.termVariable (wrap _Name (string "Rocq.list"))) (typeToTerm @@ var "t"),
    _Type_optional>>: "t" ~> Core.termApplication $ Core.application
      (Core.termVariable (wrap _Name (string "Rocq.option"))) (typeToTerm @@ var "t"),
    _Type_set>>: "t" ~> Core.termApplication $ Core.application
      (Core.termVariable (wrap _Name (string "Rocq.list"))) (typeToTerm @@ var "t"),
    _Type_application>>: "at" ~> Core.termApplication $ Core.application
      (typeToTerm @@ (Core.applicationTypeFunction $ var "at"))
      (typeToTerm @@ (Core.applicationTypeArgument $ var "at")),
    _Type_function>>: constant (Core.termVariable $ wrap _Name (string "Rocq.unit")),
    _Type_pair>>: "pt" ~> Core.termApplication $ Core.application
      (Core.termApplication $ Core.application
        (Core.termVariable (wrap _Name (string "Rocq.prod")))
        (typeToTerm @@ (Core.pairTypeFirst $ var "pt")))
      (typeToTerm @@ (Core.pairTypeSecond $ var "pt")),
    _Type_map>>: "mt" ~> Core.termApplication $ Core.application
      (Core.termVariable (wrap _Name (string "Rocq.list")))
      (Core.termApplication $ Core.application
        (Core.termVariable (wrap _Name (string "Rocq.prod")))
        (typeToTerm @@ (Core.mapTypeKeys $ var "mt"))),
    _Type_unit>>: constant (Core.termVariable $ wrap _Name (string "Rocq.unit")),
    _Type_literal>>: constant (Core.termVariable $ wrap _Name (string "Rocq.unit")),
    _Type_either>>: "et" ~> Core.termApplication $ Core.application
      (Core.termApplication $ Core.application
        (Core.termVariable (wrap _Name (string "Rocq.sum")))
        (typeToTerm @@ (Core.eitherTypeLeft $ var "et")))
      (typeToTerm @@ (Core.eitherTypeRight $ var "et")),
    _Type_record>>: constant (Core.termVariable $ wrap _Name (string "Rocq.unit")),
    _Type_union>>: constant (Core.termVariable $ wrap _Name (string "Rocq.unit")),
    _Type_wrap>>: "wt" ~> typeToTerm @@ var "wt",
    _Type_annotated>>: "at" ~> typeToTerm @@ (Core.annotatedTypeBody $ var "at"),
    _Type_forall>>: "ft" ~> typeToTerm @@ (Core.forallTypeBody $ var "ft"),
    _Type_void>>: constant (Core.termVariable $ wrap _Name (string "Rocq.Empty_set"))]
