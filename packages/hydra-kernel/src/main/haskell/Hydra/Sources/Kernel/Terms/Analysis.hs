{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Kernel.Terms.Analysis where

-- Standard imports for kernel terms modules
import Hydra.Kernel hiding (
  addNamesToModuleNames,
  allBinderNamesInDefinitions,
  allBinderNamesInTerm,
  allBinderNamesInType,
  analyzeFunctionTerm,
  analyzeFunctionTermWith,
  analyzeFunctionTermWithFinish,
  analyzeFunctionTermWithGather,
  definitionDependencyModuleNames,
  definitionDependencyNamesByModule,
  definitionReferencedNames,
  definitionTypeNames,
  dependencyModuleNames,
  gatherApplications,
  gatherArgs,
  gatherArgsWithTypeApps,
  isSimpleAssignment,
  isSelfTailRecursive,
  isTailRecursiveInTailPosition,
  lowerSelfTailRecursion,
  lowerTcoStep,
  moduleContainsBinaryLiterals,
  moduleContainsDecimalLiterals,
  moduleDependencyModuleNames,
  moduleNamesForDefinitions,
  termTypeNames)
import qualified Hydra.Core.Dsl.Paths    as Paths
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
import qualified Hydra.Core.Dsl.Errors       as Error
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants     as Variants
import           Hydra.Sources.Kernel.Types.All
import           Prelude hiding ((++))
import qualified Data.Int                    as I
import qualified Data.List                   as L
import qualified Data.Map                    as M
import qualified Data.Set                    as S
import qualified Data.Maybe                  as Y

import qualified Hydra.Sources.Kernel.Terms.Annotations  as Annotations
import qualified Hydra.Sources.Kernel.Terms.Arity        as Arity
import qualified Hydra.Sources.Kernel.Terms.Checking     as Checking
import qualified Hydra.Sources.Kernel.Terms.Constants    as Constants
import qualified Hydra.Sources.Kernel.Terms.Dependencies  as Dependencies
import qualified Hydra.Sources.Kernel.Terms.Lexical      as Lexical
import qualified Hydra.Sources.Kernel.Terms.Names        as Names
import qualified Hydra.Sources.Kernel.Terms.Rewriting    as Rewriting
import qualified Hydra.Sources.Kernel.Terms.Scoping      as Scoping
import qualified Hydra.Sources.Kernel.Terms.Strip        as Strip
import qualified Hydra.Sources.Kernel.Terms.Variables    as Variables

import qualified Hydra.Sources.Kernel.Terms.Predicates   as Predicates


ns :: ModuleName
ns = ModuleName "hydra.core.analysis"

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModuleName ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([Annotations.ns, Arity.ns, Checking.ns, Constants.ns, Dependencies.ns, ModuleName "hydra.core.decode.model", Lexical.ns, Names.ns, Predicates.ns, Rewriting.ns, Scoping.ns, Strip.ns, Variables.ns] L.++ kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just ("Module dependency module name analysis"))}
  where
    definitions = [
      toDefinition addNamesToModuleNames,
      toDefinition allBinderNamesInDefinitions,
      toDefinition allBinderNamesInTerm,
      toDefinition allBinderNamesInType,
      toDefinition analyzeFunctionTerm,
      toDefinition analyzeFunctionTermWith,
      toDefinition analyzeFunctionTermWithFinish,
      toDefinition analyzeFunctionTermWithGather,
      toDefinition definitionDependencyModuleNames,
      toDefinition definitionDependencyNamesByModule,
      toDefinition definitionReferencedNames,
      toDefinition definitionTypeNames,
      toDefinition dependencyModuleNames,
      toDefinition gatherApplications,
      toDefinition gatherArgs,
      toDefinition gatherArgsWithTypeApps,
      toDefinition isSelfTailRecursive,
      toDefinition isSimpleAssignment,
      toDefinition isTailRecursiveInTailPosition,
      toDefinition lowerSelfTailRecursion,
      toDefinition lowerTcoStep,
      toDefinition moduleContainsBinaryLiterals,
      toDefinition moduleContainsDecimalLiterals,
      toDefinition moduleDependencyModuleNames,
      toDefinition moduleNamesForDefinitions,
      toDefinition termTypeNames]

addNamesToModuleNames :: TypedTermDefinition ((ModuleName -> a) -> S.Set Name -> ModuleNames a -> ModuleNames a)
addNamesToModuleNames = define "addNamesToModuleNames" $
  doc "Add names to existing module names mapping" $
  "encodeModuleName" ~> "names" ~> "ns0" ~>
--  "nss" <~ Sets.empty $
  "nss" <~ Sets.fromList (Optionals.givens $ Lists.map (asTerm Names.moduleNameOf) $ Sets.toList $ var "names") $
  "toPair" <~ ("ns" ~> pair (var "ns") (var "encodeModuleName" @@ var "ns")) $
  Util.moduleNamesWithMapping (var "ns0") $ Maps.union
    (Util.moduleNamesMapping $ var "ns0")
    (Maps.fromList $ Lists.map (var "toPair") $ Sets.toList (var "nss" :: TypedTerm (S.Set ModuleName)))

analyzeFunctionTerm :: TypedTermDefinition (
  InferenceContext ->
  (env -> Graph) ->
  (Graph -> env -> env) ->
  env ->
  Term ->
  Either Error (FunctionStructure env))
analyzeFunctionTerm = define "analyzeFunctionTerm" $
  doc "Analyze a function term, collecting lambdas, type lambdas, lets, and type applications" $
  "cx" ~> "getTC" ~> "setTC" ~> "env" ~> "term" ~>
  analyzeFunctionTermWith @@ var "cx"
    @@ ("g" ~> "b" ~> Logic.ifElse (Predicates.isComplexBinding @@ var "g" @@ var "b") (just MetaTerms.true) nothing)
    @@ var "getTC" @@ var "setTC" @@ var "env" @@ var "term"

analyzeFunctionTermWith :: TypedTermDefinition (
  InferenceContext ->
  (Graph -> Binding -> Maybe Term) ->
  (env -> Graph) ->
  (Graph -> env -> env) ->
  env ->
  Term ->
  Either Error (FunctionStructure env))
analyzeFunctionTermWith = define "analyzeFunctionTermWith" $
  doc "Analyze a function term with configurable binding metadata" $
  "cx" ~> "forBinding" ~> "getTC" ~> "setTC" ~> "env" ~> "term" ~>
  analyzeFunctionTermWithGather @@ var "cx" @@ var "forBinding" @@ var "getTC" @@ var "setTC"
    @@ boolean True @@ var "env"
    @@ list ([] :: [TypedTerm Name])
    @@ list ([] :: [TypedTerm Name])
    @@ list ([] :: [TypedTerm Binding])
    @@ list ([] :: [TypedTerm Type])
    @@ list ([] :: [TypedTerm Type])
    @@ var "term"

analyzeFunctionTermWithFinish :: TypedTermDefinition (
  InferenceContext ->
  (env -> Graph) ->
  env -> [Name] -> [Name] -> [Binding] -> [Type] -> [Type] -> Term ->
  Either Error (FunctionStructure env))
analyzeFunctionTermWithFinish = define "analyzeFunctionTermWithFinish" $
  doc "Final step of the function-term walk: type-apply the body and assemble the FunctionStructure" $
  "cx" ~> "getTC" ~> "fEnv" ~> "tparams" ~> "args" ~> "bindings" ~> "doms" ~> "tapps" ~> "body" ~>
  "bodyWithTapps" <~ Lists.foldl
    ("trm" ~> "typ" ~> Core.termTypeApplication (Core.typeApplicationTerm (var "trm") (var "typ")))
    (var "body")
    (var "tapps") $
  -- Use typeOfTerm but fall back to Nothing if type inference fails (e.g. for untyped hoisted bindings)
  "mcod" <~ Eithers.either (constant nothing) ("c" ~> just (var "c"))
    (Checking.typeOfTerm @@ var "cx" @@ (var "getTC" @@ var "fEnv") @@ var "bodyWithTapps") $
  right $ record _FunctionStructure [
    _FunctionStructure_typeParams>>: Lists.reverse (var "tparams"),
    _FunctionStructure_params>>: Lists.reverse (var "args"),
    _FunctionStructure_bindings>>: var "bindings",
    _FunctionStructure_body>>: var "bodyWithTapps",
    _FunctionStructure_domains>>: Lists.reverse (var "doms"),
    _FunctionStructure_codomain>>: var "mcod",
    _FunctionStructure_environment>>: var "fEnv"]

analyzeFunctionTermWithGather :: TypedTermDefinition (
  InferenceContext ->
  (Graph -> Binding -> Maybe Term) ->
  (env -> Graph) ->
  (Graph -> env -> env) ->
  Bool -> env -> [Name] -> [Name] -> [Binding] -> [Type] -> [Type] -> Term ->
  Either Error (FunctionStructure env))
analyzeFunctionTermWithGather = define "analyzeFunctionTermWithGather" $
  doc "Recursive step of the function-term walk: peel lambdas / type-lambdas / type-applications, accumulating params and bindings, then call analyzeFunctionTermWithFinish" $
  "cx" ~> "forBinding" ~> "getTC" ~> "setTC" ~>
  "argMode" ~> "gEnv" ~> "tparams" ~> "args" ~> "bindings" ~> "doms" ~> "tapps" ~> "t" ~>
  match _Term (Strip.deannotateTerm @@ var "t")
    (Just $ analyzeFunctionTermWithFinish @@ var "cx" @@ var "getTC" @@ var "gEnv" @@ var "tparams" @@ var "args" @@ var "bindings" @@ var "doms" @@ var "tapps" @@ var "t") [
    _Term_lambda>>: "lam" ~>
      Logic.ifElse (var "argMode")
        ("v" <~ Core.lambdaParameter (var "lam") $
         "dom" <~ Optionals.match (Core.lambdaDomain (var "lam")) (Core.typeVariable (Core.name (string "_"))) identity $
         "body" <~ Core.lambdaBody (var "lam") $
         "newEnv" <~ (var "setTC" @@ (Scoping.extendGraphForLambda @@ (var "getTC" @@ var "gEnv") @@ var "lam") @@ var "gEnv") $
         analyzeFunctionTermWithGather @@ var "cx" @@ var "forBinding" @@ var "getTC" @@ var "setTC"
           @@ var "argMode" @@ var "newEnv"
           @@ var "tparams"
           @@ (Lists.cons (var "v") (var "args"))
           @@ var "bindings"
           @@ (Lists.cons (var "dom") (var "doms"))
           @@ var "tapps"
           @@ var "body")
        (analyzeFunctionTermWithFinish @@ var "cx" @@ var "getTC" @@ var "gEnv" @@ var "tparams" @@ var "args" @@ var "bindings" @@ var "doms" @@ var "tapps" @@ var "t"),
    _Term_let>>: "lt" ~>
      -- #799: a Let's own bindings may collide (by name) with bindings/args already
      -- accumulated from an enclosing lambda/let peeled off earlier in this same walk --
      -- not because the source term actually shadows (unshadowVariables already rules
      -- that out at the whole-term level), but because this function flattens originally
      -- separate, sibling-in-time Lets into one shared list that bindingsToStatements later
      -- renders into a single flat Java scope. Resolve each new binding name against the
      -- names already in scope (accumulated bindings + args), renaming on collision and
      -- substituting the rename into the remaining new bindings AND the body -- the same
      -- declaration-vs-use-site consistency that unshadowVariables and dedupBindingsWithBody
      -- already enforce at their own levels. Without this, a renamed declaration here
      -- reaches bindingsToStatements already decoupled from its own use sites in body,
      -- which only sees the raw (unrenamed) Let body via Core.letBody.
      "inScope0" <~ Sets.union (Sets.fromList (var "args")) (Sets.fromList (Lists.map (reify Core.bindingName) (var "bindings"))) $
      "resolveBinding" <~ ("acc" ~> "b" ~>
        "bname" <~ Core.bindingName (var "b") $
        "resolvedSoFar" <~ Pairs.first (var "acc") $
        "scopeSoFar" <~ Pairs.second (var "acc") $
        Logic.ifElse (Sets.member (var "bname") (var "scopeSoFar" :: TypedTerm (S.Set Name)))
          ("bname2" <~ Variables.freshNameAvoiding @@ var "bname" @@ var "scopeSoFar" $
            pair
              (Lists.cons (pair (var "bname") (var "bname2")) (var "resolvedSoFar"))
              (Sets.insert (var "bname2") (var "scopeSoFar")))
          (pair
            (var "resolvedSoFar")
            (Sets.insert (var "bname") (var "scopeSoFar" :: TypedTerm (S.Set Name))))) $
      "resolveState" <~ Lists.foldl (var "resolveBinding") (pair (list ([] :: [TypedTerm (Name, Name)])) (var "inScope0")) (Core.letBindings $ var "lt") $
      "renames" <~ Maps.fromList (Pairs.first (var "resolveState")) $
      "renameBindingName" <~ ("b" ~> Core.binding
        (Optionals.withDefault (Core.bindingName $ var "b") (Maps.lookup (Core.bindingName $ var "b") (var "renames" :: TypedTerm (M.Map Name Name))))
        (Variables.substituteVariables @@ var "renames" @@ (Core.bindingTerm $ var "b"))
        (Core.bindingTypeScheme $ var "b")) $
      "newBindings" <~ Lists.map (var "renameBindingName") (Core.letBindings $ var "lt") $
      "body" <~ Logic.ifElse (Maps.isEmpty (var "renames" :: TypedTerm (M.Map Name Name)))
        (Core.letBody $ var "lt")
        (Variables.substituteVariables @@ var "renames" @@ (Core.letBody $ var "lt")) $
      "newEnv" <~ (var "setTC" @@ (Scoping.extendGraphForLet @@ var "forBinding" @@ (var "getTC" @@ var "gEnv") @@ var "lt") @@ var "gEnv") $
      analyzeFunctionTermWithGather @@ var "cx" @@ var "forBinding" @@ var "getTC" @@ var "setTC"
        @@ boolean False @@ var "newEnv"
        @@ var "tparams"
        @@ var "args"
        @@ (Lists.concat2 (var "bindings") (var "newBindings"))
        @@ var "doms"
        @@ var "tapps"
        @@ var "body",
    _Term_typeApplication>>: "ta" ~>
      "taBody" <~ Core.typeApplicationTermBody (var "ta") $
      "typ" <~ Core.typeApplicationTermType (var "ta") $
      analyzeFunctionTermWithGather @@ var "cx" @@ var "forBinding" @@ var "getTC" @@ var "setTC"
        @@ var "argMode" @@ var "gEnv"
        @@ var "tparams"
        @@ var "args"
        @@ var "bindings"
        @@ var "doms"
        @@ (Lists.cons (var "typ") (var "tapps"))
        @@ var "taBody",
    _Term_typeLambda>>: "tl" ~>
      "tvar" <~ Core.typeLambdaParameter (var "tl") $
      "tlBody" <~ Core.typeLambdaBody (var "tl") $
      "newEnv" <~ (var "setTC" @@ (Scoping.extendGraphForTypeLambda @@ (var "getTC" @@ var "gEnv") @@ var "tl") @@ var "gEnv") $
      analyzeFunctionTermWithGather @@ var "cx" @@ var "forBinding" @@ var "getTC" @@ var "setTC"
        @@ var "argMode" @@ var "newEnv"
        @@ (Lists.cons (var "tvar") (var "tparams"))
        @@ var "args"
        @@ var "bindings"
        @@ var "doms"
        @@ var "tapps"
        @@ var "tlBody"]

definitionDependencyModuleNames :: TypedTermDefinition ([Definition] -> S.Set ModuleName)
definitionDependencyModuleNames = define "definitionDependencyModuleNames" $
  doc "Get dependency module names from definitions" $
  "defs" ~>
  "allNames" <~ Sets.unions (Lists.map (asTerm definitionReferencedNames) (var "defs") :: TypedTerm [S.Set Name]) $
  Sets.fromList (Optionals.givens (Lists.map (asTerm Names.moduleNameOf) (Sets.toList (var "allNames"))))

-- | Like 'definitionDependencyModuleNames', but instead of collapsing to a flat set of module
-- names it preserves, per dependency module, the COUNTED multiset of that module's local names
-- referenced by the given definitions (local name -> reference count). Needed by the textual-syntax
-- printer's import-aliasing gate (#804): the conflict graph's edges come from which local names two
-- dependency modules share, and each module's MWIS vertex weight is its total reference count here.
--
-- "Reference count" is per-definition membership: 'Dependencies.termDependencyNames'/
-- 'typeDependencyNames' return a 'Set Name' per definition (presence, not per-occurrence count), so
-- a name referenced by k of the definitions contributes k. This is a deterministic proxy for true
-- occurrence counts (which would require changing Dependencies.hs); it is sufficient for the MWIS
-- objective, where weights only decide collision winners and tie-order.
--
-- A name with no module part (a bare/unqualified name, e.g. a locally-bound variable) is dropped --
-- it belongs to no dependency module. The printed module's OWN namespace is NOT filtered out here;
-- callers that need to exclude it (as 'moduleAliases' does for self-references) delete it from the
-- result, exactly as they already delete it from 'definitionDependencyModuleNames''s output.
definitionDependencyNamesByModule :: TypedTermDefinition ([Definition] -> M.Map ModuleName (M.Map String Int))
definitionDependencyNamesByModule = define "definitionDependencyNamesByModule" $
  doc "Get, per dependency module, the counted multiset of its local names referenced by the definitions" $
  "defs" ~>
  -- One (ModuleName, localName) pair per (definition, referenced-name-with-a-module) hit; a name
  -- referenced in several definitions appears once per definition, which is exactly the count we want.
  "pairs" <~ Lists.concat (Lists.map
    ("def" ~> Optionals.givens (Lists.map
      ("nm" ~> Optionals.map
        ("mn" ~> pair (var "mn") (Names.localNameOf @@ var "nm"))
        (Names.moduleNameOf @@ var "nm"))
      (Sets.toList (Sets.union (definitionReferencedNames @@ var "def") (definitionTypeNames @@ var "def")))))
    (var "defs")) $
  -- Fold the pairs into a nested map ModuleName -> (localName -> count), incrementing on each hit.
  Lists.foldl
    ("acc" ~> "p" ~>
      "mn" <~ Pairs.first (var "p") $
      "local" <~ Pairs.second (var "p") $
      "inner" <~ Optionals.withDefault (Maps.empty :: TypedTerm (M.Map String Int)) (Maps.lookup (var "mn") (var "acc" :: TypedTerm (M.Map ModuleName (M.Map String Int)))) $
      "newCount" <~ Math.add (int32 1) (Optionals.withDefault (int32 0) (Maps.lookup (var "local") (var "inner" :: TypedTerm (M.Map String Int)))) $
      Maps.insert (var "mn") (Maps.insert (var "local") (var "newCount") (var "inner" :: TypedTerm (M.Map String Int))) (var "acc" :: TypedTerm (M.Map ModuleName (M.Map String Int))))
    (Maps.empty :: TypedTerm (M.Map ModuleName (M.Map String Int)))
    (var "pairs")

-- | Get the names a definition references, for dependency analysis: a type definition's referenced type
-- names, a term definition's referenced names, and for a primitive its signature's and optional
-- defaultImplementation's names (the latter is easy to miss; see checkUndeclaredDependencies's note).
-- A primitive additionally references the modules declaring the types that describe a primitive itself
-- (its definition record, term signature, and the types in the signature): no name inside the definition
-- mentions them, but generated code must import them (#837). This is the single source for both
-- 'definitionDependencyModuleNames' and 'definitionDependencyNamesByModule'.
definitionReferencedNames :: TypedTermDefinition (Definition -> S.Set Name)
definitionReferencedNames = define "definitionReferencedNames" $
  doc "Get the names referenced by a definition, including the primitive-shape names for a primitive" $
  "def" ~> match _Definition (var "def")
    Nothing [
    _Definition_type>>: "typeDef" ~>
      Dependencies.typeDependencyNames @@ true @@ (Core.typeSchemeBody $ Packaging.typeDefinitionBody (var "typeDef")),
    _Definition_term>>: "termDef" ~>
      Dependencies.termDependencyNames @@ true @@ true @@ true @@ Packaging.termDefinitionBody (var "termDef"),
    _Definition_primitive>>: "primDef" ~>
      Sets.union
        (Sets.fromList (list [
          Core.name (string "hydra.core.model.Type"),
          Core.name (string "hydra.core.packaging.PrimitiveDefinition"),
          Core.name (string "hydra.core.typing.TermSignature")]))
        (Sets.union
          (Dependencies.typeDependencyNames @@ true @@ (Core.typeSchemeBody $ Scoping.termSignatureToTypeScheme @@ Packaging.primitiveDefinitionSignature (var "primDef")))
          (Optionals.match (Packaging.primitiveDefinitionDefaultImplementation $ var "primDef")
            (Sets.empty :: TypedTerm (S.Set Name))
            ("impl" ~> Dependencies.termDependencyNames @@ true @@ true @@ true @@ var "impl")))]

-- | Get the names of the types that a term definition mentions only in type positions (type applications,
-- lambda domains, let-binding type schemes, its signature). 'definitionReferencedNames' does not scan these,
-- yet the printer writes each one as a name, so alias qualification must see them (#711).
definitionTypeNames :: TypedTermDefinition (Definition -> S.Set Name)
definitionTypeNames = define "definitionTypeNames" $
  doc ("Get the names of the types that a term definition mentions only in type positions (type applications, lambda domains, let-binding type schemes, its signature);"
    <> " 'definitionReferencedNames' does not scan these, yet the printer writes each one as a name") $
  "def" ~> match _Definition (var "def")
    (Just (Sets.empty :: TypedTerm (S.Set Name))) [
    _Definition_term>>: "td" ~>
      Sets.union
        (termTypeNames @@ Packaging.termDefinitionBody (var "td"))
        (Optionals.match (Packaging.termDefinitionSignature $ var "td")
          (Sets.empty :: TypedTerm (S.Set Name))
          ("sig" ~> Dependencies.typeDependencyNames @@ true @@ (Core.typeSchemeBody $ Scoping.termSignatureToTypeScheme @@ var "sig")))]

-- | Collect every local name bound by a lambda, let-binding, or forall anywhere within a term
-- (lambda/let parameters) or type (forall parameters), including under nested binders. Used by
-- the textual-syntax printer's unqualified-name gate (#711): a dependency module's local name must
-- never print bare if it coincides with a binder anywhere in the printed module, since a bare
-- reference inside that binder's scope would then resolve to the LOCAL binding instead of the
-- import on reparse -- a silent round-trip-breaking shadow, not merely an ambiguity. This is a
-- module-wide (not site-local) approximation: it forbids bareness for a name that shadows
-- ANYWHERE in the module, even in an unrelated definition where no actual conflict exists. Strictly
-- safe (never wrong), simply more conservative than an exact per-reference-site scope check would
-- be; see 'Print.Packaging.moduleAliasesWith's own doc comment for the full design note.
allBinderNamesInTerm :: TypedTermDefinition (Term -> S.Set Name)
allBinderNamesInTerm = define "allBinderNamesInTerm" $
  doc "Find every name bound by a lambda or let-binding anywhere within a term, including nested binders" $
  "term" ~>
  "ownBinders" <~ match _Term (var "term")
    (Just (Sets.empty :: TypedTerm (S.Set Name))) [
    _Term_lambda>>: "l" ~> Sets.singleton (Core.lambdaParameter $ var "l"),
    _Term_let>>: "l" ~> Sets.fromList (Lists.map (reify Core.bindingName) (Core.letBindings $ var "l"))] $
  Lists.foldl ("s" ~> "t" ~> Sets.union (var "s") (allBinderNamesInTerm @@ var "t"))
    (var "ownBinders")
    (Rewriting.subterms @@ var "term")

-- | Find every name bound by a forall anywhere within a type, including nested binders. The type
-- analog of 'allBinderNamesInTerm'.
allBinderNamesInType :: TypedTermDefinition (Type -> S.Set Name)
allBinderNamesInType = define "allBinderNamesInType" $
  doc "Find every name bound by a forall anywhere within a type, including nested binders" $
  "typ" ~>
  "ownBinders" <~ match _Type (var "typ")
    (Just (Sets.empty :: TypedTerm (S.Set Name))) [
    _Type_forall>>: "ft" ~> Sets.singleton (Core.forallTypeParameter $ var "ft")] $
  Lists.foldl ("s" ~> "t" ~> Sets.union (var "s") (allBinderNamesInType @@ var "t"))
    (var "ownBinders")
    (Rewriting.subtypes @@ var "typ")

-- | Find every name bound by a lambda, let-binding, or forall anywhere within a list of
-- definitions -- a type definition's own type-scheme variables, a term definition's own
-- lambda/let/forall binders (term-level and, via type applications/lambdas, type-level), and a
-- primitive definition's signature's forall variables. See 'allBinderNamesInTerm's doc comment for
-- why this module-wide set (not a site-local scope) is what the printer's bareness gate needs.
allBinderNamesInDefinitions :: TypedTermDefinition ([Definition] -> S.Set Name)
allBinderNamesInDefinitions = define "allBinderNamesInDefinitions" $
  doc "Find every lambda/let/forall-bound name anywhere within a list of definitions" $
  "defs" ~>
  "binderSetOf" <~ ("def" ~> match _Definition (var "def")
    Nothing [
    _Definition_type>>: "td" ~> Sets.union
      (Sets.fromList (Core.typeSchemeVariables $ Packaging.typeDefinitionBody (var "td")))
      (allBinderNamesInType @@ (Core.typeSchemeBody $ Packaging.typeDefinitionBody (var "td"))),
    _Definition_term>>: "termDef" ~> allBinderNamesInTerm @@ Packaging.termDefinitionBody (var "termDef"),
    _Definition_primitive>>: "primDef" ~> Sets.fromList
      (Core.typeSchemeVariables $ Scoping.termSignatureToTypeScheme @@ Packaging.primitiveDefinitionSignature (var "primDef"))]) $
  Sets.unions (Lists.map (var "binderSetOf") (var "defs") :: TypedTerm [S.Set Name])

dependencyModuleNames :: TypedTermDefinition (InferenceContext -> Graph -> Bool -> Bool -> Bool -> Bool -> [Binding] -> Either Error (S.Set ModuleName))
dependencyModuleNames = define "dependencyModuleNames" $
  doc "Find dependency module names in all of a set of terms (Either version)" $
  "cx" ~> "graph" ~> "binds" ~> "withPrims" ~> "withNoms" ~> "withSchema" ~> "els" ~>
  "depNames" <~ ("el" ~>
    "term" <~ Core.bindingTerm (var "el") $
    "deannotatedTerm" <~ Strip.deannotateTerm @@ var "term" $
    "dataNames" <~ Dependencies.termDependencyNames @@ var "binds" @@ var "withPrims" @@ var "withNoms" @@ var "term" $
    "schemaNames" <~ Logic.ifElse (var "withSchema")
      (Optionals.match (Core.bindingTypeScheme (var "el")) (Sets.empty :: TypedTerm (S.Set Name)) ("ts" ~> Dependencies.typeDependencyNames @@ true @@ Core.typeSchemeBody (var "ts")))
      (Sets.empty :: TypedTerm (S.Set Name)) $
    -- Handle encoded types: decode as Type and extract type dependency names
    Logic.ifElse (Predicates.isEncodedType @@ var "deannotatedTerm")
      (Eithers.map ("typ" ~> Sets.unions (list [
          var "dataNames", var "schemaNames",
          Dependencies.typeDependencyNames @@ true @@ var "typ"]))
        (Eithers.bimap ("_e" ~> Error.errorDecoding $ var "_e") ("_a" ~> var "_a")
            (decoderFor _Type @@ var "graph" @@ var "term")))
      -- Handle encoded terms: decode as Term and extract term dependency names
      (Logic.ifElse (Predicates.isEncodedTerm @@ var "deannotatedTerm")
        (Eithers.map ("decodedTerm" ~> Sets.unions (list [
            var "dataNames", var "schemaNames",
            Dependencies.termDependencyNames @@ var "binds" @@ var "withPrims" @@ var "withNoms" @@ var "decodedTerm"]))
          (Eithers.bimap ("_e" ~> Error.errorDecoding $ var "_e") ("_a" ~> var "_a")
              (decoderFor _Term @@ var "graph" @@ var "term")))
        (right (Sets.unions (list [var "dataNames", var "schemaNames"] :: TypedTerm [S.Set Name]))))) $
  Eithers.map ("namesList" ~> Sets.fromList (Optionals.givens (Lists.map (asTerm Names.moduleNameOf) (
      Sets.toList (Sets.unions (var "namesList"))))))
    (Eithers.mapList (var "depNames") (var "els"))

gatherApplications :: TypedTermDefinition (Term -> ([Term], Term))
gatherApplications = define "gatherApplications" $
  doc "Gather applications from a term, returning (args, baseTerm)" $
  "term" ~>
  -- Use a local recursive helper with an accumulator
  "go" <~ ("args" ~> "t" ~>
    match _Term (Strip.deannotateTerm @@ var "t")
      (Just $ pair (var "args") (var "t")) [
      _Term_application>>: "app" ~>
        "lhs" <~ Core.applicationFunction (var "app") $
        "rhs" <~ Core.applicationArgument (var "app") $
        var "go" @@ (Lists.cons (var "rhs") (var "args")) @@ var "lhs"]) $
  var "go" @@ (list ([] :: [TypedTerm Term])) @@ var "term"

gatherArgs :: TypedTermDefinition (Term -> [Term] -> (Term, [Term]))
gatherArgs = define "gatherArgs" $
  doc "Gather term arguments, stripping type-level constructs" $
  "term" ~> "args" ~>
  match _Term (Strip.deannotateTerm @@ var "term")
    (Just $ pair (var "term") (var "args")) [
    _Term_application>>: "app" ~>
      "lhs" <~ Core.applicationFunction (var "app") $
      "rhs" <~ Core.applicationArgument (var "app") $
      gatherArgs @@ var "lhs" @@ (Lists.cons (var "rhs") (var "args")),
    _Term_typeLambda>>: "tl" ~>
      "body" <~ Core.typeLambdaBody (var "tl") $
      gatherArgs @@ var "body" @@ var "args",
    _Term_typeApplication>>: "ta" ~>
      "body" <~ Core.typeApplicationTermBody (var "ta") $
      gatherArgs @@ var "body" @@ var "args"]

gatherArgsWithTypeApps :: TypedTermDefinition (Term -> [Term] -> [Type] -> (Term, [Term], [Type]))
gatherArgsWithTypeApps = define "gatherArgsWithTypeApps" $
  doc "Gather term and type arguments from a term" $
  "term" ~> "args" ~> "tyArgs" ~>
  match _Term (Strip.deannotateTerm @@ var "term")
    (Just $ triple (var "term") (var "args") (var "tyArgs")) [
    _Term_application>>: "app" ~>
      "lhs" <~ Core.applicationFunction (var "app") $
      "rhs" <~ Core.applicationArgument (var "app") $
      gatherArgsWithTypeApps @@ var "lhs" @@ (Lists.cons (var "rhs") (var "args")) @@ var "tyArgs",
    _Term_typeLambda>>: "tl" ~>
      "body" <~ Core.typeLambdaBody (var "tl") $
      gatherArgsWithTypeApps @@ var "body" @@ var "args" @@ var "tyArgs",
    _Term_typeApplication>>: "ta" ~>
      "body" <~ Core.typeApplicationTermBody (var "ta") $
      "typ" <~ Core.typeApplicationTermType (var "ta") $
      gatherArgsWithTypeApps @@ var "body" @@ var "args" @@ (Lists.cons (var "typ") (var "tyArgs"))]

lowerSelfTailRecursion :: TypedTermDefinition (Name -> [Name] -> Term -> Maybe TcoLoopPlan)
lowerSelfTailRecursion = define "lowerSelfTailRecursion" $
  doc "Lower a self-tail-recursive function body into an explicit TcoLoopPlan, or none if the body is not self-tail-recursive. Mirrors the traversal of isTailRecursiveInTailPosition, but builds a TcoStep tree instead of a boolean verdict." $
  "funcName" ~> "paramNames" ~> "body" ~>
  Logic.ifElse (isSelfTailRecursive @@ var "funcName" @@ var "body")
    (just $ record _TcoLoopPlan [
      _TcoLoopPlan_params>>: var "paramNames",
      _TcoLoopPlan_body>>: (lowerTcoStep @@ var "funcName" @@ var "paramNames" @@ var "body")])
    nothing

-- | Lower a term known to be in tail position (per isTailRecursiveInTailPosition) into a TcoStep.
--   Precondition: isTailRecursiveInTailPosition funcName term == True.
lowerTcoStep :: TypedTermDefinition (Name -> [Name] -> Term -> TcoStep)
lowerTcoStep = define "lowerTcoStep" $
  doc "Lower a term in tail position into a TcoStep (continue/return/cases/let_)" $
  "funcName" ~> "paramNames" ~> "term" ~>
    "stripped" <~ (Strip.deannotateAndDetypeTerm @@ var "term") $
    match _Term (var "stripped") (Just $
      -- Default: not a recognized tail-recursive shape; this is a terminal value
      inject _TcoStep _TcoStep_return (var "term")) [
      _Term_application>>: "app" ~>
        "gathered" <~ (gatherApplications @@ var "stripped") $
        "gatherArgs" <~ (Pairs.first $ var "gathered") $
        "gatherFun" <~ (Pairs.second $ var "gathered") $
        "strippedFun" <~ (Strip.deannotateAndDetypeTerm @@ var "gatherFun") $
        match _Term (var "strippedFun") (Just $
          inject _TcoStep _TcoStep_return (var "term")) [
          _Term_variable>>: "vname" ~>
            Logic.ifElse (Equality.equal (var "vname") (var "funcName"))
              -- Self-call in tail position: emit a continue step with the gathered
              -- arguments, reordered to match paramNames (by position; the Logic.and
              -- guard in isTailRecursiveInTailPosition already confirmed arity and
              -- argument safety, so no re-validation is needed here)
              (inject _TcoStep _TcoStep_continue (var "gatherArgs"))
              -- Not a self-call: terminal value
              (inject _TcoStep _TcoStep_return (var "term")),
          _Term_cases>>: "cs" ~>
            "tname" <~ (Core.caseStatementTypeName $ var "cs") $
            "cases_" <~ (Core.caseStatementCases $ var "cs") $
            "dflt" <~ (Core.caseStatementDefault $ var "cs") $
            "loweredCases" <~ (Lists.map
              ("field" ~>
                "handler" <~ (Core.caseAlternativeHandler $ var "field") $
                "strippedHandler" <~ (Strip.deannotateAndDetypeTerm @@ var "handler") $
                match _Term (var "strippedHandler") (Just $
                  -- Handlers are always lambdas by construction (CaseAlternative's own
                  -- invariant); this default never fires in practice, but is required by
                  -- the exhaustiveness check. Falls back to lowering the raw handler term
                  -- with a synthetic, never-referenced parameter name.
                  record _TcoCaseAlternative [
                    _TcoCaseAlternative_name>>: Core.caseAlternativeName (var "field"),
                    _TcoCaseAlternative_parameter>>: Core.name (string "_"),
                    _TcoCaseAlternative_handler>>:
                      (lowerTcoStep @@ var "funcName" @@ var "paramNames" @@ var "handler")]) [
                  _Term_lambda>>: "lam" ~>
                    "param" <~ (Core.lambdaParameter $ var "lam") $
                    "lamBody" <~ (Core.lambdaBody $ var "lam") $
                    record _TcoCaseAlternative [
                      _TcoCaseAlternative_name>>: Core.caseAlternativeName (var "field"),
                      _TcoCaseAlternative_parameter>>: var "param",
                      _TcoCaseAlternative_handler>>:
                        (lowerTcoStep @@ var "funcName" @@ var "paramNames" @@ var "lamBody")]])
              (var "cases_")) $
            "loweredDflt" <~ (Optionals.map
              ("d" ~> lowerTcoStep @@ var "funcName" @@ var "paramNames" @@ var "d")
              (var "dflt")) $
            -- The cases dispatch is unary (application(cases(...), scrutinee)); the
            -- DSL's `match` combinator always desugars to exactly this shape, so
            -- gatherArgs has exactly one element here.
            "scrutinee_" <~ (Optionals.withDefault (var "term") (Lists.head (var "gatherArgs"))) $
            inject _TcoStep _TcoStep_cases (record _TcoCaseStatement [
              _TcoCaseStatement_typeName>>: var "tname",
              _TcoCaseStatement_scrutinee>>: var "scrutinee_",
              _TcoCaseStatement_default>>: var "loweredDflt",
              _TcoCaseStatement_cases>>: var "loweredCases"])],
      -- Lambda: tail position is the body (transparent; the lambda itself is not re-emitted,
      -- consistent with isTailRecursiveInTailPosition treating it as a pass-through)
      _Term_lambda>>: "lam" ~>
        lowerTcoStep @@ var "funcName" @@ var "paramNames" @@ (Core.lambdaBody $ var "lam"),
      -- Let: tail position is the body; bindings are carried into the loop, recomputed each iteration
      _Term_let>>: "lt" ~>
        "loweredBindings" <~ (Lists.map
          ("b" ~> record _TcoBinding [
            _TcoBinding_name>>: Core.bindingName (var "b"),
            _TcoBinding_term>>: Core.bindingTerm (var "b"),
            _TcoBinding_typeScheme>>: Core.bindingTypeScheme (var "b")])
          (Core.letBindings $ var "lt")) $
        inject _TcoStep _TcoStep_let_ (record _TcoLet [
          _TcoLet_bindings>>: var "loweredBindings",
          _TcoLet_body>>: (lowerTcoStep @@ var "funcName" @@ var "paramNames" @@ (Core.letBody $ var "lt"))])]

isSelfTailRecursive :: TypedTermDefinition (Name -> Term -> Bool)
isSelfTailRecursive = define "isSelfTailRecursive" $
  doc "Check if a term body is self-tail-recursive with respect to a function name" $
  "funcName" ~> "body" ~>
    -- isFreeVariableInTerm returns True when v is NOT free (not present).
    -- So Logic.not means: the name IS present as a free variable.
    "callsSelf" <~ Logic.not (Variables.isFreeVariableInTerm @@ var "funcName" @@ var "body") $
    Logic.ifElse (var "callsSelf")
      (isTailRecursiveInTailPosition @@ var "funcName" @@ var "body")
      false

isSimpleAssignment :: TypedTermDefinition (Term -> Bool)
isSimpleAssignment = define "isSimpleAssignment" $
  doc "Check if a term can be encoded as a simple assignment" $
  "term" ~>
  match _Term (var "term")
    (Just $
      -- Check if the base term (after gathering args) is a union elimination
      "baseTerm" <~ Pairs.first (gatherArgs @@ var "term" @@ list ([] :: [TypedTerm Term])) $
      match _Term (var "baseTerm")
        (Just $ boolean True) [
        _Term_cases>>: constant (boolean False)]) [
    _Term_annotated>>: "at" ~>
      isSimpleAssignment @@ (Core.annotatedTermBody $ var "at"),
    _Term_lambda>>: constant (boolean False),
    _Term_let>>: constant (boolean False),
    _Term_typeLambda>>: constant (boolean False),
    _Term_typeApplication>>: "ta" ~>
      isSimpleAssignment @@ (Core.typeApplicationTermBody $ var "ta")]

isTailRecursiveInTailPosition :: TypedTermDefinition (Name -> Term -> Bool)
isTailRecursiveInTailPosition = define "isTailRecursiveInTailPosition" $
  doc "Check that all self-references are in tail position" $
  "funcName" ~> "term" ~>
    "stripped" <~ (Strip.deannotateAndDetypeTerm @@ var "term") $
    match _Term (var "stripped") (Just $
      -- Default: funcName must NOT appear free in this term (not a recognized tail position)
      Variables.isFreeVariableInTerm @@ var "funcName" @@ var "term") [
      -- Application: check if it's a self-tail-call or a case statement application
      _Term_application>>: "app" ~>
        "gathered" <~ (gatherApplications @@ var "stripped") $
        "gatherArgs" <~ (Pairs.first $ var "gathered") $
        "gatherFun" <~ (Pairs.second $ var "gathered") $
        "strippedFun" <~ (Strip.deannotateAndDetypeTerm @@ var "gatherFun") $
        match _Term (var "strippedFun") (Just $
          -- Unknown function form: funcName must not appear anywhere
          Variables.isFreeVariableInTerm @@ var "funcName" @@ var "term") [
          -- Variable: check if self-call
          _Term_variable>>: "vname" ~>
            Logic.ifElse (Equality.equal (var "vname") (var "funcName"))
              -- Self-call in tail position: args must not contain funcName
              -- and must not contain lambdas (closures over parameters break TCO
              -- because Python closures capture by reference, not by value)
              ("argsNoFunc" <~ (Lists.foldl
                ("ok" ~> "arg" ~>
                  Logic.and (var "ok")
                    (Variables.isFreeVariableInTerm @@ var "funcName" @@ var "arg"))
                true
                (var "gatherArgs")) $
               "argsNoLambda" <~ (Lists.foldl
                ("ok" ~> "arg" ~>
                  Logic.and (var "ok")
                    (Logic.not $ Rewriting.foldOverTerm @@ Coders.traversalOrderPre
                      @@ ("found" ~> "t" ~>
                        Logic.or (var "found")
                          (match _Term (var "t") (Just false) [
                            _Term_lambda>>: "lam" ~>
                              -- Any lambda in an argument disqualifies from TCO
                              "ignore" <~ (Core.lambdaBody $ var "lam") $
                              true]))
                      @@ false
                      @@ var "arg"))
                true
                (var "gatherArgs")) $
               Logic.and (var "argsNoFunc") (var "argsNoLambda"))
              -- Not a self-call: funcName must not appear anywhere in the term
              (Variables.isFreeVariableInTerm @@ var "funcName" @@ var "term"),
          -- Cases: case statement (union elimination)
          _Term_cases>>: "cs" ~>
            "cases_" <~ (Core.caseStatementCases $ var "cs") $
            "dflt" <~ (Core.caseStatementDefault $ var "cs") $
            -- All case branches must have funcName only in tail position
            "branchesOk" <~ (Lists.foldl
              ("ok" ~> "field" ~>
                Logic.and (var "ok")
                  (isTailRecursiveInTailPosition @@ var "funcName" @@ Core.caseAlternativeHandler (var "field")))
              true
              (var "cases_")) $
            -- Default branch (if present) must also be tail-recursive
            "dfltOk" <~ (Optionals.match (var "dflt") true ("d" ~> isTailRecursiveInTailPosition @@ var "funcName" @@ var "d")) $
            -- Arguments to the case statement must NOT contain funcName
            "argsOk" <~ (Lists.foldl
              ("ok" ~> "arg" ~>
                Logic.and (var "ok")
                  (Variables.isFreeVariableInTerm @@ var "funcName" @@ var "arg"))
              true
              (var "gatherArgs")) $
            Logic.and (Logic.and (var "branchesOk") (var "dfltOk")) (var "argsOk")],
      -- Lambda: tail position is the body
      _Term_lambda>>: "lam" ~>
        isTailRecursiveInTailPosition @@ var "funcName" @@ (Core.lambdaBody $ var "lam"),
      -- Let: tail position is the body; bindings must not contain funcName
      _Term_let>>: "lt" ~>
        "bindingsOk" <~ (Lists.foldl
          ("ok" ~> "b" ~>
            Logic.and (var "ok")
              (Variables.isFreeVariableInTerm @@ var "funcName" @@ Core.bindingTerm (var "b")))
          true
          (Core.letBindings $ var "lt")) $
        Logic.and (var "bindingsOk")
          (isTailRecursiveInTailPosition @@ var "funcName" @@ (Core.letBody $ var "lt"))]

moduleContainsBinaryLiterals :: TypedTermDefinition (Module -> Bool)
moduleContainsBinaryLiterals = define "moduleContainsBinaryLiterals" $
  doc "Check whether a module contains any binary literal values" $
  "mod" ~>
  "checkTerm" <~ ("found" ~> "term" ~> Logic.or (var "found") $
    match _Term (var "term") (Just false) [
      _Term_literal>>: "lit" ~>
        match _Literal (var "lit") (Just false) [
          _Literal_binary>>: constant true]]) $
  "termContainsBinary" <~ ("term" ~>
    Rewriting.foldOverTerm @@ Coders.traversalOrderPre @@ var "checkTerm" @@ false @@ var "term") $
  "defTerms" <~ Optionals.givens (Lists.map
    ("d" ~> match _Definition (var "d") (Just nothing) [
      _Definition_term>>: "td" ~> just (Packaging.termDefinitionBody $ var "td")])
    (Packaging.moduleDefinitions (var "mod"))) $
  Lists.foldl
    ("acc" ~> "t" ~> Logic.or (var "acc") (var "termContainsBinary" @@ var "t"))
    false
    (var "defTerms")

moduleContainsDecimalLiterals :: TypedTermDefinition (Module -> Bool)
moduleContainsDecimalLiterals = define "moduleContainsDecimalLiterals" $
  doc "Check whether a module contains any decimal literal values" $
  "mod" ~>
  "checkTerm" <~ ("found" ~> "term" ~> Logic.or (var "found") $
    match _Term (var "term") (Just false) [
      _Term_literal>>: "lit" ~>
        match _Literal (var "lit") (Just false) [
          _Literal_decimal>>: constant true]]) $
  "termContainsDecimal" <~ ("term" ~>
    Rewriting.foldOverTerm @@ Coders.traversalOrderPre @@ var "checkTerm" @@ false @@ var "term") $
  "defTerms" <~ Optionals.givens (Lists.map
    ("d" ~> match _Definition (var "d") (Just nothing) [
      _Definition_term>>: "td" ~> just (Packaging.termDefinitionBody $ var "td")])
    (Packaging.moduleDefinitions (var "mod"))) $
  Lists.foldl
    ("acc" ~> "t" ~> Logic.or (var "acc") (var "termContainsDecimal" @@ var "t"))
    false
    (var "defTerms")

moduleDependencyModuleNames :: TypedTermDefinition (InferenceContext -> Graph -> Bool -> Bool -> Bool -> Bool -> Module -> Either Error (S.Set ModuleName))
moduleDependencyModuleNames = define "moduleDependencyModuleNames" $
  doc "Find dependency module names in all elements of a module, excluding the module's own module name (Either version)" $
  "cx" ~> "graph" ~> "binds" ~> "withPrims" ~> "withNoms" ~> "withSchema" ~> "mod" ~>
  "allBindings" <~ Optionals.givens (Lists.map
    ("d" ~> match _Definition (var "d") (Just nothing) [
      _Definition_type>>: "td" ~>
        just (Annotations.typeBinding @@ (Packaging.typeDefinitionName $ var "td") @@ (Core.typeSchemeBody $ Packaging.typeDefinitionBody $ var "td")),
      _Definition_term>>: "td" ~>
        just (Core.binding (Packaging.termDefinitionName $ var "td") (Packaging.termDefinitionBody $ var "td")
          (Optionals.map (asTerm Scoping.termSignatureToTypeScheme) $ Packaging.termDefinitionSignature $ var "td"))])
    (Packaging.moduleDefinitions (var "mod"))) $
  Eithers.map
    ("deps" ~> Sets.delete (Packaging.moduleName (var "mod")) (var "deps"))
    (dependencyModuleNames @@ var "cx" @@ var "graph" @@ var "binds" @@ var "withPrims" @@ var "withNoms" @@ var "withSchema" @@
      (var "allBindings"))

moduleNamesForDefinitions :: TypedTermDefinition ((ModuleName -> a) -> ModuleName -> [Definition] -> ModuleNames a)
moduleNamesForDefinitions = define "moduleNamesForDefinitions" $
  doc "Create module names mapping for definitions" $
  "encodeModuleName" ~> "focusNs" ~> "defs" ~>
  "nss" <~ Sets.delete (var "focusNs") (definitionDependencyModuleNames @@ var "defs") $
  "toPair" <~ ("ns" ~> pair (var "ns") (var "encodeModuleName" @@ var "ns")) $
  Util.moduleNames (var "toPair" @@ var "focusNs") (Maps.fromList (Lists.map (var "toPair") (Sets.toList (var "nss" :: TypedTerm (S.Set ModuleName)))))

-- | Collect the names of the types that a term's own nodes mention, at any depth: type applications,
-- lambda domains and let-binding type schemes.
termTypeNames :: TypedTermDefinition (Term -> S.Set Name)
termTypeNames = define "termTypeNames" $
  doc "Collect the names of the types that a term's own nodes mention, at any depth: type applications, lambda domains and let-binding type schemes" $
  "term" ~>
  "own" <~ match _Term (var "term")
    (Just (Sets.empty :: TypedTerm (S.Set Name))) [
    _Term_lambda>>: "l" ~> Optionals.match (Core.lambdaDomain $ var "l")
      (Sets.empty :: TypedTerm (S.Set Name))
      ("dom" ~> Dependencies.typeDependencyNames @@ true @@ var "dom"),
    _Term_let>>: "l" ~> Sets.unions (Lists.map
      ("b" ~> Optionals.match (Core.bindingTypeScheme $ var "b")
        (Sets.empty :: TypedTerm (S.Set Name))
        ("ts" ~> Dependencies.typeDependencyNames @@ true @@ (Core.typeSchemeBody $ var "ts")))
      (Core.letBindings $ var "l")),
    _Term_typeApplication>>: "ta" ~> Dependencies.typeDependencyNames @@ true @@ (Core.typeApplicationTermType $ var "ta")] $
  Lists.foldl ("s" ~> "t" ~> Sets.union (var "s") (termTypeNames @@ var "t"))
    (var "own")
    (Rewriting.subterms @@ var "term")
