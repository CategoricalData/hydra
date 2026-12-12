{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Kernel.Terms.Dependencies where

-- Standard imports for kernel terms modules
import Hydra.Kernel hiding (
  definitionsWithDependencies,
  flattenLetTerms,
  inlineType,
  isLambda,
  liftLambdaAboveLet,
  pruneLet,
  replaceTypedefs,
  simplifyTerm,
  termDependencyNames,
  toShortNames,
  topologicalSortBindingMap,
  topologicalSortBindings,
  topologicalSortTypeDefinitions,
  typeDependencyNames,
  typeNamesInType)
import qualified Hydra.Core.Dsl.Paths        as Paths
import qualified Hydra.Core.Overlay.Haskell.Dsl.Annotations       as Annotations
import qualified Hydra.Sources.Kernel.Terms.Annotations as KernelAnnotations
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
import qualified Hydra.Core.Dsl.Lib.Ordering as Ordering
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
import qualified Hydra.Core.Dsl.Errors       as Error
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants     as Variants
import           Hydra.Sources.Kernel.Types.All
import           Prelude hiding ((++))
import qualified Data.Int                    as I
import qualified Data.List                   as L
import qualified Data.Map                    as M
import qualified Data.Set                    as S
import qualified Data.Maybe                  as Y

import qualified Hydra.Sources.Kernel.Terms.Constants as Constants
import qualified Hydra.Sources.Kernel.Terms.Lexical as Lexical
import qualified Hydra.Sources.Kernel.Terms.Names as Names
import qualified Hydra.Sources.Kernel.Terms.Rewriting as Rewriting
import qualified Hydra.Sources.Kernel.Terms.Sorting as Sorting
import qualified Hydra.Sources.Kernel.Terms.Strip as Strip
import qualified Hydra.Sources.Kernel.Terms.Variables as Variables


ns :: ModuleName
ns = ModuleName "hydra.core.dependencies"

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModuleName ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([KernelAnnotations.ns, Constants.ns, Lexical.ns, Names.ns, Rewriting.ns, Sorting.ns, Strip.ns, Variables.ns] L.++ kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just ("Dependency extraction, binding sort, and let normalization"))}
  where
   definitions = [
     toDefinition definitionsWithDependencies,
     toDefinition flattenLetTerms,
     toDefinition inlineType,
     toDefinition isLambda,
     toDefinition liftLambdaAboveLet,
     toDefinition pruneLet,
     toDefinition replaceTypedefs,
     toDefinition simplifyTerm,
     toDefinition termDependencyNames,
     toDefinition toShortNames,
     toDefinition topologicalSortBindingMap,
     toDefinition topologicalSortBindings,
     toDefinition topologicalSortTypeDefinitions,
     toDefinition typeDependencyNames,
     toDefinition typeNamesInType]

definitionsWithDependencies :: TypedTermDefinition (InferenceContext -> Graph -> [Binding] -> Either Error [Binding])
definitionsWithDependencies = define "definitionsWithDependencies" $
  doc "Get definitions with their dependencies" $
  "cx" ~> "graph" ~> "original" ~>
  "depNames" <~ ("el" ~> Sets.toList (termDependencyNames @@ true @@ false @@ false @@ (Core.bindingTerm (var "el")))) $
  "allDepNames" <~ Lists.distinct (Lists.concat2
    (Lists.map (reify Core.bindingName) (var "original"))
    (Lists.concat (Lists.map (var "depNames") (var "original")))) $
  Eithers.mapList ("name" ~> Lexical.requireBinding @@ var "graph" @@ var "name") (var "allDepNames")

flattenLetTerms :: TypedTermDefinition (Term -> Term)
flattenLetTerms = define "flattenLetTerms" $
  doc "Flatten nested let expressions" $
  "term" ~>
  "rewriteBinding" <~ ("binding" ~>
    "key0" <~ Core.bindingName (var "binding") $
    "val0" <~ Core.bindingTerm (var "binding") $
    "t" <~ Core.bindingTypeScheme (var "binding") $
    match _Term (var "val0")
      (Just $ pair (Core.binding (var "key0") (var "val0") (var "t")) (list ([] :: [TypedTerm Binding]))) [
      _Term_annotated>>: "at" ~>
        "val1" <~ Core.annotatedTermBody (var "at") $
        "ann" <~ Core.annotatedTermAnnotation (var "at") $
        "recursive" <~ var "rewriteBinding" @@ (Core.binding (var "key0") (var "val1") (var "t")) $
        "innerBinding" <~ Pairs.first (var "recursive") $
        "deps" <~ Pairs.second (var "recursive") $
        "val2" <~ Core.bindingTerm (var "innerBinding") $
        pair
          (Core.binding (var "key0") (Core.termAnnotated $ Core.annotatedTerm (var "val2") (var "ann")) (var "t"))
          (var "deps"),
      _Term_let>>: "innerLet" ~>
        "bindings1" <~ Core.letBindings (var "innerLet") $
        "body1" <~ Core.letBody (var "innerLet") $
        "prefix" <~ Strings.concat2 (unwrap _Name @@ var "key0") (string "_") $
        "qualify" <~ ("n" ~> Core.name $ Strings.concat2 (var "prefix") (unwrap _Name @@ var "n")) $
        "toSubstPair" <~ ("b" ~> pair (Core.bindingName $ var "b") (var "qualify" @@ (Core.bindingName $ var "b"))) $
        "subst" <~ (Maps.fromList (Lists.map (var "toSubstPair") (var "bindings1")) :: TypedTerm (M.Map Name Name)) $
        "replaceVars" <~ Variables.substituteVariables @@ var "subst" $
        "newBody" <~ var "replaceVars" @@ var "body1" $
        "newBinding" <~ ("b" ~> Core.binding
          (var "qualify" @@ (Core.bindingName $ var "b"))
          (var "replaceVars" @@ (Core.bindingTerm $ var "b"))
          (Core.bindingTypeScheme $ var "b")) $
        pair
          (Core.binding (var "key0") (var "newBody") (var "t"))
          (Lists.map (var "newBinding") (var "bindings1"))]) $
  -- flattenBodyLet: if body is a let, merge its bindings into the outer let
  -- Note: The default case uses concat2 with empty list to force bindings to have type [Binding]
  -- This ensures proper type inference and prevents incorrect generalization
  "flattenBodyLet" <~ ("bindings" ~> "body" ~>
    match _Term (var "body") (Just $ pair (Lists.concat2 (list ([] :: [TypedTerm Binding])) (var "bindings")) (var "body")) [
      _Term_let>>: "innerLt" ~>
        "innerBindings" <~ Core.letBindings (var "innerLt") $
        "innerBody" <~ Core.letBody (var "innerLt") $
        var "flattenBodyLet" @@ Lists.concat2 (var "bindings") (var "innerBindings") @@ var "innerBody"]) $
  "flatten" <~ ("recurse" ~> "term" ~>
    "rewritten" <~ var "recurse" @@ var "term" $
    match _Term (var "rewritten")
      (Just $ var "rewritten") [
      _Term_let>>: "lt" ~>
        "bindings" <~ Core.letBindings (var "lt") $
        "body" <~ Core.letBody (var "lt") $
        -- Put dependencies BEFORE the binding that depends on them
        -- This is important for hoisting: dependencies need to be hoisted first
        -- so that transitive capture works correctly
        "forResult" <~ ("hr" ~> Lists.concat2 (Pairs.second $ var "hr") (Lists.singleton (Pairs.first $ var "hr"))) $
        "flattenedBindings" <~ Lists.concat (Lists.map (var "forResult" <.> var "rewriteBinding") (var "bindings")) $
        -- Now check if body is also a let and merge those bindings too
        "merged" <~ var "flattenBodyLet" @@ var "flattenedBindings" @@ var "body" $
        "newBindings" <~ Pairs.first (var "merged") $
        "newBody" <~ Pairs.second (var "merged") $
        Core.termLet $ Core.let_ (var "newBindings") (var "newBody")]) $
  Rewriting.rewriteTerm @@ var "flatten" @@ var "term"

inlineType :: TypedTermDefinition (M.Map Name Type -> Type -> Prelude.Either Error Type)
inlineType = define "inlineType" $
  doc "Inline all type variables in a type using the provided schema (Either version). Note: this function is only appropriate for nonrecursive type definitions; a cycle of type references is an error" $
  "schema" ~> "typ" ~>
  "go" <~ ("visited" ~> "t0" ~>
    "f" <~ ("recurse" ~> "typ" ~>
      "afterRecurse" <~ ("tr" ~> match _Type (var "tr")
        (Just $ right $ var "tr") [
        _Type_variable>>: "v" ~>
          Logic.ifElse (Sets.member (var "v" :: TypedTerm Name) (var "visited"))
            (left $ Error.errorOther $ Error.otherError $ Strings.concat2 (string "cyclic type reference through ") (unwrap _Name @@ var "v"))
            (Optionals.match (Maps.lookup (var "v" :: TypedTerm Name) (var "schema")) (left $ Error.errorOther $ Error.otherError $ Strings.concat2 (string "No such type in schema: ") (unwrap _Name @@ var "v")) (var "go" @@ (Sets.insert (var "v" :: TypedTerm Name) (var "visited"))))]) $
      "tr" <<~ var "recurse" @@ var "typ" $
      var "afterRecurse" @@ var "tr") $
    Rewriting.rewriteTypeM @@ var "f" @@ var "t0") $
  var "go" @@ (Sets.empty :: TypedTerm (S.Set Name)) @@ var "typ"

isLambda :: TypedTermDefinition (Term -> Bool)
isLambda = define "isLambda" $
  doc "Check whether a term is a lambda, possibly nested within let and/or annotation terms" $
  "term" ~> match _Term (Strip.deannotateTerm @@ var "term")
    (Just false) [
    _Term_lambda>>: constant true,
    _Term_let>>: "lt" ~> isLambda @@ (project _Let _Let_body @@ var "lt")]

-- TODO: account for shadowing among let- and lambda-bound variables
liftLambdaAboveLet :: TypedTermDefinition (Term -> Term)
liftLambdaAboveLet = define "liftLambdaAboveLet" $
  doc ("Rewrite terms like `let foo = bar in λx.baz` to `λx.let foo = bar in baz`, lifting lambda-bound variables"
    <> " above let-bound variables, recursively. This is helpful for targets such as Python.") $
  "term0" ~>
  "rewrite" <~ ("recurse" ~> "term" ~>
    "rewriteBinding" <~ ("b" ~> Core.bindingWithTerm (var "b") $ var "rewrite" @@ var "recurse" @@ Core.bindingTerm (var "b")) $
    "rewriteBindings" <~ ("bs" ~> Lists.map (var "rewriteBinding") (var "bs")) $
    "digForLambdas" <~ ("original" ~> "cons" ~> "term" ~> match _Term (var"term")
      (Just $ var "recurse" @@ var "original") [
      _Term_annotated>>: "at" ~> var "digForLambdas"
        @@ var "original"
        @@ ("t" ~> Core.termAnnotated $ Core.annotatedTermWithBody (var "at") (var "cons" @@ var "t"))
        @@ (Core.annotatedTermBody $ var "at"),
      _Term_lambda>>: "l" ~> Core.termLambda $ Core.lambdaWithBody (var "l") $
        var "digForLambdas"
          @@ (var "cons" @@ (Core.lambdaBody $ var "l"))
          @@ ("t" ~> var "cons" @@ var "t")
          @@ (Core.lambdaBody $ var "l"),
      _Term_let>>: "l" ~> var "digForLambdas"
        @@ var "original"
        @@ ("t" ~> var "cons" @@ (Core.termLet $ Core.let_ (var "rewriteBindings" @@ (Core.letBindings $ var "l")) (var "t")))
        @@ Core.letBody (var "l")]) $
    -- Note: we match *before* recursing for the sake of efficiency.
    match _Term (var "term")
      (Just $ var "recurse" @@ var "term") [
      _Term_let>>: "l" ~> var "digForLambdas"
        @@ var "term"
        @@ ("t" ~> Core.termLet $ Core.let_ (var "rewriteBindings" @@ (Core.letBindings $ var "l")) (var "t"))
        @@ Core.letBody (var "l")]) $
  Rewriting.rewriteTerm @@ var "rewrite" @@ var "term0"

pruneLet :: TypedTermDefinition (Let -> Let)
pruneLet = define "pruneLet" $
  doc ("Given a let expression, remove any unused bindings. The resulting expression is still a let,"
    <> " even if has no remaining bindings") $
  "l" ~>
  "bindingMap" <~ (Maps.fromList (Lists.map
    ("b" ~> pair (Core.bindingName $ var "b") (Core.bindingTerm $ var "b")) $ Core.letBindings $ var "l") :: TypedTerm (M.Map Name Term)) $
  "rootName" <~ Core.name (string "[[[root]]]") $
  -- Look up n in bindingMap; a missing name is unreachable here since the
  -- caller only calls adj on names present in the map. Fall back to Unit.
  "adj" <~ ("n" ~> Sets.intersection (Sets.fromList $ Maps.keys $ var "bindingMap")
      (Variables.freeVariablesInTerm @@ (Logic.ifElse (Equality.equal (var "n") (var "rootName"))
        (Core.letBody $ var "l")
        (Optionals.withDefault Core.termUnit (Maps.lookup (var "n" :: TypedTerm Name) (var "bindingMap")))))) $
  "reachable" <~ (Sorting.findReachableNodes @@ var "adj" @@ (var "rootName" :: TypedTerm Name)) $
  "prunedBindings" <~ Lists.filter
    ("b" ~> Sets.member (Core.bindingName $ var "b") (var "reachable"))
    (Core.letBindings $ var "l") $
  Core.let_
    (var "prunedBindings")
    (Core.letBody $ var "l")

replaceTypedefs :: TypedTermDefinition (M.Map Name TypeScheme -> Type -> Prelude.Either Error Type)
replaceTypedefs = define "replaceTypedefs" $
  doc "Replace all occurrences of simple typedefs (type aliases) with the aliased types, recursively; a cycle of aliases is an error" $
  "types" ~> "typ0" ~>
  "go" <~ ("visited" ~> "t0" ~>
    "rewrite" <~ ("recurse" ~> "typ" ~>
      -- Note: dflt (recurse @@ typ) is NOT bound as a let here, because in strict languages (Java, Python)
      -- this would eagerly recurse into Record/Union/Wrap fields, causing infinite recursion on recursive types.
      -- Instead, we inline (recurse @@ typ) only where needed.
      match _Type (var "typ")
        (Just $ var "recurse" @@ var "typ") [
  --      _Type_forall>>: "ft" ~> ... -- TODO: shadowing via forall-bound variables
        _Type_annotated>>: "at" ~>
          "body" <<~ var "rewrite" @@ var "recurse" @@ (Core.annotatedTypeBody $ var "at") $
          right $ Core.typeAnnotated $ Core.annotatedType
            (var "body")
            (Core.annotatedTypeAnnotation $ var "at"),
        _Type_record>>: constant $ right $ var "typ",
        _Type_union>>: constant $ right $ var "typ",
        _Type_variable>>: "v" ~>
          "forMono" <~ ("t" ~> match _Type (var "t")
            (Just $
              Logic.ifElse (Sets.member (var "v" :: TypedTerm Name) (var "visited"))
                (left $ Error.errorOther $ Error.otherError $ Strings.concat2 (string "cyclic type alias through ") (unwrap _Name @@ var "v"))
                (var "go" @@ (Sets.insert (var "v" :: TypedTerm Name) (var "visited")) @@ var "t")) [
            _Type_record>>: constant $ right $ var "typ",
            _Type_union>>: constant $ right $ var "typ",
            _Type_wrap>>: constant $ right $ var "typ"]) $
          "forTypeScheme" <~ ("ts" ~>
            "t" <~ Core.typeSchemeBody (var "ts") $
            Logic.ifElse (Lists.isEmpty $ Core.typeSchemeVariables $ var "ts")
              (var "forMono" @@ var "t")
              (right $ var "typ")) $ -- TODO: this may be too simple
          optCases (Maps.lookup (var "v" :: TypedTerm Name) (var "types"))
          (right $ var "typ")
          ("ts" ~> var "forTypeScheme" @@ var "ts"),
        _Type_wrap>>: constant $ right $ var "typ"]) $
    Rewriting.rewriteTypeM @@ var "rewrite" @@ var "t0") $
  var "go" @@ (Sets.empty :: TypedTerm (S.Set Name)) @@ var "typ0"

simplifyTerm :: TypedTermDefinition (Term -> Term)
simplifyTerm = define "simplifyTerm" $
  doc "Simplify terms by applying beta reduction where possible" $
  "term" ~>
  "simplify" <~ ("recurse" ~> "term" ~>
    "forRhs" <~ ("rhs" ~> "var" ~> "body" ~> match _Term (Strip.deannotateTerm @@ var "rhs")
      (Just $ var "term") [
      _Term_variable>>: "v" ~>
        simplifyTerm @@ (Variables.substituteVariable @@ var "var" @@ var "v" @@ var "body")]) $
    "forLhs" <~ ("lhs" ~> "rhs" ~>
      match _Term (Strip.deannotateTerm @@ var "lhs")
        (Just $ var "term") [
        _Term_lambda>>: "l" ~>
          "var" <~ Core.lambdaParameter (var "l") $
          "body" <~ Core.lambdaBody (var "l") $
          Logic.ifElse (Sets.member (var "var") (Variables.freeVariablesInTerm @@ var "body"))
            (var "forRhs" @@ var "rhs" @@ var "var" @@ var "body")
            (simplifyTerm @@ var "body")]) $
    "forTerm" <~ ("stripped" ~> match _Term (var "stripped")
      (Just $ var "term") [
      _Term_application>>: "app" ~>
        "lhs" <~ Core.applicationFunction (var "app") $
        "rhs" <~ Core.applicationArgument (var "app") $
        var "forLhs" @@ var "lhs" @@ var "rhs"]) $
    "stripped" <~ Strip.deannotateTerm @@ var "term" $
    var "recurse" @@ (var "forTerm" @@ var "stripped")) $
  Rewriting.rewriteTerm @@ var "simplify" @@ var "term"

termDependencyNames :: TypedTermDefinition (Bool -> Bool -> Bool -> Term -> S.Set Name)
termDependencyNames = define "termDependencyNames" $
  doc "Note: does not distinguish between bound and free variables; use freeVariablesInTerm for that" $
  "binds" ~> "withPrims" ~> "withNoms" ~> "term0" ~>
  "addNames" <~ ("names" ~> "term" ~>
    "nominal" <~ ("name" ~> Logic.ifElse (var "withNoms")
      (Sets.insert (var "name" :: TypedTerm Name) (var "names"))
      (var "names")) $
    "prim" <~ ("name" ~> Logic.ifElse (var "withPrims")
      (Sets.insert (var "name" :: TypedTerm Name) (var "names"))
      (var "names")) $
    "var" <~ ("name" ~> Logic.ifElse (var "binds")
      (Sets.insert (var "name" :: TypedTerm Name) (var "names"))
      (var "names")) $
    match _Term (var "term")
      (Just $ var "names") [
      _Term_cases>>: "caseStmt" ~> var "nominal" @@ (Core.caseStatementTypeName $ var "caseStmt"),
      _Term_project>>: "proj" ~> var "nominal" @@ (Core.projectionTypeName $ var "proj"),
      _Term_unwrap>>: "name" ~> var "nominal" @@ var "name",
      _Term_record>>: "record" ~> var "nominal" @@ (Core.recordTypeName $ var "record"),
      _Term_inject>>: "injection" ~> var "nominal" @@ (Core.injectionTypeName $ var "injection"),
      _Term_variable>>: "name" ~> var "var" @@ var "name",
      _Term_wrap>>: "wrappedTerm" ~> var "nominal" @@ (Core.wrappedTermTypeName $ var "wrappedTerm")]) $
  Rewriting.foldOverTerm @@ Coders.traversalOrderPre @@ var "addNames" @@ (Sets.empty :: TypedTerm (S.Set Name)) @@ var "term0"

toShortNames :: TypedTermDefinition ([Name] -> M.Map Name Name)
toShortNames = define "toShortNames" $
  doc "Generate short names from a list of fully qualified names" $
  "original" ~>
  "addName" <~ ("acc" ~> "name" ~>
    "local" <~ Names.localNameOf @@ var "name" $
    "group" <~ Optionals.withDefault (Sets.empty :: TypedTerm (S.Set Name)) (Maps.lookup (var "local" :: TypedTerm Name) (var "acc")) $
    Maps.insert (var "local" :: TypedTerm Name) (Sets.insert (var "name" :: TypedTerm Name) (var "group")) (var "acc")) $
  "groupNamesByLocal" <~ ("names" ~> Lists.foldl (var "addName") (Maps.empty :: TypedTerm (M.Map Name (S.Set Name))) (var "names")) $
  "groups" <~ var "groupNamesByLocal" @@ var "original" $
  "renameGroup" <~ ("localNames" ~>
    "local" <~ Pairs.first (var "localNames") $
    "names" <~ Pairs.second (var "localNames") $
    "rangeFrom" <~ ("start" ~> Lists.cons (var "start") (var "rangeFrom" @@ (Math.add (var "start") (int32 1)))) $
    "rename" <~ ("name" ~> "i" ~> pair (var "name") $ Core.name $
      Logic.ifElse (Ordering.gt (var "i") (int32 1))
        (Strings.concat2 (var "local") (Literals.printInt32 $ var "i"))
        (var "local")) $
    Lists.zipWith (var "rename") (Sets.toList (var "names" :: TypedTerm (S.Set Name))) (var "rangeFrom" @@ int32 1)) $
  ((Maps.fromList $ Lists.concat $ Lists.map (var "renameGroup") $ Maps.toList (var "groups" :: TypedTerm (M.Map Name (S.Set Name)))) :: TypedTerm (M.Map Name Name))

topologicalSortBindingMap :: TypedTermDefinition (M.Map Name Term -> [[(Name, Term)]])
topologicalSortBindingMap = define "topologicalSortBindingMap" $
  doc ("Topological sort of connected components, in terms of dependencies between variable/term binding pairs."
    <> " The SCC partitioning is what makes the result usable as an emission order in every target language:"
    <> " non-recursive bindings emit in dependency order, while a mutually recursive cluster is delivered"
    <> " together so the emitter can wrap it in whatever construct the host requires (mutual `let`s, joint"
    <> " class files, forward declarations).") $
  "bindingMap" ~>
  "bindings" <~ Maps.toList (var "bindingMap" :: TypedTerm (M.Map Name Term)) $
  "keys" <~ (Sets.fromList (Lists.map (reify Pairs.first) (var "bindings")) :: TypedTerm (S.Set Name)) $
  "hasTypeAnnotation" <~ ("term" ~>
    Optionals.isGiven (KernelAnnotations.getTermAnnotation @@ Constants.keyType @@ var "term")) $
  "depsOf" <~ ("nameAndTerm" ~>
    "name" <~ Pairs.first (var "nameAndTerm") $
    "term" <~ Pairs.second (var "nameAndTerm") $
    pair (var "name") $ Logic.ifElse (var "hasTypeAnnotation" @@ var "term")
      (list ([] :: [TypedTerm Name]))
      (Sets.toList $ Sets.intersection (var "keys") $ Variables.freeVariablesInTerm @@ var "term")) $
  "toPair" <~ ("name" ~> pair (var "name") $ Optionals.withDefault
    (Core.termLiteral $ Core.literalString $ string "Impossible!")
    (Maps.lookup (var "name" :: TypedTerm Name) (var "bindingMap"))) $
  Lists.map (reify $ Lists.map $ var "toPair") (Sorting.topologicalSortComponents @@ (Lists.map (var "depsOf") (var "bindings") :: TypedTerm [(Name, [Name])]))

topologicalSortBindings :: TypedTermDefinition ([Binding] -> Either [[Name]] [Name])
topologicalSortBindings = define "topologicalSortBindings" $
  doc ("Topological sort of bindings based on their dependencies."
    <> " Returns `Right` with a flat order when the dependency graph is acyclic;"
    <> " returns `Left` with the cyclic SCCs when it is not. Use this variant when the consumer needs"
    <> " a strict acyclic ordering and must reject cycles (e.g. import resolution);"
    <> " use `topologicalSortBindingMap` when mutual recursion should be packaged into SCC groups instead.") $
  "els" ~>
  "adjlist" <~ ("e" ~> pair
    (Core.bindingName $ var "e")
    (Sets.toList $ termDependencyNames @@ false @@ true @@ true @@ (Core.bindingTerm $ var "e"))) $
  Sorting.topologicalSort @@ (Lists.map (var "adjlist") (var "els") :: TypedTerm [(Name, [Name])])

topologicalSortTypeDefinitions :: TypedTermDefinition ([TypeDefinition] -> [[TypeDefinition]])
topologicalSortTypeDefinitions = define "topologicalSortTypeDefinitions" $
  doc ("Topologically sort type definitions by their structural dependencies, grouped into SCCs."
    <> " The SCC grouping handles mutually recursive types (e.g. a pair of records that reference each"
    <> " other's names) by delivering them together as one cluster, so the emitter can produce a coherent"
    <> " set of declarations rather than failing with an undefined-name error mid-emission.") $
  "defs" ~>
  "toPair" <~ ("def" ~> pair
    (Packaging.typeDefinitionName (var "def"))
    (Sets.toList (typeDependencyNames @@ false @@ (Core.typeSchemeBody $ Packaging.typeDefinitionBody (var "def"))))) $
  "nameToDef" <~ (Maps.fromList (Lists.map
    ("d" ~> pair (Packaging.typeDefinitionName (var "d")) (var "d"))
    (var "defs")) :: TypedTerm (M.Map Name TypeDefinition)) $
  "sorted" <~ Sorting.topologicalSortComponents @@ (Lists.map (var "toPair") (var "defs") :: TypedTerm [(Name, [Name])]) $
  Lists.map ("names" ~> Optionals.givens (Lists.map ("n" ~> Maps.lookup (var "n" :: TypedTerm Name) (var "nameToDef")) (var "names"))) (
    var "sorted")

typeDependencyNames :: TypedTermDefinition (Bool -> Type -> S.Set Name)
typeDependencyNames = define "typeDependencyNames" $
  doc "Collect all type names referenced by a type. The boolean controls whether type-scheme references (free variables in type expressions) are included alongside structural references" $
  "withSchema" ~> "typ" ~> Logic.ifElse (var "withSchema")
    (Sets.union
      (Variables.freeVariablesInType @@ var "typ")
      (typeNamesInType @@ var "typ"))
    (Variables.freeVariablesInType @@ var "typ")

typeNamesInType :: TypedTermDefinition (Type -> S.Set Name)
typeNamesInType = define "typeNamesInType" $
  doc "Collect every type name that appears anywhere inside a type expression" $
  "typ0" ~>
  "addNames" <~ ("names" ~> "typ" ~> var "names") $
  Rewriting.foldOverType @@ Coders.traversalOrderPre @@ var "addNames" @@ (Sets.empty :: TypedTerm (S.Set Name)) @@ var "typ0"
