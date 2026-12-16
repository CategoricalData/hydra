{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Kernel.Terms.Inference where

-- Standard imports for kernel terms modules
import Hydra.Kernel hiding (
  atOrFail,
  bindConstraints, bindUnboundTypeVariables, buildTypeApplicationTerm,
  dischargeClassConstraints,
  expandTransparentAliasesInTerm, expandTransparentAliasesInType,
  extendContext, finalizeInferredTerm,
  forInferredTerm, freeVariablesInContext, freshVariableType,
  generalize, headOrFail, inferGraphTypes, inferInGraphContext, inferMany,
  inferTypeOf, inferTypeOfAnnotatedTerm, inferTypeOfApplication,
  inferTypeOfCaseStatement, inferTypeOfCollection,
  inferTypeOfEither, inferTypeOfInjection,
  inferTypeOfLambda, inferTypeOfLet, inferTypeOfLetNormalized,
  inferTypeOfList, inferTypeOfLiteral,
  inferTypeOfMap, inferTypeOfOptional,
  inferTypeOfPair,
  inferTypeOfProjection, inferTypeOfRecord,
  inferTypeOfSet, inferTypeOfTerm,
  inferTypeOfTypeLambda, inferTypeOfTypeApplication,
  inferTypeOfUnit, inferTypeOfUnwrap, inferTypeOfVariable,
  inferTypeOfWrappedTerm, inferTypesOfTemporaryBindings,
  isUnbound, mapConstraints, mergeClassConstraints, showInferenceResult, yield, yieldChecked,
  yieldCheckedWithConstraints, yieldWithConstraints)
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
import qualified Hydra.Core.Dsl.Errors       as Error
import qualified Hydra.Core.Dsl.Util         as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants     as Variants
import           Hydra.Sources.Kernel.Types.All
import           Prelude hiding ((++))
import qualified Data.Int                    as I
import qualified Data.List                   as L
import qualified Data.Map                    as M
import qualified Data.Set                    as S
import qualified Data.Maybe                  as Y

import qualified Hydra.Core.Dsl.Error.Model       as ErrorsCore
import qualified Hydra.Sources.Kernel.Terms.Annotations  as Annotations
import qualified Hydra.Sources.Kernel.Terms.Checking     as Checking
import qualified Hydra.Sources.Kernel.Terms.Classes      as Classes
import qualified Hydra.Sources.Kernel.Terms.Extract.Core as ExtractCore
import qualified Hydra.Sources.Kernel.Terms.Lexical      as Lexical
import qualified Hydra.Sources.Kernel.Terms.Reflect      as Reflect
import qualified Hydra.Sources.Kernel.Terms.Rewriting    as Rewriting
import qualified Hydra.Sources.Kernel.Terms.Names        as Names
import qualified Hydra.Sources.Kernel.Terms.Resolution   as Resolution
import qualified Hydra.Sources.Kernel.Terms.Scoping      as Scoping
import qualified Hydra.Sources.Kernel.Terms.Variables    as Variables
import qualified Hydra.Sources.Kernel.Terms.Print.Core    as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Print.Errors  as PrintError
import qualified Hydra.Sources.Kernel.Terms.Print.Typing  as PrintTyping
import qualified Hydra.Sources.Kernel.Terms.Sorting      as Sorting
import qualified Hydra.Sources.Kernel.Terms.Strip        as Strip
import qualified Hydra.Sources.Kernel.Terms.Substitution as Substitution
import qualified Hydra.Sources.Kernel.Terms.Unification  as Unification


ns :: ModuleName
ns = ModuleName "hydra.core.inference"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([Annotations.ns, Checking.ns, Classes.ns, ExtractCore.ns, Lexical.ns, Reflect.ns,
      Rewriting.ns, Names.ns, Resolution.ns, Scoping.ns, PrintCore.ns, PrintError.ns, PrintTyping.ns, Sorting.ns, Strip.ns, Substitution.ns, Variables.ns,
      Unification.ns] L.++ kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just $ "Type inference for Hydra: Hindley-Milner with elaboration to System F."
              L.++ " Extends textbook Algorithm W with nominal types, explicit type abstraction"
              L.++ " and application, and class constraints. See the Inference wiki page for the"
              L.++ " full picture.")}
  where
    definitions = [
      toDefinition atOrFail,
      toDefinition bindConstraints,
      toDefinition bindUnboundTypeVariables,
      toDefinition buildTypeApplicationTerm,
      toDefinition dischargeClassConstraints,
      toDefinition expandTransparentAliasesInTerm,
      toDefinition expandTransparentAliasesInType,
      toDefinition extendContext,
      toDefinition finalizeInferredTerm,
      toDefinition forInferredTerm,
      toDefinition freeVariablesInContext,
      toDefinition freshVariableType,
      toDefinition generalize,
      toDefinition headOrFail,
      toDefinition inferGraphTypes,
      toDefinition inferInGraphContext,
      toDefinition inferMany,
      toDefinition inferTypeOf,
      toDefinition inferTypeOfAnnotatedTerm,
      toDefinition inferTypeOfApplication,
      toDefinition inferTypeOfCaseStatement,
      toDefinition inferTypeOfCollection,
      toDefinition inferTypeOfEither,
      toDefinition inferTypeOfInjection,
      toDefinition inferTypeOfLambda,
      toDefinition inferTypeOfLet,
      toDefinition inferTypeOfLetNormalized,
      toDefinition inferTypeOfList,
      toDefinition inferTypeOfLiteral,
      toDefinition inferTypeOfMap,
      toDefinition inferTypeOfOptional,
      toDefinition inferTypeOfPair,
      toDefinition inferTypeOfProjection,
      toDefinition inferTypeOfRecord,
      toDefinition inferTypeOfSet,
      toDefinition inferTypeOfTerm,
      toDefinition inferTypeOfTypeApplication,
      toDefinition inferTypeOfTypeLambda,
      toDefinition inferTypeOfUnit,
      toDefinition inferTypeOfUnwrap,
      toDefinition inferTypeOfVariable,
      toDefinition inferTypeOfWrappedTerm,
      toDefinition inferTypesOfTemporaryBindings,
      toDefinition isUnbound,
      toDefinition mapConstraints,
      toDefinition mergeClassConstraints,
      toDefinition showInferenceResult,
      toDefinition yield,
      toDefinition yieldChecked,
      toDefinition yieldCheckedWithConstraints,
      toDefinition yieldWithConstraints]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

-- | Format an Error as a string
formatError :: TypedTerm (Error -> String)
formatError = "e" ~> PrintError.error_ @@ var "e"

-- | Format a UnificationError as a string
formatUnifError :: TypedTerm (UnificationError -> String)
formatUnifError = "e" ~> Error.unificationErrorMessage (var "e")

-- | Lift a UnificationError to an Error, stamping the current trace from
-- the InferenceContext (reversed: trace is accumulated leaf-to-root; the
-- SubtermPath we attach is root-to-leaf, matching the natural reading order
-- of "from the term root, the failure happened at <path>").
wrapUnifError :: TypedTerm InferenceContext -> TypedTerm UnificationError -> TypedTerm Error
wrapUnifError cx e = Error.errorInference (Error.inferenceErrorUnification
  (Error.unificationInferenceError
    (Paths.subtermPath (Lists.reverse (Typing.inferenceContextTrace cx)))
    e))

--

-- | Return the element at the given index, or Left(Other) with the given
-- description if the index is out of range. Used to destructure lists of
-- statically known length in Either-returning contexts.
atOrFail :: TypedTermDefinition (Int -> String -> [a] -> Prelude.Either Error a)
atOrFail = define "atOrFail" $
  doc "Return the element at the given index, or Left(Other) with the given description if out of range" $
  "i" ~> "desc" ~> "xs" ~>
  Optionals.match (Lists.at (var "i") (var "xs")) (left $ Error.errorOther $ Error.otherError $ (string "atOrFail: ") ++ var "desc") (reify right)

bindConstraints :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> [TypeConstraint] -> Either Error TypeSubst)
bindConstraints = define "bindConstraints" $
  doc "Unify type constraints and check the substitution" $
  "flowCx" ~> "cx" ~> "schema" ~> "constraints" ~>
  "s" <<~ Eithers.bimap
    ("_e" ~> wrapUnifError (var "flowCx") (var "_e"))
    ("_a" ~> var "_a")
    (Unification.unifyTypeConstraintsRigid @@ var "flowCx" @@ (Graph.graphSchemaTypes $ var "cx") @@ (Graph.graphTypeVariables $ var "cx") @@ var "constraints") $
  Eithers.bind (Checking.checkTypeSubst @@ var "flowCx" @@ var "cx" @@ var "s") (
    "_" ~> right (var "s"))

bindUnboundTypeVariables :: TypedTermDefinition (Graph -> Term -> Term)
bindUnboundTypeVariables = define "bindUnboundTypeVariables" $
  doc ("Handle unbound type variables under a typed let binding."
    <> " Variables appearing free in the binding's declared type (but not in schema types or the scheme's own"
    <> " quantified variables) are added to the scheme and the term is wrapped in matching TypeLambdas."
    <> " Variables appearing only in the term body (at type-application or lambda-domain positions)"
    <> " are phantom — they have no external effect on the binding's type — and are substituted with"
    <> " hydra.core.model.Unit in the body rather than generalized. This keeps downstream stages from seeing"
    <> " vacuous foralls that target languages with non-polymorphic value bindings (e.g. Scala val) cannot express.") $
  "cx" ~> "term0" ~>
  "svars" <~ Sets.fromList (Maps.keys $ Graph.graphSchemaTypes $ var "cx") $
  "rewrite" <~ ("recurse" ~> "term" ~> match _Term (var "term")
    (Just $ var "recurse" @@ var "term") [
    _Term_let>>: "l" ~>
      "forBinding" <~ ("b" ~>
        "bname" <~ (Core.bindingName $ var "b") $
        "bterm" <~ (Core.bindingTerm $ var "b") $
        optCases (Core.bindingTypeScheme $ var "b")
          (Core.binding (var "bname") (bindUnboundTypeVariables @@ var "cx" @@ var "bterm") nothing)
          ("ts" ~>
            "bvars" <~ Sets.fromList (Core.typeSchemeVariables $ var "ts") $
            "excluded" <~ Sets.union (var "svars" :: TypedTerm (S.Set Name)) (var "bvars") $
            "inType" <~ Sets.difference
              (Variables.freeVariablesInType @@ (Core.typeSchemeBody $ var "ts"))
              (var "excluded") $
            "phantoms" <~ Sets.difference
              (Variables.freeTypeVariablesInTerm @@ var "bterm")
              (Sets.union (var "excluded") (var "inType")) $
            -- Phantom variables appear only in the term body (e.g. at type-application
            -- positions left behind by inference for unconstrained slots) and have no
            -- external effect on the binding's type. Substitute them with Unit in the
            -- body so downstream stages see a closed monomorphic term.
            "phantomSubst" <~ Typing.typeSubst (Maps.fromList
              (Lists.map ("v" ~> pair (var "v") Core.typeUnit) (Sets.toList (var "phantoms" :: TypedTerm (S.Set Name))))) $
            "bterm1" <~ Substitution.substTypesInTerm @@ var "phantomSubst" @@ var "bterm" $
            -- Generalize only over variables that appear in the declared type.
            "unbound" <~ Sets.toList (var "inType" :: TypedTerm (S.Set Name)) $
            "ts2" <~ Core.typeScheme
              (Lists.concat2
                (Core.typeSchemeVariables $ var "ts")
                (var "unbound"))
              (Core.typeSchemeBody $ var "ts")
              (Core.typeSchemeConstraints $ var "ts") $
            "bterm2" <~ Lists.foldl
              ("t" ~> "v" ~> Core.termTypeLambda
                (Core.typeLambda (var "v") (var "t")))
              (var "bterm1")
              (var "unbound") $
            Core.binding (var "bname") (var "bterm2") (just $ var "ts2"))) $
      Core.termLet $ Core.let_
        (Lists.map (var "forBinding") (Core.letBindings $ var "l"))
        (bindUnboundTypeVariables @@ var "cx" @@ (Core.letBody $ var "l"))]) $
  Rewriting.rewriteTerm @@ var "rewrite" @@ var "term0"

buildTypeApplicationTerm :: TypedTermDefinition ([Name] -> Term -> Term)
buildTypeApplicationTerm = define "buildTypeApplicationTerm" $
  doc "Fold a list of type variables over a term to build a type application term" $
  "tvars" ~> "body" ~> Lists.foldl
    ("t" ~> "v" ~> Core.termTypeApplication $ Core.typeApplicationTerm (var "t") (Core.typeVariable (var "v")))
    (var "body")
    (var "tvars")

expandTransparentAliasesInTerm :: TypedTermDefinition (M.Map Name TypeScheme -> Term -> Term)
expandTransparentAliasesInTerm = define "expandTransparentAliasesInTerm" $
  doc ("Expand transparent schema aliases (type Foo = bar) in the type annotations within a term:"
    <> " lambda domains, type applications, and the type schemes of let bindings."
    <> " Record, union and wrapper types are never expanded; see expandTransparentAliasesInType.") $
  "schema" ~> "term0" ~>
  "expandType" <~ (expandTransparentAliasesInType @@ var "schema") $
  "rewrite" <~ ("recurse" ~> "term" ~>
    "dflt" <~ (var "recurse" @@ var "term") $
    "forLambda" <~ ("l" ~> Core.termLambda $ Core.lambda
      (Core.lambdaParameter $ var "l")
      (Optionals.map (var "expandType") $ Core.lambdaDomain $ var "l")
      (expandTransparentAliasesInTerm @@ var "schema" @@ (Core.lambdaBody $ var "l"))) $
    "forLet" <~ ("l" ~>
      "rewriteBinding" <~ ("b" ~> Core.binding
        (Core.bindingName $ var "b")
        (expandTransparentAliasesInTerm @@ var "schema" @@ (Core.bindingTerm $ var "b"))
        (Optionals.map
          ("ts" ~> Core.typeScheme
            (Core.typeSchemeVariables $ var "ts")
            (var "expandType" @@ (Core.typeSchemeBody $ var "ts"))
            (Core.typeSchemeConstraints $ var "ts"))
          (Core.bindingTypeScheme $ var "b"))) $
      Core.termLet $ Core.let_
        (Lists.map (var "rewriteBinding") (Core.letBindings $ var "l"))
        (expandTransparentAliasesInTerm @@ var "schema" @@ (Core.letBody $ var "l"))) $
    "forTypeApplication" <~ ("tt" ~> Core.termTypeApplication $ Core.typeApplicationTerm
      (expandTransparentAliasesInTerm @@ var "schema" @@ (Core.typeApplicationTermBody $ var "tt"))
      (var "expandType" @@ (Core.typeApplicationTermType $ var "tt"))) $
    match _Term (var "term")
      (Just $ var "dflt") [
      _Term_lambda>>: "l" ~> var "forLambda" @@ var "l",
      _Term_let>>: "l" ~> var "forLet" @@ var "l",
      _Term_typeApplication>>: "ta" ~> var "forTypeApplication" @@ var "ta"]) $
  Rewriting.rewriteTerm @@ var "rewrite" @@ var "term0"

expandTransparentAliasesInType :: TypedTermDefinition (M.Map Name TypeScheme -> Type -> Type)
expandTransparentAliasesInType = define "expandTransparentAliasesInType" $
  doc ("Expand transparent schema aliases (type Foo = bar) in a type, so that the same type always has one form."
    <> " Only a non-parameterized schema type whose body is not a record, union or wrapper is expanded:"
    <> " nominal types such as a record Person or a wrapper Degrees keep their names (#901, #875).") $
  "schema" ~> "typ" ~>
  "isOpaque" <~ ("body" ~> match _Type (var "body")
    (Just false) [
    _Type_record>>: constant true,
    _Type_union>>: constant true,
    _Type_wrap>>: constant true]) $
  "rewrite" <~ ("recurse" ~> "t" ~> match _Type (var "t")
    (Just $ var "recurse" @@ var "t") [
    _Type_variable>>: "v" ~> Optionals.match (Maps.lookup (var "v" :: TypedTerm Name) (var "schema"))
      (var "t")
      ("ts" ~>
        "body" <~ (Strip.deannotateType @@ (Core.typeSchemeBody $ var "ts")) $
        Logic.ifElse (Logic.and
            (Lists.isEmpty $ Core.typeSchemeVariables $ var "ts")
            (Logic.and
              (Logic.not $ var "isOpaque" @@ var "body")
              (Logic.not $ Equality.equal (var "body") (Core.typeVariable $ var "v"))))
          (expandTransparentAliasesInType @@ var "schema" @@ var "body")
          (var "t"))]) $
  Rewriting.rewriteType @@ var "rewrite" @@ var "typ"

extendContext :: TypedTermDefinition ([(Name, TypeScheme)] -> Graph -> Graph)
extendContext = define "extendContext" $
  doc "Add (term variable, type scheme) pairs to the graph's bound types" $
  "pairs" ~> "cx" ~>
  Graph.graphWithBoundTypes (var "cx") $ Maps.union
    (Maps.fromList $ var "pairs")
    (Graph.graphBoundTypes $ var "cx")

-- | Discharge accumulated class constraints against a final type substitution: for every type
-- variable that was constrained during inference AND resolved to a concrete type by the
-- substitution, check that the resolved type is an instance of every class the variable was
-- constrained to. This is the entailment step named in the #317/#648 design (Stage C
-- enforcement): constraints are collected throughout inference (Graph.classConstraints,
-- generalize, mergeClassConstraints) but nothing previously checked them against the concrete
-- types variables actually resolved to, so e.g. divide's fractional constraint type-checked
-- but never rejected an int32 argument.
--
-- Called once at each of the three genuine top-level entry points into inference
-- (inferGraphTypes, inferTypeOf, inferInGraphContext) rather than inside any individual inference
-- sub-rule: most sub-rules (application, let, literal, type application, ...) construct their
-- InferenceResult directly rather than through yieldChecked/yieldWithConstraints, so a per-rule
-- hook would miss most of inference. Every sub-rule's constraints and substitution flow through the
-- same InferenceResult record on the way to one of these entry points, so checking there is
-- complete. (inferInGraphContext formerly skipped this tail and so silently accepted ill-typed
-- terms -- #748; it now runs the same discharge + finalize tail as the other two.)
dischargeClassConstraints :: TypedTermDefinition (InferenceContext -> M.Map Name TypeScheme -> TypeSubst -> M.Map Name TypeVariableConstraints -> Prelude.Either Error ())
dischargeClassConstraints = define "dischargeClassConstraints" $
  doc "Check that every constrained type variable's final resolved type is an instance of each class it was constrained to." $
  "fcx" ~> "schema" ~> "subst" ~> "constraints" ~>
  "substMap" <~ Typing.unTypeSubst (var "subst") $
  "checkOne" <~ ("pair" ~>
    "varName" <~ Pairs.first (var "pair") $
    "varConstraints" <~ Pairs.second (var "pair") $
    Optionals.match (Maps.lookup (var "varName" :: TypedTerm Name) (var "substMap"))
      (right unit)
      ("resolvedType" ~>
        "checkClass" <~ ("classConstraint" ~>
          "className" <~ match _TypeClassConstraint (var "classConstraint") Nothing [
            _TypeClassConstraint_simple>>: "n" ~> var "n"] $
          Logic.ifElse (Classes.classIsSatisfiedByType @@ var "schema" @@ var "className" @@ var "resolvedType")
            (right unit)
            (left (Error.errorInference $ Error.inferenceErrorOther $ Error.otherInferenceError
              (Paths.subtermPath (Lists.reverse $ Typing.inferenceContextTrace (var "fcx")))
              (Strings.concat $ list [
                (string "Type "), PrintCore.type_ @@ var "resolvedType",
                (string " does not satisfy constraint "), Core.unName (var "className")])))) $
        Eithers.bind (Eithers.mapSet (var "checkClass") (Core.typeVariableConstraintsClasses $ var "varConstraints") :: TypedTerm (Prelude.Either Error (S.Set ())))
          ("_" ~> right unit))) $
  Eithers.bind (Eithers.mapList (var "checkOne") (Maps.toList $ (var "constraints" :: TypedTerm (M.Map Name TypeVariableConstraints))))
    ("_" ~> right unit)

finalizeInferredTerm :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> Term -> Prelude.Either Error Term)
finalizeInferredTerm = define "finalizeInferredTerm" $
  doc "Finalize an inferred term by checking for unbound type variables, then normalizing type variables" $
  "flowCx" ~> "cx" ~> "schema" ~> "term" ~>
  "term2" <~ bindUnboundTypeVariables @@ var "cx" @@ var "term" $
  "_" <<~ Checking.checkForUnboundTypeVariables @@ var "flowCx" @@ var "cx" @@ var "term2" $
  right (Variables.normalizeTypeVariablesInTerm @@ var "term2")

forInferredTerm :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> Term -> String -> (InferenceResult -> a) -> Prelude.Either Error (a, InferenceContext))
forInferredTerm = define "forInferredTerm" $
  doc "Infer a term's type and map over the result" $
  "fcx" ~> "cx" ~> "schema" ~> "term" ~> "desc" ~> "f" ~>
  "rp" <<~ inferTypeOfTerm @@ var "fcx" @@ var "cx" @@ var "schema" @@ var "term" @@ var "desc" $
  right $ pair (var "f" @@ var "rp") (Typing.inferenceResultContext (var "rp"))

freeVariablesInContext :: TypedTermDefinition (Graph -> S.Set Name)
freeVariablesInContext = define "freeVariablesInContext" $
  doc "Get all free variables in a graph's bound types" $
  "cx" ~>
    Lists.foldl (reify2 Sets.union) Sets.empty $
      Lists.map (asTerm Variables.freeVariablesInTypeSchemeSimple) $
        Maps.elems $ Graph.graphBoundTypes $ var "cx"

freshVariableType :: TypedTermDefinition (InferenceContext -> (Type, InferenceContext))
freshVariableType = define "freshVariableType" $
  doc "Generate a fresh type variable" $
  "cx" ~>
  "result" <~ Names.freshName @@ var "cx" $
  "name" <~ Pairs.first (var "result") $
  "cx2" <~ Pairs.second (var "result") $
  pair (Core.typeVariable (var "name")) (var "cx2")

generalize :: TypedTermDefinition (Graph -> Type -> TypeScheme)
generalize = define "generalize" $
  doc "Generalize a type to a type scheme. Paper: inference.tex, gen() and rule Gen." $
  "cx" ~> "typ" ~>
  -- IMPORTANT: freeVariablesInTypeOrdered returns ALL names from Type_variable positions,
  -- including qualified type names (like hydra.core.model.Lambda) which are NOT actual type variables.
  -- We must filter these out to avoid quantifying over type names.
  "isTypeVarName" <~ ("name" ~>
    "parts" <~ Strings.splitOn (string ".") (Core.unName $ var "name") $
    Ordering.lte (Lists.length $ var "parts") (int32 1)) $
  -- Hoisted out of the per-variable filter below: 'generalize' is called once per binding in a
  -- let-group sharing the same 'cx', so computing this per-candidate-variable (as isUnbound does)
  -- rescans all of graphBoundTypes once per binding instead of once per group. That's quadratic in
  -- the per-package driver's growing accumulator (#381), which is what #592 traced the cold-clone
  -- slowdown to.
  "boundFreeVars" <~ freeVariablesInContext @@ var "cx" $
  "isUnboundFast" <~ ("v" ~> Logic.and
    (Logic.not $ Sets.member (var "v" :: TypedTerm Name) (var "boundFreeVars"))
    (Logic.not $ Maps.member (var "v" :: TypedTerm Name) (Graph.graphSchemaTypes $ var "cx"))) $
  "vars" <~ Lists.distinct (Lists.filter ("v" ~> Logic.and (var "isUnboundFast" @@ var "v") (var "isTypeVarName" @@ var "v")) $
     Variables.freeVariablesInTypeOrdered @@ var "typ") $
  -- Extract constraints for the generalized variables from the context
  "allConstraints" <~ Graph.graphClassConstraints (var "cx") $
  "relevantConstraints" <~ (Maps.fromList (Optionals.givens $ Lists.map
    ("v" ~> Optionals.map ("meta" ~> pair (var "v") (var "meta")) $ Maps.lookup (var "v" :: TypedTerm Name) (var "allConstraints"))
    (var "vars")) :: TypedTerm (M.Map Name TypeVariableConstraints)) $
  Core.typeScheme (var "vars") (var "typ") (var "relevantConstraints")

-- | Extract the first element of a list, or fail with a descriptive error if
-- the list is empty. Used to destructure lists whose non-emptiness is
-- structurally guaranteed by the caller but not expressible in the type.

-- | Extract the first element of a list, or fail with a descriptive error if
-- the list is empty. Used to destructure lists whose non-emptiness is
-- structurally guaranteed by the caller but not expressible in the type.
headOrFail :: TypedTermDefinition (String -> [a] -> Prelude.Either Error a)
headOrFail = define "headOrFail" $
  doc "Return the first element of a list, or Left(Other) with the given description if the list is empty" $
  "desc" ~> "xs" ~>
  Optionals.match (Lists.head $ var "xs") (left $ Error.errorOther $ Error.otherError $ (string "headOrFail: ") ++ var "desc") (reify right)
inferGraphTypes :: TypedTermDefinition (InferenceContext -> [Binding] -> Graph -> Prelude.Either Error ((Graph, [Binding]), InferenceContext))
inferGraphTypes = define "inferGraphTypes" $
  doc ("Infer types for all elements in a graph, using the provided ordered bindings."
    <> " Returns both the inferred graph and the ordered inferred bindings."
    <> " Paper: inference.tex, the SCC treatment of cycles (section introduction); the whole graph is one mutually recursive let.") $
  "fcx0" ~> "bindings0" ~> "g0" ~>
  "fcx" <~ (var "fcx0") $
  -- The schema is read once here and threaded down as a parameter. Reading it from each nested
  -- context instead would leave lazily-evaluated class-constraint results holding on to those
  -- contexts (#848).
  "schema" <~ Graph.graphSchemaTypes (var "g0") $
  "let0" <~ Core.let_ (var "bindings0") Core.termUnit $
  -- Reconstruct a (Graph, [Binding]) from an inferred Let term, preserving binding order
  "fromLetTerm" <~ ("l" ~>
    "bindings" <~ Core.letBindings (var "l") $
    "prims" <~ Graph.graphPrimitives (var "g0") $
    "schemaTypes" <~ Graph.graphSchemaTypes (var "g0") $
    "rawG" <~ (Lexical.buildGraph @@ var "bindings" @@ Maps.empty @@ var "prims") $
    "g" <~ Graph.graphWithSchemaTypes (var "rawG") (var "schemaTypes") $
    pair (var "g") (var "bindings")) $
  "result" <<~ inferTypeOfTerm @@ var "fcx" @@ var "g0" @@ var "schema" @@ (Core.termLet $ var "let0") @@ (string "graph term") $
  "fcx2" <~ Typing.inferenceResultContext (var "result") $
  "term" <~ Typing.inferenceResultTerm (var "result") $
  "_" <<~ dischargeClassConstraints @@ var "fcx2" @@ var "schema" @@ (Typing.inferenceResultSubst (var "result")) @@ (Typing.inferenceResultClassConstraints (var "result")) $
  "finalized" <<~ finalizeInferredTerm @@ var "fcx2" @@ var "g0" @@ var "schema" @@ var "term" $
  match _Term (var "finalized")
    Nothing [
    _Term_let>>: "l" ~>
      -- Canonicalize the inferred types of the bindings that had no declared signature (#901, #875):
      -- which alias form unification leaves behind depends on constraint order, which differs between
      -- full and incremental inference. Declared signatures keep their authored form.
      "unannotated" <~ Sets.fromList (Lists.map ("b" ~> Core.bindingName $ var "b")
        (Lists.filter ("b" ~> Optionals.isNone $ Core.bindingTypeScheme $ var "b") (var "bindings0"))) $
      "canonicalize" <~ ("b" ~> Logic.ifElse (Sets.member (Core.bindingName $ var "b") (var "unannotated"))
        (Core.binding
          (Core.bindingName $ var "b")
          (expandTransparentAliasesInTerm @@ var "schema" @@ (Core.bindingTerm $ var "b"))
          (Optionals.map
            ("ts" ~> Core.typeScheme
              (Core.typeSchemeVariables $ var "ts")
              (expandTransparentAliasesInType @@ var "schema" @@ (Core.typeSchemeBody $ var "ts"))
              (Core.typeSchemeConstraints $ var "ts"))
            (Core.bindingTypeScheme $ var "b")))
        (var "b")) $
      "canonical" <~ Core.let_
        (Lists.map (var "canonicalize") (Core.letBindings $ var "l"))
        (Core.letBody $ var "l") $
      right $ pair (var "fromLetTerm" @@ var "canonical") (var "fcx2"),
    _Term_variable>>: constant $ left (Error.errorInference $ Error.inferenceErrorOther $ Error.otherInferenceError
      (Paths.subtermPath (Lists.reverse $ Typing.inferenceContextTrace (var "fcx2")))
      (string "Expected inferred graph as let term"))]

inferInGraphContext :: TypedTermDefinition (InferenceContext -> Graph -> Term -> Prelude.Either Error InferenceResult)
inferInGraphContext = define "inferInGraphContext" $
  doc "Infer the type of a term in a given inference context, running the same soundness tail (class-constraint discharge and finalization) as the other top-level entry points" $
  "fcx" ~> "cx" ~> "term" ~>
  -- The schema is read once here and threaded down as a parameter. Reading it from each nested
  -- context instead would leave lazily-evaluated class-constraint results holding on to those
  -- contexts (#848).
  "schema" <~ Graph.graphSchemaTypes (var "cx") $
  "result" <<~ inferTypeOfTerm @@ var "fcx" @@ var "cx" @@ var "schema" @@ var "term" @@ (string "single term") $
  "fcx2" <~ Typing.inferenceResultContext (var "result") $
  "_" <<~ dischargeClassConstraints @@ var "fcx2" @@ var "schema" @@ (Typing.inferenceResultSubst (var "result")) @@ (Typing.inferenceResultClassConstraints (var "result")) $
  "finalized" <<~ finalizeInferredTerm @@ var "fcx2" @@ var "cx" @@ var "schema" @@ Typing.inferenceResultTerm (var "result") $
  right $ Typing.inferenceResult
    (var "finalized")
    (Typing.inferenceResultType (var "result"))
    (Typing.inferenceResultSubst (var "result"))
    (Typing.inferenceResultClassConstraints (var "result"))
    (var "fcx2")

inferMany :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> [(Term, String)] -> Prelude.Either Error (([Term], ([Type], (TypeSubst, M.Map Name TypeVariableConstraints))), InferenceContext))
inferMany = define "inferMany" $
  doc "Infer types for multiple terms, propagating class constraints from sub-expressions" $
  "fcx" ~> "cx" ~> "schema" ~> "pairs" ~>
  "emptyResult" <~ (right $ pair (pair (list ([] :: [TypedTerm Term])) $ pair (list ([] :: [TypedTerm Type])) (pair Substitution.idTypeSubst (Maps.empty :: TypedTerm (M.Map Name TypeVariableConstraints)))) (var "fcx")) $
  Optionals.match (Lists.uncons (var "pairs")) (var "emptyResult") ("pairsUc" ~>
    "headPair" <~ Pairs.first (var "pairsUc") $
    "tl" <~ Pairs.second (var "pairsUc") $
    "e" <~ Pairs.first (var "headPair") $
    "desc" <~ Pairs.second (var "headPair") $
    "result1" <<~ inferTypeOfTerm @@ var "fcx" @@ var "cx" @@ var "schema" @@ var "e" @@ var "desc" $
    "fcx2" <~ Typing.inferenceResultContext (var "result1") $
    "e1" <~ Typing.inferenceResultTerm (var "result1") $
    "t1" <~ Typing.inferenceResultType (var "result1") $
    "s1" <~ Typing.inferenceResultSubst (var "result1") $
    "c1" <~ Typing.inferenceResultClassConstraints (var "result1") $
    "rp2" <<~ inferMany @@ var "fcx2" @@ (Substitution.substInContext @@ var "s1" @@ var "cx") @@ var "schema" @@ var "tl" $
    "result2" <~ Pairs.first (var "rp2") $
    "fcx3" <~ Pairs.second (var "rp2") $
    "e2" <~ Pairs.first (var "result2") $
    "t2" <~ Pairs.first (Pairs.second $ var "result2") $
    "s2" <~ Pairs.first (Pairs.second $ Pairs.second $ var "result2") $
    "c2" <~ Pairs.second (Pairs.second $ Pairs.second $ var "result2") $
    "c1Subst" <~ Substitution.substInClassConstraints @@ var "schema" @@ var "s2" @@ var "c1" $
    "mergedConstraints" <~ mergeClassConstraints @@ var "c1Subst" @@ var "c2" $
    right $ pair (pair
      (Lists.cons (Substitution.substTypesInTerm @@ var "s2" @@ var "e1") (var "e2"))
      (pair
        (Lists.cons (Substitution.substInType @@ var "s2" @@ var "t1") (var "t2"))
        (pair (Substitution.composeTypeSubst @@ var "s1" @@ var "s2") (var "mergedConstraints")))) (var "fcx3"))


inferTypeOf :: TypedTermDefinition (InferenceContext -> Graph -> Term -> Prelude.Either Error ((Term, TypeScheme), InferenceContext))
inferTypeOf = define "inferTypeOf" $
  doc "Map a possibly untyped term to a fully typed term and its type" $
  "fcx" ~> "cx" ~> "term" ~>
  -- The schema is read once here and threaded down as a parameter. Reading it from each nested
  -- context instead would leave lazily-evaluated class-constraint results holding on to those
  -- contexts (#848).
  "schema" <~ Graph.graphSchemaTypes (var "cx") $
  -- Top-level let term which allows us to easily extract an inferred type scheme
  "letTerm" <~ Core.termLet (Core.let_
    (list [Core.binding (Core.name $ (string "ignoredVariableName")) (var "term") nothing])
    (MetaTerms.string "ignoredBody")) $
  "result" <<~ inferTypeOfTerm @@ var "fcx" @@ var "cx" @@ var "schema" @@ var "letTerm" @@ (string "infer type of term") $
  "fcx2" <~ Typing.inferenceResultContext (var "result") $
  "_" <<~ dischargeClassConstraints @@ var "fcx2" @@ var "schema" @@ (Typing.inferenceResultSubst (var "result")) @@ (Typing.inferenceResultClassConstraints (var "result")) $
  "finalized" <<~ finalizeInferredTerm @@ var "fcx2" @@ var "cx" @@ var "schema" @@ Typing.inferenceResultTerm (var "result") $
  "letResult" <<~ ExtractCore.let_ @@ var "cx" @@ var "finalized" $
  "bindings" <~ Core.letBindings (var "letResult") $
  Logic.ifElse (Equality.equal (int32 1) (Lists.length $ var "bindings"))
    ("binding" <<~ headOrFail @@ string "inferTypeOf: single binding expected" @@ var "bindings" $
     "term1" <~ Core.bindingTerm (var "binding") $
     "mts" <~ Core.bindingTypeScheme (var "binding") $
     Optionals.match (var "mts") (left (Error.errorInference $ Error.inferenceErrorOther $ Error.otherInferenceError
         (Paths.subtermPath (Lists.reverse $ Typing.inferenceContextTrace (var "fcx2")))
         (string "Expected a type scheme"))) ("ts" ~> right $ pair (pair (var "term1") (var "ts")) (var "fcx2")))
    (left (Error.errorInference $ Error.inferenceErrorOther $ Error.otherInferenceError
      (Paths.subtermPath (Lists.reverse $ Typing.inferenceContextTrace (var "fcx2")))
      (Strings.concat $ list [
        (string "Expected a single binding with a type scheme, but got: "),
        Literals.printInt32 $ Lists.length $ var "bindings",
        (string " bindings")])))


inferTypeOfAnnotatedTerm :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> AnnotatedTerm -> Prelude.Either Error InferenceResult)
inferTypeOfAnnotatedTerm = define "inferTypeOfAnnotatedTerm" $
  doc "Infer the type of an annotated term (Either version). Paper: inference.tex, rule Ann." $
  "fcx" ~> "cx" ~> "schema" ~> "at" ~>
  "term" <~ Core.annotatedTermBody (var "at") $
  "ann" <~ Core.annotatedTermAnnotation (var "at") $
  -- Descend into the annotated body with annotatedBody step on the trace
  "fcxBody" <~ Names.pushSubtermStep @@ Paths.subtermStepAnnotatedBody @@ var "fcx" $
  "result" <<~ inferTypeOfTerm @@ var "fcxBody" @@ var "cx" @@ var "schema" @@ var "term" @@ (string "annotated term") $
  -- Restore the trace to the pre-descent level
  "fcx2" <~ Names.restoreTrace @@ var "fcx" @@ Typing.inferenceResultContext (var "result") $
  "iterm" <~ Typing.inferenceResultTerm (var "result") $
  "itype" <~ Typing.inferenceResultType (var "result") $
  "isubst" <~ Typing.inferenceResultSubst (var "result") $
  "iconstraints" <~ Typing.inferenceResultClassConstraints (var "result") $
  right $ Typing.inferenceResult
    (Core.termAnnotated $ Core.annotatedTerm (var "iterm") (var "ann"))
    (var "itype")
    (var "isubst")
    (var "iconstraints")
    (var "fcx2")


inferTypeOfApplication :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> Application -> Prelude.Either Error InferenceResult)
inferTypeOfApplication = define "inferTypeOfApplication" $
  doc "Infer the type of a function application (Either version). Paper: inference.tex, rule App (elaboration form)." $
  "fcx0" ~> "cx" ~> "schema" ~> "app" ~>
  "e0" <~ Core.applicationFunction (var "app") $
  "e1" <~ Core.applicationArgument (var "app") $
  -- Descend into function position with applicationFunction step on the trace
  "fcxFun" <~ Names.pushSubtermStep @@ Paths.subtermStepApplicationFunction @@ var "fcx0" $
  "lhsResult" <<~ inferTypeOfTerm @@ var "fcxFun" @@ var "cx" @@ var "schema" @@ var "e0" @@ (string "lhs") $
  -- Restore the trace for the sibling sub-inference (counter preserved)
  "fcx2" <~ Names.restoreTrace @@ var "fcx0" @@ Typing.inferenceResultContext (var "lhsResult") $
  "a" <~ Typing.inferenceResultTerm (var "lhsResult") $
  "t0" <~ Typing.inferenceResultType (var "lhsResult") $
  "s0" <~ Typing.inferenceResultSubst (var "lhsResult") $
  "c0" <~ Typing.inferenceResultClassConstraints (var "lhsResult") $
  -- Descend into argument position with applicationArgument step on the trace
  "fcxArg" <~ Names.pushSubtermStep @@ Paths.subtermStepApplicationArgument @@ var "fcx2" $
  "rhsResult" <<~ inferTypeOfTerm @@ var "fcxArg"
    @@ (Substitution.substInContext @@ var "s0" @@ var "cx")
    @@ var "schema"
    @@ var "e1"
    @@ (string "rhs") $
  -- Restore the trace to the pre-application level: unification at the application node
  -- itself is not "inside" either lhs or rhs.
  "fcx3" <~ Names.restoreTrace @@ var "fcx0" @@ Typing.inferenceResultContext (var "rhsResult") $
  "b" <~ Typing.inferenceResultTerm (var "rhsResult") $
  "t1" <~ Typing.inferenceResultType (var "rhsResult") $
  "s1" <~ Typing.inferenceResultSubst (var "rhsResult") $
  "c1" <~ Typing.inferenceResultClassConstraints (var "rhsResult") $
  "vResult" <~ Names.freshName @@ var "fcx3" $
  "v" <~ Pairs.first (var "vResult") $
  "fcx4" <~ Pairs.second (var "vResult") $
  "s2" <<~ Eithers.bimap
    ("_e" ~> wrapUnifError (var "fcx4") (var "_e"))
    ("_a" ~> var "_a")
    (Unification.unifyTypeConstraintsRigid
    @@ var "fcx4"
    @@ (Graph.graphSchemaTypes $ var "cx")
    @@ (Graph.graphTypeVariables $ var "cx")
    @@ list [Typing.typeConstraint
      (Substitution.substInType @@ var "s1" @@ var "t0")
      (Core.typeFunction $ Core.functionType (var "t1") (Core.typeVariable $ var "v"))
      (string "application lhs")]) $
  "_" <<~ Checking.checkTypeSubst @@ var "fcx4" @@ var "cx" @@ var "s2" $
  "rExpr" <~ Core.termApplication (Core.application
    (Substitution.substTypesInTerm @@ (Substitution.composeTypeSubst @@ var "s1" @@ var "s2") @@ var "a")
    (Substitution.substTypesInTerm @@ var "s2" @@ var "b")) $
  "rType" <~ Substitution.substInType @@ var "s2" @@ Core.typeVariable (var "v") $
  "rSubst" <~ Substitution.composeTypeSubstList @@ list [var "s0", var "s1", var "s2"] $
  "c0Subst" <~ Substitution.substInClassConstraints @@ var "schema" @@ var "s2" @@ (Substitution.substInClassConstraints @@ var "schema" @@ var "s1" @@ var "c0") $
  "c1Subst" <~ Substitution.substInClassConstraints @@ var "schema" @@ var "s2" @@ var "c1" $
  "rConstraints" <~ mergeClassConstraints @@ var "c0Subst" @@ var "c1Subst" $
  right $ Typing.inferenceResult (var "rExpr") (var "rType") (var "rSubst") (var "rConstraints") (var "fcx4")

inferTypeOfCaseStatement :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> CaseStatement -> Prelude.Either Error InferenceResult)
inferTypeOfCaseStatement = define "inferTypeOfCaseStatement" $
  doc "Infer the type of a case statement (Either version). Paper: inference.tex, rules Case and Case_d." $
  "fcx" ~> "cx" ~> "schema" ~> "caseStmt" ~>
  "tname" <~ Core.caseStatementTypeName (var "caseStmt") $
  "dflt" <~ Core.caseStatementDefault (var "caseStmt") $
  "match" <~ Core.caseStatementCases (var "caseStmt") $
  "fnames" <~ Lists.map (reify Core.caseAlternativeName) (var "match") $
  "stRp" <<~ Resolution.requireSchemaType @@ var "fcx" @@ (Graph.graphSchemaTypes $ var "cx") @@ var "tname" $
  "schemaType" <~ Pairs.first (var "stRp") $
  "fcx2" <~ Pairs.second (var "stRp") $
  "svars" <~ Core.typeSchemeVariables (var "schemaType") $
  "stype" <~ Core.typeSchemeBody (var "schemaType") $
  "sfields" <<~ ExtractCore.unionType @@ var "tname" @@ var "stype" $
  -- Descend into the default branch (if present) with casesDefault step on the trace
  "fcxDflt" <~ Names.pushSubtermStep @@ Paths.subtermStepCasesDefault @@ var "fcx2" $
  "dfltRp" <<~ Eithers.mapOptional ("t" ~> inferTypeOfTerm @@ var "fcxDflt" @@ var "cx" @@ var "schema" @@ var "t" @@
    (Strings.concat $ list [(string "case "), Core.unName $ var "tname", (string ".<default>")])) (var "dflt") $
  -- dfltRp :: Maybe InferenceResult (context is inside the result)
  "dfltResult" <~ var "dfltRp" $
  -- Restore the trace to the pre-default level so sibling case-branch inference
  -- doesn't include the default's path. Counter is preserved from the descent result if any.
  "fcx3" <~ Optionals.withDefault (var "fcx2") (Optionals.map ("_r" ~> Names.restoreTrace @@ var "fcx2" @@ Typing.inferenceResultContext (var "_r")) (var "dfltRp")) $
  "caseRp" <<~ inferMany @@ var "fcx3" @@ var "cx" @@ var "schema" @@ Lists.map
    ("f" ~> pair (Core.caseAlternativeHandler $ var "f")
      (Strings.concat $ list [(string "case "), Core.unName $ var "tname", (string "."), Core.unName $ Core.caseAlternativeName $ var "f"]))
    (var "match") $
  "caseResults" <~ Pairs.first (var "caseRp") $
  "fcx4" <~ Pairs.second (var "caseRp") $
  "iterms" <~ Pairs.first (var "caseResults") $
  "itypes" <~ Pairs.first (Pairs.second $ var "caseResults") $
  "isubst" <~ Pairs.first (Pairs.second $ Pairs.second $ var "caseResults") $
  "caseElemConstraints" <~ Pairs.second (Pairs.second $ Pairs.second $ var "caseResults") $
  "codvResult" <~ Names.freshName @@ var "fcx4" $
  "codv" <~ Pairs.first (var "codvResult") $
  "fcx5" <~ Pairs.second (var "codvResult") $
  "cod" <~ Core.typeVariable (var "codv") $
  "caseMap" <~ (Maps.fromList (Lists.map
    ("ft" ~> pair (Core.fieldTypeName $ var "ft") (Core.fieldTypeType $ var "ft"))
    (var "sfields")) :: TypedTerm (M.Map Name Type)) $
  "dfltConstraints" <~ Optionals.toList (Optionals.map
    ("r" ~> Typing.typeConstraint (var "cod")
      (Substitution.substInType @@ var "isubst" @@ (Typing.inferenceResultType $ var "r"))
      (string "match default"))
    (var "dfltResult")) $
  "caseConstraints" <~ Optionals.givens (Lists.zipWith
    ("fname" ~> "itype" ~> Optionals.map
      ("ftype" ~> Typing.typeConstraint
        (var "itype")
        (Core.typeFunction $ Core.functionType (var "ftype") (var "cod"))
        (string "case type"))
      (Maps.lookup (var "fname" :: TypedTerm Name) (var "caseMap")))
    (var "fnames") (var "itypes")) $
  "dfltClassConstraints" <~ Optionals.withDefault Maps.empty (Optionals.map (reify Typing.inferenceResultClassConstraints) (var "dfltResult")) $
  "allElemConstraints" <~ mergeClassConstraints @@ var "caseElemConstraints" @@ var "dfltClassConstraints" $
  "mcResult" <<~ mapConstraints @@ var "fcx5" @@ var "cx" @@ var "schema"
    @@ ("subst" ~> yieldWithConstraints
      @@ var "fcx5"
      @@ (buildTypeApplicationTerm @@ var "svars"
          @@ (Core.termCases $ Core.caseStatement (var "tname") (Optionals.map (reify Typing.inferenceResultTerm) $ var "dfltResult") $
            Lists.zipWith ("n" ~> "t" ~> Core.caseAlternative (var "n") (var "t")) (var "fnames") (var "iterms")))
      @@ (Core.typeFunction $ Core.functionType
          (Resolution.nominalApplication @@ var "tname" @@ Lists.map (reify Core.typeVariable) (var "svars"))
          (var "cod"))
      @@ (Substitution.composeTypeSubstList
        @@ (Lists.concat $ list [
          Optionals.toList (Optionals.map (reify Typing.inferenceResultSubst) (var "dfltResult")),
          list [var "isubst", var "subst"]]))
      @@ (Substitution.substInClassConstraints @@ var "schema" @@ var "subst" @@ var "allElemConstraints"))
    @@ (Lists.concat $ list [var "dfltConstraints", var "caseConstraints"]) $
  right (var "mcResult")

inferTypeOfCollection :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> (Type -> Type) -> ([Term] -> Term) -> String -> S.Set Name -> [Term] -> Prelude.Either Error InferenceResult)
inferTypeOfCollection = define "inferTypeOfCollection" $
  doc "Infer the type of a collection. The classNames parameter specifies type classes (e.g. ordering) that the element type variable must satisfy. Paper: inference.tex, shared implementation of the collection introduction rules (Lst_0/Lst_+, Set_0/Set_+)." $
  "fcx" ~> "cx" ~> "schema" ~> "typCons" ~> "trmCons" ~> "desc" ~> "classNames" ~> "els" ~>
  "varResult" <~ Names.freshName @@ var "fcx" $
  "var" <~ Pairs.first (var "varResult") $
  "fcx2" <~ Pairs.second (var "varResult") $
  "classConstraints" <~ Logic.ifElse (Sets.isEmpty $ (var "classNames" :: TypedTerm (S.Set Name)))
    (Maps.empty :: TypedTerm (M.Map Name TypeVariableConstraints))
    (Maps.singleton (var "var") (Core.typeVariableConstraints $ Sets.map ("n" ~> Core.typeClassConstraintSimple (var "n")) (var "classNames" :: TypedTerm (S.Set Name)))) $
  Logic.ifElse (Lists.isEmpty $ var "els")
    (right (yieldWithConstraints
      @@ var "fcx2"
      @@ (buildTypeApplicationTerm
        @@ list [var "var"]
        @@ (var "trmCons" @@ list ([] :: [TypedTerm Term])))
      @@ (var "typCons" @@ (Core.typeVariable $ var "var"))
      @@ (Substitution.idTypeSubst)
      @@ var "classConstraints"))
    ("resultsRp" <<~ inferMany @@ var "fcx2" @@ var "cx" @@ var "schema" @@
      (Lists.zip (var "els") $ Lists.map ("i" ~> Strings.concat $ list [(string "#"), Literals.printInt32 $ var "i"]) $
        Math.range (int32 1) (Math.add (Lists.length $ var "els") (int32 1))) $
    "results" <~ Pairs.first (var "resultsRp") $
    "fcx3" <~ Pairs.second (var "resultsRp") $
    "terms" <~ Pairs.first (var "results") $
    "types" <~ Pairs.first (Pairs.second $ var "results") $
    "subst1" <~ Pairs.first (Pairs.second $ Pairs.second $ var "results") $
    "elemConstraints" <~ Pairs.second (Pairs.second $ Pairs.second $ var "results") $
    "constraints" <~ Lists.map ("t" ~> Typing.typeConstraint (Core.typeVariable $ var "var") (var "t") (var "desc")) (var "types") $
    "allConstraints" <~ mergeClassConstraints @@ var "classConstraints" @@ var "elemConstraints" $
    "mcResult" <<~ mapConstraints @@ var "fcx3" @@ var "cx" @@ var "schema" @@
      ("subst2" ~>
        "iterm" <~ var "trmCons" @@ var "terms" $
        "itype" <~ var "typCons" @@ (Core.typeVariable $ var "var") $
        "isubst" <~ Substitution.composeTypeSubst @@ var "subst1" @@ var "subst2" $
        yieldWithConstraints @@ var "fcx3" @@ var "iterm" @@ var "itype" @@ var "isubst" @@ (Substitution.substInClassConstraints @@ var "schema" @@ var "subst2" @@ var "allConstraints")) @@
      var "constraints" $
    right (var "mcResult"))

inferTypeOfEither :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> Prelude.Either Term Term -> Prelude.Either Error InferenceResult)
inferTypeOfEither = define "inferTypeOfEither" $
  doc "Infer the type of an either value (Either version). Paper: inference.tex, rules Eith_L and Eith_R." $
  "fcx" ~> "cx" ~> "schema" ~> "e" ~>
  Eithers.either
    ("l" ~>
      "r1" <<~ inferTypeOfTerm @@ var "fcx" @@ var "cx" @@ var "schema" @@ var "l" @@ (string "either left value") $
      "fcx2" <~ Typing.inferenceResultContext (var "r1") $
      "iterm" <~ Typing.inferenceResultTerm (var "r1") $
      "leftType" <~ Typing.inferenceResultType (var "r1") $
      "subst" <~ Typing.inferenceResultSubst (var "r1") $
      "fvResult" <~ freshVariableType @@ var "fcx2" $
      "rightType" <~ Pairs.first (var "fvResult") $
      "fcx3" <~ Pairs.second (var "fvResult") $
      "eitherTerm" <~ (Core.termEither $ left $ var "iterm") $
      "termWithLeftType" <~ (Core.termTypeApplication $ Core.typeApplicationTerm (var "eitherTerm") (var "leftType")) $
      "termWithBothTypes" <~ (Core.termTypeApplication $ Core.typeApplicationTerm (var "termWithLeftType") (var "rightType")) $
      "eitherType" <~ (Core.typeEither $ Core.eitherType (var "leftType") (var "rightType")) $
      right (yieldChecked @@ var "fcx3" @@ var "termWithBothTypes" @@ var "eitherType" @@ var "subst"))
    ("r" ~>
      "r1" <<~ inferTypeOfTerm @@ var "fcx" @@ var "cx" @@ var "schema" @@ var "r" @@ (string "either right value") $
      "fcx2" <~ Typing.inferenceResultContext (var "r1") $
      "iterm" <~ Typing.inferenceResultTerm (var "r1") $
      "rightType" <~ Typing.inferenceResultType (var "r1") $
      "subst" <~ Typing.inferenceResultSubst (var "r1") $
      "fvResult" <~ freshVariableType @@ var "fcx2" $
      "leftType" <~ Pairs.first (var "fvResult") $
      "fcx3" <~ Pairs.second (var "fvResult") $
      "eitherTerm" <~ (Core.termEither $ right $ var "iterm") $
      "termWithLeftType" <~ (Core.termTypeApplication $ Core.typeApplicationTerm (var "eitherTerm") (var "leftType")) $
      "termWithBothTypes" <~ (Core.termTypeApplication $ Core.typeApplicationTerm (var "termWithLeftType") (var "rightType")) $
      "eitherType" <~ (Core.typeEither $ Core.eitherType (var "leftType") (var "rightType")) $
      right (yieldChecked @@ var "fcx3" @@ var "termWithBothTypes" @@ var "eitherType" @@ var "subst"))
    (var "e")

inferTypeOfInjection :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> Injection -> Prelude.Either Error InferenceResult)
inferTypeOfInjection = define "inferTypeOfInjection" $
  doc "Infer the type of a union injection (Either version). Paper: inference.tex, rule Inj." $
  "fcx" ~> "cx" ~> "schema" ~> "injection" ~>
  "tname" <~ Core.injectionTypeName (var "injection") $
  "field" <~ Core.injectionField (var "injection") $
  "fname" <~ Core.fieldName (var "field") $
  "term" <~ Core.fieldTerm (var "field") $
  -- Descend into the injected term with injectField step (carrying the field name) on the trace
  "fcxInj" <~ Names.pushSubtermStep @@ (Paths.subtermStepInjectField $ var "fname") @@ var "fcx" $
  "result" <<~ inferTypeOfTerm @@ var "fcxInj" @@ var "cx" @@ var "schema" @@ var "term" @@ (string "injected term") $
  -- Restore the trace to the pre-descent level
  "fcx2" <~ Names.restoreTrace @@ var "fcx" @@ Typing.inferenceResultContext (var "result") $
  "stRp" <<~ Resolution.requireSchemaType @@ var "fcx2" @@ (Graph.graphSchemaTypes $ var "cx") @@ var "tname" $
  "schemaType" <~ Pairs.first (var "stRp") $
  "fcx3" <~ Pairs.second (var "stRp") $
  "svars" <~ Core.typeSchemeVariables (var "schemaType") $
  "stype" <~ Core.typeSchemeBody (var "schemaType") $
  "iterm" <~ Typing.inferenceResultTerm (var "result") $
  "ityp" <~ Typing.inferenceResultType (var "result") $
  "isubst" <~ Typing.inferenceResultSubst (var "result") $
  "iconstraints" <~ Typing.inferenceResultClassConstraints (var "result") $
  "sfields" <<~ ExtractCore.unionType @@ var "tname" @@ var "stype" $
  "ftyp" <<~ Resolution.findFieldType @@ var "fcx3" @@ var "fname" @@ var "sfields" $
  "mcResult" <<~ mapConstraints @@ var "fcx3" @@ var "cx" @@ var "schema" @@
    ("subst" ~>
      -- Fast path: the overwhelming majority of injected subterms (every Core/AST/JSON union,
      -- etc.) carry no class constraints at all, so skip the constraint-propagation machinery
      -- entirely and match the original (pre-#702) cost exactly. Only nodes with a live
      -- constraint (e.g. encodeMap/encodeSet's Ord-constrained bimap body) take the propagating
      -- path below, which is rare (#702).
      Logic.ifElse (Maps.isEmpty (var "iconstraints" :: TypedTerm (M.Map Name TypeVariableConstraints)))
        (yield
          @@ var "fcx3"
          @@ (buildTypeApplicationTerm @@ var "svars"
            @@ (Core.termInject $ Core.injection (var "tname") $ Core.field (var "fname") (var "iterm")))
          @@ (Resolution.nominalApplication @@ var "tname" @@ Lists.map (reify Core.typeVariable) (var "svars"))
          @@ (Substitution.composeTypeSubst @@ var "isubst" @@ var "subst"))
        (yieldWithConstraints
          @@ var "fcx3"
          @@ (buildTypeApplicationTerm @@ var "svars"
            @@ (Core.termInject $ Core.injection (var "tname") $ Core.field (var "fname") (var "iterm")))
          @@ (Resolution.nominalApplication @@ var "tname" @@ Lists.map (reify Core.typeVariable) (var "svars"))
          @@ (Substitution.composeTypeSubst @@ var "isubst" @@ var "subst")
          @@ (Substitution.substInClassConstraints @@ var "schema" @@ var "subst" @@ var "iconstraints"))) @@
    list [Typing.typeConstraint (var "ftyp") (var "ityp") (string "schema type of injected field")] $
  right (var "mcResult")

inferTypeOfLambda :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> Lambda -> Prelude.Either Error InferenceResult)
inferTypeOfLambda = define "inferTypeOfLambda" $
  doc "Infer the type of a lambda function (Either version). Paper: inference.tex, rule Abs (elaboration form)." $
  "fcx" ~> "cx" ~> "schema" ~> "lambda" ~>
  "var" <~ Core.lambdaParameter (var "lambda") $
  "body" <~ Core.lambdaBody (var "lambda") $
  "vdomResult" <~ Names.freshName @@ var "fcx" $
  "vdom" <~ Pairs.first (var "vdomResult") $
  "fcx1" <~ Pairs.second (var "vdomResult") $
  -- A declared domain is the parameter's type. Its free type variables other than schema type names are
  -- instantiated with fresh variables (as for a binding's declared scheme), except those bound by an enclosing type lambda (rigid), so annotations left by an earlier
  -- inference pass do not clash on re-inference. A conflicting use of the parameter in the body fails unification.
  "declared" <~ Optionals.match (Core.lambdaDomain (var "lambda"))
    (pair (Core.typeVariable (var "vdom")) (var "fcx1"))
    ("d" ~>
      "flex" <~ Sets.toList (Sets.difference
        (Variables.freeVariablesInType @@ var "d")
        (Sets.union (Sets.fromList (Maps.keys $ Graph.graphSchemaTypes $ var "cx")) (Graph.graphTypeVariables $ var "cx"))) $
      "inst" <~ Resolution.instantiateTypeScheme @@ var "fcx1" @@ (Core.typeScheme (var "flex") (var "d") Maps.empty) $
      pair (Core.typeSchemeBody $ Pairs.first $ var "inst") (Pairs.second $ var "inst")) $
  "dom" <~ Pairs.first (var "declared") $
  "fcx2" <~ Pairs.second (var "declared") $
  "cx2" <~ (extendContext @@ list [pair (var "var") (Core.typeScheme (list ([] :: [TypedTerm Name])) (var "dom") Maps.empty)] @@ var "cx") $
  -- Descend into the lambda body with lambdaBody step on the trace
  "fcxBody" <~ Names.pushSubtermStep @@ Paths.subtermStepLambdaBody @@ var "fcx2" $
  "result" <<~ inferTypeOfTerm @@ var "fcxBody" @@ var "cx2" @@ var "schema" @@ var "body" @@ (string "lambda body") $
  -- Restore the trace to the pre-descent level (counter preserved)
  "fcx3" <~ Names.restoreTrace @@ var "fcx2" @@ Typing.inferenceResultContext (var "result") $
  "iterm" <~ Typing.inferenceResultTerm (var "result") $
  "icod" <~ Typing.inferenceResultType (var "result") $
  "isubst" <~ Typing.inferenceResultSubst (var "result") $
  "rdom" <~ Substitution.substInType @@ var "isubst" @@ var "dom" $
  "rterm" <~ Core.termLambda (Core.lambda (var "var") (just $ var "rdom") (var "iterm")) $
  "rtype" <~ Core.typeFunction (Core.functionType (var "rdom") (var "icod")) $
  "vars" <~ (Sets.unions $ list [
    Variables.freeVariablesInType @@ var "rdom",
    Variables.freeVariablesInType @@ var "icod",
    freeVariablesInContext @@ (Substitution.substInContext @@ var "isubst" @@ var "cx2")]) $
  "cx3" <~ Substitution.substInContext @@ var "isubst" @@ var "cx" $
  "iconstraints" <~ Substitution.substInClassConstraints @@ var "schema" @@ var "isubst" @@ (Typing.inferenceResultClassConstraints $ var "result") $
  right (Typing.inferenceResult (var "rterm") (var "rtype") (var "isubst") (var "iconstraints") (var "fcx3"))
inferTypeOfLet :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> Let -> Prelude.Either Error InferenceResult)
inferTypeOfLet = define "inferTypeOfLet" $
  doc ("Normalize a let term before inferring its type (Either version)."
    <> " The bindings are partitioned into strongly connected components and reorganized as nested"
    <> " lets, one let per SCC, in dependency order. This is the standard Hindley-Milner treatment of"
    <> " mutual recursion: each SCC is generalized once at its boundary (sound, because nothing inside"
    <> " the cluster sees a polymorphic instance of its siblings), and acyclic bindings generalize"
    <> " individually as usual."
    <> " Paper: inference.tex, the SCC treatment of cycles (section introduction) and the remark following the elaboration-form Let rule.") $
  "fcx0" ~> "cx" ~> "schema" ~> "let0" ~>
  "fcx" <~ (var "fcx0") $
  "bindings0" <~ Core.letBindings (var "let0") $
  "body0" <~ Core.letBody (var "let0") $
  "names" <~ Lists.map (reify Core.bindingName) (var "bindings0") $
  "nameSet" <~ Sets.fromList (var "names" :: TypedTerm [Name]) $
  "toPair" <~ ("binding" ~>
    "name" <~ Core.bindingName (var "binding") $
    "term" <~ Core.bindingTerm (var "binding") $
    pair (var "name") $ Lists.filter ("n" ~> Sets.member (var "n" :: TypedTerm Name) (var "nameSet")) $
      Sets.toList $ Variables.freeVariablesInTerm @@ var "term") $
  "adjList" <~ Lists.map (var "toPair") (var "bindings0") $
  "groups" <~ (Sorting.topologicalSortComponents :: TypedTermDefinition ([(Name, [Name])] -> [[Name]])) @@ var "adjList" $
  "bindingMap" <~ (Maps.fromList (Lists.zip (var "names") (var "bindings0")) :: TypedTerm (M.Map Name Binding)) $
  "createLet" <~ ("e" ~> "group" ~> Core.termLet $ Core.let_
    (Optionals.givens $ Lists.map ("n" ~> Maps.lookup (var "n" :: TypedTerm Name) (var "bindingMap")) (var "group"))
    (var "e")) $
  "rewrittenLet" <~ Lists.foldl (var "createLet") (var "body0") (Lists.reverse $ var "groups") $
  "restoreLet" <~ ("iterm" ~>
    "helper" <~ ("level" ~> "bins" ~> "term" ~>
      "nonzero" <~ ("term" ~> match _Term (var "term") Nothing [
        _Term_let>>: "l" ~>
          "bs" <~ Core.letBindings (var "l") $
          "letBody" <~ Core.letBody (var "l") $
          var "helper" @@
            (Math.sub (var "level") (int32 1)) @@
            (Lists.concat $ list [var "bs", var "bins"]) @@
            (var "letBody")]) $
      Logic.ifElse (Equality.equal (var "level") (int32 0))
        (pair (var "bins") (var "term"))
        (var "nonzero" @@ var "term")) $
    "result" <~ var "helper" @@ (Lists.length $ var "groups") @@ list ([] :: [TypedTerm Binding]) @@ var "iterm" $
    "bindingList" <~ Pairs.first (var "result") $
    "e" <~ Pairs.second (var "result") $
    "bindingMap2" <~ (Maps.fromList (Lists.map ("b" ~> pair (Core.bindingName $ var "b") (var "b")) (var "bindingList")) :: TypedTerm (M.Map Name Binding)) $
    Core.termLet $ Core.let_
      (Optionals.givens $ Lists.map ("n" ~> Maps.lookup (var "n" :: TypedTerm Name) (var "bindingMap2")) (var "names"))
      (var "e")) $
  "rewriteResult" <~ ("iresult" ~>
    "fcxR" <~ Typing.inferenceResultContext (var "iresult") $
    "iterm" <~ Typing.inferenceResultTerm (var "iresult") $
    "itype" <~ Typing.inferenceResultType (var "iresult") $
    "isubst" <~ Typing.inferenceResultSubst (var "iresult") $
    "iconstraints" <~ Typing.inferenceResultClassConstraints (var "iresult") $
    Typing.inferenceResult (var "restoreLet" @@ var "iterm") (var "itype") (var "isubst") (var "iconstraints") (var "fcxR")) $
  "res" <~ (match _Term (var "rewrittenLet")
     (Just $ inferTypeOfTerm @@ var "fcx" @@ var "cx" @@ var "schema" @@ var "rewrittenLet" @@ (string "empty let term")) [
     _Term_let>>: "l" ~> inferTypeOfLetNormalized @@ var "fcx" @@ var "cx" @@ var "schema" @@ var "l"]) $
  Eithers.map (var "rewriteResult") (var "res")

inferTypeOfLetNormalized :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> Let -> Prelude.Either Error InferenceResult)
inferTypeOfLetNormalized = define "inferTypeOfLetNormalized" $
  doc "Infer the type of a let (letrec) term which is already in a normal form (Either version). Paper: inference.tex, rule Let (elaboration form)." $
  "fcx0" ~> "cx0" ~> "schema" ~> "letTerm" ~>
  "fcx" <~ (var "fcx0") $
  "bins0" <~ Core.letBindings (var "letTerm") $
  "body0" <~ Core.letBody (var "letTerm") $
  "bnames" <~ Lists.map (reify Core.bindingName) (var "bins0") $

  -- Phase 1: Create fresh temporary type variables
  "bvarsResult" <~ Names.freshNames @@ (Lists.length $ var "bins0") @@ var "fcx" $
  "bvars" <~ Pairs.first (var "bvarsResult") $
  "fcx2" <~ Pairs.second (var "bvarsResult") $
  "tbins0" <~ Lists.map (reify Core.typeVariable) (var "bvars") $

  "cx1" <~ (extendContext
    @@ (Lists.zip (var "bnames") $ Lists.map ("t" ~> Core.typeScheme (list ([] :: [TypedTerm Name])) (var "t") Maps.empty) (var "tbins0"))
    @@ (var "cx0")) $

  -- Phase 2: Infer actual types
  "irRp" <<~ inferTypesOfTemporaryBindings @@ var "fcx2" @@ var "cx1" @@ var "schema" @@ var "bins0" $
  "inferredResult" <~ Pairs.first (var "irRp") $
  "fcx3" <~ Pairs.second (var "irRp") $
  "bterms1" <~ Pairs.first (var "inferredResult") $
  "tbins1" <~ Pairs.first (Pairs.second $ var "inferredResult") $
  "substAndConstraints" <~ Pairs.second (Pairs.second $ var "inferredResult") $
  "s1" <~ Pairs.first (var "substAndConstraints") $
  "inferredConstraints" <~ Pairs.second (var "substAndConstraints") $

  -- Phase 3: Unify temporary types with actual inferred types
  "s2" <<~ Eithers.bimap
    ("_e" ~> wrapUnifError (var "fcx3") (var "_e"))
    ("_a" ~> var "_a")
    (Unification.unifyTypeConstraintsRigid
    @@ var "fcx3"
    @@ (Graph.graphSchemaTypes $ var "cx0")
    @@ (Graph.graphTypeVariables $ var "cx0")
    @@ (Lists.zipWith
      ("l" ~> "r" ~> Typing.typeConstraint (var "l") (var "r") (string "temporary type bindings"))
      (Lists.map (Substitution.substInType @@ var "s1") (var "tbins0"))
      (var "tbins1"))) $
  "_" <<~ Checking.checkTypeSubst @@ var "fcx3" @@ var "cx0" @@ var "s2" $

  "g2base" <~ (Substitution.substInContext @@
    (Substitution.composeTypeSubst @@ var "s1" @@ var "s2") @@
    (var "cx0")) $
  "constraintsWithS2" <~ Substitution.substInClassConstraints @@ var "schema" @@ var "s2" @@ var "inferredConstraints" $

  "composedSubst" <~ Substitution.composeTypeSubst @@ var "s1" @@ var "s2" $
  "originalBindingConstraints" <~ Lists.foldl
    ("acc" ~> "b" ~>
      Optionals.match (Core.bindingTypeScheme $ var "b") (var "acc") ("ts" ~> mergeClassConstraints @@ var "acc" @@ (Core.typeSchemeConstraints $ var "ts")))
    (Maps.empty :: TypedTerm (M.Map Name TypeVariableConstraints))
    (var "bins0") $
  "originalConstraintsSubst" <~ Substitution.substInClassConstraints @@ var "schema" @@ var "composedSubst" @@ var "originalBindingConstraints" $

  "allInferredConstraints" <~ mergeClassConstraints @@ var "constraintsWithS2" @@ var "originalConstraintsSubst" $
  "mergedConstraints" <~ mergeClassConstraints @@ (Graph.graphClassConstraints $ var "g2base") @@ var "allInferredConstraints" $
  "g2" <~ Graph.graphWithClassConstraints (var "g2base") (var "mergedConstraints") $

  "bterms1Subst" <~ Lists.map (Substitution.substTypesInTerm @@ var "s2") (var "bterms1") $

  -- Phase 4: Generalize
  "tsbins1" <~ (Lists.zip (var "bnames") $
    Lists.map ("t" ~> generalize @@ var "g2" @@
      (Substitution.substInType @@ var "s2" @@ var "t")) (var "tbins1")) $

  -- Phase 5: Infer body type
  -- Descend into the let body with letBody step on the trace
  "fcx3Body" <~ Names.pushSubtermStep @@ Paths.subtermStepLetBody @@ var "fcx3" $
  "bodyResult" <<~ inferTypeOfTerm @@ var "fcx3Body" @@
    (extendContext @@ var "tsbins1" @@ var "g2") @@
    var "schema" @@
    (var "body0") @@
    (string "let body") $
  -- Restore the trace to the pre-descent level (counter preserved)
  "fcx4" <~ Names.restoreTrace @@ var "fcx3" @@ Typing.inferenceResultContext (var "bodyResult") $
  "body1" <~ Typing.inferenceResultTerm (var "bodyResult") $
  "tbody" <~ Typing.inferenceResultType (var "bodyResult") $
  "sbody" <~ Typing.inferenceResultSubst (var "bodyResult") $

  -- Phase 6: Create term substitution for polymorphic instantiation
  "st1" <~ (Typing.termSubst (Maps.fromList $
    Lists.map
      ("pair" ~>
        "name" <~ Pairs.first (var "pair") $
        "ts" <~ Pairs.second (var "pair") $
        pair
          (var "name") $
          (buildTypeApplicationTerm
            @@ (Core.typeSchemeVariables $ var "ts")
            @@ (Core.termVariable $ var "name")))
      (var "tsbins1"))) $

  -- Phase 7: Create final bindings with type lambdas
  "createBinding" <~ ("bindingPair" ~>
    "nameTsPair" <~ Pairs.first (var "bindingPair") $
    "term" <~ Pairs.second (var "bindingPair") $
    "name" <~ Pairs.first (var "nameTsPair") $
    "ts" <~ Pairs.second (var "nameTsPair") $
    "finalTs" <~ Substitution.substInTypeScheme @@ var "sbody" @@ var "ts" $
    "typeLambdaTerm" <~ Lists.foldl
      ("b" ~> "v" ~> Core.termTypeLambda $ Core.typeLambda (var "v") (var "b"))
      (Substitution.substituteInTerm @@ var "st1" @@ var "term")
      (Lists.reverse $ Core.typeSchemeVariables $ var "finalTs") $
    Core.binding (var "name")
      (Substitution.substTypesInTerm @@
        (Substitution.composeTypeSubst @@ var "sbody" @@ var "s2") @@
        (var "typeLambdaTerm"))
      (just $ var "finalTs")) $

  "bins1" <~ (Lists.map (var "createBinding") $
    Lists.zip (var "tsbins1") (var "bterms1Subst")) $

  "bodyConstraints" <~ Substitution.substInClassConstraints @@ var "schema" @@ var "sbody" @@ (Typing.inferenceResultClassConstraints $ var "bodyResult") $
  "bindingConstraintsSubst" <~ Substitution.substInClassConstraints @@ var "schema" @@ var "sbody" @@ var "constraintsWithS2" $
  "allConstraints" <~ mergeClassConstraints @@ var "bindingConstraintsSubst" @@ var "bodyConstraints" $

  right (Typing.inferenceResult
    (Core.termLet $ Core.let_ (var "bins1") (var "body1"))
    (var "tbody")
    (Substitution.composeTypeSubstList @@ list [var "s1", var "s2", var "sbody"])
    (var "allConstraints")
    (var "fcx4"))

inferTypeOfList :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> [Term] -> Prelude.Either Error InferenceResult)
inferTypeOfList = define "inferTypeOfList" $
  doc "Infer the type of a list (Either version). Paper: inference.tex, rules Lst_0 and Lst_+." $
  "fcx" ~> "cx" ~> "schema" ~> inferTypeOfCollection
    @@ var "fcx"
    @@ var "cx"
    @@ var "schema"
    @@ (reify Core.typeList)
    @@ (reify Core.termList)
    @@ (string "list element")
    @@ (Sets.empty :: TypedTerm (S.Set Name))

inferTypeOfLiteral :: TypedTermDefinition (InferenceContext -> Literal -> InferenceResult)
inferTypeOfLiteral = define "inferTypeOfLiteral" $
  doc "Infer the type of a literal. Paper: inference.tex, rule Lit." $
  "fcx" ~> "lit" ~>
  Typing.inferenceResult
    (Core.termLiteral $ var "lit")
    (Core.typeLiteral $ Reflect.literalType @@ var "lit")
    (asTerm Substitution.idTypeSubst)
    Maps.empty
    (var "fcx")

inferTypeOfMap :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> M.Map Term Term -> Prelude.Either Error InferenceResult)
inferTypeOfMap = define "inferTypeOfMap" $
  doc "Infer the type of a map (Either version). Paper: inference.tex, rules Map_0 and Map_+." $
  "fcx" ~> "cx" ~> "schema" ~> "m" ~>
  "kvarResult" <~ Names.freshName @@ var "fcx" $
  "kvar" <~ Pairs.first (var "kvarResult") $
  "fcx2" <~ Pairs.second (var "kvarResult") $
  "vvarResult" <~ Names.freshName @@ var "fcx2" $
  "vvar" <~ Pairs.first (var "vvarResult") $
  "fcx3" <~ Pairs.second (var "vvarResult") $
  "keyConstraints" <~ (Maps.singleton (var "kvar") (Core.typeVariableConstraints $ Sets.singleton $ Core.typeClassConstraintSimple $ Core.name (string "ordering")) :: TypedTerm (M.Map Name TypeVariableConstraints)) $
  Logic.ifElse (Maps.isEmpty $ (var "m" :: TypedTerm (M.Map Term Term)))
    (right (yieldWithConstraints
      @@ var "fcx3"
      @@ (buildTypeApplicationTerm
        @@ list [var "kvar", var "vvar"]
        @@ (Core.termMap Maps.empty))
      @@ (Core.typeMap $ Core.mapType (Core.typeVariable $ var "kvar") (Core.typeVariable $ var "vvar"))
      @@ Substitution.idTypeSubst
      @@ var "keyConstraints"))
    ("kRp" <<~ inferMany @@ var "fcx3" @@ var "cx" @@ var "schema" @@
      (Lists.map ("k" ~> pair (var "k") (string "map key")) $ Maps.keys $ (var "m" :: TypedTerm (M.Map Term Term))) $
    "kResults" <~ Pairs.first (var "kRp") $
    "fcx4" <~ Pairs.second (var "kRp") $
    "kterms" <~ Pairs.first (var "kResults") $
    "ktypes" <~ Pairs.first (Pairs.second $ var "kResults") $
    "ksubst" <~ Pairs.first (Pairs.second $ Pairs.second $ var "kResults") $
    "kElemConstraints" <~ Pairs.second (Pairs.second $ Pairs.second $ var "kResults") $
    "vRp" <<~ inferMany @@ var "fcx4" @@ (Substitution.substInContext @@ var "ksubst" @@ var "cx") @@ var "schema" @@
      (Lists.map ("v" ~> pair (var "v") (string "map value")) $ Maps.elems $ (var "m" :: TypedTerm (M.Map Term Term))) $
    "vResults" <~ Pairs.first (var "vRp") $
    "fcx5" <~ Pairs.second (var "vRp") $
    "vterms" <~ Pairs.first (var "vResults") $
    "vtypes" <~ Pairs.first (Pairs.second $ var "vResults") $
    "vsubst" <~ Pairs.first (Pairs.second $ Pairs.second $ var "vResults") $
    "vElemConstraints" <~ Pairs.second (Pairs.second $ Pairs.second $ var "vResults") $
    "kcons" <~ Lists.map ("t" ~> Typing.typeConstraint (Core.typeVariable $ var "kvar") (var "t") (string "map key")) (var "ktypes") $
    "vcons" <~ Lists.map ("t" ~> Typing.typeConstraint (Core.typeVariable $ var "vvar") (var "t") (string "map value")) (var "vtypes") $
    "allMapConstraints" <~ mergeClassConstraints @@ var "keyConstraints" @@ (mergeClassConstraints @@ var "kElemConstraints" @@ var "vElemConstraints") $
    "mcResult" <<~ mapConstraints @@ var "fcx5" @@ var "cx" @@ var "schema" @@
      ("subst" ~> yieldWithConstraints
        @@ var "fcx5"
        @@ (Core.termMap $ Maps.fromList $ Lists.zip (var "kterms") (var "vterms"))
        @@ (Core.typeMap $ Core.mapType (Core.typeVariable $ var "kvar") (Core.typeVariable $ var "vvar"))
        @@ (Substitution.composeTypeSubstList @@ list [var "ksubst", var "vsubst", var "subst"])
        @@ (Substitution.substInClassConstraints @@ var "schema" @@ var "subst" @@ var "allMapConstraints")) @@
      (Lists.concat $ list [var "kcons", var "vcons"]) $
    right (var "mcResult"))

inferTypeOfOptional :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> Maybe Term -> Prelude.Either Error InferenceResult)
inferTypeOfOptional = define "inferTypeOfOptional" $
  doc "Infer the type of an optional value. Paper: inference.tex, rules Opt_0 and Opt_1." $
  "fcx" ~> "cx" ~> "schema" ~> "m" ~>
  "trmCons" <~ ("terms" ~> Core.termOptional (Lists.head $ var "terms")) $
  inferTypeOfCollection
    @@ var "fcx"
    @@ var "cx"
    @@ var "schema"
    @@ (reify Core.typeOptional)
    @@ var "trmCons"
    @@ (string "optional element")
    @@ (Sets.empty :: TypedTerm (S.Set Name))
    @@ (Optionals.match (var "m") (list ([] :: [TypedTerm Term])) (reify Lists.singleton))

inferTypeOfPair :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> (Term, Term) -> Prelude.Either Error InferenceResult)
inferTypeOfPair = define "inferTypeOfPair" $
  doc "Infer the type of a pair (Either version). Paper: inference.tex, rule Pair." $
  "fcx" ~> "cx" ~> "schema" ~> "p" ~>
  "rp" <<~ inferMany @@ var "fcx" @@ var "cx" @@ var "schema" @@ list [
    pair (Pairs.first $ var "p") (string "pair first element"),
    pair (Pairs.second $ var "p") (string "pair second element")] $
  "results" <~ Pairs.first (var "rp") $
  "fcx2" <~ Pairs.second (var "rp") $
  "iterms" <~ Pairs.first (var "results") $
  "itypes" <~ Pairs.first (Pairs.second $ var "results") $
  "isubst" <~ Pairs.first (Pairs.second $ Pairs.second $ var "results") $
  "pairElemConstraints" <~ Pairs.second (Pairs.second $ Pairs.second $ var "results") $
  -- inferMany with two inputs returns exactly two elements in iterms/itypes.
  "ifst"  <<~ atOrFail @@ int32 0 @@ string "inferTypeOfPair ifst"  @@ var "iterms" $
  "isnd"  <<~ atOrFail @@ int32 1 @@ string "inferTypeOfPair isnd"  @@ var "iterms" $
  "tyFst" <<~ atOrFail @@ int32 0 @@ string "inferTypeOfPair tyFst" @@ var "itypes" $
  "tySnd" <<~ atOrFail @@ int32 1 @@ string "inferTypeOfPair tySnd" @@ var "itypes" $
  "pairTerm" <~ (Core.termPair $ pair (var "ifst") (var "isnd")) $
  "termWithTypes" <~ (Core.termTypeApplication $ Core.typeApplicationTerm
    (Core.termTypeApplication $ Core.typeApplicationTerm (var "pairTerm") (var "tyFst"))
    (var "tySnd")) $
  right (yieldWithConstraints
    @@ var "fcx2"
    @@ var "termWithTypes"
    @@ (Core.typePair $ Core.pairType (var "tyFst") (var "tySnd"))
    @@ var "isubst"
    @@ var "pairElemConstraints")

inferTypeOfProjection :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> Projection -> Prelude.Either Error InferenceResult)
inferTypeOfProjection = define "inferTypeOfProjection" $
  doc "Infer the type of a record projection (Either version). Paper: inference.tex, rule Proj." $
  "fcx" ~> "cx" ~> "schema" ~> "proj" ~>
  "tname" <~ Core.projectionTypeName (var "proj") $
  "fname" <~ Core.projectionFieldName (var "proj") $
  "stRp" <<~ Resolution.requireSchemaType @@ var "fcx" @@ (Graph.graphSchemaTypes $ var "cx") @@ var "tname" $
  "schemaType" <~ Pairs.first (var "stRp") $
  "fcx2" <~ Pairs.second (var "stRp") $
  "svars" <~ Core.typeSchemeVariables (var "schemaType") $
  "stype" <~ Core.typeSchemeBody (var "schemaType") $
  "sfields" <<~ ExtractCore.recordType @@ var "tname" @@ var "stype" $
  "ftyp" <<~ Resolution.findFieldType @@ var "fcx2" @@ var "fname" @@ var "sfields" $
  right (yield
    @@ var "fcx2"
    @@ (buildTypeApplicationTerm @@ var "svars"
      @@ (Core.termProject $ Core.projection (var "tname") (var "fname")))
    @@ (Core.typeFunction $ Core.functionType
      (Resolution.nominalApplication @@ var "tname" @@ Lists.map (reify Core.typeVariable) (var "svars"))
      (var "ftyp"))
    @@ Substitution.idTypeSubst)

inferTypeOfRecord :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> Record -> Prelude.Either Error InferenceResult)
inferTypeOfRecord = define "inferTypeOfRecord" $
  doc "Infer the type of a record (Either version). Paper: inference.tex, rule Rec." $
  "fcx" ~> "cx" ~> "schema" ~> "record" ~>
  "tname" <~ Core.recordTypeName (var "record") $
  "fields" <~ Core.recordFields (var "record") $
  "fnames" <~ Lists.map (reify Core.fieldName) (var "fields") $
  "stRp" <<~ Resolution.requireSchemaType @@ var "fcx" @@ (Graph.graphSchemaTypes $ var "cx") @@ var "tname" $
  "schemaType" <~ Pairs.first (var "stRp") $
  "fcx2" <~ Pairs.second (var "stRp") $
  "rp" <<~ inferMany @@ var "fcx2" @@ var "cx" @@ var "schema" @@ Lists.map
    ("f" ~> pair
      (Core.fieldTerm $ var "f")
      (Strings.concat2 (string "field ") (Core.unName $ Core.fieldName $ var "f")))
    (var "fields") $
  "results" <~ Pairs.first (var "rp") $
  "fcx3" <~ Pairs.second (var "rp") $
  "svars" <~ Core.typeSchemeVariables (var "schemaType") $
  "stype" <~ Core.typeSchemeBody (var "schemaType") $
  "iterms" <~ Pairs.first (var "results") $
  "itypes" <~ Pairs.first (Pairs.second $ var "results") $
  "isubst" <~ Pairs.first (Pairs.second $ Pairs.second $ var "results") $
  "recElemConstraints" <~ Pairs.second (Pairs.second $ Pairs.second $ var "results") $
  "ityp" <~ Core.typeRecord (
      Lists.zipWith ("n" ~> "t" ~> Core.fieldType (var "n") (var "t")) (var "fnames") (var "itypes")) $
  "mcResult" <<~ mapConstraints @@ var "fcx3" @@ var "cx" @@ var "schema" @@
    ("subst" ~> yieldWithConstraints
      @@ var "fcx3"
      @@ (buildTypeApplicationTerm @@ var "svars" @@
        (Core.termRecord $ Core.record (var "tname") $ Lists.zipWith
          ("n" ~> "t" ~> Core.field (var "n") (var "t"))
          (var "fnames")
          (var "iterms")))
      @@ (Resolution.nominalApplication @@ var "tname" @@ Lists.map (reify Core.typeVariable) (var "svars"))
      @@ (Substitution.composeTypeSubst @@ var "isubst" @@ var "subst")
      @@ (Substitution.substInClassConstraints @@ var "schema" @@ var "subst" @@ var "recElemConstraints")) @@
    list [Typing.typeConstraint (var "stype") (var "ityp") (string "schema type of record")] $
  right (var "mcResult")

inferTypeOfSet :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> S.Set Term -> Prelude.Either Error InferenceResult)
inferTypeOfSet = define "inferTypeOfSet" $
  doc "Infer the type of a set (Either version). Paper: inference.tex, rules Set_0 and Set_+." $
  "fcx" ~> "cx" ~> "schema" ~>
  "s" ~>
  inferTypeOfCollection
    @@ var "fcx"
    @@ var "cx"
    @@ var "schema"
    @@ (reify Core.typeSet)
    @@ ("terms" ~> Core.termSet $ Sets.fromList $ var "terms")
    @@ (string "set element")
    @@ (Sets.singleton $ Core.name (string "ordering"))
    @@ (Sets.toList $ var "s")

inferTypeOfTerm :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> Term -> String -> Prelude.Either Error InferenceResult)
inferTypeOfTerm = define "inferTypeOfTerm" $
  doc "Infer the type of a given term (Either version)" $
  "fcx" ~> "cx" ~> "schema" ~> "term" ~> "desc" ~>
  "fcx2" <~ (var "fcx") $
  match _Term (var "term") Nothing [
    _Term_annotated>>: "a" ~> inferTypeOfAnnotatedTerm @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "a",
    _Term_application>>: "a" ~> inferTypeOfApplication @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "a",
    _Term_cases>>: "c" ~> inferTypeOfCaseStatement @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "c",
    _Term_either>>: "e" ~> inferTypeOfEither @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "e",
    _Term_lambda>>: "l" ~> inferTypeOfLambda @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "l",
    _Term_let>>: "l" ~> inferTypeOfLet @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "l",
    _Term_list>>: "els" ~> inferTypeOfList @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "els",
    _Term_literal>>: "l" ~> right (inferTypeOfLiteral @@ var "fcx2" @@ var "l"),
    _Term_map>>: "m" ~> inferTypeOfMap @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "m",
    _Term_optional>>: "m" ~> inferTypeOfOptional @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "m",
    _Term_pair>>: "p" ~> inferTypeOfPair @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "p",
    _Term_project>>: "p" ~> inferTypeOfProjection @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "p",
    _Term_record>>: "r" ~> inferTypeOfRecord @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "r",
    _Term_set>>: "s" ~> inferTypeOfSet @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "s",
    _Term_typeApplication>>: "tt" ~> inferTypeOfTypeApplication @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "tt",
    _Term_typeLambda>>: "ta" ~> inferTypeOfTypeLambda @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "ta",
    _Term_inject>>: "i" ~> inferTypeOfInjection @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "i",
    _Term_unit>>: constant $ right (inferTypeOfUnit @@ var "fcx2"),
    _Term_unwrap>>: "tname" ~> inferTypeOfUnwrap @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "tname",
    _Term_variable>>: "name" ~> inferTypeOfVariable @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "name",
    _Term_wrap>>: "w" ~> inferTypeOfWrappedTerm @@ var "fcx2" @@ var "cx" @@ var "schema" @@ var "w"]

inferTypeOfTypeApplication :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> TypeApplicationTerm -> Prelude.Either Error InferenceResult)
inferTypeOfTypeApplication = define "inferTypeOfTypeApplication" $
  doc "Infer the type of a type application (Either version). Paper: inference.tex, type application terms in the elaborated Term grammar." $
  "fcx" ~> "cx" ~> "schema" ~> "tt" ~>
  -- Descend into the applied term with typeApplicationBody step on the trace
  "fcxBody" <~ Names.pushSubtermStep @@ Paths.subtermStepTypeApplicationBody @@ var "fcx" $
  "result" <<~ inferTypeOfTerm @@ var "fcxBody" @@ var "cx" @@ var "schema" @@ (Core.typeApplicationTermBody $ var "tt") @@ (string "type application term") $
  -- Restore the trace to the pre-descent level
  "fcx2" <~ Names.restoreTrace @@ var "fcx" @@ Typing.inferenceResultContext (var "result") $
  right $ Typing.inferenceResult
    (Typing.inferenceResultTerm $ var "result")
    (Typing.inferenceResultType $ var "result")
    (Typing.inferenceResultSubst $ var "result")
    (Typing.inferenceResultClassConstraints $ var "result")
    (var "fcx2")

inferTypeOfTypeLambda :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> TypeLambda -> Prelude.Either Error InferenceResult)
inferTypeOfTypeLambda = define "inferTypeOfTypeLambda" $
  doc "Infer the type of a type abstraction (Either version). Paper: inference.tex, type abstraction terms in the elaborated Term grammar." $
  "fcx" ~> "cx" ~> "schema" ~> "ta" ~>
  -- Descend into the type-lambda body with typeLambdaBody step on the trace
  "fcxBody0" <~ Names.pushSubtermStep @@ Paths.subtermStepTypeLambdaBody @@ var "fcx" $
  -- The bound variable is rigid within the body: unification may not bind it to anything but itself.
  -- It is renamed to a fresh variable first, so that it cannot collide with the (flexible) fresh variables
  -- inference generates, which are numbered from the same counter.
  "vResult" <~ Names.freshName @@ var "fcxBody0" $
  "v" <~ Pairs.first (var "vResult") $
  "fcxBody" <~ Pairs.second (var "vResult") $
  "rename" <~ Substitution.singletonTypeSubst @@ (Core.typeLambdaParameter $ var "ta") @@ (Core.typeVariable $ var "v") $
  "ta2" <~ Core.typeLambda (var "v") (Substitution.substTypesInTerm @@ var "rename" @@ (Core.typeLambdaBody $ var "ta")) $
  "cxBody" <~ Scoping.extendGraphForTypeLambda @@ var "cx" @@ var "ta2" $
  "result" <<~ inferTypeOfTerm @@ var "fcxBody" @@ var "cxBody" @@ var "schema" @@ (Core.typeLambdaBody $ var "ta2") @@ (string "type abstraction") $
  -- Restore the trace to the pre-descent level
  "fcx2" <~ Names.restoreTrace @@ var "fcx" @@ Typing.inferenceResultContext (var "result") $
  right $ Typing.inferenceResult
    (Typing.inferenceResultTerm $ var "result")
    (Typing.inferenceResultType $ var "result")
    (Typing.inferenceResultSubst $ var "result")
    (Typing.inferenceResultClassConstraints $ var "result")
    (var "fcx2")

inferTypeOfUnit :: TypedTermDefinition (InferenceContext -> InferenceResult)
inferTypeOfUnit = define "inferTypeOfUnit" $
  doc "The trivial inference rule for the unit term. Paper: inference.tex, rule Unit." $
  "fcx" ~>
  Typing.inferenceResult
    (Core.termUnit)
    (Core.typeUnit)
    (asTerm Substitution.idTypeSubst)
    Maps.empty
    (var "fcx")

inferTypeOfUnwrap :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> Name -> Prelude.Either Error InferenceResult)
inferTypeOfUnwrap = define "inferTypeOfUnwrap" $
  doc "Infer the type of an unwrap operation (Either version). Paper: inference.tex, rule Unwr." $
  "fcx" ~> "cx" ~> "schema" ~> "tname" ~>
  "stRp" <<~ Resolution.requireSchemaType @@ var "fcx" @@ (Graph.graphSchemaTypes $ var "cx") @@ var "tname" $
  "schemaType" <~ Pairs.first (var "stRp") $
  "fcx2" <~ Pairs.second (var "stRp") $
  "svars" <~ Core.typeSchemeVariables (var "schemaType") $
  "stype" <~ Core.typeSchemeBody (var "schemaType") $
  "wtyp" <<~ ExtractCore.wrappedType @@ var "tname" @@ var "stype" $
  right (yield
    @@ var "fcx2"
    @@ (buildTypeApplicationTerm @@ var "svars"
      @@ (Core.termUnwrap $ var "tname"))
    @@ (Core.typeFunction $ Core.functionType
      (Resolution.nominalApplication @@ var "tname" @@ Lists.map (reify Core.typeVariable) (var "svars"))
      (var "wtyp"))
    @@ Substitution.idTypeSubst)

inferTypeOfVariable :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> Name -> Prelude.Either Error InferenceResult)
inferTypeOfVariable = define "inferTypeOfVariable" $
  doc "Infer the type of a variable (Either version). Paper: inference.tex, rule Var (elaboration form), with rule Prim as the primitive-namespace fallback." $
  "fcx" ~> "cx" ~> "schema" ~> "name" ~>
  Optionals.match
    (Maps.lookup (var "name") (Graph.graphBoundTypes $ var "cx"))
    -- Not found in graphBoundTypes: fall through to graphPrimitives
    (Optionals.match (Optionals.map ("_p" ~> Scoping.termSignatureToTypeScheme @@ (Packaging.primitiveDefinitionSignature $ Graph.primitiveDefinition (var "_p"))) $ Maps.lookup (var "name") (Graph.graphPrimitives $ var "cx")) (left (Error.errorResolution $ Error.resolutionErrorNoSuchBinding $ Error.noSuchBindingError (var "name"))) ("scheme" ~>
        "tsResult" <~ Resolution.instantiateTypeScheme @@ var "fcx" @@ var "scheme" $
        "ts" <~ Pairs.first (var "tsResult") $
        "fcx2" <~ Pairs.second (var "tsResult") $
        "constraints" <~ Core.typeSchemeConstraints (var "ts") $
        right (yieldCheckedWithConstraints
          @@ var "fcx2"
          @@ var "schema"
          @@ (buildTypeApplicationTerm
            @@ Core.typeSchemeVariables (var "ts")
            @@ Core.termVariable (var "name"))
          @@ Core.typeSchemeBody (var "ts")
          @@ Substitution.idTypeSubst
          @@ var "constraints")))
    -- Found in graphBoundTypes: use the type scheme directly
    ("scheme" ~>
      "tsResult" <~ Resolution.instantiateTypeScheme @@ var "fcx" @@ var "scheme" $
      "ts" <~ Pairs.first (var "tsResult") $
      "fcx2" <~ Pairs.second (var "tsResult") $
      "constraints" <~ Core.typeSchemeConstraints (var "ts") $
      right (Typing.inferenceResult
        (buildTypeApplicationTerm
          @@ Core.typeSchemeVariables (var "ts")
          @@ Core.termVariable (var "name"))
        (Core.typeSchemeBody $ var "ts")
        (asTerm Substitution.idTypeSubst)
        (var "constraints")
        (var "fcx2")))

inferTypeOfWrappedTerm :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> WrappedTerm -> Prelude.Either Error InferenceResult)
inferTypeOfWrappedTerm = define "inferTypeOfWrappedTerm" $
  doc "Infer the type of a wrapped term (Either version). Paper: inference.tex, rule Wrp." $
  "fcx" ~> "cx" ~> "schema" ~> "wt" ~>
  "tname" <~ Core.wrappedTermTypeName (var "wt") $
  "term" <~ Core.wrappedTermBody (var "wt") $
  "stRp" <<~ Resolution.requireSchemaType @@ var "fcx" @@ (Graph.graphSchemaTypes $ var "cx") @@ var "tname" $
  "schemaType" <~ Pairs.first (var "stRp") $
  "fcx2" <~ Pairs.second (var "stRp") $
  -- Descend into the wrapped body with wrapBody step on the trace
  "fcxBody" <~ Names.pushSubtermStep @@ Paths.subtermStepWrapBody @@ var "fcx2" $
  "result" <<~ inferTypeOfTerm @@ var "fcxBody" @@ var "cx" @@ var "schema" @@ var "term" @@ (string "wrapped term") $
  -- Restore the trace to the pre-descent level
  "fcx3" <~ Names.restoreTrace @@ var "fcx2" @@ Typing.inferenceResultContext (var "result") $
  "svars" <~ Core.typeSchemeVariables (var "schemaType") $
  "stype" <~ Core.typeSchemeBody (var "schemaType") $
  "iterm" <~ Typing.inferenceResultTerm (var "result") $
  "itype" <~ Typing.inferenceResultType (var "result") $
  "isubst" <~ Typing.inferenceResultSubst (var "result") $
  "ityp" <~ Core.typeWrap (var "itype") $
  "mcResult" <<~ mapConstraints @@ var "fcx3" @@ var "cx" @@ var "schema"
    @@ ("subst" ~> yield
      @@ var "fcx3"
      @@ (buildTypeApplicationTerm @@ var "svars" @@ (Core.termWrap $ Core.wrappedTerm (var "tname") (var "iterm")))
      @@ (Resolution.nominalApplication @@ var "tname" @@ Lists.map (reify Core.typeVariable) (var "svars"))
      @@ (Substitution.composeTypeSubst @@ var "isubst" @@ var "subst"))
    @@ list [Typing.typeConstraint (var "stype") (var "ityp") (string "schema type of wrapper")] $
  right (var "mcResult")

inferTypesOfTemporaryBindings :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> [Binding] -> Prelude.Either Error (([Term], ([Type], (TypeSubst, M.Map Name TypeVariableConstraints))), InferenceContext))
inferTypesOfTemporaryBindings = define "inferTypesOfTemporaryBindings" $
  doc "Infer types for temporary let bindings (Either version)" $
  "fcx" ~> "cx" ~> "schema" ~> "bins" ~>
  "emptyResult" <~ (right $ pair (pair (list ([] :: [TypedTerm Term])) (pair (list ([] :: [TypedTerm Type])) (pair (Substitution.idTypeSubst) (Maps.empty :: TypedTerm (M.Map Name TypeVariableConstraints))))) (var "fcx")) $
  Optionals.match (Lists.uncons (var "bins")) (var "emptyResult") ("binsUc" ~>
    "binding" <~ Pairs.first (var "binsUc") $
    "tl" <~ Pairs.second (var "binsUc") $
    "k" <~ Core.bindingName (var "binding") $
    "v" <~ Core.bindingTerm (var "binding") $
    -- Descend into this binding with letBinding step (carrying the binding name) on the trace
    "fcxBind" <~ Names.pushSubtermStep @@ (Paths.subtermStepLetBinding (var "k")) @@ var "fcx" $
    "result1" <<~ inferTypeOfTerm @@ var "fcxBind" @@ var "cx" @@ var "schema" @@ var "v" @@
      (Strings.concat $ list [
        (string "temporary let binding '"),
        Core.unName $ var "k",
        (string "'")]) $
    -- Restore the trace to the pre-descent level so sibling bindings don't inherit this path
    "fcx2" <~ Names.restoreTrace @@ var "fcx" @@ Typing.inferenceResultContext (var "result1") $
    "j" <~ Typing.inferenceResultTerm (var "result1") $
    "u_prime" <~ Typing.inferenceResultType (var "result1") $
    "u" <~ Typing.inferenceResultSubst (var "result1") $
    "c1Inferred" <~ Typing.inferenceResultClassConstraints (var "result1") $

    -- Extract constraints from the original binding's TypeScheme
    "originalBindingConstraints" <<~ Optionals.match (Core.bindingTypeScheme $ var "binding") (right (Maps.empty :: TypedTerm (M.Map Name TypeVariableConstraints))) ("ts" ~>
        "tsResult" <~ Resolution.instantiateTypeScheme @@ var "fcx2" @@ var "ts" $
        "instantiatedTs" <~ Pairs.first (var "tsResult") $
        "freshConstraints" <~ Core.typeSchemeConstraints (var "instantiatedTs") $
        -- Unify the instantiated type with the inferred type to map fresh variables
        "unifySubst" <<~ Eithers.bimap
          ("_e" ~> wrapUnifError (var "fcx2") (var "_e"))
          ("_a" ~> var "_a")
          (Unification.unifyTypeConstraintsRigid
            @@ var "fcx2"
            @@ (Graph.graphSchemaTypes $ var "cx")
            @@ (Graph.graphTypeVariables $ var "cx")
            @@ list [Typing.typeConstraint (Core.typeSchemeBody $ var "instantiatedTs") (var "u_prime") (string "original binding type")]) $
        right (Substitution.substInClassConstraints @@ var "schema" @@ var "unifySubst" @@ var "freshConstraints")) $

    "c1" <~ mergeClassConstraints @@ var "c1Inferred" @@ var "originalBindingConstraints" $

    "rp2" <<~ inferTypesOfTemporaryBindings @@ var "fcx2" @@
      (Substitution.substInContext @@ var "u" @@ var "cx") @@
      var "schema" @@
      var "tl" $
    "result2" <~ Pairs.first (var "rp2") $
    "fcx3" <~ Pairs.second (var "rp2") $
    "h" <~ Pairs.first (var "result2") $
    "r_prime" <~ Pairs.first (Pairs.second $ var "result2") $
    "restPair" <~ Pairs.second (Pairs.second $ var "result2") $
    "r" <~ Pairs.first (var "restPair") $
    "c2" <~ Pairs.second (var "restPair") $
    "c1Subst" <~ Substitution.substInClassConstraints @@ var "schema" @@ var "r" @@ var "c1" $
    "mergedConstraints" <~ mergeClassConstraints @@ var "c1Subst" @@ var "c2" $
    right $ pair (pair
      (Lists.cons (Substitution.substTypesInTerm @@ var "r" @@ var "j") (var "h"))
      (pair
        (Lists.cons (Substitution.substInType @@ var "r" @@ var "u_prime") (var "r_prime"))
        (pair (Substitution.composeTypeSubst @@ var "u" @@ var "r") (var "mergedConstraints")))) (var "fcx3"))

isUnbound :: TypedTermDefinition (Graph -> Name -> Bool)
isUnbound = define "isUnbound" $
  doc "Check if a variable is unbound in context" $
  "cx" ~> "v" ~>
  Logic.and
    (Logic.not $ Sets.member (var "v") $ freeVariablesInContext @@ var "cx")
    (Logic.not $ Maps.member (var "v") $ Graph.graphSchemaTypes $ var "cx")

mapConstraints :: TypedTermDefinition (InferenceContext -> Graph -> M.Map Name TypeScheme -> (TypeSubst -> a) -> [TypeConstraint] -> Either Error a)
mapConstraints = define "mapConstraints" $
  doc "Map over type constraints after unification" $
  "flowCx" ~> "cx" ~> "schema" ~> "f" ~> "constraints" ~>
  "s" <<~ Eithers.bimap
    ("_e" ~> wrapUnifError (var "flowCx") (var "_e"))
    ("_a" ~> var "_a")
    (Unification.unifyTypeConstraintsRigid @@ var "flowCx" @@ (Graph.graphSchemaTypes $ var "cx") @@ (Graph.graphTypeVariables $ var "cx") @@ var "constraints") $
  Eithers.bind (Checking.checkTypeSubst @@ var "flowCx" @@ var "cx" @@ var "s") (
    "_" ~> right (var "f" @@ var "s"))

mergeClassConstraints :: TypedTermDefinition (M.Map Name TypeVariableConstraints -> M.Map Name TypeVariableConstraints -> M.Map Name TypeVariableConstraints)
mergeClassConstraints = define "mergeClassConstraints" $
  doc "Merge two maps of class constraints. When both maps have constraints for the same variable, union the class sets." $
  "m1" ~> "m2" ~>
  Lists.foldl
    ("acc" ~> "pair" ~>
      "k" <~ Pairs.first (var "pair") $
      "v" <~ Pairs.second (var "pair") $
      Optionals.match (Maps.lookup (var "k" :: TypedTerm Name) (var "acc")) (Maps.insert (var "k") (var "v") (var "acc" :: TypedTerm (M.Map Name TypeVariableConstraints))) ("existing" ~>
          "merged" <~ Core.typeVariableConstraints (Sets.union (Core.typeVariableConstraintsClasses $ var "existing") (Core.typeVariableConstraintsClasses $ var "v")) $
          Maps.insert (var "k") (var "merged") (var "acc" :: TypedTerm (M.Map Name TypeVariableConstraints))))
    (var "m1")
    (Maps.toList $ (var "m2" :: TypedTerm (M.Map Name TypeVariableConstraints)))

showInferenceResult :: TypedTermDefinition (InferenceResult -> String)
showInferenceResult = define "showInferenceResult" $
  doc "Print an inference result for debugging" $
  "result" ~>
  "term" <~ Typing.inferenceResultTerm (var "result") $
  "typ" <~ Typing.inferenceResultType (var "result") $
  "subst" <~ Typing.inferenceResultSubst (var "result") $
  Strings.concat $ list [
    (string "{term="),
    PrintCore.term @@ var "term",
    (string ", type="),
    PrintCore.type_ @@ var "typ",
    (string ", subst="),
    PrintTyping.typeSubst @@ var "subst",
    (string "}")]

yield :: TypedTermDefinition (InferenceContext -> Term -> Type -> TypeSubst -> InferenceResult)
yield = define "yield" $
  doc "Create an inference result with no class constraints" $
  "fcx" ~> "term" ~> "typ" ~> "subst" ~>
  Typing.inferenceResult
    (Substitution.substTypesInTerm @@ var "subst" @@ var "term")
    (Substitution.substInType @@ var "subst" @@ var "typ")
    (var "subst")
    Maps.empty
    (var "fcx")

-- "Checked" here refers to the type substitution having been applied, not to class-constraint
-- discharge -- that happens once, centrally, in dischargeClassConstraints at the two top-level
-- inference entry points (not per yield site; most inference sub-rules don't call these yield
-- helpers at all, so a per-site check here would not be complete).
yieldChecked :: TypedTermDefinition (InferenceContext -> Term -> Type -> TypeSubst -> InferenceResult)
yieldChecked = define "yieldChecked" $
  doc "Create a checked inference result" $
  "fcx" ~> "term" ~> "typ" ~> "subst" ~>
  "iterm" <~ Substitution.substTypesInTerm @@ var "subst" @@ var "term" $
  "itype" <~ Substitution.substInType @@ var "subst" @@ var "typ" $
  Typing.inferenceResult (var "iterm") (var "itype") (var "subst") Maps.empty (var "fcx")

yieldCheckedWithConstraints :: TypedTermDefinition (InferenceContext -> M.Map Name TypeScheme -> Term -> Type -> TypeSubst -> M.Map Name TypeVariableConstraints -> InferenceResult)
yieldCheckedWithConstraints = define "yieldCheckedWithConstraints" $
  doc "Create a checked inference result with class constraints" $
  "fcx" ~> "schema" ~> "term" ~> "typ" ~> "subst" ~> "constraints" ~>
  "iterm" <~ Substitution.substTypesInTerm @@ var "subst" @@ var "term" $
  "itype" <~ Substitution.substInType @@ var "subst" @@ var "typ" $
  -- Apply the substitution to constraint keys as well, so they track the final variable names
  "iconstraints" <~ Substitution.substInClassConstraints @@ var "schema" @@ var "subst" @@ var "constraints" $
  Typing.inferenceResult (var "iterm") (var "itype") (var "subst") (var "iconstraints") (var "fcx")

-- ============================================================================
-- Inference functions: Either Error InferenceResult
-- All take "fcx" (InferenceContext for errors/tracing) and "cx" (Graph for type context)
-- and return InferenceResult (which contains the updated InferenceContext).
-- ============================================================================

yieldWithConstraints :: TypedTermDefinition (InferenceContext -> Term -> Type -> TypeSubst -> M.Map Name TypeVariableConstraints -> InferenceResult)
yieldWithConstraints = define "yieldWithConstraints" $
  doc "Create an inference result with class constraints" $
  "fcx" ~> "term" ~> "typ" ~> "subst" ~> "constraints" ~>
  Typing.inferenceResult
    (Substitution.substTypesInTerm @@ var "subst" @@ var "term")
    (Substitution.substInType @@ var "subst" @@ var "typ")
    (var "subst")
    (var "constraints")
    (var "fcx")
