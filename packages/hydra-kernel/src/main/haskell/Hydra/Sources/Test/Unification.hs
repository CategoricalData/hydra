{-# LANGUAGE FlexibleContexts #-}

-- | Test cases for type unification operations
module Hydra.Sources.Test.Unification where

-- Standard imports for tests
import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                 as Testing
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms                   as Terms hiding ((@@))
import Hydra.Sources.Kernel.Types.All
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core          as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Phantoms      as Phantoms
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                ((@@))
import qualified Hydra.Core.Dsl.Lib.Pairs     as Pairs
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types         as T
import qualified Hydra.Core.Dsl.Typing             as Typing
import qualified Hydra.Core.Dsl.Lib.Eithers   as Eithers
import qualified Hydra.Core.Dsl.Lib.Lists     as Lists
import qualified Hydra.Core.Dsl.Lib.Literals  as Literals
import qualified Hydra.Core.Dsl.Lib.Maps      as Maps
import qualified Hydra.Core.Dsl.Lib.Sets      as Sets
import qualified Hydra.Core.Dsl.Lib.Strings   as Strings
import qualified Hydra.Sources.Test.TestGraph as TestGraph
import qualified Hydra.Sources.Test.TestTerms as TestTerms
import qualified Hydra.Sources.Test.TestTypes as TestTypes
import qualified Hydra.Sources.Kernel.Terms.Lexical as Lexical
import qualified Hydra.Sources.Kernel.Terms.Print.Core as PrintCore
import qualified Data.List                    as L
import qualified Data.Map                     as M

import Hydra.Core.Testing
import qualified Hydra.Sources.Kernel.Terms.Inference as InferenceModule
import qualified Hydra.Sources.Kernel.Terms.Unification as UnificationModule


ns :: ModuleName
ns = ModuleName "hydra.core.test.unification"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> ([InferenceModule.ns, UnificationModule.ns, Lexical.ns, PrintCore.ns] ++ kernelTypesModuleNames),
            moduleMetadata = descriptionMetadata ((Just "Test cases for type and term unification operations"))}
  where
    definitions = [Phantoms.toDefinition allTests]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

-- Helper to build names
nm :: String -> TypedTerm Name
nm s = Core.name $ Phantoms.string s

-- Local alias for polymorphic application

allTests :: TypedTermDefinition TestGroup
allTests = define "allTests" $
    Phantoms.doc "Test cases for type and term unification operations" $
    supergroup "unification" [
      variableOccursInTypeTests,
      unifyTypesTests,
      unifyTypesRigidTests,
      expandTransparentAliasesInTypeTests,
      joinTypesTests,
      unifyTermsTests]

-- | Build schema types map from a list of names.
-- Each name gets TypeScheme [] (TypeVariable name) mempty -- a transparent (self-referential)
-- alias, standing in for a nominal type like Vertex whose body is a plain structural type.
buildSchemaMap :: TypedTerm [Name] -> TypedTerm (M.Map Name TypeScheme)
buildSchemaMap names = Maps.fromList (Lists.map
  (Phantoms.lambda "n" $ Phantoms.pair (Phantoms.var "n") (T.mono (Core.typeVariable (Phantoms.var "n"))))
  names)

-- | Build schema types map from a list of names, each carrying an OPAQUE (empty record-bodied)
-- TypeScheme -- standing in for a genuine nominal type like FilePath, which must never be bound
-- as if it were a free variable.
buildOpaqueSchemaMap :: TypedTerm [Name] -> TypedTerm (M.Map Name TypeScheme)
buildOpaqueSchemaMap names = Maps.fromList (Lists.map
  (Phantoms.lambda "n" $ Phantoms.pair (Phantoms.var "n") (T.mono (T.record (Phantoms.var "n") [])))
  names)

-- | Build a schema types map with a single name carrying a genuinely TRANSPARENT (concrete,
-- non-self-referential) body, standing in for a real kernel alias like
-- 'hydra.core.topology.Vertex = int32'. Unlike buildSchemaMap's self-referential placeholder
-- (whose body is TypeVariable name, fine for identity/free-var-binding cases but not usable to
-- test genuine expand-then-unify against a concrete body), this lets a test assert what
-- unification against the alias's *actual* structural body produces.
buildTransparentSchemaMap :: TypedTerm Name -> TypedTerm Type -> TypedTerm (M.Map Name TypeScheme)
buildTransparentSchemaMap name body = Maps.fromList (Phantoms.list [Phantoms.pair name (T.mono body)])

-- Helper to create type constraints
constraint :: TypedTerm Type -> TypedTerm Type -> TypedTerm TypeConstraint
constraint left right = Phantoms.record _TypeConstraint [
  Phantoms.field _TypeConstraint_left left,
  Phantoms.field _TypeConstraint_right right,
  Phantoms.field _TypeConstraint_comment (Phantoms.string "join types; test")]

-- Helper: empty substitution (success with no bindings)
emptySubst :: [(TypedTerm Name, TypedTerm Type)]
emptySubst = []

-- | Universal joinTypes test case (expecting success)
joinTypesCase :: String -> TypedTerm Type -> TypedTerm Type -> TypedTerm [TypeConstraint] -> TypedTerm TestCaseWithMetadata
joinTypesCase cname left right constraints = universalCase cname
  (Eithers.either
    (Phantoms.lambda "_" $ Phantoms.string "failure")
    (Phantoms.lambda "cs" $ showConstraints (Phantoms.var "cs"))
    (UnificationModule.joinTypes @@ Lexical.emptyInferenceContext @@ left @@ right @@ Phantoms.string "test"))
  (showConstraints constraints)

-- | Universal joinTypes test case (expecting failure)
joinTypesFailCase :: String -> TypedTerm Type -> TypedTerm Type -> TypedTerm TestCaseWithMetadata
joinTypesFailCase cname left right = universalCase cname
  (Eithers.either
    (Phantoms.lambda "_" $ Phantoms.string "failure")
    (Phantoms.lambda "cs" $ showConstraints (Phantoms.var "cs"))
    (UnificationModule.joinTypes @@ Lexical.emptyInferenceContext @@ left @@ right @@ Phantoms.string "test"))
  (Phantoms.string "failure")

-- ============================================================
-- expandTransparentAliasesInType tests (#901, #875)
-- ============================================================

-- | Universal expandTransparentAliasesInType test case over a schema of (name, body) pairs
expandAliasesCase :: String -> [(String, TypedTerm Type)] -> TypedTerm Type -> TypedTerm Type -> TypedTerm TestCaseWithMetadata
expandAliasesCase cname schemaPairs typ expected = universalCase cname
  (PrintCore.type_ @@ (InferenceModule.expandTransparentAliasesInType @@ schemaMap @@ typ))
  (PrintCore.type_ @@ expected)
  where
    schemaMap = Maps.fromList (Phantoms.list [Phantoms.pair (nm n) (T.mono b) | (n, b) <- schemaPairs])

expandTransparentAliasesInTypeTests :: TypedTerm TestGroup
expandTransparentAliasesInTypeTests = subgroup "expandTransparentAliasesInType" [
  -- A bare alias (type Seq = list<int32>) is replaced by its body
  expandAliasesCase "expand a bare alias"
    [("Seq", T.list T.int32)]
    (T.var "Seq")
    (T.list T.int32),

  expandAliasesCase "expand an alias nested in a list"
    [("Seq", T.list T.int32)]
    (T.list (T.var "Seq"))
    (T.list (T.list T.int32)),

  expandAliasesCase "expand an alias of an alias"
    [("Seq", T.list T.int32), ("Seqs", T.list (T.var "Seq"))]
    (T.var "Seqs")
    (T.list (T.list T.int32)),

  -- An alias of a bare primitive type (type Degrees = int32) expands too
  expandAliasesCase "expand an alias of a primitive type"
    [("Degrees", T.int32)]
    (T.function (T.var "Degrees") (T.var "Degrees"))
    (T.function T.int32 T.int32),

  -- Nominal types keep their names: a record, a union and a wrapper are never expanded
  expandAliasesCase "keep a record type name"
    [("Person", T.record (nm "Person") [(nm "firstName", T.string)])]
    (T.var "Person")
    (T.var "Person"),

  expandAliasesCase "keep a union type name"
    [("Shape", T.union (nm "Shape") [(nm "circle", T.int32)])]
    (T.list (T.var "Shape"))
    (T.list (T.var "Shape")),

  expandAliasesCase "keep a wrapper type name"
    [("Degrees", T.wrap (nm "Degrees") T.int32)]
    (T.function (T.var "Degrees") (T.var "Degrees"))
    (T.function (T.var "Degrees") (T.var "Degrees")),

  -- An alias whose body mentions a nominal type expands, and the nominal type inside keeps its name
  expandAliasesCase "expand an alias of a list of records, keeping the record name"
    [("People", T.list (T.var "Person")),
     ("Person", T.record (nm "Person") [(nm "firstName", T.string)])]
    (T.var "People")
    (T.list (T.var "Person")),

  -- A name that is not in the schema is a type variable and is left alone
  expandAliasesCase "keep a type variable"
    [("Seq", T.list T.int32)]
    (T.list (T.var "a"))
    (T.list (T.var "a"))]

-- ============================================================
-- variableOccursInType tests
-- ============================================================

joinTypesTests :: TypedTerm TestGroup
joinTypesTests = subgroup "joinTypes" [
  -- Identical primitive types produce no constraints
  joinTypesCase "join identical int32"
    T.int32
    T.int32
    noConstraints,

  joinTypesCase "join identical string"
    T.string
    T.string
    noConstraints,

  -- Note: joinTypes doesn't handle type variables directly - those are handled by unifyTypeConstraints.
  -- Testing variable joining with joinTypes would fail because it's not the right level of abstraction.

  -- List types produce constraint on element types
  joinTypesCase "join list types"
    (T.list (T.var "a"))
    (T.list T.int32)
    (Phantoms.list [constraint (T.var "a") T.int32]),

  -- Function types produce constraints on domain and codomain
  joinTypesCase "join function types"
    (T.function (T.var "a") (T.var "b"))
    (T.function T.int32 T.string)
    (Phantoms.list [constraint (T.var "a") T.int32, constraint (T.var "b") T.string]),

  -- Optional types
  joinTypesCase "join optional types"
    (T.optional (T.var "a"))
    (T.optional T.int32)
    (Phantoms.list [constraint (T.var "a") T.int32]),

  -- Pair types
  joinTypesCase "join pair types"
    (T.pair (T.var "a") (T.var "b"))
    (T.pair T.int32 T.string)
    (Phantoms.list [constraint (T.var "a") T.int32, constraint (T.var "b") T.string]),

  -- Either types
  joinTypesCase "join either types"
    (T.either_ (T.var "a") (T.var "b"))
    (T.either_ T.int32 T.string)
    (Phantoms.list [constraint (T.var "a") T.int32, constraint (T.var "b") T.string]),

  -- Map types
  joinTypesCase "join map types"
    (T.map (T.var "k") (T.var "v"))
    (T.map T.string T.int32)
    (Phantoms.list [constraint (T.var "k") T.string, constraint (T.var "v") T.int32]),

  -- Set types
  joinTypesCase "join set types"
    (T.set (T.var "a"))
    (T.set T.int32)
    (Phantoms.list [constraint (T.var "a") T.int32]),

  -- Unit types
  joinTypesCase "join unit types"
    T.unit
    T.unit
    noConstraints,

  -- Failure cases
  joinTypesFailCase "fail to join int32 with string"
    T.int32
    T.string,

  joinTypesFailCase "fail to join list with function"
    (T.list T.int32)
    (T.function T.int32 T.int32),

  joinTypesFailCase "fail to join pair with either"
    (T.pair T.int32 T.string)
    (T.either_ T.int32 T.string)]

-- ============================================================
-- All tests
-- ============================================================

-- Helper for empty constraint list
noConstraints :: TypedTerm [TypeConstraint]
noConstraints = Phantoms.list ([] :: [TypedTerm TypeConstraint])

-- Helper: empty schema types list
noSchema :: TypedTerm [Name]
noSchema = Phantoms.list ([] :: [TypedTerm Name])

-- Helper: schema types list from plain names
schema :: [String] -> TypedTerm [Name]
schema names = Phantoms.list (nm <$> names)

-- | Show a list of TypeConstraints as "[(left ~ right), ...]"
showConstraints :: TypedTerm [TypeConstraint] -> TypedTerm String
showConstraints cs = Strings.concat (Phantoms.list [
  Phantoms.string "[",
  Strings.join (Phantoms.string ", ")
    (Lists.map (Phantoms.lambda "c" $ Strings.concat (Phantoms.list [
      Phantoms.string "(",
      PrintCore.type_ @@ Typing.typeConstraintLeft (Phantoms.var "c"),
      Phantoms.string " ~ ",
      PrintCore.type_ @@ Typing.typeConstraintRight (Phantoms.var "c"),
      Phantoms.string ")"]))
      cs),
  Phantoms.string "]"])

-- | Show a TypeSubst as a sorted string like "{a: int32, b: string}"
showTypeSubst :: TypedTerm TypeSubst -> TypedTerm String
showTypeSubst ts = Strings.concat (Phantoms.list [
  Phantoms.string "{",
  Strings.join (Phantoms.string ", ")
    (Lists.map (Phantoms.lambda "p" $ Strings.concat (Phantoms.list [
      Core.unName (Pairs.first (Phantoms.var "p")),
      Phantoms.string ": ",
      PrintCore.type_ @@ Pairs.second (Phantoms.var "p")]))
      (Maps.toList (Typing.unTypeSubst ts))),
  Phantoms.string "}"])

-- | Show a TermSubst as a sorted string like "{a: 1:int32, b: \"x\"}"
showTermSubst :: TypedTerm TermSubst -> TypedTerm String
showTermSubst ts = Strings.concat (Phantoms.list [
  Phantoms.string "{",
  Strings.join (Phantoms.string ", ")
    (Lists.map (Phantoms.lambda "p" $ Strings.concat (Phantoms.list [
      Core.unName (Pairs.first (Phantoms.var "p")),
      Phantoms.string ": ",
      PrintCore.term @@ Pairs.second (Phantoms.var "p")]))
      (Maps.toList (Typing.unTermSubst ts))),
  Phantoms.string "}"])

-- | Universal unifyTerms test case (expecting success); the first argument lists the nulls in scope
unifyTermsCase :: String -> [String] -> TypedTerm Term -> TypedTerm Term -> [(TypedTerm Name, TypedTerm Term)] -> TypedTerm TestCaseWithMetadata
unifyTermsCase cname nulls left right substPairs = universalCase cname
  (Eithers.either
    (Phantoms.lambda "_" $ Phantoms.string "failure")
    (Phantoms.lambda "ts" $ showTermSubst (Phantoms.var "ts"))
    (UnificationModule.unifyTerms @@ Sets.fromList (Phantoms.list (nm <$> nulls)) @@ left @@ right @@ Phantoms.string "test"))
  (showTermSubst (Phantoms.wrap _TermSubst (Phantoms.map (M.fromList substPairs))))

-- | Universal unifyTerms test case (expecting failure)
unifyTermsFailCase :: String -> [String] -> TypedTerm Term -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
unifyTermsFailCase cname nulls left right = universalCase cname
  (Eithers.either
    (Phantoms.lambda "_" $ Phantoms.string "failure")
    (Phantoms.lambda "ts" $ showTermSubst (Phantoms.var "ts"))
    (UnificationModule.unifyTerms @@ Sets.fromList (Phantoms.list (nm <$> nulls)) @@ left @@ right @@ Phantoms.string "test"))
  (Phantoms.string "failure")

unifyTermsTests :: TypedTerm TestGroup
unifyTermsTests = subgroup "unifyTerms" [
  -- Identical terms unify with the empty substitution
  unifyTermsCase "unify identical literals" []
    (Terms.int32 1) (Terms.int32 1) [],

  unifyTermsCase "unify identical references" []
    (Terms.var "r") (Terms.var "r") [],

  -- A null binds to a term, in either direction
  unifyTermsCase "unify null with literal" ["x"]
    (Terms.var "x") (Terms.string "a") [(nm "x", Terms.string "a")],

  unifyTermsCase "unify literal with null" ["x"]
    (Terms.string "a") (Terms.var "x") [(nm "x", Terms.string "a")],

  unifyTermsCase "unify two nulls" ["x", "y"]
    (Terms.var "x") (Terms.var "y") [(nm "x", Terms.var "y")],

  -- Structural unification binds nulls inside terms
  unifyTermsCase "unify lists elementwise" ["x", "y"]
    (Terms.list [Terms.var "x", Terms.var "y"]) (Terms.list [Terms.int32 1, Terms.int32 2])
    [(nm "x", Terms.int32 1), (nm "y", Terms.int32 2)],

  unifyTermsCase "unify pairs" ["x"]
    (Terms.pair (Terms.var "x") (Terms.int32 2)) (Terms.pair (Terms.int32 1) (Terms.int32 2))
    [(nm "x", Terms.int32 1)],

  unifyTermsCase "unify records fieldwise" ["x"]
    (Terms.record (nm "Person") [(nm "name", Terms.var "x")])
    (Terms.record (nm "Person") [(nm "name", Terms.string "Ford")])
    [(nm "x", Terms.string "Ford")],

  unifyTermsCase "unify optionals" ["x"]
    (Terms.optional (Phantoms.just (Terms.var "x"))) (Terms.optional (Phantoms.just (Terms.int32 1)))
    [(nm "x", Terms.int32 1)],

  -- A null shared across a term must bind consistently
  unifyTermsCase "unify shared null consistently" ["x"]
    (Terms.pair (Terms.var "x") (Terms.var "x")) (Terms.pair (Terms.int32 1) (Terms.int32 1))
    [(nm "x", Terms.int32 1)],

  unifyTermsFailCase "unify shared null with conflicting literals" ["x"]
    (Terms.pair (Terms.var "x") (Terms.var "x")) (Terms.pair (Terms.int32 1) (Terms.int32 2)),

  -- Only nulls bind; other variables are references
  unifyTermsFailCase "unify reference with literal" []
    (Terms.var "r") (Terms.string "a"),

  unifyTermsFailCase "unify two different references" []
    (Terms.var "r") (Terms.var "s"),

  -- Occurs check
  unifyTermsFailCase "unify null with a term containing it" ["x"]
    (Terms.var "x") (Terms.list [Terms.var "x"]),

  -- Structural mismatches fail
  unifyTermsFailCase "unify different literals" []
    (Terms.int32 1) (Terms.int32 2),

  unifyTermsFailCase "unify lists of different lengths" []
    (Terms.list [Terms.int32 1]) (Terms.list [Terms.int32 1, Terms.int32 2]),

  unifyTermsFailCase "unify records of different types" []
    (Terms.record (nm "Person") [(nm "name", Terms.string "a")])
    (Terms.record (nm "Place") [(nm "name", Terms.string "a")]),

  unifyTermsFailCase "unify optional with empty optional" ["x"]
    (Terms.optional (Phantoms.just (Terms.var "x"))) (Terms.optional Phantoms.nothing)]

-- | Universal unifyTypes test case (expecting success)
unifyTypesCase :: String -> TypedTerm [Name] -> TypedTerm Type -> TypedTerm Type -> [(TypedTerm Name, TypedTerm Type)] -> TypedTerm TestCaseWithMetadata
unifyTypesCase cname schemaTypes left right substPairs = universalCase cname
  (Eithers.either
    (Phantoms.lambda "_" $ Phantoms.string "failure")
    (Phantoms.lambda "ts" $ showTypeSubst (Phantoms.var "ts"))
    (UnificationModule.unifyTypes @@ Lexical.emptyInferenceContext @@ buildSchemaMap schemaTypes @@ left @@ right @@ Phantoms.string "test"))
  (showTypeSubst (Phantoms.wrap _TypeSubst (Phantoms.map (M.fromList substPairs))))

-- | Universal unifyTypes test case (expecting failure)
unifyTypesFailCase :: String -> TypedTerm [Name] -> TypedTerm Type -> TypedTerm Type -> String -> TypedTerm TestCaseWithMetadata
unifyTypesFailCase cname schemaTypes left right _errSubstring = universalCase cname
  (Eithers.either
    (Phantoms.lambda "_" $ Phantoms.string "failure")
    (Phantoms.lambda "ts" $ showTypeSubst (Phantoms.var "ts"))
    (UnificationModule.unifyTypes @@ Lexical.emptyInferenceContext @@ buildSchemaMap schemaTypes @@ left @@ right @@ Phantoms.string "test"))
  (Phantoms.string "failure")

-- | Universal unifyTypes test case with an OPAQUE schema (expecting failure) -- for cases that
-- specifically test the opaque-nominal-vs-concrete rejection, as opposed to the transparent-alias
-- pass-through that buildSchemaMap's self-referential placeholder would otherwise trigger.
unifyTypesOpaqueFailCase :: String -> TypedTerm [Name] -> TypedTerm Type -> TypedTerm Type -> String -> TypedTerm TestCaseWithMetadata
unifyTypesOpaqueFailCase cname schemaTypes left right _errSubstring = universalCase cname
  (Eithers.either
    (Phantoms.lambda "_" $ Phantoms.string "failure")
    (Phantoms.lambda "ts" $ showTypeSubst (Phantoms.var "ts"))
    (UnificationModule.unifyTypes @@ Lexical.emptyInferenceContext @@ buildOpaqueSchemaMap schemaTypes @@ left @@ right @@ Phantoms.string "test"))
  (Phantoms.string "failure")

-- | Universal unifyTypes test case with a single TRANSPARENT schema name carrying a genuine
-- (non-self-referential) concrete body -- for cases that test expand-then-unify against that
-- body, as opposed to the identity/free-var-binding cases that buildSchemaMap's self-referential
-- placeholder already covers.
unifyTransparentAliasCase :: String -> TypedTerm Name -> TypedTerm Type -> TypedTerm Type -> TypedTerm Type -> [(TypedTerm Name, TypedTerm Type)] -> TypedTerm TestCaseWithMetadata
unifyTransparentAliasCase cname aliasName aliasBody left right substPairs = universalCase cname
  (Eithers.either
    (Phantoms.lambda "_" $ Phantoms.string "failure")
    (Phantoms.lambda "ts" $ showTypeSubst (Phantoms.var "ts"))
    (UnificationModule.unifyTypes @@ Lexical.emptyInferenceContext @@ buildTransparentSchemaMap aliasName aliasBody @@ left @@ right @@ Phantoms.string "test"))
  (showTypeSubst (Phantoms.wrap _TypeSubst (Phantoms.map (M.fromList substPairs))))

-- | Universal unifyTypeConstraintsRigid test case: the given type variables are rigid (#924)
unifyTypesRigidCase :: String -> TypedTerm [Name] -> [String] -> TypedTerm Type -> TypedTerm Type -> Maybe [(TypedTerm Name, TypedTerm Type)] -> TypedTerm TestCaseWithMetadata
unifyTypesRigidCase cname schemaTypes rigid left right expected = universalCase cname
  (Eithers.either
    (Phantoms.lambda "_" $ Phantoms.string "failure")
    (Phantoms.lambda "ts" $ showTypeSubst (Phantoms.var "ts"))
    (UnificationModule.unifyTypeConstraintsRigid @@ Lexical.emptyInferenceContext @@ buildSchemaMap schemaTypes
      @@ Sets.fromList (Phantoms.list (nm <$> rigid))
      @@ Phantoms.list [Typing.typeConstraint left right (Phantoms.string "test")]))
  (case expected of
    Nothing -> Phantoms.string "failure"
    Just pairs -> showTypeSubst (Phantoms.wrap _TypeSubst (Phantoms.map (M.fromList pairs))))

unifyTypesRigidTests :: TypedTerm TestGroup
unifyTypesRigidTests = subgroup "unifyTypeConstraintsRigid" [
  unifyTypesRigidCase "rigid variable does not bind to a concrete type" noSchema ["t"]
    (T.var "t") T.int32 Nothing,
  unifyTypesRigidCase "rigid variable does not bind to a concrete type (flipped)" noSchema ["t"]
    T.int32 (T.var "t") Nothing,
  unifyTypesRigidCase "rigid variable unifies with itself" noSchema ["t"]
    (T.var "t") (T.var "t") (Just []),
  unifyTypesRigidCase "two distinct rigid variables do not unify" noSchema ["s", "t"]
    (T.var "s") (T.var "t") Nothing,
  unifyTypesRigidCase "flexible variable binds to rigid variable (rigid on the right)" noSchema ["t"]
    (T.var "a") (T.var "t") (Just [(nm "a", T.var "t")]),
  unifyTypesRigidCase "flexible variable binds to rigid variable (rigid on the left)" noSchema ["t"]
    (T.var "t") (T.var "a") (Just [(nm "a", T.var "t")]),
  unifyTypesRigidCase "rigid variable does not bind to a schema name (rigid on the left)" (schema ["Person"]) ["t"]
    (T.var "t") (T.var "Person") Nothing,
  unifyTypesRigidCase "rigid variable does not bind to a schema name (rigid on the right)" (schema ["Person"]) ["t"]
    (T.var "Person") (T.var "t") Nothing]

unifyTypesTests :: TypedTerm TestGroup
unifyTypesTests = subgroup "unifyTypes" [
  -- Identical types unify with empty substitution
  unifyTypesCase "unify identical int32 types"
    noSchema
    T.int32
    T.int32
    emptySubst,

  unifyTypesCase "unify identical string types"
    noSchema
    T.string
    T.string
    emptySubst,

  unifyTypesCase "unify identical variable types"
    noSchema
    (T.var "a")
    (T.var "a")
    emptySubst,

  -- Variable unifies with concrete type
  unifyTypesCase "unify variable with int32"
    noSchema
    (T.var "a")
    T.int32
    [(nm "a", T.int32)],

  unifyTypesCase "unify int32 with variable"
    noSchema
    T.int32
    (T.var "a")
    [(nm "a", T.int32)],

  -- Variable unifies with variable (binding one to the other)
  unifyTypesCase "unify two different variables"
    noSchema
    (T.var "a")
    (T.var "b")
    [(nm "a", T.var "b")],

  -- List types unify element types
  unifyTypesCase "unify list of variables with list of int32"
    noSchema
    (T.list (T.var "a"))
    (T.list T.int32)
    [(nm "a", T.int32)],

  unifyTypesCase "unify identical list types"
    noSchema
    (T.list T.string)
    (T.list T.string)
    emptySubst,

  -- Function types unify domains and codomains
  unifyTypesCase "unify function types with variables"
    noSchema
    (T.function (T.var "a") (T.var "b"))
    (T.function T.int32 T.string)
    [(nm "a", T.int32), (nm "b", T.string)],

  unifyTypesCase "unify identical function types"
    noSchema
    (T.function T.int32 T.string)
    (T.function T.int32 T.string)
    emptySubst,

  -- Optional types
  unifyTypesCase "unify optional types"
    noSchema
    (T.optional (T.var "a"))
    (T.optional T.int32)
    [(nm "a", T.int32)],

  -- Pair types
  unifyTypesCase "unify pair types"
    noSchema
    (T.pair (T.var "a") (T.var "b"))
    (T.pair T.int32 T.string)
    [(nm "a", T.int32), (nm "b", T.string)],

  -- Either types
  unifyTypesCase "unify either types"
    noSchema
    (T.either_ (T.var "a") (T.var "b"))
    (T.either_ T.int32 T.string)
    [(nm "a", T.int32), (nm "b", T.string)],

  -- Map types
  unifyTypesCase "unify map types"
    noSchema
    (T.map (T.var "k") (T.var "v"))
    (T.map T.string T.int32)
    [(nm "k", T.string), (nm "v", T.int32)],

  -- Set types
  unifyTypesCase "unify set types"
    noSchema
    (T.set (T.var "a"))
    (T.set T.int32)
    [(nm "a", T.int32)],

  -- Unit types
  unifyTypesCase "unify unit types"
    noSchema
    T.unit
    T.unit
    emptySubst,

  -- Failure cases
  unifyTypesFailCase "fail to unify int32 with string"
    noSchema
    T.int32
    T.string
    "cannot unify",

  unifyTypesFailCase "fail to unify list with function"
    noSchema
    (T.list T.int32)
    (T.function T.int32 T.int32)
    "cannot unify",

  -- Occur check failure
  unifyTypesFailCase "occur check: variable with list containing it"
    noSchema
    (T.var "a")
    (T.list (T.var "a"))
    "appears free",

  -- Schema (nominal) types: a schema name unifies with itself trivially (var/var, same name)
  unifyTypesCase "unify a schema name with itself"
    (schema ["Foo"])
    (T.var "Foo")
    (T.var "Foo")
    emptySubst,

  -- A schema name unifies with a genuinely free variable by binding the free variable to it,
  -- regardless of which side the schema name appears on (var/var, different names)
  unifyTypesCase "unify a schema name (left) with a free variable"
    (schema ["Foo"])
    (T.var "Foo")
    (T.var "a")
    [(nm "a", T.var "Foo")],

  unifyTypesCase "unify a free variable with a schema name (right)"
    (schema ["Foo"])
    (T.var "a")
    (T.var "Foo")
    [(nm "a", T.var "Foo")],

  -- An OPAQUE schema name (record/union/wrap-bodied, e.g. FilePath) must not be silently bound
  -- as if free when it meets a concrete/structural type on the other side (var/concrete); this
  -- is the #613 regression. A TRANSPARENT (literal-bodied, e.g. Vertex) schema name is exempt
  -- from this check -- see "unify a transparent schema name with a concrete type" below.
  unifyTypesOpaqueFailCase "fail to unify a schema name (left) with an unrelated concrete type"
    (schema ["Foo"])
    (T.var "Foo")
    T.int32
    "Cannot unify schema name",

  unifyTypesOpaqueFailCase "fail to unify an unrelated concrete type with a schema name (right)"
    (schema ["Foo"])
    T.int32
    (T.var "Foo")
    "Cannot unify schema name",

  -- A TRANSPARENT schema name (literal-bodied, e.g. hydra.core.topology.Vertex = int32) legitimately
  -- unifies structurally with a matching concrete type -- it is not an opaque nominal, so
  -- unification succeeds, not a #613-shaped bug. (Regression test: an earlier, too-broad version
  -- of the #613 fix treated ALL schema names as opaque, which broke this case for real kernel
  -- code.) Unification succeeds by expanding the alias's body (int32) and unifying THAT against
  -- the concrete type, rather than by binding the schema NAME itself -- so the substitution is
  -- empty, not {Foo: int32}. Binding the name would make it a substitution-map key, and since a
  -- TypeSubst is applied globally across a whole inference batch, that would silently rewrite
  -- every other, unrelated occurrence of Foo elsewhere in the batch into bare int32 -- exactly
  -- the #711 print.errors unit-vs-nominal drift (hydra.core.errors.EmptyListError, a transparent
  -- alias of unit, was being erased this way wherever a sibling definition's unification happened
  -- to touch it in the same batch).
  unifyTransparentAliasCase "unify a transparent schema name with a matching concrete type"
    (nm "Foo")
    T.int32
    (T.var "Foo")
    T.int32
    emptySubst,

  -- The same schema name occurring in both argument and nested-return position of a signature
  -- must still unify with itself once instantiated (the listDirectory shape from #613): the
  -- name is compared against itself both directly (var/var) and nested inside a list (list/list
  -- structural descent reducing to var/var again), never against a differing concrete type.
  unifyTypesCase "unify a schema name nested in a list with itself"
    (schema ["Foo"])
    (T.list (T.var "Foo"))
    (T.list (T.var "Foo"))
    emptySubst,

  -- Two distinct schema names can never unify with each other
  unifyTypesFailCase "fail to unify two distinct schema names"
    (schema ["Foo", "Bar"])
    (T.var "Foo")
    (T.var "Bar")
    "Attempted to unify schema names"]

-- ============================================================
-- joinTypes tests
-- ============================================================

-- | Universal variableOccursInType test case
variableOccursCase :: String -> TypedTerm Name -> TypedTerm Type -> TypedTerm Bool -> TypedTerm TestCaseWithMetadata
variableOccursCase cname variable typ expected =
  universalCase cname
    (Literals.printBoolean (UnificationModule.variableOccursInType @@ variable @@ typ))
    (Literals.printBoolean expected)

variableOccursInTypeTests :: TypedTerm TestGroup
variableOccursInTypeTests = subgroup "variableOccursInType" [
  -- Variable occurs in itself
  variableOccursCase "variable occurs in itself"
    (nm "a")
    (T.var "a")
    Phantoms.true,

  -- Variable does not occur in different variable
  variableOccursCase "variable does not occur in different variable"
    (nm "a")
    (T.var "b")
    Phantoms.false,

  -- Variable does not occur in primitive type
  variableOccursCase "variable does not occur in int32"
    (nm "a")
    T.int32
    Phantoms.false,

  variableOccursCase "variable does not occur in string"
    (nm "a")
    T.string
    Phantoms.false,

  -- Variable occurs in list type
  variableOccursCase "variable occurs in list element type"
    (nm "a")
    (T.list (T.var "a"))
    Phantoms.true,

  variableOccursCase "variable does not occur in list of different type"
    (nm "a")
    (T.list (T.var "b"))
    Phantoms.false,

  -- Variable occurs in function type
  variableOccursCase "variable occurs in function domain"
    (nm "a")
    (T.function (T.var "a") T.int32)
    Phantoms.true,

  variableOccursCase "variable occurs in function codomain"
    (nm "a")
    (T.function T.int32 (T.var "a"))
    Phantoms.true,

  variableOccursCase "variable does not occur in function with different vars"
    (nm "a")
    (T.function (T.var "b") (T.var "c"))
    Phantoms.false,

  -- Variable occurs in optional type
  variableOccursCase "variable occurs in optional type"
    (nm "a")
    (T.optional (T.var "a"))
    Phantoms.true,

  -- Variable occurs in pair type
  variableOccursCase "variable occurs in pair first"
    (nm "a")
    (T.pair (T.var "a") T.int32)
    Phantoms.true,

  variableOccursCase "variable occurs in pair second"
    (nm "a")
    (T.pair T.int32 (T.var "a"))
    Phantoms.true,

  -- Variable occurs in either type
  variableOccursCase "variable occurs in either left"
    (nm "a")
    (T.either_ (T.var "a") T.int32)
    Phantoms.true,

  variableOccursCase "variable occurs in either right"
    (nm "a")
    (T.either_ T.int32 (T.var "a"))
    Phantoms.true,

  -- Variable occurs in map type
  variableOccursCase "variable occurs in map key type"
    (nm "a")
    (T.map (T.var "a") T.int32)
    Phantoms.true,

  variableOccursCase "variable occurs in map value type"
    (nm "a")
    (T.map T.string (T.var "a"))
    Phantoms.true,

  -- Variable occurs in set type
  variableOccursCase "variable occurs in set type"
    (nm "a")
    (T.set (T.var "a"))
    Phantoms.true,

  -- Nested structures
  variableOccursCase "variable occurs in nested list"
    (nm "a")
    (T.list (T.list (T.var "a")))
    Phantoms.true,

  variableOccursCase "variable occurs in list of functions"
    (nm "a")
    (T.list (T.function T.int32 (T.var "a")))
    Phantoms.true,

  variableOccursCase "variable does not occur in complex type without it"
    (nm "a")
    (T.function (T.list T.int32) (T.optional (T.pair T.string (T.var "b"))))
    Phantoms.false,

  variableOccursCase "variable occurs deep in complex type"
    (nm "a")
    (T.function (T.list T.int32) (T.optional (T.pair T.string (T.var "a"))))
    Phantoms.true,

  -- Forall types (note: no distinction between free and bound)
  variableOccursCase "variable occurs in forAll body"
    (nm "a")
    (T.forAll "b" (T.function (T.var "b") (T.var "a")))
    Phantoms.true,

  variableOccursCase "variable occurs in forAll bound position"
    (nm "a")
    (T.forAll "a" (T.function (T.var "a") (T.var "a")))
    Phantoms.true]

-- ============================================================
-- unifyTypes tests
-- ============================================================
