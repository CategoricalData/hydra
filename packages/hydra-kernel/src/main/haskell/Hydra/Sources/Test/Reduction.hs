{-# LANGUAGE FlexibleContexts #-}

-- | Test cases for term reduction/evaluation mechanics
module Hydra.Sources.Test.Reduction where

-- Standard imports for term-encoded tests
import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                 as Testing
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms                   as Terms
import Hydra.Sources.Kernel.Types.All
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core          as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Phantoms      as Phantoms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types         as T
import qualified Hydra.Sources.Test.TestGraph as TestGraph
import qualified Hydra.Sources.Test.TestTerms as TestTerms
import qualified Hydra.Sources.Test.TestTypes as TestTypes
import qualified Data.List                    as L
import qualified Data.Map                     as M

import Hydra.Core.Testing

import qualified Hydra.Sources.Kernel.Terms.Print.Core as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Reduction as Reduction
import qualified Hydra.Core.Dsl.Lib.Eithers as Eithers
import qualified Hydra.Core.Overlay.Haskell.Dsl.Prims as Prims
import qualified Hydra.Core.Lib.Functions as DefFunctions
import qualified Hydra.Core.Lib.Lists as DefLists
import qualified Hydra.Core.Lib.Math as DefMath
import qualified Hydra.Core.Lib.Sets as DefSets
import qualified Hydra.Core.Lib.Strings as DefStrings


-- Local alias for polymorphic application (Phantoms.@@ applies TypedBindings; Terms.@@ only works on TypedTerm Term)
(#) :: (AsTerm f (a -> b), AsTerm g a) => f -> g -> TypedTerm b
(#) = (Phantoms.@@)
infixl 1 #

-- Field constructor for cases/match (uses Phantoms.>>: to create Field, since the unqualified >>: from Testing creates tuples)
(~>:) :: AsTerm t a => Name -> t -> Field
(~>:) = (Phantoms.>>:)
infixr 0 ~>:

ns :: ModuleName
ns = ModuleName "hydra.core.test.reduction"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> [ModuleName "hydra.core.reduction", ModuleName "hydra.core.inference", ModuleName "hydra.core.print.model", ModuleName "hydra.core.typing", ModuleName "hydra.core.model", ModuleName "hydra.core.errors", ModuleName "hydra.core.test.testGraph", ModuleName "hydra.core.testing"],
            moduleMetadata = descriptionMetadata (Just "Test cases for term reduction/evaluation mechanics")}
  where
    definitions = [Phantoms.toDefinition allTests]

allTests :: TypedTermDefinition TestGroup
allTests = definitionInModule module_ "allTests" $
    Phantoms.doc "Test cases for term reduction mechanics" $
    supergroup "reduction" [
      betaReductionTests,
      monomorphicPrimitiveTests,
      polymorphicPrimitiveTests,
      nullaryPrimitiveTests,
      literalValueTests,
      listReductionTests,
      optionalReductionTests,
      alphaConversionTests,
      contractionRuleTests,
      evaluationStrategyTests,
      typeReductionTests,
      etaExpandTermGroup]

-- | Test cases for the contraction rules of the reduction semantics (reduction.md section 3)
-- Property: (proj) selects the named field of a record.
-- Property: (case) applies the matching handler to the payload; (case_d) returns the default unapplied.
-- Property: (unwrap) removes the wrapper.
-- Property: (delta-prim) applies surplus arguments to the result; an unsaturated primitive is left alone.
-- Property: an eliminator with no matching alternative, or applied to the wrong shape, fails (section 5).
contractionRuleTests :: TypedTerm TestGroup
contractionRuleTests = subgroup "contraction rules" [
  test "projection selects the field"
    (project (nm "Person") (nm "firstName") @@ person)
    (string "Alice"),
  test "projection selects a non-first field"
    (project (nm "Person") (nm "age") @@ person)
    (int32 30),
  test "case applies the matching handler to the payload"
    (numberCases (Phantoms.nothing) @@ inject (nm "Number") "int" (int32 5))
    (int32 5),
  test "case applies the handler of the other variant"
    (numberCases (Phantoms.nothing) @@ inject (nm "Number") "float" (float32 1.5))
    (int32 0),
  test "case default is returned, not applied to the payload"
    (match (nm "Number") (Phantoms.just (string "other")) [
        (nm "int", lambda "i" (string "int"))] @@ inject (nm "Number") "float" (float32 1.0))
    (string "other"),
  test "case with a matching handler ignores the default"
    (match (nm "Number") (Phantoms.just (string "other")) [
        (nm "int", lambda "i" (var "i"))] @@ inject (nm "Number") "int" (int32 7))
    (int32 7),
  failure "case without a handler or default fails"
    (match (nm "Number") Phantoms.nothing [
        (nm "int", lambda "i" (var "i"))] @@ inject (nm "Number") "float" (float32 1.0)),
  test "unwrap removes the wrapper"
    (unwrap (nm "StringAlias") @@ wrap (nm "StringAlias") (string "hello"))
    (string "hello"),
  failure "projection applied to a non-record fails"
    (project (nm "Person") (nm "firstName") @@ int32 42),
  test "surplus arguments are applied to the primitive's result"
    (primitive DefFunctions.identity @@ lambda "x" (var "x") @@ int32 7)
    (int32 7),
  test "unsaturated primitive application is left unchanged"
    (primitive DefMath.add @@ int32 1)
    (primitive DefMath.add @@ int32 1)]
  where
    test name input output = evalCase name input output
    failure name input = reduceFailureCase name input
    person = record (nm "Person") [
      (nm "firstName", string "Alice"),
      (nm "lastName", string "Smith"),
      (nm "age", int32 30)]
    numberCases def = match (nm "Number") def [
      (nm "int", lambda "i" (var "i")),
      (nm "float", lambda "f" (int32 0))]

-- | Test cases for the eager and lazy evaluation strategies (reduction.md section 4)
-- Property: eager evaluation does not reduce the body of a lambda.
-- Property: lazy evaluation reduces only the root, to head form; arguments are reduced on demand.
-- Property: on a terminating closed term, eager and lazy evaluation agree.
evaluationStrategyTests :: TypedTerm TestGroup
evaluationStrategyTests = subgroup "evaluation strategy" [
  evalCase "eager evaluation does not reduce under a lambda"
    (lambda "x" (primitive DefMath.add @@ int32 1 @@ int32 2))
    (lambda "x" (primitive DefMath.add @@ int32 1 @@ int32 2)),
  evalCase "eager evaluation reduces list elements"
    (list [primitive DefMath.add @@ int32 1 @@ int32 2])
    (list [int32 3]),
  lazyCase "lazy evaluation does not descend into list elements"
    (list [primitive DefMath.add @@ int32 1 @@ int32 2])
    (list [primitive DefMath.add @@ int32 1 @@ int32 2]),
  lazyCase "lazy evaluation reduces primitive arguments on demand"
    (primitive DefMath.add @@ (primitive DefMath.add @@ int32 1 @@ int32 1) @@ int32 1)
    (int32 3),
  lazyCase "lazy evaluation agrees with eager on a beta redex"
    (lambda "x" (primitive DefMath.add @@ var "x" @@ int32 1) @@ int32 41)
    (int32 42),
  evalCase "eager evaluation agrees with lazy on a beta redex"
    (lambda "x" (primitive DefMath.add @@ var "x" @@ int32 1) @@ int32 41)
    (int32 42)]

-- | Test cases for alpha conversion (variable renaming in lambda calculus)
-- Property: Variables are correctly substituted at all levels.
-- Property: Lambdas binding the old variable are opaque to alpha conversion (prevent variable capture).
alphaConversionTests :: TypedTerm TestGroup
alphaConversionTests = subgroup "alpha conversion" [
  -- Variables are substituted at the top level
  alphaCase "variable at top level"
    (var "x")
    (name "x") (name "y")
    (var "y"),
  -- Variables are substituted within subexpressions
  alphaCase "variable in list"
    (list [int32 42, var "x"])
    (name "x") (name "y")
    (list [int32 42, var "y"]),
  -- Lambdas with unrelated variables are transparent to alpha conversion
  alphaCase "lambda with different variable is transparent"
    (lambda "z" $ list [int32 42, var "x", var "z"])
    (name "x") (name "y")
    (lambda "z" $ list [int32 42, var "y", var "z"]),
  -- Lambdas of the same variable are opaque to alpha conversion (to prevent capture)
  alphaCase "lambda with same variable is opaque"
    (lambda "x" $ list [int32 42, var "x", var "z"])
    (name "x") (name "y")
    (lambda "x" $ list [int32 42, var "x", var "z"]),
  -- Nested lambdas
  alphaCase "nested lambda outer variable"
    (lambda "a" $ lambda "b" $ var "x")
    (name "x") (name "y")
    (lambda "a" $ lambda "b" $ var "y"),
  alphaCase "nested lambda shadows outer"
    (lambda "x" $ lambda "y" $ var "x")
    (name "x") (name "z")
    (lambda "x" $ lambda "y" $ var "x"),
  -- Application
  alphaCase "application with variable"
    (var "f" @@ var "x")
    (name "x") (name "y")
    (var "f" @@ var "y"),
  alphaCase "application with both variables same"
    (var "x" @@ var "x")
    (name "x") (name "y")
    (var "y" @@ var "y")]

-- | Test cases for beta reduction (lambda application)
betaReductionTests :: TypedTerm TestGroup
betaReductionTests = subgroup "beta reduction" [
  test "identity function applied to literal"
    (lambda "x" (var "x") @@ int32 42)
    (int32 42),
  test "constant function"
    (lambda "x" (int32 1) @@ int32 42)
    (int32 1),
  test "nested application"
    (lambda "x" (lambda "y" (var "x")) @@ int32 1 @@ int32 2)
    (int32 1)]
  where
    test name input output = evalCase name input output

-- | Universal eta expansion test case: applies etaExpandTypedTerm with testContext and testGraph
etaCase :: String -> TypedTerm Term -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
etaCase cname input output = universalCase cname
  (Eithers.either
    (Phantoms.lambda "_" $ Phantoms.string "eta expansion failed")
    (Phantoms.lambda "t" $ PrintCore.term # Phantoms.var "t")
    (Reduction.etaExpandTypedTerm # TestGraph.testContext # TestGraph.testGraph # input))
  (showTerm output)

-- | Test cases for eta expansion of terms
-- Eta expansion adds explicit lambda wrappers to partially applied functions
etaExpandTermGroup :: TypedTerm TestGroup
etaExpandTermGroup = subgroup "etaExpandTerm" [
    -- Terms that don't expand (already saturated or not functions)
    etaCase "integer literal unchanged"
      (int32 42)
      (int32 42),

    etaCase "string list unchanged"
      (list [string "foo", string "bar"])
      (list [string "foo", string "bar"]),

    etaCase "fully applied binary function unchanged"
      (apply (apply (primitive DefStrings.splitOn) (string "foo")) (string "bar"))
      (apply (apply (primitive DefStrings.splitOn) (string "foo")) (string "bar")),

    -- Lambda with fully applied primitive using a string literal (matches EtaExpansion.hs pattern)
    etaCase "lambda with fully applied primitive unchanged"
      (lambda "x" (apply (apply (primitive DefStrings.splitOn) (string ",")) (var "x")))
      (lambda "x" (apply (apply (primitive DefStrings.splitOn) (string ",")) (var "x"))),

    etaCase "lambda returning constant unchanged"
      (lambda "x" (int32 42))
      (lambda "x" (int32 42)),

    -- Bare primitives are NOT expanded (they stay as-is)
    etaCase "bare unary primitive unchanged"
      (primitive DefStrings.toLower)
      (primitive DefStrings.toLower),

    etaCase "bare binary primitive unchanged"
      (primitive DefStrings.splitOn)
      (primitive DefStrings.splitOn),

    etaCase "partially applied binary primitive expands to one lambda"
      (apply (primitive DefStrings.splitOn) (var "foo"))
      (lambda "v1" (apply (apply (primitive DefStrings.splitOn) (var "foo")) (var "v1"))),

    etaCase "projection expands to lambda"
      (project (nm "Person") (nm "firstName"))
      (lambda "v1" (apply (project (nm "Person") (nm "firstName")) (var "v1"))),

    -- Subterms within applications
    etaCase "partial application inside lambda expands"
      (lambda "x" (apply (primitive DefStrings.splitOn) (var "x")))
      (lambda "x" (lambda "v1" (apply (apply (primitive DefStrings.splitOn) (var "x")) (var "v1")))),

    -- Let bindings
    etaCase "let with constant body unchanged"
      (letExpr "foo" (int32 137) (int32 42))
      (letExpr "foo" (int32 137) (int32 42)),

    etaCase "let with bare primitive value unchanged"
      (letExpr "foo" (primitive DefStrings.splitOn) (var "foo"))
      (letExpr "foo" (primitive DefStrings.splitOn) (var "foo")),

    -- Complete applications are no-ops
    etaCase "fully applied unary unchanged"
      (apply (primitive DefStrings.toLower) (string "FOO"))
      (apply (primitive DefStrings.toLower) (string "FOO")),

    -- Subterms
    etaCase "partial application in list expands"
      (list [lambda "x" (list [string "foo"]), apply (primitive DefStrings.splitOn) (string "bar")])
      (list [lambda "x" (list [string "foo"]), lambda "v1" (apply (apply (primitive DefStrings.splitOn) (string "bar")) (var "v1"))])]

-- Helper for single-binding let
letExpr :: String -> TypedTerm Term -> TypedTerm Term -> TypedTerm Term
letExpr varName value body = lets [(nm varName, value)] body

-- | Universal test case which reduces a term lazily and compares the result
lazyCase :: String -> TypedTerm Term -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
lazyCase cname input output = universalCase cname
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.string "<<eval error>>")
    (Phantoms.lambda "t" $ PrintCore.term # Phantoms.var "t")
    (Reduction.reduceTerm # TestGraph.testContext # TestGraph.testGraph # Phantoms.boolean False # input))
  (showTerm output)

-- | Universal test case which expects reduction to fail
reduceFailureCase :: String -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
reduceFailureCase cname input = universalCase cname
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.string "<<eval error>>")
    (Phantoms.lambda "t" $ Phantoms.string "<<unexpected success>>")
    (Reduction.reduceTerm # TestGraph.testContext # TestGraph.testGraph # Phantoms.boolean True # input))
  (Phantoms.string "<<eval error>>")

-- | Test cases for list reduction
listReductionTests :: TypedTerm TestGroup
listReductionTests = subgroup "list reduction" [
  test "empty list is a value"
    (list [])
    (list []),
  test "list of literals is a value"
    (list [int32 1, int32 2, int32 3])
    (list [int32 1, int32 2, int32 3]),
  test "list with reducible element"
    (list [lambda "x" (var "x") @@ int32 42])
    (list [int32 42])]
  where
    test name input output = evalCase name input output

-- | Test cases for literal values
-- Property: Literal terms are fully reduced; evaluating a literal returns the same literal.
-- Property: Literal terms cannot be applied; applying a literal to another term leaves the application unchanged.
literalValueTests :: TypedTerm TestGroup
literalValueTests = subgroup "literals as values" [
  -- Various literal types reduce to themselves
  test "integer literal is a value"
    (int32 42)
    (int32 42),
  test "negative integer literal"
    (int32 (-17))
    (int32 (-17)),
  test "zero integer literal"
    (int32 0)
    (int32 0),
  test "string literal is a value"
    (string "hello")
    (string "hello"),
  test "empty string literal"
    (string "")
    (string ""),
  test "string with special characters"
    (string "hello\nworld\ttab")
    (string "hello\nworld\ttab"),
  test "boolean true is a value"
    true
    true,
  test "boolean false is a value"
    false
    false,
  test "float literal is a value"
    (float64 3.14)
    (float64 3.14),
  test "negative float literal"
    (float64 (-2.718))
    (float64 (-2.718)),
  test "zero float literal"
    (float64 0.0)
    (float64 0.0)]
  -- Note: "literal applied to literal" tests removed; they produce non-well-typed output
  where
    test name input output = evalCase name input output

-- | Test cases for monomorphic primitive application
-- Property: Simple applications of a unary primitive function succeed.
-- Property: Simple applications of a binary primitive function succeed.
-- Property: Extra arguments to a primitive function are tolerated (primitive is applied, extra args remain).
monomorphicPrimitiveTests :: TypedTerm TestGroup
monomorphicPrimitiveTests = subgroup "monomorphic primitives" [
  -- Unary string functions
  test "toUpper on lowercase"
    (primitive DefStrings.toUpper @@ string "hello")
    (string "HELLO"),
  test "toUpper on mixed case"
    (primitive DefStrings.toUpper @@ string "Hello World")
    (string "HELLO WORLD"),
  test "toUpper on empty string"
    (primitive DefStrings.toUpper @@ string "")
    (string ""),
  test "toLower on uppercase"
    (primitive DefStrings.toLower @@ string "HELLO")
    (string "hello"),
  test "string length"
    (primitive DefStrings.length @@ string "hello")
    (int32 5),
  test "string length of empty"
    (primitive DefStrings.length @@ string "")
    (int32 0),
  -- Binary arithmetic functions
  test "add two positive integers"
    (primitive DefMath.add @@ int32 3 @@ int32 5)
    (int32 8),
  test "add negative and positive"
    (primitive DefMath.add @@ int32 (-10) @@ int32 3)
    (int32 (-7)),
  test "add with zero"
    (primitive DefMath.add @@ int32 0 @@ int32 42)
    (int32 42),
  test "subtract integers"
    (primitive DefMath.sub @@ int32 10 @@ int32 3)
    (int32 7),
  test "multiply integers"
    (primitive DefMath.mul @@ int32 6 @@ int32 7)
    (int32 42),
  test "multiply by zero"
    (primitive DefMath.mul @@ int32 100 @@ int32 0)
    (int32 0),
  test "divide integers"
    (primitive DefMath.div @@ int32 20 @@ int32 4)
    (Core.termOptional $ just (int32 5)),
  test "modulo"
    (primitive DefMath.mod @@ int32 17 @@ int32 5)
    (Core.termOptional $ just (int32 2)),
  -- Binary string functions
  test "splitOn basic"
    (primitive DefStrings.splitOn @@ string "," @@ string "a,b,c")
    (list [string "a", string "b", string "c"]),
  test "cat2 strings"
    (primitive DefStrings.concat2 @@ string "hello" @@ string "world")
    (string "helloworld")]
  -- Note: "extra arguments are tolerated" test removed; it produces non-well-typed output
  where
    test name input output = evalCase name input output

-- Helper to build names
nm :: String -> TypedTerm Name
nm s = Core.name $ Phantoms.string s

-- | Test cases for nullary primitives (constants)
nullaryPrimitiveTests :: TypedTerm TestGroup
nullaryPrimitiveTests = subgroup "nullary primitives" [
  test "empty set has size zero"
    (primitive DefSets.size @@ primitive DefSets.empty)
    (int32 0)]
  where
    test name input output = evalCase name input output

-- | Test cases for optional/maybe reduction
optionalReductionTests :: TypedTerm TestGroup
optionalReductionTests = subgroup "optional reduction" [
  test "nothing is a value"
    (optional nothing)
    (optional nothing),
  test "just literal is a value"
    (optional $ just $ int32 42)
    (optional $ just $ int32 42),
  test "just with reducible content"
    (optional $ just $ lambda "x" (var "x") @@ int32 42)
    (optional $ just $ int32 42)]
  where
    test name input output = evalCase name input output

-- | Test cases for polymorphic primitive application
-- Property: Polymorphic primitives work correctly with different element types.
polymorphicPrimitiveTests :: TypedTerm TestGroup
polymorphicPrimitiveTests = subgroup "polymorphic primitives" [
  -- List length (polymorphic in element type)
  test "length of integer list"
    (primitive DefLists.length @@ list [int32 1, int32 2, int32 3])
    (int32 3),
  test "length of string list"
    (primitive DefLists.length @@ list [string "a", string "b"])
    (int32 2),
  test "length of empty list"
    (primitive DefLists.length @@ list [])
    (int32 0),
  test "length of single element list"
    (primitive DefLists.length @@ list [true])
    (int32 1),
  -- List maybeHead
  test "maybeHead of integer list"
    (primitive DefLists.head @@ list [int32 10, int32 20, int32 30])
    (Core.termOptional $ just (int32 10)),
  test "maybeHead of string list"
    (primitive DefLists.head @@ list [string "first", string "second"])
    (Core.termOptional $ just (string "first")),
  -- List maybeLast
  test "maybeLast of integer list"
    (primitive DefLists.last @@ list [int32 10, int32 20, int32 30])
    (Core.termOptional $ just (int32 30)),
  -- List concat
  test "concat two integer lists"
    (primitive DefLists.concat2 @@ list [int32 1, int32 2] @@ list [int32 3, int32 4])
    (list [int32 1, int32 2, int32 3, int32 4]),
  test "concat with empty list"
    (primitive DefLists.concat2 @@ list [] @@ list [int32 1, int32 2])
    (list [int32 1, int32 2]),
  -- List reverse
  test "reverse integer list"
    (primitive DefLists.reverse @@ list [int32 1, int32 2, int32 3])
    (list [int32 3, int32 2, int32 1]),
  test "reverse empty list"
    (primitive DefLists.reverse @@ list [])
    (list [])]
  where
    test name input output = evalCase name input output

-- | Show a term as a string using PrintCore.term
showTerm :: TypedTerm Term -> TypedTerm String
showTerm t = PrintCore.term # t

-- | Test cases for type-level beta reduction
-- Property: Type applications of forall types are reduced by substitution.
-- Property: Non-application types are unchanged by reduction.
typeReductionTests :: TypedTerm TestGroup
typeReductionTests = subgroup "type reduction" [
  -- Non-application types are unchanged
  typeRedCase "unit type unchanged"
    T.unit
    T.unit,
  typeRedCase "string type unchanged"
    T.string
    T.string,
  typeRedCase "int32 type unchanged"
    T.int32
    T.int32,
  -- Simple type application: (forall t. t -> t) String = String -> String
  typeRedCase "identity type applied to string"
    (T.forAll "t" (T.function (T.var "t") (T.var "t")) T.@@ T.string)
    (T.function T.string T.string),
  -- Type application with unused variable: (forall x. Int32) Bool = Int32
  typeRedCase "constant type ignores argument"
    (T.forAll "x" T.int32 T.@@ T.boolean)
    T.int32,
  -- Nested forall application
  typeRedCase "nested forall first application"
    (T.forAll "x" (T.forAll "y" (T.function (T.var "x") (T.var "y"))) T.@@ T.int32)
    (T.forAll "y" (T.function T.int32 (T.var "y"))),
  -- Full application of nested forall
  typeRedCase "nested forall both applications"
    (T.forAll "x" (T.forAll "y" (T.function (T.var "x") (T.var "y"))) T.@@ T.int32 T.@@ T.string)
    (T.function T.int32 T.string),
  -- List type application
  typeRedCase "list type applied"
    (T.forAll "a" (T.list (T.var "a")) T.@@ T.int32)
    (T.list T.int32),
  -- Optional type application
  typeRedCase "optional type applied"
    (T.forAll "a" (T.optional (T.var "a")) T.@@ T.string)
    (T.optional T.string)]
