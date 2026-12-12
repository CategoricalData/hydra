{-# LANGUAGE FlexibleContexts #-}

-- | Test cases for dependency analysis and let-term transformations
module Hydra.Sources.Test.Dependencies where

-- Standard imports for tests
import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                 as Testing
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms                   as Terms hiding ((@@))
import Hydra.Sources.Kernel.Types.All
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core          as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Phantoms      as Phantoms
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                ((@@))
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types         as T
import qualified Hydra.Sources.Test.TestGraph as TestGraph
import qualified Hydra.Sources.Test.TestTerms as TestTerms
import qualified Hydra.Sources.Test.TestTypes as TestTypes
import qualified Data.List                    as L
import qualified Data.Map                     as M

import Hydra.Core.Testing

import qualified Hydra.Sources.Kernel.Terms.Print.Core as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Dependencies as Dependencies
import qualified Hydra.Sources.Kernel.Terms.Adapt as Adapt
import qualified Hydra.Sources.Kernel.Terms.Constants as Constants
import qualified Hydra.Sources.Kernel.Terms.Lexical as Lexical
import qualified Hydra.Sources.Kernel.Terms.Resolution as Resolution
import qualified Hydra.Sources.Kernel.Terms.Templates as Templates
import qualified Hydra.Core.Dsl.Lib.Eithers as Eithers
import qualified Hydra.Core.Dsl.Lib.Maps as Maps
import qualified Hydra.Core.Dsl.Lib.Pairs as Pairs
import qualified Hydra.Core.Dsl.Lib.Strings as Strings


ns :: ModuleName
ns = ModuleName "hydra.core.test.dependencies"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> ([Adapt.ns, Lexical.ns, PrintCore.ns, Dependencies.ns, Resolution.ns, Templates.ns, TestGraph.ns] ++ kernelTypesModuleNames),
            moduleMetadata = descriptionMetadata ((Just "Test cases for dependency analysis and let-term transformations"))}
  where
    definitions = [Phantoms.toDefinition allTests]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_


-- Helper for single-binding let
letExpr :: String -> TypedTerm Term -> TypedTerm Term -> TypedTerm Term
letExpr varName value body = lets [(nm varName, value)] body

-- Helper to build names
nm :: String -> TypedTerm Name
nm s = Core.name $ Phantoms.string s

-- | Show a term as a string using PrintCore.term
showTerm :: TypedTerm Term -> TypedTerm String
showTerm t = PrintCore.term @@ t

-- | Helper for Term -> Term kernel function test cases
termCase :: String -> TypedTermDefinition (Term -> Term) -> TypedTerm Term -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
termCase cname func input output = universalCase cname (showTerm (func @@ input)) (showTerm output)

-- Helper for multi-binding let

allTests :: TypedTermDefinition TestGroup
allTests = define "allTests" $
    Phantoms.doc "Test cases for dependency analysis and let-term transformations" $
    supergroup "dependencies" [
      simplifyTermGroup,
      flattenLetTermsGroup,
      liftLambdaAboveLetGroup,
      topologicalSortBindingsGroup,
      cycleGuardsGroup]

-- Helper to build an empty annotation map
emptyAnnMap :: TypedTerm (M.Map Name Term)
emptyAnnMap = Phantoms.map M.empty

-- | Convenience helpers for specific kernel functions
flattenCase :: String -> TypedTerm Term -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
flattenCase cname = termCase cname Dependencies.flattenLetTerms

-- | Test cases for flattening nested let terms
flattenLetTermsGroup :: TypedTerm TestGroup
flattenLetTermsGroup = subgroup "flattenLetTerms" [
    flattenCase "non-let term unchanged"
      (int32 42)
      (int32 42),

    flattenCase "list term unchanged"
      (list [string "foo"])
      (list [string "foo"]),

    flattenCase "sequential lets in body are flattened"
      -- let x = 1 in (let y = 2 in [x, y]) becomes let x = 1, y = 2 in [x, y]
      (letExpr "x" (int32 1)
        (letExpr "y" (int32 2)
          (list [var "x", var "y"])))
      (lets [(nm "x", int32 1), (nm "y", int32 2)]
        (list [var "x", var "y"])),

    -- Nested bindings are flattened with prefix renaming
    -- Dependencies come BEFORE bindings that use them (important for hoisting)
    flattenCase "nested binding in let value is flattened"
      -- let a = 1; b = (let x = 1; y = 2 in [x, y]) in [a, b]
      (lets [
        (nm "a", int32 1),
        (nm "b", lets [(nm "x", int32 1), (nm "y", int32 2)]
                (list [var "x", var "y"]))]
        (list [var "a", var "b"]))
      -- let a = 1; b_x = 1; b_y = 2; b = [b_x, b_y] in [a, b]
      -- Note: dependencies (b_x, b_y) come before b
      (lets [
        (nm "a", int32 1),
        (nm "b_x", int32 1),
        (nm "b_y", int32 2),
        (nm "b", list [var "b_x", var "b_y"])]
        (list [var "a", var "b"])),

    -- Multiple levels of nesting
    -- Dependencies come BEFORE bindings that use them (important for hoisting)
    flattenCase "multiple levels of nesting are flattened"
      -- let a = 1; b = (let x = 1; y = (let p = 137; q = [x, 5] in [a, q]) in [x, y]) in [a, b]
      (lets [
        (nm "a", int32 1),
        (nm "b", lets [
          (nm "x", int32 1),
          (nm "y", lets [
            (nm "p", int32 137),
            (nm "q", list [var "x", int32 5])]
            (list [var "a", var "q"]))]
          (list [var "x", var "y"]))]
        (list [var "a", var "b"]))
      -- Flattened with proper prefixes
      -- Order: a, then b's deps (b_x, b_y's deps (b_y_p, b_y_q), b_y), then b
      (lets [
        (nm "a", int32 1),
        (nm "b_x", int32 1),
        (nm "b_y_p", int32 137),
        (nm "b_y_q", list [var "b_x", int32 5]),
        (nm "b_y", list [var "a", var "b_y_q"]),
        (nm "b", list [var "b_x", var "b_y"])]
        (list [var "a", var "b"]))]

-- | Test cases for lifting lambda above let
liftLambdaAboveLetGroup :: TypedTerm TestGroup
liftLambdaAboveLetGroup = subgroup "liftLambdaAboveLet" [
    liftLambdaCase "simple let with lambda in body"
      (letExpr "x" (int32 42)
        (lambda "y" (var "x")))
      (lambda "y"
        (letExpr "x" (int32 42)
          (var "x"))),

    liftLambdaCase "bare lambda unchanged"
      (lambda "x" (var "x"))
      (lambda "x" (var "x")),

    liftLambdaCase "bare let unchanged"
      (letExpr "x" (int32 42) (var "x"))
      (letExpr "x" (int32 42) (var "x")),

    liftLambdaCase "lambda with let in body unchanged"
      (lambda "y" (letExpr "x" (int32 42) (var "x")))
      (lambda "y" (letExpr "x" (int32 42) (var "x"))),

    liftLambdaCase "let with two nested lambdas"
      (letExpr "x" (int32 42)
        (lambda "y" (lambda "z" (var "x"))))
      (lambda "y"
        (lambda "z"
          (letExpr "x" (int32 42) (var "x")))),

    liftLambdaCase "lambda inside let body already above let"
      (lambda "x"
        (lambda "y"
          (letExpr "z" (int32 42) (var "z"))))
      (lambda "x"
        (lambda "y"
          (letExpr "z" (int32 42) (var "z")))),

    -- Multiple bindings and nested lets
    liftLambdaCase "let without lambda in body unchanged"
      (lets [(nm "x", int32 42), (nm "y", string "hello")]
        (pair (var "x") (var "y")))
      (lets [(nm "x", int32 42), (nm "y", string "hello")]
        (pair (var "x") (var "y"))),

    liftLambdaCase "multiple let bindings with lambda"
      (lets [(nm "x", int32 42), (nm "y", string "hello")]
        (lambda "z" (var "x")))
      (lambda "z"
        (lets [(nm "x", int32 42), (nm "y", string "hello")]
          (var "x"))),

    liftLambdaCase "nested lets with lambda at innermost level"
      (letExpr "x" (int32 42)
        (letExpr "y" (string "hello")
          (lambda "z" (var "x"))))
      (lambda "z"
        (letExpr "x" (int32 42)
          (letExpr "y" (string "hello")
            (var "x")))),

    liftLambdaCase "lambda between two lets"
      (letExpr "x" (int32 42)
        (lambda "y"
          (letExpr "z" (string "hello")
            (var "x"))))
      (lambda "y"
        (letExpr "x" (int32 42)
          (letExpr "z" (string "hello")
            (var "x")))),

    liftLambdaCase "multiple lambdas between nested lets"
      (letExpr "a" (int32 1)
        (lambda "x"
          (lambda "y"
            (letExpr "b" (int32 2)
              (var "a")))))
      (lambda "x"
        (lambda "y"
          (letExpr "a" (int32 1)
            (letExpr "b" (int32 2)
              (var "a"))))),

    liftLambdaCase "multiple lambdas already above let"
      (lambda "x"
        (lambda "y"
          (letExpr "z" (int32 42)
            (var "z"))))
      (lambda "x"
        (lambda "y"
          (letExpr "z" (int32 42)
            (var "z")))),

    -- Annotation cases
    liftLambdaCase "annotation above let containing lambda"
      (annots emptyAnnMap
        (letExpr "x" (int32 42) (lambda "y" (var "x"))))
      (annots emptyAnnMap
        (lambda "y" (letExpr "x" (int32 42) (var "x")))),

    liftLambdaCase "annotation above lambda in let body"
      (letExpr "x" (int32 42)
        (annots emptyAnnMap (lambda "y" (var "x"))))
      (lambda "y"
        (annots emptyAnnMap (letExpr "x" (int32 42) (var "x")))),

    liftLambdaCase "annotation between two lambdas"
      (letExpr "x" (int32 42)
        (lambda "y"
          (annots emptyAnnMap (lambda "z" (var "x")))))
      (lambda "y"
        (lambda "z"
          (annots emptyAnnMap (letExpr "x" (int32 42) (var "x"))))),

    liftLambdaCase "annotation on the body of lambda in let"
      (letExpr "x" (int32 42)
        (lambda "y"
          (annots emptyAnnMap (var "x"))))
      (lambda "y"
        (letExpr "x" (int32 42)
          (annots emptyAnnMap (var "x")))),

    liftLambdaCase "annotation on lambda already above let"
      (annots emptyAnnMap
        (lambda "y" (letExpr "x" (int32 42) (var "x"))))
      (annots emptyAnnMap
        (lambda "y" (letExpr "x" (int32 42) (var "x")))),

    -- Recursive lifting in nested structures
    liftLambdaCase "let-lambda inside a list"
      (list [
        int32 1,
        letExpr "x" (int32 42) (lambda "y" (var "x")),
        int32 2])
      (list [
        int32 1,
        lambda "y" (letExpr "x" (int32 42) (var "x")),
        int32 2]),

    liftLambdaCase "let-lambda in multiple list elements"
      (list [
        letExpr "x" (int32 1) (lambda "y" (var "x")),
        letExpr "z" (int32 2) (lambda "w" (var "z"))])
      (list [
        lambda "y" (letExpr "x" (int32 1) (var "x")),
        lambda "w" (letExpr "z" (int32 2) (var "z"))]),

    liftLambdaCase "let-lambda in a let binding value"
      (letExpr "f" (letExpr "x" (int32 42) (lambda "y" (var "x")))
        (var "f"))
      (letExpr "f" (lambda "y" (letExpr "x" (int32 42) (var "x")))
        (var "f")),

    liftLambdaCase "let-lambda inside a pair"
      (pair
        (letExpr "x" (int32 42) (lambda "y" (var "x")))
        (string "test"))
      (pair
        (lambda "y" (letExpr "x" (int32 42) (var "x")))
        (string "test")),

    liftLambdaCase "let-lambda in both elements of a pair"
      (pair
        (letExpr "x" (int32 1) (lambda "y" (var "x")))
        (letExpr "z" (int32 2) (lambda "w" (var "z"))))
      (pair
        (lambda "y" (letExpr "x" (int32 1) (var "x")))
        (lambda "w" (letExpr "z" (int32 2) (var "z")))),

    liftLambdaCase "let-lambda inside lambda body"
      (lambda "outer"
        (letExpr "x" (int32 42) (lambda "inner" (var "x"))))
      (lambda "outer"
        (lambda "inner" (letExpr "x" (int32 42) (var "x"))))]

liftLambdaCase :: String -> TypedTerm Term -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
liftLambdaCase cname = termCase cname Dependencies.liftLambdaAboveLet

simplifyCase :: String -> TypedTerm Term -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
simplifyCase cname = termCase cname Dependencies.simplifyTerm

-- | Test cases for term simplification (beta reduction)
simplifyTermGroup :: TypedTerm TestGroup
simplifyTermGroup = subgroup "simplifyTerm" [
    simplifyCase "const application with literal"
      (apply (lambda "x" (string "foo")) (int32 42))
      (string "foo"),

    simplifyCase "identity application"
      (apply
        (lambda "x" (list [var "x", var "x"]))
        (var "y"))
      (list [var "y", var "y"]),

    simplifyCase "unused parameter"
      (apply (lambda "x" (string "foo")) (var "y"))
      (string "foo"),

    simplifyCase "nested lambda applications"
      (apply
        (lambda "x"
          (apply
            (lambda "a" (list [string "foo", var "a"]))
            (var "x")))
        (var "y"))
      (list [string "foo", var "y"])]

-- | Universal sortBindingsCase: applies topologicalSortBindingMap and shows result
sortBindingsCase :: String -> TypedTerm [(Name, Term)] -> TypedTerm [[(Name, Term)]] -> TypedTerm TestCaseWithMetadata
sortBindingsCase cname bindings expected = universalCase cname
  (showBindingGroups (Dependencies.topologicalSortBindingMap @@ Maps.fromList bindings))
  (showBindingGroups expected)
  where
    showBindingGroups :: TypedTerm [[(Name, Term)]] -> TypedTerm String
    showBindingGroups groups = PrintCore.list_ @@ showGroupFn @@ groups
    showGroupFn :: TypedTerm ([(Name, Term)] -> String)
    showGroupFn = Phantoms.lambda "group" $ PrintCore.list_ @@ showBindingFn @@ Phantoms.var "group"
    showBindingFn :: TypedTerm ((Name, Term) -> String)
    showBindingFn = Phantoms.lambda "pair" $ Strings.concat (Phantoms.list [
      Phantoms.string "(",
      Core.unName (Pairs.first (Phantoms.var "pair")),
      Phantoms.string ", ",
      PrintCore.term @@ Pairs.second (Phantoms.var "pair"),
      Phantoms.string ")"])

-- | Test cases for topological sort of bindings
-- The function topologicalSortBindingMap takes a map of (name -> term) bindings
-- and returns groups of bindings in topological order, where each group contains
-- mutually recursive bindings (strongly connected components).
topologicalSortBindingsGroup :: TypedTerm TestGroup
topologicalSortBindingsGroup = subgroup "topologicalSortBindings" [
    sortBindingsCase "isolated bindings"
      (Phantoms.list [
        Phantoms.pair (nm "a") (string "foo"),
        Phantoms.pair (nm "b") (string "bar")])
      (Phantoms.list [
        Phantoms.list [Phantoms.pair (nm "a") (string "foo")],
        Phantoms.list [Phantoms.pair (nm "b") (string "bar")]]),

    sortBindingsCase "single recursive binding"
      (Phantoms.list [
        Phantoms.pair (nm "a") (list [var "a"])])
      (Phantoms.list [
        Phantoms.list [Phantoms.pair (nm "a") (list [var "a"])]]),

    sortBindingsCase "mutually recursive bindings"
      (Phantoms.list [
        Phantoms.pair (nm "a") (list [var "b"]),
        Phantoms.pair (nm "b") (list [var "a"])])
      (Phantoms.list [
        Phantoms.list [
          Phantoms.pair (nm "a") (list [var "b"]),
          Phantoms.pair (nm "b") (list [var "a"])]]),

    sortBindingsCase "mixed bindings"
      (Phantoms.list [
        Phantoms.pair (nm "a") (var "b"),
        Phantoms.pair (nm "b") (list [var "a", var "c"]),
        Phantoms.pair (nm "c") (string "foo"),
        Phantoms.pair (nm "d") (string "bar")])
      (Phantoms.list [
        Phantoms.list [Phantoms.pair (nm "c") (string "foo")],
        Phantoms.list [
          Phantoms.pair (nm "a") (var "b"),
          Phantoms.pair (nm "b") (list [var "a", var "c"])],
        Phantoms.list [Phantoms.pair (nm "d") (string "bar")]]),

    sortBindingsCase "type-annotated binding is dependency-free"
      (Phantoms.list [
        Phantoms.pair (nm "a") (annotatedStringWithTypeKey (var "b")),
        Phantoms.pair (nm "b") (string "bar")])
      (Phantoms.list [
        Phantoms.list [Phantoms.pair (nm "a") (annotatedStringWithTypeKey (var "b"))],
        Phantoms.list [Phantoms.pair (nm "b") (string "bar")]])]

-- | Wrap a term with a 'keyType' annotation, so hasTypeAnnotation's True branch fires
-- and the binding is treated as dependency-free during topological sort, even though
-- its subject term references another binding.
annotatedStringWithTypeKey :: TypedTerm Term -> TypedTerm Term
annotatedStringWithTypeKey subject =
  annots (Phantoms.map (M.fromList [(Phantoms.asTerm Constants.keyType, string "someType")])) subject

-- | Render an Either Error value as "error" on failure, or via the given function on success
showResult :: (TypedTerm a -> TypedTerm String) -> TypedTerm (Either Error a) -> TypedTerm String
showResult showFn result = Eithers.either
  (Phantoms.constant (Phantoms.string "error"))
  (Phantoms.lambda "v" (showFn (Phantoms.var "v")))
  result

-- | A fixed marker for successful results whose exact value is not under test
okResult :: TypedTerm a -> TypedTerm String
okResult _ = Phantoms.string "ok"

showType :: TypedTerm Type -> TypedTerm String
showType t = PrintCore.type_ @@ t

-- | A graph whose bound terms are the given (name, term) pairs
graphOf :: [(String, TypedTerm Term)] -> TypedTerm Graph
graphOf bindings = graphOfWithSchema [] bindings

-- | A graph with the given schema types and bound terms
graphOfWithSchema :: [(String, TypedTerm Type)] -> [(String, TypedTerm Term)] -> TypedTerm Graph
graphOfWithSchema schema bindings = Lexical.elementsToGraph
  @@ Phantoms.asTerm Lexical.emptyGraph
  @@ Phantoms.map (M.fromList [(nm n, monoScheme t) | (n, t) <- schema])
  @@ Phantoms.list [Core.binding (nm n) t Phantoms.nothing | (n, t) <- bindings]

monoScheme :: TypedTerm Type -> TypedTerm TypeScheme
monoScheme t = Core.typeScheme (Phantoms.list ([] :: [TypedTerm Name])) t (Phantoms.map M.empty)

-- | Two aliases that refer to each other
cyclicAliases :: [(String, TypedTerm Type)]
cyclicAliases = [("A", T.var "B"), ("B", T.var "A")]

-- | Two bindings whose bodies are variables referring to each other
cyclicBindings :: [(String, TypedTerm Term)]
cyclicBindings = [("x", var "y"), ("y", var "x")]

-- | Test cases for the visited-set guards: a cycle is an error rather than non-termination
cycleGuardsGroup :: TypedTerm TestGroup
cycleGuardsGroup = subgroup "cycle guards" [
    universalCase "inlineType: cyclic aliases are an error"
      (showResult showType (Dependencies.inlineType @@ Phantoms.map (M.fromList [(nm n, t) | (n, t) <- cyclicAliases]) @@ T.var "A"))
      (Phantoms.string "error"),

    universalCase "inlineType: an acyclic alias is inlined"
      (showResult showType (Dependencies.inlineType @@ Phantoms.map (M.fromList [(nm "A", T.int32)]) @@ T.var "A"))
      (showType T.int32),

    universalCase "replaceTypedefs: cyclic aliases are an error"
      (showResult showType (Dependencies.replaceTypedefs @@ Phantoms.map (M.fromList [(nm n, monoScheme t) | (n, t) <- cyclicAliases]) @@ T.var "A"))
      (Phantoms.string "error"),

    universalCase "replaceTypedefs: an acyclic alias is replaced"
      (showResult showType (Dependencies.replaceTypedefs @@ Phantoms.map (M.fromList [(nm "A", monoScheme T.int32)]) @@ T.list (T.var "A")))
      (showType (T.list T.int32)),

    universalCase "stripAndDereferenceTerm: cyclic variables are an error"
      (showResult showTerm (Lexical.stripAndDereferenceTerm @@ graphOf cyclicBindings @@ var "x"))
      (Phantoms.string "error"),

    universalCase "stripAndDereferenceTerm: an acyclic chain is followed"
      (showResult showTerm (Lexical.stripAndDereferenceTerm @@ graphOf [("x", var "y"), ("y", int32 1)] @@ var "x"))
      (showTerm (int32 1)),

    universalCase "stripAndDereferenceTermEither: cyclic variables are an error"
      (showResult showTerm (Lexical.stripAndDereferenceTermEither @@ graphOf cyclicBindings @@ var "x"))
      (Phantoms.string "error"),

    universalCase "stripAndDereferenceTermEither: an acyclic chain is followed"
      (showResult showTerm (Lexical.stripAndDereferenceTermEither @@ graphOf [("x", var "y"), ("y", int32 1)] @@ var "x"))
      (showTerm (int32 1)),

    universalCase "resolveTerm: cyclic variables are an error"
      (showResult okResult (Lexical.resolveTerm @@ graphOf cyclicBindings @@ nm "x"))
      (Phantoms.string "error"),

    universalCase "resolveTerm: an acyclic chain resolves"
      (showResult okResult (Lexical.resolveTerm @@ graphOf [("x", var "y"), ("y", int32 1)] @@ nm "x"))
      (Phantoms.string "ok"),

    universalCase "dereferenceSchemaType: cyclic aliases are an error"
      (showResult okResult (Lexical.dereferenceSchemaType @@ nm "A" @@ Phantoms.map (M.fromList [(nm n, monoScheme t) | (n, t) <- cyclicAliases])))
      (Phantoms.string "error"),

    universalCase "dereferenceSchemaType: an acyclic alias resolves"
      (showResult okResult (Lexical.dereferenceSchemaType @@ nm "A" @@ Phantoms.map (M.fromList [(nm "A", monoScheme T.int32)])))
      (Phantoms.string "ok"),

    universalCase "matchUnion: cyclic variables are an error"
      (showResult showTerm (Lexical.matchUnion
        @@ graphOf cyclicBindings
        @@ nm "T"
        @@ Phantoms.list ([] :: [TypedTerm (Name, Term -> Either Error Term)])
        @@ var "x"))
      (Phantoms.string "error"),

    universalCase "fieldTypes: cyclic type references are an error"
      (showResult okResult (Resolution.fieldTypes
        @@ Phantoms.asTerm Lexical.emptyInferenceContext
        @@ graphOfWithSchema cyclicAliases []
        @@ T.var "A"))
      (Phantoms.string "error"),

    universalCase "instantiateTemplate: a self-referential type is an error"
      (showResult okResult (Templates.instantiateTemplate
        @@ Phantoms.asTerm Lexical.emptyInferenceContext
        @@ Phantoms.boolean True
        @@ Phantoms.map (M.fromList [(nm "A", T.var "A")])
        @@ nm "A"
        @@ T.var "A"))
      (Phantoms.string "error"),

    universalCase "adaptFloatType: an unsupported type with no supported alternative is an error"
      (showResult okResult (Adapt.adaptFloatType
        @@ noFloatConstraints
        @@ Core.floatTypeFloat32))
      (Phantoms.string "error")]
  where
    noFloatConstraints :: TypedTerm LanguageConstraints
    noFloatConstraints = Phantoms.record _LanguageConstraints [
      _LanguageConstraints_literalVariants Phantoms.>>: Phantoms.set ([] :: [TypedTerm LiteralVariant]),
      _LanguageConstraints_floatTypes Phantoms.>>: Phantoms.set ([] :: [TypedTerm FloatType]),
      _LanguageConstraints_integerTypes Phantoms.>>: Phantoms.set ([] :: [TypedTerm IntegerType]),
      _LanguageConstraints_termVariants Phantoms.>>: Phantoms.set ([] :: [TypedTerm TermVariant]),
      _LanguageConstraints_typeVariants Phantoms.>>: Phantoms.set ([] :: [TypedTerm TypeVariant]),
      _LanguageConstraints_types Phantoms.>>: Phantoms.constant (Phantoms.boolean True)]
