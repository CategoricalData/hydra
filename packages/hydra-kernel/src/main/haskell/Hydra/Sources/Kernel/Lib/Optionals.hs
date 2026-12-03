-- | Primitive declarations for the hydra.core.lib.optionals namespace.
{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Kernel.Lib.Optionals where

import Hydra.Kernel
import qualified Hydra.Core.Overlay.Haskell.Bootstrap         as Bootstrap
import qualified Hydra.Core.Dsl.Lib.Lists    as Lists
import qualified Hydra.Core.Dsl.Lib.Optionals as Optionals
import qualified Hydra.Core.Dsl.Lib.Sets     as Sets
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms     as Phantoms hiding (apply, compose, map, match)
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types             as Types
import           Hydra.Sources.Kernel.Types.All
import           Prelude hiding ((++), map)
import qualified Data.Set                    as S


ns :: ModuleName
ns = ModuleName "hydra.core.lib.optionals"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = DefinitionPrimitive <$> definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> kernelTypesModuleNames,
            moduleMetadata = descriptionMetadataWithComments (Just "Primitives in the hydra.core.lib.optionals module.") [
              "The optional type is Hydra's presence/absence type: a value of optional<t> is either\
              \ given(x), carrying a value x of type t, or none, carrying nothing.",
              "The optional type is a monad, and this module provides the full monad row -- given (the\
              \ unit), map, apply, bind, and compose -- together with elimination (match), predicates, and\
              \ traversal."]}
  where
    definitions = [apply, bind, compose, foldList, given, givens, isGiven, isNone,
                   map, mapList, mapOptional, mapSet, match, toList, withDefault]

define :: String -> String -> TermSignature -> [String] -> PrimitiveDefinition
define = primitiveInModule module_

defineWithDefault :: String -> String -> TermSignature -> [String] -> TypedTerm a -> PrimitiveDefinition
defineWithDefault = primitiveWithDefaultInModule module_

-- Shared type variables
tx, ty, tz :: Type
tx = Types.var "x"
ty = Types.var "y"
tz = Types.var "z"

apply :: PrimitiveDefinition
apply = availableSince "0.15" $ withProvisions [
  requirement "appliesFunctionWhenBothGiven"
    "apply returns given of the function applied to the value when both the function and the\
    \ argument are given, and none when either side is none."]
  $ defineWithDefault "apply" "Applicative apply for optionals: combine an optional function and an optional argument."
  (sigWithParams [("mf", "the optional function"), ("mx", "the optional argument")] $ TypeScheme [Name "x", Name "y"]
    (Types.optional (tx Types.~> ty) Types.~> Types.optional tx Types.~> Types.optional ty)
    mempty)
  ["apply(mf, mx) returns given(f x) when mf is given(f) and mx is given(x), and none if either is\
  \ none.",
   "The applicative apply for optionals; threads a function-in-context with a value-in-context.",
   "Total. Corresponds to Haskell's (<*>) :: Maybe (a -> b) -> Maybe a -> Maybe b."]
  ("mf" ~> "mx" ~> Optionals.bind (var "mf")
    ("f" ~> Optionals.map ("x" ~> var "f" @@ var "x") (var "mx")))

bind :: PrimitiveDefinition
bind = availableSince "0.15" $ withProvisions [
  requirement "chainsOnGivenPropagatesNone"
    "bind applies the continuation to the contained value when the optional is given,\
    \ returning the continuation's own result; when the optional is none, bind returns none\
    \ without invoking the continuation."]
  $ defineWithDefault "bind" "Monadic bind for optionals."
  (sigWithParams [("m", "the optional value to bind"), ("f", "the continuation to apply to the contained value")] $ TypeScheme [Name "x", Name "y"]
    (Types.optional tx Types.~> (tx Types.~> Types.optional ty) Types.~> Types.optional ty)
    mempty)
  ["bind(m, f) returns f(x) when m is given(x), and none when m is none.",
   "The monadic bind for optionals; used to chain computations that may be absent.",
   "Total. Corresponds to Haskell's (>>=) :: Maybe a -> (a -> Maybe b) -> Maybe b."]
  ("m" ~> "f" ~> Optionals.match (var "m") nothing (var "f"))

compose :: PrimitiveDefinition
compose = availableSince "0.15" $ withProvisions [
  requirement "kleisliComposesShortCircuitingOnNone"
    "compose(f, g, x) applies f to x, then g to the result of f, short-circuiting to none as\
    \ soon as either stage yields none."]
  $ defineWithDefault "compose" "Kleisli composition for optionals."
  (sigWithParams [("f", "the first Kleisli arrow"), ("g", "the second Kleisli arrow"), ("x", "the value to apply the composition to")] $ TypeScheme [Name "x", Name "y", Name "z"]
    ((tx Types.~> Types.optional ty) Types.~> (ty Types.~> Types.optional tz) Types.~> tx Types.~> Types.optional tz)
    mempty)
  ["compose(f, g, x) returns the Kleisli composition of f and g applied to x: bind(f(x), g).",
   "If either f or the second stage produces none, the result is none.",
   "Total. Corresponds to Haskell's Kleisli composition for Maybe, (>=>) :: (a -> Maybe b) -> (b ->\
   \ Maybe c) -> a -> Maybe c."]
  ("f" ~> "g" ~> "x" ~> Optionals.bind (var "f" @@ var "x") (var "g"))

foldList :: PrimitiveDefinition
foldList = availableSince "0.17.6" $ defineWithDefault "foldList" "Left-fold over a list with an optional-returning function, short-circuiting on none."
  (sigWithParams [("f", "the optional-returning step function"), ("acc", "the initial accumulator"), ("xs", "the list to fold over")] $ TypeScheme [Name "x", Name "y"]
    ((tx Types.~> ty Types.~> Types.optional tx) Types.~> tx Types.~> Types.list ty Types.~> Types.optional tx)
    mempty)
  ["foldList(f, acc, xs) folds f over xs from the left, iterating while each application yields given,\
  \ and returns none as soon as any step yields none. If every element is processed, the result is\
  \ given of the final accumulator.",
   "foldList(f, acc, xs) is lists.foldl(\\m y -> bind(m, \\x -> f(x, y)), given(acc), xs); this defining\
  \ equation is the specification, and the default implementation.",
   "Total. Corresponds to a short-circuiting foldM specialised to optional."]
  ("f" ~> "acc" ~> "xs" ~>
    Lists.foldl
      ("m" ~> "y" ~> Optionals.bind (var "m") ("x" ~> var "f" @@ var "x" @@ var "y"))
      (Optionals.given (var "acc"))
      (var "xs"))

given :: PrimitiveDefinition
given = availableSince "0.17.6" $ withProvisions [
  requirement "wrapsValueAsPresent"
    "given wraps a value as the present variant of an optional, for any value type including\
    \ integers and strings."]
  $ define "given" "Wrap a value in given."
  (sigWithParams [("x", "the value to wrap in given")] $ TypeScheme [Name "x"] (tx Types.~> Types.optional tx) mempty)
  ["given(x) is the optional value containing x.",
   "The constructor for the present case of an optional value.",
   "Total. Corresponds to Haskell's Just :: a -> Maybe a."]

givens :: PrimitiveDefinition
givens = availableSince "0.17.6" $ withComments [
  "Renamed from hydra.lib.optionals.cat."]
  $ withProvisions [
  requirement "keepsPresentValuesPreservingOrder"
    "givens returns the list of contained values from every given element of the input list,\
    \ in original order, discarding none elements; an all-none or empty input list yields the\
    \ empty list."]
  $ defineWithDefault "givens" "Concatenate optionals, keeping only the present values."
  (sigWithParams [("xs", "the list of optionals to concatenate")] $ TypeScheme [Name "x"]
    (Types.list (Types.optional tx) Types.~> Types.list tx)
    mempty)
  ["givens(xs) returns the list of contained values from given elements of xs, in original order; none\
  \ elements are discarded.",
   "Total. Corresponds to Haskell's Data.Maybe.catMaybes :: [Maybe a] -> [a]."]
  ("xs" ~> Lists.foldr
    ("m" ~> "acc" ~> Optionals.match (var "m")
      (var "acc" :: TypedTerm [a])
      ("v" ~> Lists.cons (var "v") (var "acc")))
    (list ([] :: [TypedTerm a]))
    (var "xs"))

isGiven :: PrimitiveDefinition
isGiven = availableSince "0.15" $ withProvisions [
  requirement "testsPresentVariant"
    "isGiven returns true exactly when the optional is the given variant, and false for\
    \ none."]
  $ defineWithDefault "isGiven" "Test whether an optional is present (given)."
  (sigWithParams [("m", "the optional to test")] $ TypeScheme [Name "x"] (Types.optional tx Types.~> Types.boolean) mempty)
  ["isGiven(m) returns true iff m is a given variant.",
   "Total. Corresponds to Haskell's Data.Maybe.isJust :: Maybe a -> Bool."]
  ("m" ~> Optionals.match (var "m") false ("_" ~> true))

isNone :: PrimitiveDefinition
isNone = availableSince "0.15" $ withProvisions [
  requirement "testsAbsentVariant"
    "isNone returns true exactly when the optional is the none variant, and false for given."]
  $ defineWithDefault "isNone" "Test whether an optional is absent (none)."
  (sigWithParams [("m", "the optional to test")] $ TypeScheme [Name "x"] (Types.optional tx Types.~> Types.boolean) mempty)
  ["isNone(m) returns true iff m is the none variant.",
   "Total. Corresponds to Haskell's Data.Maybe.isNothing :: Maybe a -> Bool."]
  ("m" ~> Optionals.match (var "m") true ("_" ~> false))

map :: PrimitiveDefinition
map = availableSince "0.15" $ withProvisions [
  requirement "mapsGivenLeavesNoneUnchanged"
    "map applies the given function to the contained value when the optional is given, and\
    \ leaves none completely unchanged."]
  $ defineWithDefault "map" "Map a function over an optional."
  (sigWithParams [("f", "the function to apply to the contained value"), ("m", "the optional to map over")] $ TypeScheme [Name "x", Name "y"]
    ((tx Types.~> ty) Types.~> Types.optional tx Types.~> Types.optional ty)
    mempty)
  ["map(f, m) returns given(f x) when m is given(x), and none when m is none.",
   "The functor instance for optionals.",
   "Total. Corresponds to Haskell's fmap :: (a -> b) -> Maybe a -> Maybe b."]
  ("f" ~> "m" ~> Optionals.match (var "m") nothing ("x" ~> just (var "f" @@ var "x")))

mapList :: PrimitiveDefinition
mapList = availableSince "0.17.6" $ defineWithDefault "mapList" "Traverse a list in the optional monad."
  (sigWithParams [("f", "the optional-returning function to apply to each element"), ("xs", "the list to traverse")] $ TypeScheme [Name "x", Name "y"]
    ((tx Types.~> Types.optional ty) Types.~> Types.list tx Types.~> Types.optional (Types.list ty))
    mempty)
  ["mapList(f, xs) applies f to each element of xs. If every application yields given, the result is\
  \ given of the list of contained values, in their original order. The result is none as soon as any\
  \ application yields none.",
   "Total. Corresponds to Haskell's traverse :: (a -> Maybe b) -> [a] -> Maybe [b]."]
  ("f" ~> "xs" ~>
    Lists.foldr
      ("x" ~> "acc" ~>
        Optionals.bind (var "f" @@ var "x") $
          "y" ~> Optionals.map ("ys" ~> Lists.cons (var "y") (var "ys")) (var "acc"))
      (Optionals.given (list ([] :: [TypedTerm b])))
      (var "xs"))

mapOptional :: PrimitiveDefinition
mapOptional = withProvisions [
  requirement "filtersAndTransformsKeepingGiven"
    "mapOptional applies the given partial (optional-returning) function to each element of the\
    \ input list and returns the list of contained values from every given result, in original\
    \ order, discarding elements for which the function returned none; an input that yields no\
    \ given results, or an empty input list, produces the empty list."]
  $ deprecatedSince "0.18" "hydra.core.lib.lists.mapGivens" $ defineWithDefault "mapOptional" "Map a partial function over a list, keeping only the present results."
  (sigWithParams [("f", "the partial function to apply to each element"), ("xs", "the list to map over")] $ TypeScheme [Name "x", Name "y"]
    ((tx Types.~> Types.optional ty) Types.~> Types.list tx Types.~> Types.list ty)
    mempty)
  ["mapOptional(f, xs) applies f to each element of xs and returns the list of contained values from given\
  \ results in original order; none results are discarded.",
   "Total. Corresponds to Haskell's Data.Maybe.mapMaybe :: (a -> Maybe b) -> [a] -> [b]."]
  ("f" ~> "xs" ~> Optionals.givens (Lists.map (var "f") (var "xs")))

mapSet :: PrimitiveDefinition
mapSet = availableSince "0.17.6" $ defineWithDefault "mapSet" "Traverse a set in the optional monad."
  (sigWithParams [("f", "the optional-returning function to apply to each element"), ("s", "the set to traverse")] $ Types.polyConstrained [("x", [Name "ordering"]), ("y", [Name "ordering"])]
    ((tx Types.~> Types.optional ty) Types.~> Types.set tx Types.~> Types.optional (Types.set ty)))
  ["mapSet(f, s) applies f to each element of s. If every application yields given, the result is given\
  \ of the set of contained values, deduplicated by the result type's ordering. The result is none as\
  \ soon as any application yields none.",
   "Requires 'ordering' constraints on both element types (the set type contract).",
   "Total. Corresponds to a traverse-style operation specialised to Set in the Maybe monad."]
  (("f" ~> "s" ~>
    Optionals.map
      ("ys" ~> (Sets.fromList (var "ys") :: TypedTerm (S.Set Int)))
      (Lists.foldr
        ("x" ~> "acc" ~>
          Optionals.bind (var "f" @@ var "x") $
            "y" ~> Optionals.map ("ys" ~> Lists.cons (var "y") (var "ys")) (var "acc"))
        (Optionals.given (list ([] :: [TypedTerm Int])))
        (Sets.toList (var "s" :: TypedTerm (S.Set Int))))) :: TypedTerm ((Int -> Maybe Int) -> S.Set Int -> Maybe (S.Set Int)))

-- The default value (position 1) is lazy: it is only evaluated when the optional is empty.
match :: PrimitiveDefinition
match = availableSince "0.15" $ withProvisions [
  requirement "eliminatesByVariant"
    "match returns the result of applying the given function to the contained value when the\
    \ optional is given, and returns the default value unevaluated-until-needed when the\
    \ optional is none."]
  $ define "match" "The fundamental eliminator for the optional type, scrutinee-first."
  (markLazyParams [1] $ sigWithParams [("m", "the optional value to eliminate"), ("def", "the value to return when the optional is none"), ("f", "the function to apply to the contained value when the optional is given")] $ TypeScheme [Name "x", Name "y"]
    (Types.optional tx Types.~> ty Types.~> (tx Types.~> ty) Types.~> ty)
    mempty)
  ["match(m, def, f) returns f(x) when m is given(x), and def when m is none.",
   "The fundamental eliminator for the optional type; every other primitive in this namespace can be\
   \ derived from it. The optional value is the first argument, matching the convention for\
   \ case-statement-like elimination.",
   "Total. Argument order is (m, def, f) rather than Haskell's maybe :: (def, f, m)."]

toList :: PrimitiveDefinition
toList = availableSince "0.15" $ withProvisions [
  requirement "convertsGivenToSingletonNoneToEmpty"
    "toList converts a given value to a one-element list containing it, and none to the empty\
    \ list."]
  $ defineWithDefault "toList" "Convert an optional to a list: given x maps to [x], none to []."
  (sigWithParams [("m", "the optional to convert")] $ TypeScheme [Name "x"] (Types.optional tx Types.~> Types.list tx) mempty)
  ["toList(m) returns [x] when m is given(x), and the empty list when m is none.",
   "Total. Corresponds to Haskell's Data.Maybe.maybeToList :: Maybe a -> [a]."]
  ("m" ~> Optionals.match (var "m")
    (list ([] :: [TypedTerm a]))
    ("x" ~> list [var "x"]))

withDefault :: PrimitiveDefinition
withDefault = availableSince "0.17.6" $ withComments [
  "Renamed from hydra.lib.optionals.fromOptional."]
  $ withProvisions [
  requirement "returnsContainedValueOrDefault"
    "withDefault returns the contained value when the optional is given, and the supplied\
    \ default when the optional is none."]
  $ defineWithDefault "withDefault" "Return the value contained in an optional, falling back to a default if absent."
  (markLazyParams [0] $ sigWithParams [("def", "the default value to return when the optional is none"), ("m", "the optional to unwrap")] $ TypeScheme [Name "x"]
    (tx Types.~> Types.optional tx Types.~> tx)
    mempty)
  ["withDefault(def, m) returns x when m is given(x), and def when m is none.",
   "Total. Corresponds to Haskell's Data.Maybe.fromMaybe :: a -> Maybe a -> a."]
  ("def" ~> "m" ~> Optionals.match (var "m") (var "def" :: TypedTerm a) ("x" ~> var "x"))
