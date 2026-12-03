{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Json.Extract where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                   as Phantoms hiding (opt)
import qualified Hydra.Core.Overlay.Haskell.Dsl.Annotations                     as Annotations
import qualified Hydra.Core.Overlay.Haskell.Bootstrap                       as Bootstrap
import qualified Hydra.Core.Overlay.Haskell.Dsl.LiteralTypes                    as LiteralTypes
import qualified Hydra.Core.Overlay.Haskell.Dsl.Literals                        as Literals
import qualified Hydra.Core.Dsl.Paths                  as Paths
import qualified Hydra.Core.Dsl.Ast                        as Ast
import qualified Hydra.Core.Overlay.Haskell.Dsl.Base                       as MetaBase
import qualified Hydra.Core.Dsl.Coders                     as Coders
import qualified Hydra.Core.Dsl.Util                    as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core                       as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Graph                      as Graph
import qualified Hydra.Core.Dsl.Json.Model                       as Json
import qualified Hydra.Core.Dsl.Lib.Chars                  as Chars
import qualified Hydra.Core.Dsl.Lib.Eithers                as Eithers
import qualified Hydra.Core.Dsl.Lib.Equality               as Equality
import qualified Hydra.Core.Dsl.Lib.Lists                  as Lists
import qualified Hydra.Core.Dsl.Lib.Literals               as Literals
import qualified Hydra.Core.Dsl.Lib.Logic                  as Logic
import qualified Hydra.Core.Dsl.Lib.Maps                   as Maps
import qualified Hydra.Core.Dsl.Lib.Math                   as Math
import qualified Hydra.Core.Dsl.Lib.Optionals                 as Optionals
import qualified Hydra.Core.Dsl.Lib.Pairs                  as Pairs
import qualified Hydra.Core.Dsl.Lib.Sets                   as Sets
import qualified Hydra.Core.Dsl.Packaging                     as Packaging
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms                      as MetaTerms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                    as Testing
import qualified Hydra.Core.Dsl.Topology                   as Topology
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types                      as MetaTypes
import qualified Hydra.Core.Dsl.Typing                     as Typing
import qualified Hydra.Core.Dsl.Util                       as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants                   as Variants
import qualified Hydra.Core.Overlay.Haskell.Dsl.Prims                           as Prims
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Tabular                         as Tabular
import qualified Hydra.Core.Overlay.Haskell.Dsl.Terms                           as Terms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Tests                           as Tests
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types                           as Types
import qualified Hydra.Sources.Kernel.Terms.Adapt           as Adapt
import qualified Hydra.Sources.Kernel.Terms.All            as KernelTerms
import qualified Hydra.Sources.Kernel.Terms.Annotations    as Annotations
import qualified Hydra.Sources.Kernel.Terms.Arity          as Arity
import qualified Hydra.Sources.Kernel.Terms.Checking       as Checking
import qualified Hydra.Sources.Kernel.Terms.Constants      as Constants
import qualified Hydra.Sources.Kernel.Terms.Extract.Core   as ExtractCore
import qualified Hydra.Sources.Kernel.Terms.Extract.Util   as ExtractUtil
import qualified Hydra.Sources.Kernel.Terms.Formatting     as Formatting
import qualified Hydra.Sources.Kernel.Terms.Inference      as Inference
import qualified Hydra.Sources.Kernel.Terms.Languages      as Languages
import qualified Hydra.Sources.Kernel.Terms.Lexical        as Lexical
import qualified Hydra.Sources.Kernel.Terms.Literals       as Literals
import qualified Hydra.Sources.Kernel.Terms.Names          as Names
import qualified Hydra.Sources.Kernel.Terms.Reduction      as Reduction
import qualified Hydra.Sources.Kernel.Terms.Reflect        as Reflect
import qualified Hydra.Sources.Kernel.Terms.Rewriting      as Rewriting
import qualified Hydra.Sources.Kernel.Terms.Serialization  as Serialization
import qualified Hydra.Sources.Kernel.Terms.Print.Paths as PrintPaths
import qualified Hydra.Sources.Kernel.Terms.Print.Core      as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Print.Graph     as PrintGraph
import qualified Hydra.Sources.Kernel.Terms.Print.Variants      as PrintVariants
import qualified Hydra.Sources.Kernel.Terms.Print.Typing    as PrintTyping
import qualified Hydra.Sources.Kernel.Terms.Sorting        as Sorting
import qualified Hydra.Sources.Kernel.Terms.Substitution   as Substitution
import qualified Hydra.Sources.Kernel.Terms.Templates      as Templates
import qualified Hydra.Sources.Kernel.Terms.Unification    as Unification
import qualified Hydra.Sources.Kernel.Types.All            as KernelTypes
import           Prelude hiding ((++))
import qualified Data.Int                                  as I
import qualified Data.List                                 as L
import qualified Data.Map                                  as M
import qualified Data.Scientific                           as Sci
import qualified Data.Set                                  as S
import qualified Data.Maybe                                as Y

-- Additional imports
import Hydra.Core.Json.Model
import qualified Hydra.Sources.Json.Writer as JsonWriter


ns :: ModuleName
ns = ModuleName "hydra.core.extract.json"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([moduleName JsonWriter.module_] L.++ KernelTypes.kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Utilities for extracting values from JSON objects")}
  where
    definitions = [
      toDefinition expectArray,
      toDefinition expectNumber,
      toDefinition expectObject,
      toDefinition expectString,
      toDefinition opt,
      toDefinition optArray,
      toDefinition optString,
      toDefinition require,
      toDefinition requireArray,
      toDefinition requireNumber,
      toDefinition requireString,
      toDefinition showValue]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

expectArray :: TypedTermDefinition (Value -> Either String [Value])
expectArray = define "expectArray" $
  doc "Extract an array from a JSON value, failing if the value is not an array" $
  lambda "value" $ match _Value (var "value")
    (Just $ left $ Strings.concat2 (Strings.concat2 (string "expected ") (string "JSON array")) (Strings.concat2 (string " but found ") (showValue @@ var "value"))) [
    _Value_array>>: lambda "els" $ right $ var "els"]

expectNumber :: TypedTermDefinition (Value -> Either String Sci.Scientific)
expectNumber = define "expectNumber" $
  doc "Extract a number from a JSON value, failing if the value is not a number" $
  lambda "value" $ match _Value (var "value")
    (Just $ left $ Strings.concat2 (Strings.concat2 (string "expected ") (string "JSON number")) (Strings.concat2 (string " but found ") (showValue @@ var "value"))) [
    _Value_number>>: lambda "d" $ right $ var "d"]

expectObject :: TypedTermDefinition (Value -> Either String (M.Map String Value))
expectObject = define "expectObject" $
  doc "Extract an object from a JSON value as a name-keyed map, failing if the value is not an object. Field order is not preserved; lookups are by name." $
  lambda "value" $ match _Value (var "value")
    (Just $ left $ Strings.concat2 (Strings.concat2 (string "expected ") (string "JSON object")) (Strings.concat2 (string " but found ") (showValue @@ var "value"))) [
    _Value_object>>: lambda "m" $ right $ (Maps.fromList (var "m") :: TypedTerm (M.Map String Value))]

expectString :: TypedTermDefinition (Value -> Either String String)
expectString = define "expectString" $
  doc "Extract a string from a JSON value, failing if the value is not a string" $
  lambda "value" $ match _Value (var "value")
    (Just $ left $ Strings.concat2 (Strings.concat2 (string "expected ") (string "JSON string")) (Strings.concat2 (string " but found ") (showValue @@ var "value"))) [
    _Value_string>>: lambda "s" $ right $ var "s"]

opt :: TypedTermDefinition (String -> M.Map String Value -> Maybe Value)
opt = define "opt" $
  doc "Look up an optional field in a JSON object" $
  lambdas ["fname", "m"] $ Maps.lookup (var "fname") (var "m" :: TypedTerm (M.Map String Value))

optArray :: TypedTermDefinition (String -> M.Map String Value -> Either String (Maybe [Value]))
optArray = define "optArray" $
  doc "Look up an optional array field in a JSON object" $
  lambdas ["fname", "m"] $ Optionals.match (opt @@ var "fname" @@ var "m") (right nothing) (lambda "a" $ Eithers.map (lambda "x" (just $ var "x")) $ expectArray @@ var "a")

optString :: TypedTermDefinition (String -> M.Map String Value -> Either String (Maybe String))
optString = define "optString" $
  doc "Look up an optional string field in a JSON object" $
  lambdas ["fname", "m"] $ Optionals.match (opt @@ var "fname" @@ var "m") (right nothing) (lambda "s" $ Eithers.map (lambda "x" (just $ var "x")) $ expectString @@ var "s")

require :: TypedTermDefinition (String -> M.Map String Value -> Either String Value)
require = define "require" $
  doc "Look up a required field in a JSON object, failing if not found" $
  lambdas ["fname", "m"] $ Optionals.match (Maps.lookup (var "fname") (var "m" :: TypedTerm (M.Map String Value))) (left $ Strings.concat $ list [
      string "required attribute ",
      showValue @@ (Json.valueString $ var "fname"),
      string " not found"]) (lambda "value" $ right $ var "value")

requireArray :: TypedTermDefinition (String -> M.Map String Value -> Either String [Value])
requireArray = define "requireArray" $
  doc "Look up a required array field in a JSON object" $
  lambdas ["fname", "m"] $ Eithers.bind
    (require @@ var "fname" @@ var "m")
    (asTerm expectArray)

requireNumber :: TypedTermDefinition (String -> M.Map String Value -> Either String Sci.Scientific)
requireNumber = define "requireNumber" $
  doc "Look up a required number field in a JSON object" $
  lambdas ["fname", "m"] $ Eithers.bind
    (require @@ var "fname" @@ var "m")
    (asTerm expectNumber)

requireString :: TypedTermDefinition (String -> M.Map String Value -> Either String String)
requireString = define "requireString" $
  doc "Look up a required string field in a JSON object" $
  lambdas ["fname", "m"] $ Eithers.bind
    (require @@ var "fname" @@ var "m")
    (asTerm expectString)

showValue :: TypedTermDefinition (Value -> String)
showValue = define "showValue" $
  doc "Print a JSON value as a string" $
  lambda "value" $ JsonWriter.printJson @@ var "value"
