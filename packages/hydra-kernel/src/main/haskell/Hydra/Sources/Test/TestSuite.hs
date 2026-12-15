-- | Complete test suite combining all Hydra test groups

module Hydra.Sources.Test.TestSuite where

-- Standard imports for deep DSL tests (produces TypedTerm a with specific types)
import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                 as Testing
import Hydra.Core.Overlay.Haskell.Dsl.Phantoms                as Phantoms hiding ((++))
import Hydra.Sources.Kernel.Types.All
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core          as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types         as T
import qualified Hydra.Sources.Test.TestGraph as TestGraph
import qualified Hydra.Sources.Test.TestTerms as TestTerms
import qualified Hydra.Sources.Test.TestTypes as TestTypes
import qualified Data.List                    as L
import qualified Data.Map                     as M

-- Test module imports
import qualified Hydra.Sources.Test.Lib.Chars as Chars
import qualified Hydra.Sources.Test.Lib.Effects as Effects
import qualified Hydra.Sources.Test.Lib.Eithers as Eithers
import qualified Hydra.Sources.Test.Lib.Equality as Equality
import qualified Hydra.Sources.Test.Lib.Files as Files
import qualified Hydra.Sources.Test.Lib.Functions as Functions
import qualified Hydra.Sources.Test.Lib.Hashing as Hashing
import qualified Hydra.Sources.Test.Lib.Lists as Lists
import qualified Hydra.Sources.Test.Lib.Literals as Literals
import qualified Hydra.Sources.Test.Lib.Logic as Logic
import qualified Hydra.Sources.Test.Lib.Maps as Maps
import qualified Hydra.Sources.Test.Lib.Math as Math
import qualified Hydra.Sources.Test.Lib.Optionals as Optionals
import qualified Hydra.Sources.Test.Lib.Ordering as LibOrdering
import qualified Hydra.Sources.Test.Annotations as Annotations
import qualified Hydra.Sources.Test.Ordering as Ordering
import qualified Hydra.Sources.Test.Lib.Pairs as Pairs
import qualified Hydra.Sources.Test.Lib.Regex as Regex
import qualified Hydra.Sources.Test.Lib.Sets as Sets
import qualified Hydra.Sources.Test.Lib.Strings as Strings
import qualified Hydra.Sources.Test.Lib.System as System
import qualified Hydra.Sources.Test.Lib.Text as Text
import qualified Hydra.Sources.Test.Checking.All as CheckingAll
import qualified Hydra.Sources.Test.Checking.Advanced as CheckingAdvanced
import qualified Hydra.Sources.Test.Checking.AlgebraicTypes as CheckingAlgebraicTypes
import qualified Hydra.Sources.Test.Checking.Collections as CheckingCollections
import qualified Hydra.Sources.Test.Checking.Failures as CheckingFailures
import qualified Hydra.Sources.Test.Checking.Fundamentals as CheckingFundamentals
import qualified Hydra.Sources.Test.Checking.NominalTypes as CheckingNominalTypes
import qualified Hydra.Sources.Test.EtaExpansion as EtaExpansion
import qualified Hydra.Sources.Test.Formatting as Formatting
import qualified Hydra.Sources.Test.Generation as Generation
import qualified Hydra.Sources.Test.Inference.All as InferenceAll
import qualified Hydra.Sources.Test.Inference.AlgebraicTypes as InferenceAlgebraicTypes
import qualified Hydra.Sources.Test.Inference.AlgorithmW as InferenceAlgorithmW
import qualified Hydra.Sources.Test.Inference.Annotations as InferenceAnnotations
import qualified Hydra.Sources.Test.Inference.Failures as InferenceFailures
import qualified Hydra.Sources.Test.Inference.Fundamentals as InferenceFundamentals
import qualified Hydra.Sources.Test.Inference.Idempotence as InferenceIdempotence
import qualified Hydra.Sources.Test.Inference.KernelExamples as InferenceKernelExamples
import qualified Hydra.Sources.Test.Inference.Classes as InferenceClasses
import qualified Hydra.Sources.Test.Inference.NominalTypes as InferenceNominalTypes
import qualified Hydra.Sources.Test.Json.Parser as JsonParser
import qualified Hydra.Sources.Test.Json.Roundtrip as JsonRoundtrip
import qualified Hydra.Sources.Test.Json.Writer as JsonWriter
import qualified Hydra.Sources.Test.Json.Yaml as JsonYaml
import qualified Hydra.Sources.Test.Names as Names
import qualified Hydra.Sources.Test.Hoisting.All as HoistingAll
import qualified Hydra.Sources.Test.Hoisting.Cases as HoistingCases
import qualified Hydra.Sources.Test.Hoisting.Let as HoistingLet
import qualified Hydra.Sources.Test.Dependencies as Dependencies
import qualified Hydra.Sources.Test.Differentiation as Differentiation
import qualified Hydra.Sources.Test.Query as Query
import qualified Hydra.Sources.Test.Reduction as Reduction
import qualified Hydra.Sources.Test.Rewriting as Rewriting
import qualified Hydra.Sources.Test.Serialization as Serialization
import qualified Hydra.Sources.Test.Sorting as Sorting
import qualified Hydra.Sources.Test.Strip as Strip
import qualified Hydra.Sources.Test.Subterms as Subterms
import qualified Hydra.Sources.Test.Substitution as Substitution
import qualified Hydra.Sources.Test.Syntax as Syntax
import qualified Hydra.Sources.Test.Unification as Unification
import qualified Hydra.Sources.Test.Validate.All as ValidateAll
import qualified Hydra.Sources.Test.Validate.Core as ValidateCore
import qualified Hydra.Sources.Test.Validate.Packaging as ValidatePackaging
import qualified Hydra.Sources.Test.Validate.Totality as ValidateTotality
import qualified Hydra.Sources.Test.Variables as Variables


ns :: ModuleName
ns = ModuleName "hydra.core.test.testSuite"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> (namespaces ++ kernelTypesModuleNames),
            moduleMetadata = descriptionMetadata (Just ("Hydra's common test suite, which is designed to run identically in each Hydra implementation;"
      <> " the criterion for a true Hydra implementation is that all test cases pass."))}
  where
    definitions = [Phantoms.toDefinition allTests]
    namespaces = fst <$> testPairs

allTests :: TypedTermDefinition TestGroup
allTests = definitionInModule module_ "allTests" $
    doc "The group of all common tests" $
    Testing.testGroup (string "common") nothing (list subgroups) (list ([] :: [TypedTerm TestCaseWithMetadata]))
  where
    subgroups = snd <$> testPairs

libPairs :: [(ModuleName, TypedTermDefinition TestGroup)]
libPairs = [
  (Chars.ns, Chars.allTests),
  (Effects.ns, Effects.allTests),
  (Eithers.ns, Eithers.allTests),
  (Equality.ns, Equality.allTests),
  (Files.ns, Files.allTests),
  (Functions.ns, Functions.allTests),
  (Hashing.ns, Hashing.allTests),
  (Lists.ns, Lists.allTests),
  (Literals.ns, Literals.allTests),
  (Logic.ns, Logic.allTests),
  (Maps.ns, Maps.allTests),
  (Math.ns, Math.allTests),
  (Optionals.ns, Optionals.allTests),
  (LibOrdering.ns, LibOrdering.allTests),
  (Pairs.ns, Pairs.allTests),
  (Regex.ns, Regex.allTests),
  (Sets.ns, Sets.allTests),
  (Strings.ns, Strings.allTests),
  (System.ns, System.allTests),
  (Text.ns, Text.allTests)]

otherPairs :: [(ModuleName, TypedTermDefinition TestGroup)]
otherPairs = [
  (Annotations.ns, Annotations.allTests),
  (CheckingAll.ns, CheckingAll.allTests),
  (Dependencies.ns, Dependencies.allTests),
  (Differentiation.ns, Differentiation.allTests),
  (EtaExpansion.ns, EtaExpansion.allTests),
  (Formatting.ns, Formatting.allTests),
  (Generation.ns, Generation.allTests),
  (HoistingAll.ns, HoistingAll.allTests),
  (InferenceAll.ns, InferenceAll.allTests),
  (JsonParser.ns, JsonParser.allTests),
  (JsonRoundtrip.ns, JsonRoundtrip.allTests),
  (JsonWriter.ns, JsonWriter.allTests),
  (JsonYaml.ns, JsonYaml.allTests),
  (Names.ns, Names.allTests),
  (Ordering.ns, Ordering.allTests),
  (Query.ns, Query.allTests),
  (Reduction.ns, Reduction.allTests),
  (Rewriting.ns, Rewriting.allTests),
  (Serialization.ns, Serialization.allTests),
  (Sorting.ns, Sorting.allTests),
  (Strip.ns, Strip.allTests),
  (Subterms.ns, Subterms.allTests),
  (Substitution.ns, Substitution.allTests),
  (Syntax.ns, Syntax.allTests),
  (Unification.ns, Unification.allTests),
  (ValidateAll.ns, ValidateAll.allTests),
  (Variables.ns, Variables.allTests)]

testPairs :: [(ModuleName, TypedTermDefinition TestGroup)]
testPairs = libPairs ++ otherPairs

-- | All test suite modules (the actual Module values)
testSuiteModules :: [Module]
testSuiteModules =
  -- Lib tests
  [Chars.module_, Effects.module_, Eithers.module_, Equality.module_, Files.module_,
   Functions.module_, Hashing.module_,
   Lists.module_, Literals.module_, Logic.module_, Maps.module_,
   Math.module_, Optionals.module_, LibOrdering.module_, Pairs.module_, Regex.module_, Sets.module_, Strings.module_,
   System.module_, Text.module_,
   -- Hoisting tests (including sub-modules)
   HoistingAll.module_, HoistingCases.module_, HoistingLet.module_,
   -- Other tests
   Annotations.module_, Dependencies.module_, Differentiation.module_, EtaExpansion.module_, Formatting.module_,
   Generation.module_,
   JsonParser.module_, JsonRoundtrip.module_, JsonWriter.module_, JsonYaml.module_,
   Names.module_,
   Reduction.module_, Rewriting.module_, Serialization.module_, Sorting.module_,
   Strip.module_, Subterms.module_, Syntax.module_, Variables.module_, Ordering.module_,
   -- Checking tests (including sub-modules)
   CheckingAll.module_,
   CheckingAdvanced.module_, CheckingAlgebraicTypes.module_, CheckingCollections.module_,
   CheckingFailures.module_, CheckingFundamentals.module_, CheckingNominalTypes.module_,
   -- Inference tests (including sub-modules)
   InferenceAll.module_,
   InferenceAlgebraicTypes.module_, InferenceAlgorithmW.module_, InferenceAnnotations.module_, InferenceClasses.module_, InferenceFailures.module_,
   InferenceFundamentals.module_, InferenceIdempotence.module_, InferenceKernelExamples.module_, InferenceNominalTypes.module_,
   -- Substitution and unification tests
   Substitution.module_, Unification.module_,
   -- Query answering tests (#867; authored in .hydra)
   Query.module_,
   -- Validation tests
   ValidateAll.module_, ValidateCore.module_, ValidatePackaging.module_, ValidateTotality.module_]
