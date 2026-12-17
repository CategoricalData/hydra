{-# LANGUAGE ScopedTypeVariables #-}

-- | Haskell test code generation in Hydra DSL.
-- This module generates HSpec-based test files for Haskell from universal test cases.

module Hydra.Sources.Haskell.Testing where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
import Hydra.Core.File (_FileExtension)
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                   as Phantoms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core                       as Core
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
import qualified Hydra.Core.Dsl.Util                       as Util
import qualified Hydra.Sources.Kernel.Terms.Constants      as Constants
import qualified Hydra.Sources.Kernel.Terms.Formatting     as Formatting
import qualified Hydra.Sources.Kernel.Terms.Lexical        as Lexical
import qualified Hydra.Sources.Kernel.Terms.Scoping        as Scoping
import qualified Hydra.Sources.Kernel.Terms.Names          as Names
import qualified Hydra.Sources.Kernel.Terms.Dependencies   as Dependencies
import qualified Hydra.Sources.Kernel.Terms.Rewriting      as Rewriting
import qualified Hydra.Sources.Kernel.Terms.Strip          as Strip
import qualified Hydra.Sources.Kernel.Terms.Predicates     as Predicates
import qualified Hydra.Sources.Kernel.Terms.Print.Errors    as PrintError
import qualified Hydra.Sources.Kernel.Types.All            as KernelTypes
import           Prelude hiding ((++))
import qualified Data.List                  as L
import qualified Data.Map                                  as M
import qualified Data.Set                                  as S

-- Additional imports
import qualified Hydra.Haskell.Syntax as H
import qualified Hydra.Sources.Haskell.Syntax as HaskellSyntax
import qualified Hydra.Sources.Haskell.Utils as HaskellUtilsSource


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_


ns :: ModuleName
ns = ModuleName "hydra.haskell.testing"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> [ModuleName "hydra.core.coders", ModuleName "hydra.core.constants", ModuleName "hydra.core.decode.model", ModuleName "hydra.core.dependencies", ModuleName "hydra.core.file", ModuleName "hydra.core.formatting", ModuleName "hydra.core.lexical", ModuleName "hydra.core.lib.eithers", ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.math", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.model", ModuleName "hydra.core.names", ModuleName "hydra.core.packaging", ModuleName "hydra.core.predicates", ModuleName "hydra.core.print.errors", ModuleName "hydra.core.rewriting", ModuleName "hydra.core.scoping", ModuleName "hydra.core.strip", ModuleName "hydra.core.testing", ModuleName "hydra.core.util", ModuleName "hydra.haskell.syntax", ModuleName "hydra.haskell.utils"],
            moduleMetadata = descriptionMetadata (Just "Haskell test code generation for HSpec-based generation tests")}
  where
    definitions = [
      toDefinition addNamespacesToNamespaces,
      toDefinition buildNamespacesForTestGroup,
      toDefinition buildTestModule,
      toDefinition collectNames,
      toDefinition collectTestCases,
      toDefinition extractEncodedTermVariableNames,
      toDefinition extractTestTerms,
      toDefinition findHaskellImports,
      toDefinition generateHaskellTestFile,
      toDefinition generateTestCase,
      toDefinition generateTestFile,
      toDefinition generateTestGroupHierarchy,
      toDefinition namespaceToModuleName]


-- | Add namespaces from a set of names to existing namespaces
addNamespacesToNamespaces :: TypedTermDefinition (ModuleNames H.ModuleName -> S.Set Name -> ModuleNames H.ModuleName)
addNamespacesToNamespaces = define "addNamespacesToNamespaces" $
  doc "Add namespaces from a set of names to existing namespaces" $
  lambda "ns0" $ lambda "names" $ lets [
    "newNamespaces">: Sets.fromList (Optionals.givens (Lists.map (asTerm Names.moduleNameOf) (Sets.toList (var "names")))),
    "toModuleName">: lambda "namespace" $
      wrap H._ModuleName (Formatting.capitalize @@ (Optionals.withDefault (unwrap _ModuleName @@ var "namespace") (Lists.last (Strings.splitOn (string ".") (unwrap _ModuleName @@ var "namespace"))))),
    "newMappings">: (Maps.fromList (Lists.map (lambda "ns_" $ pair (var "ns_") (var "toModuleName" @@ var "ns_")) (Sets.toList (var "newNamespaces" :: TypedTerm (S.Set ModuleName)))) :: TypedTerm (M.Map ModuleName H.ModuleName))] $
    record _ModuleNames [
      _ModuleNames_focus>>: project _ModuleNames _ModuleNames_focus @@ var "ns0",
      _ModuleNames_mapping>>: Maps.union (project _ModuleNames _ModuleNames_mapping @@ var "ns0") (var "newMappings" :: TypedTerm (M.Map ModuleName H.ModuleName))]


-- | Build namespaces for a test group including encoded term references
buildNamespacesForTestGroup :: TypedTermDefinition (Module -> TestGroup -> Graph -> Either String (ModuleNames H.ModuleName))
buildNamespacesForTestGroup = define "buildNamespacesForTestGroup" $
  doc "Build namespaces for a test group including encoded term references" $
  lambda "mod" $ lambda "tgroup" $ lambda "graph_" $ lets [
    "testCases_">: collectTestCases @@ var "tgroup",
    "testTerms">: Lists.concat (Lists.map (asTerm extractTestTerms) (var "testCases_")),
    "testBindings">: Lists.map
      (lambda "term" $
        record _Binding [
          _Binding_name>>: wrap _Name (string "_test_"),
          _Binding_term>>: var "term",
          _Binding_typeScheme>>: nothing])
      (var "testTerms"),
    "tempModule">: record _Module [
      _Module_name>>: Packaging.moduleName (var "mod"),
      _Module_metadata>>: project _Module _Module_metadata @@ var "mod",
      _Module_dependencies>>: project _Module _Module_dependencies @@ var "mod",
      _Module_definitions>>: Lists.map ("b" ~> Packaging.definitionTerm (Packaging.termDefinition
        (Core.bindingName $ var "b") nothing
        (Optionals.map (asTerm Scoping.typeSchemeToTermSignature) $ Core.bindingTypeScheme $ var "b")
        (Core.bindingTerm $ var "b")))
        (var "testBindings")]] $
    Eithers.bind
      (Eithers.bimap
        (lambda "e" $ PrintError.error_ @@ var "e")
        (lambda "a" $ var "a")
        (HaskellUtilsSource.namespacesForModule @@ var "tempModule" @@ asTerm Lexical.emptyInferenceContext @@ var "graph_"))
      (lambda "baseNamespaces" $ lets [
        "encodedNames">: (Sets.unions (Lists.map (lambda "t" $ extractEncodedTermVariableNames @@ var "graph_" @@ var "t") (var "testTerms")) :: TypedTerm (S.Set Name))] $
        right (addNamespacesToNamespaces @@ var "baseNamespaces" @@ var "encodedNames"))


-- | Build the complete test module for Haskell HSpec
buildTestModule :: TypedTermDefinition (Module -> TestGroup -> String -> ModuleNames H.ModuleName -> String)
buildTestModule = define "buildTestModule" $
  doc "Build the complete test module for Haskell HSpec" $
  lambda "testModule" $ lambda "testGroup" $ lambda "testBody" $ lambda "namespaces" $ lets [
    "ns_">: Packaging.moduleName (var "testModule"),
    "specNs">: wrap _ModuleName (Strings.concat2 (unwrap _ModuleName @@ var "ns_") (string "Spec")),
    "moduleNameString">: namespaceToModuleName @@ var "specNs",
    "groupName_">: project _TestGroup _TestGroup_name @@ var "testGroup",
    "domainImports">: findHaskellImports @@ var "namespaces" @@ Sets.empty,
    "standardImports">: list [
      string "import Hydra.Kernel",
      string "import qualified Test.Hspec as H",
      string "import qualified Data.List as L",
      string "import qualified Data.Map as M",
      string "import qualified Data.Set as S",
      string "import qualified Data.Maybe as Y"],
    "allImports">: Lists.concat2 (var "standardImports") (var "domainImports"),
    "header">: Strings.join (string "\n") (Lists.concat (list [
      list [
        Strings.concat2 (string "-- ") (asTerm Constants.warningAutoGeneratedFile),
        string ""],
      list [
        string "",
        Strings.concat (list [string "module ", var "moduleNameString", string " where"]),
        string ""],
      var "allImports",
      list [
        string "",
        string "spec :: H.Spec",
        Strings.concat (list [string "spec = H.describe ", Literals.printString (var "groupName_"), string " $ do"])]]))] $
    Strings.concat (list [var "header", string "\n", var "testBody", string "\n"])


-- | Collect variable names from encoded terms within a single term node
collectNames :: TypedTermDefinition (Graph -> S.Set Name -> Term -> S.Set Name)
collectNames = define "collectNames" $
  doc "Collect variable names from encoded terms within a single term node" $
  lambda "graf" $ lambda "names" $ lambda "t" $
    Logic.ifElse (Predicates.isEncodedTerm @@ (Strip.deannotateTerm @@ var "t"))
      (Eithers.either
        (lambda "_" $ var "names")
        (lambda "decodedTerm" $
          Sets.union (var "names") (Dependencies.termDependencyNames @@ true @@ true @@ true @@ var "decodedTerm"))
        (Eithers.bimap
          (lambda "_e" $ var "_e")
          (lambda "_a" $ var "_a")
          (decoderFor _Term @@ var "graf" @@ var "t")))
      (var "names")


-- | Collect all test cases from a test group (recursively)
collectTestCases :: TypedTermDefinition (TestGroup -> [TestCaseWithMetadata])
collectTestCases = define "collectTestCases" $
  doc "Collect all test cases from a test group recursively" $
  lambda "tg" $
    Lists.concat2
      (project _TestGroup _TestGroup_cases @@ var "tg")
      (Lists.concat (Lists.map (asTerm collectTestCases) (project _TestGroup _TestGroup_subgroups @@ var "tg")))


-- | Extract all variable names from term-encoded terms in a given term
extractEncodedTermVariableNames :: TypedTermDefinition (Graph -> Term -> S.Set Name)
extractEncodedTermVariableNames = define "extractEncodedTermVariableNames" $
  doc "Extract all variable names from term-encoded terms in a given term" $
  lambda "graf" $ lambda "term" $
    Rewriting.foldOverTerm @@ inject _TraversalOrder _TraversalOrder_pre unit @@ (collectNames @@ var "graf") @@ Sets.empty @@ var "term"


-- | Extract terms from a test case
extractTestTerms :: TypedTermDefinition (TestCaseWithMetadata -> [Term])
extractTestTerms = define "extractTestTerms" $
  doc "Extract input and output terms from a test case" $
  lambda "tcm" $
    list ([] :: [TypedTerm Term])


-- | Find necessary imports for Haskell based on referenced names
findHaskellImports :: TypedTermDefinition (ModuleNames H.ModuleName -> S.Set Name -> [String])
findHaskellImports = define "findHaskellImports" $
  doc "Find necessary imports for Haskell based on referenced names" $
  lambda "namespaces" $ lambda "names_" $ lets [
    "mapping_">: project _ModuleNames _ModuleNames_mapping @@ var "namespaces",
    "filtered">: Maps.filterWithKey
      (lambda "ns_" $ lambda "_v" $
        Logic.not (Equality.equal
          (Optionals.withDefault (string "") (Lists.head (Strings.splitOn (string "hydra.core.test.") (unwrap _ModuleName @@ var "ns_"))))
          (string "")))
      (var "mapping_" :: TypedTerm (M.Map ModuleName H.ModuleName))] $
    Lists.map
      (lambda "entry" $ Strings.concat (list [
        string "import qualified ",
        Strings.join (string ".") (Lists.map (asTerm Formatting.capitalize) (Strings.splitOn (string ".") (unwrap _ModuleName @@ Pairs.first (var "entry")))),
        string " as ",
        unwrap H._ModuleName @@ Pairs.second (var "entry")]))
      (Maps.toList (var "filtered" :: TypedTerm (M.Map ModuleName H.ModuleName)))


-- | Generate a Haskell test file for a test group, with type inference and namespace building
generateHaskellTestFile :: TypedTermDefinition (Module -> TestGroup -> Graph -> Either String (String, String))
generateHaskellTestFile = define "generateHaskellTestFile" $
  doc "Generate a Haskell test file for a test group, with type inference and namespace building" $
  lambda "testModule" $ lambda "testGroup" $ lambda "g" $
    Eithers.bind
      (buildNamespacesForTestGroup @@ var "testModule" @@ var "testGroup" @@ var "g")
      (lambda "namespaces" $
        generateTestFile @@ var "testModule" @@ var "testGroup" @@ var "namespaces")


-- | Generate a single HSpec test case from a universal test case
generateTestCase :: TypedTermDefinition (Int -> TestCaseWithMetadata -> Either String [String])
generateTestCase = define "generateTestCase" $
  doc "Generate a single HSpec test case from a universal test case" $
  lambda "depth" $ lambda "tcm" $ lets [
    "name_">: project _TestCaseWithMetadata _TestCaseWithMetadata_name @@ var "tcm",
    "tcase">: project _TestCaseWithMetadata _TestCaseWithMetadata_case @@ var "tcm",
    "universal">: cases _TestCase Nothing ["universal">: lambda "u" $ var "u"] @@ var "tcase",
    "actual_">: project _UniversalTestCase _UniversalTestCase_actual @@ var "universal" @@ unit,
    "expected_">: project _UniversalTestCase _UniversalTestCase_expected @@ var "universal" @@ unit] $
    right (list [
      Strings.concat (list [string "H.it ", Literals.printString (var "name_"), string " $ H.shouldBe"]),
      Strings.concat (list [string "  (", var "actual_", string ")"]),
      Strings.concat (list [string "  (", var "expected_", string ")"])])


-- | Generate a complete Haskell test file
generateTestFile :: TypedTermDefinition (Module -> TestGroup -> ModuleNames H.ModuleName -> Either String (String, String))
generateTestFile = define "generateTestFile" $
  doc "Generate a complete Haskell test file" $
  lambda "testModule" $ lambda "testGroup" $ lambda "namespaces" $
    Eithers.map
      (lambda "testBody" $ lets [
        "testModuleContent">: buildTestModule @@ var "testModule" @@ var "testGroup" @@ var "testBody" @@ var "namespaces",
        "ns_">: Packaging.moduleName (var "testModule"),
        "specNs">: wrap _ModuleName (Strings.concat2 (unwrap _ModuleName @@ var "ns_") (string "Spec")),
        "filePath">: Names.moduleNameToFilePath @@ Util.caseConventionPascal @@ (wrap _FileExtension (string "hs")) @@ var "specNs"] $
        pair (var "filePath") (var "testModuleContent"))
      (generateTestGroupHierarchy @@ int32 1 @@ var "testGroup")


-- | Generate test hierarchy preserving the structure with H.describe blocks for subgroups
generateTestGroupHierarchy :: TypedTermDefinition (Int -> TestGroup -> Either String String)
generateTestGroupHierarchy = define "generateTestGroupHierarchy" $
  doc "Generate test hierarchy preserving the structure with H.describe blocks for subgroups" $
  lambda "depth" $ lambda "testGroup" $ lets [
    "cases_">: project _TestGroup _TestGroup_cases @@ var "testGroup",
    "subgroups">: project _TestGroup _TestGroup_subgroups @@ var "testGroup",
    "indent">: Strings.fromList (Lists.replicate (Math.mul (var "depth") (int32 2)) (int32 32))] $  -- space char
    Eithers.bind
      (Eithers.mapList
        (lambda "tc" $ generateTestCase @@ var "depth" @@ var "tc")
        (var "cases_"))
      (lambda "testCaseLinesRaw" $ lets [
        "testCaseLines">: Lists.map
          (lambda "lines_" $ Lists.map (lambda "line" $ Strings.concat2 (var "indent") (var "line")) (var "lines_"))
          (var "testCaseLinesRaw"),
        "testCasesStr">: Strings.join (string "\n") (Lists.concat (var "testCaseLines"))] $
        Eithers.map
          (lambda "subgroupsStr" $
            Strings.concat (list [
              var "testCasesStr",
              Logic.ifElse (Logic.or (Equality.equal (var "testCasesStr") (string "")) (Equality.equal (var "subgroupsStr") (string "")))
                (string "")
                (string "\n"),
              var "subgroupsStr"]))
          (Eithers.map
            (lambda "blocks" $ Strings.join (string "\n") (var "blocks"))
            (Eithers.mapList
              (lambda "subgroup" $ lets [
                "groupName_">: project _TestGroup _TestGroup_name @@ var "subgroup"] $
                Eithers.map
                  (lambda "content" $
                    Strings.concat (list [
                      var "indent",
                      string "H.describe ",
                      Literals.printString (var "groupName_"),
                      string " $ do\n",
                      var "content"]))
                  (generateTestGroupHierarchy @@ Math.add (var "depth") (int32 1) @@ var "subgroup"))
              (var "subgroups"))))


-- | Convert namespace to Haskell module name
namespaceToModuleName :: TypedTermDefinition (ModuleName -> String)
namespaceToModuleName = define "namespaceToModuleName" $
  doc "Convert namespace to Haskell module name" $
  lambda "ns_" $
    Strings.join (string ".") (Lists.map (asTerm Formatting.capitalize) (Strings.splitOn (string ".") (unwrap _ModuleName @@ var "ns_")))


