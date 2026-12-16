{-# LANGUAGE FlexibleContexts #-}

-- | Test cases for the generation-profile evaluator in hydra.build.profiles (#851).
--
-- Mirrors bin/test/generation_profile_test.py, the tests of the Python reference reader, so the two
-- implementations are held to the same semantics. Values are rendered to strings for universalCase comparison.
module Hydra.Sources.Build.Test.Profiles where

-- Standard imports for tests
import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                 as Testing
import Hydra.Sources.Kernel.Types.All
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core          as Core
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms      as Phantoms hiding ((++))
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                ((@@))
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types         as T
import qualified Hydra.Core.Dsl.Packaging          as Packaging
import qualified Hydra.Core.Dsl.Lib.Eithers        as Eithers
import qualified Hydra.Core.Dsl.Lib.Logic          as Logic

import qualified Hydra.Sources.Build.Profiles as Profiles
import qualified Hydra.Sources.Kernel.Terms.Print.Core     as PrintCore


ns :: ModuleName
ns = ModuleName "hydra.build.test.profiles"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> [
              ModuleName "hydra.build.format", ModuleName "hydra.build.profiles",
              ModuleName "hydra.core.lib.eithers", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.model",
              ModuleName "hydra.core.packaging", ModuleName "hydra.core.print.model",
              ModuleName "hydra.core.testing"],
            moduleMetadata = descriptionMetadata (Just "Test cases for the generation-profile evaluator in hydra.build.profiles")}
  where
    definitions = [Phantoms.toDefinition allTests]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

----------------------------------------
-- Building blocks

modName :: String -> TypedTerm ModuleName
modName s = Packaging.moduleName2 (Phantoms.string s)

modNames :: [String] -> TypedTerm [ModuleName]
modNames ss = Phantoms.list (modName <$> ss)

patterns :: [String] -> TypedTerm (Maybe [String])
patterns [] = Phantoms.nothing
patterns ps = Phantoms.just (Phantoms.list (Phantoms.string <$> ps))

-- A FamilySelection record: a selector ("none", "types" or "all") with include and exclude patterns.
selection :: String -> [String] -> [String] -> TypedTerm Term
selection sel inc exc = Phantoms.record Profiles.familySelectionName [
  "select"  Phantoms.>: Phantoms.injectUnit Profiles.moduleSelectorName (Name sel),
  "include" Phantoms.>: patterns inc,
  "exclude" Phantoms.>: patterns exc]

moduleFilter :: [String] -> [String] -> TypedTerm Term
moduleFilter inc exc = Phantoms.record Profiles.moduleFilterName [
  "include" Phantoms.>: patterns inc,
  "exclude" Phantoms.>: patterns exc]

moduleScan :: Maybe (TypedTerm Term) -> TypedTerm Term
moduleScan flt = Phantoms.record Profiles.moduleScanName [
  "test" Phantoms.>: maybe Phantoms.nothing Phantoms.just flt]

aTypeDef :: String -> TypedTerm Definition
aTypeDef nm = Packaging.definitionType
  (Packaging.typeDefinition (Core.name $ Phantoms.string nm) Phantoms.nothing (T.mono T.int32))

mod' :: String -> [TypedTerm Definition] -> TypedTerm Module
mod' name defs = Packaging.module_
  (modName name)
  Phantoms.nothing
  (Phantoms.list ([] :: [TypedTerm ModuleDependency]))
  (Phantoms.list defs)

mainMods :: TypedTerm [ModuleName]
mainMods = modNames ["a.b.lib.one", "a.b.lib.two", "a.b.model", "a.b.terms", "a.b.util"]

typeMods :: TypedTerm [ModuleName]
typeMods = modNames ["a.b.model", "a.b.util"]

----------------------------------------
-- Show helpers

showNames :: TypedTerm [ModuleName] -> TypedTerm String
showNames ns' = PrintCore.list_ @@ Phantoms.lambda "n" (Packaging.unModuleName (Phantoms.var "n")) @@ ns'

-- An error renders as "left" (its message is not part of the contract); a result renders as its name list.
showResult :: TypedTerm (Either Error [ModuleName]) -> TypedTerm String
showResult = Eithers.either
  (Phantoms.lambda "_" (Phantoms.string "left"))
  (Phantoms.lambda "r" (showNames (Phantoms.var "r")))

showPartition :: TypedTerm ([ModuleName], [ModuleName]) -> TypedTerm String
showPartition p = PrintCore.pair_
  @@ Phantoms.lambda "xs" (showNames (Phantoms.var "xs"))
  @@ Phantoms.lambda "ys" (showNames (Phantoms.var "ys"))
  @@ p

showBool :: TypedTerm Bool -> TypedTerm String
showBool b = Logic.ifElse b (Phantoms.string "true") (Phantoms.string "false")

----------------------------------------
-- Test groups

allTests :: TypedTermDefinition TestGroup
allTests = define "allTests" $
    Phantoms.doc "Test cases for the generation-profile evaluator in hydra.build.profiles" $
    supergroup "build.profiles" [
      filterModuleNamesGroup,
      moduleNameMatchesGroup,
      partitionScannedModulesGroup,
      selectFamilyModulesGroup,
      typeDefiningModuleNamesGroup]

filterModuleNamesGroup :: TypedTerm TestGroup
filterModuleNamesGroup = subgroup "filterModuleNames" [
    universalCase "include minus exclude, in input order"
      (showNames (Profiles.filterModuleNames @@ moduleFilter ["a.b.lib.*", "a.b.model"] ["a.b.lib.two"] @@ mainMods))
      (showNames (modNames ["a.b.lib.one", "a.b.model"])),
    universalCase "no include patterns pass nothing"
      (showNames (Profiles.filterModuleNames @@ moduleFilter [] [] @@ mainMods))
      (showNames (modNames []))]

moduleNameMatchesGroup :: TypedTerm TestGroup
moduleNameMatchesGroup = subgroup "moduleNameMatches" [
    universalCase "prefix pattern matches a submodule"
      (showBool (Profiles.moduleNameMatches @@ Phantoms.string "a.b.lib.*" @@ modName "a.b.lib.one"))
      (Phantoms.string "true"),
    universalCase "prefix pattern does not match a sibling with the same leading characters"
      (showBool (Profiles.moduleNameMatches @@ Phantoms.string "a.b.lib.*" @@ modName "a.b.library"))
      (Phantoms.string "false"),
    universalCase "exact pattern matches itself"
      (showBool (Profiles.moduleNameMatches @@ Phantoms.string "a.b.model" @@ modName "a.b.model"))
      (Phantoms.string "true"),
    universalCase "exact pattern does not match a submodule"
      (showBool (Profiles.moduleNameMatches @@ Phantoms.string "a.b.model" @@ modName "a.b.model.x"))
      (Phantoms.string "false")]

partitionScannedModulesGroup :: TypedTerm TestGroup
partitionScannedModulesGroup = subgroup "partitionScannedModules" [
    universalCase "test filter splits main from test, both sorted"
      (showPartition (Profiles.partitionScannedModules
        @@ moduleScan (Just (moduleFilter ["x.core.test.*"] ["x.core.test.utils"]))
        @@ modNames ["x.core.test.utils", "x.core.model", "x.core.test.suite"]))
      (showPartition (Phantoms.pair (modNames ["x.core.model", "x.core.test.utils"]) (modNames ["x.core.test.suite"]))),
    universalCase "no test filter means no test modules"
      (showPartition (Profiles.partitionScannedModules @@ moduleScan Nothing @@ modNames ["x.b", "x.a"]))
      (showPartition (Phantoms.pair (modNames ["x.a", "x.b"]) (modNames [])))]

selectFamilyModulesGroup :: TypedTerm TestGroup
selectFamilyModulesGroup = subgroup "selectFamilyModules" [
    universalCase "none selects nothing"
      (showResult (select (selection "none" [] [])))
      (showNames (modNames [])),
    universalCase "types selects the type-defining modules"
      (showResult (select (selection "types" [] [])))
      (showNames typeMods),
    universalCase "all selects every main module"
      (showResult (select (selection "all" [] [])))
      (showNames mainMods),
    universalCase "include adds and exclude removes, sorted"
      (showResult (select (selection "types" ["a.b.lib.*"] ["a.b.lib.two"])))
      (showNames (modNames ["a.b.lib.one", "a.b.model", "a.b.util"])),
    universalCase "exclude wins over include"
      (showResult (select (selection "none" ["a.b.terms"] ["a.b.terms"])))
      (showNames (modNames [])),
    universalCase "an include pattern matching no main module is an error"
      (showResult (select (selection "none" ["a.b.missing"] [])))
      (Phantoms.string "left")]
  where
    select sel = Profiles.selectFamilyModules @@ sel @@ mainMods @@ typeMods

typeDefiningModuleNamesGroup :: TypedTerm TestGroup
typeDefiningModuleNamesGroup = subgroup "typeDefiningModuleNames" [
    universalCase "modules without type definitions are dropped"
      (showNames (Profiles.typeDefiningModuleNames @@ Phantoms.list [
        mod' "a.types" [aTypeDef "a.types.T"],
        mod' "a.empty" []]))
      (showNames (modNames ["a.types"]))]
