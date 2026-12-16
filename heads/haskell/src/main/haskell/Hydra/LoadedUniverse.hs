-- | The hydra-kernel module universe loaded straight from its .hydra sources (#711, step 1 of the kernel-DSL-twin deletion).
--
-- 'Hydra.Sources.All' and the kernel Manifest assemble the kernel universe from compiled Haskell DSL modules.
-- This module builds the same lists from packages/hydra-kernel/src/main/hydra instead, with no DSL module
-- involved, so the DSL twins can eventually be deleted. Nothing consumes it yet: the executables still use
-- 'Hydra.Sources.All', and 'LoadedUniverseSpec' pins the two to each other.
--
-- Every .hydra file of the package is parsed in one two-stage 'ParsePackaging.parseModules' call with no dependency
-- modules (the kernel depends on nothing else), so primitive definitions with their default implementations and the
-- test modules load like any other module. Failures are fatal: an unparseable file, or a file whose declared module
-- does not match its path, stops the load.
--
-- The groups are derived rather than listed, except for the JSON runtime and "other" modules, whose membership is
-- a deliberate choice (the same names as the kernel Manifest):
--
--   * lib modules: the primitive-defining hydra.core.lib.* modules, except hydra.core.lib.hashing, which the kernel
--     lists as a term module but never as a lib module (hydra-kernel's package.json excludes it from DSL generation)
--   * types modules: every other module whose definitions are all type definitions
--   * terms modules: every remaining module (this includes the lib modules, as in 'kernelTermsModules')
--   * test modules: hydra.core.test.* except the two test-support modules, which are "other" modules
--
-- Modules are sorted by name, so the order differs from the hand-curated DSL lists, and dependencies are as the
-- .hydra headers declare them (the DSL lists run 'alignDependencies'; the printed headers already carry its result).
module Hydra.LoadedUniverse (
  KernelUniverse(..),
  loadKernelUniverse,
  kernelModules,
  mainModules,
  mainDslModules,
  mainEncodingModules,
) where

import Hydra.Kernel
import Hydra.Core.Packaging
import qualified Hydra.Core.Parse.Packaging as ParsePackaging

import qualified Data.List as L
import qualified Data.Set as S
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>))


-- | The kernel's modules, grouped as the kernel Manifest and 'Hydra.Sources.Kernel.Types.All' / 'Terms.All' group them.
data KernelUniverse = KernelUniverse {
  kuTypesModules :: [Module],
  -- | Includes the lib modules
  kuTermsModules :: [Module],
  kuLibModules :: [Module],
  kuJsonModules :: [Module],
  kuOtherModules :: [Module],
  kuTestModules :: [Module]}

-- | Load every .hydra module of hydra-kernel. The argument is the directory holding the package directories
-- (the repository's "packages" directory).
loadKernelUniverse :: FilePath -> IO KernelUniverse
loadKernelUniverse packagesRoot = do
  files <- hydraFilesUnder root
  sources <- mapM (\file -> (,) file <$> readFile file) files
  loaded <- case ParsePackaging.parseModules [] sources of
    Left err -> fail err
    Right ms -> return ms
  mapM_ (\(file, m) -> let expected = moduleNameOf file in when' (unModuleName (moduleName m) /= expected) $
      fail $ file ++ ": declares module " ++ unModuleName (moduleName m) ++ ", expected " ++ expected)
    (zip files loaded)
  return $ classify loaded
  where
    root = packagesRoot </> "hydra-kernel" </> "src/main/hydra"
    moduleNameOf file = L.map slashToDot (dropExt (drop (length root + 1) file))
    slashToDot c = if c == '/' then '.' else c
    dropExt f = take (length f - length ".hydra") f
    when' c a = if c then a else return ()

-- | Split the loaded modules into the Manifest's groups.
classify :: [Module] -> KernelUniverse
classify mods = KernelUniverse {
    kuTypesModules = L.filter isTypes grouped,
    kuTermsModules = L.filter (not . isTypes) grouped,
    kuLibModules = L.filter (isLib . nameOf) sorted,
    kuJsonModules = L.filter (inSet jsonNames . nameOf) sorted,
    kuOtherModules = L.filter (inSet otherNames . nameOf) sorted,
    kuTestModules = L.filter (isTest . nameOf) sorted}
  where
    sorted = L.sortOn nameOf mods
    -- the kernel's own groups: not JSON runtime, not "other", not tests
    grouped = [m | m <- sorted, not (inSet jsonNames (nameOf m)), not (inSet otherNames (nameOf m)), not (isTest (nameOf m))]
    isTypes m = not (null defs) && all isTypeDef defs where defs = moduleDefinitions m
    isTypeDef d = case d of
      DefinitionType _ -> True
      _ -> False
    isLib n = "hydra.core.lib." `L.isPrefixOf` n && n /= "hydra.core.lib.hashing"
    isTest n = "hydra.core.test." `L.isPrefixOf` n && not (inSet otherNames n)

nameOf :: Module -> String
nameOf = unModuleName . moduleName

inSet :: S.Set String -> String -> Bool
inSet = flip S.member

-- | The JSON runtime modules (the kernel Manifest's jsonModules)
jsonNames :: S.Set String
jsonNames = S.fromList [
  "hydra.core.extract.json",
  "hydra.core.json.decode",
  "hydra.core.json.decoding",
  "hydra.core.json.encode",
  "hydra.core.json.parser",
  "hydra.core.json.writer"]

-- | Yaml support, test transform helpers and the json/yaml bridges (the kernel Manifest's otherModules)
otherNames :: S.Set String
otherNames = S.fromList [
  "hydra.core.json.yaml.decode",
  "hydra.core.json.yaml.encode",
  "hydra.core.test.transform",
  "hydra.core.test.utils",
  "hydra.core.yaml.model"]

-- | The term modules that also project to DSL wrappers (the kernel Manifest's dslTermModules, #467); the same
-- modules the "generation.dsl.include" patterns of hydra-kernel's package.json select besides types and lib modules.
dslTermNames :: S.Set String
dslTermNames = S.fromList [
  "hydra.core.analysis",
  "hydra.core.annotations",
  "hydra.core.arity",
  "hydra.core.checking",
  "hydra.core.constants",
  "hydra.core.dependencies",
  "hydra.core.environment",
  "hydra.core.formatting",
  "hydra.core.lexical",
  "hydra.core.names",
  "hydra.core.predicates",
  "hydra.core.print.docs",
  "hydra.core.reduction",
  "hydra.core.refs",
  "hydra.core.resolution",
  "hydra.core.rewriting",
  "hydra.core.scoping",
  "hydra.core.serialization",
  "hydra.core.sorting",
  "hydra.core.strip",
  "hydra.core.variables"]

-- | Types, terms and JSON runtime modules ('Hydra.Sources.All.kernelModules', which update-json-kernel consumes)
kernelModules :: KernelUniverse -> [Module]
kernelModules u = kuTypesModules u ++ kuTermsModules u ++ kuJsonModules u

-- | All kernel modules ('Hydra.Sources.Kernel.Manifest.mainModules')
mainModules :: KernelUniverse -> [Module]
mainModules u = kernelModules u ++ kuOtherModules u

-- | Source modules from which DSL wrapper modules are derived ('Hydra.Sources.Kernel.Manifest.mainDslModules')
mainDslModules :: KernelUniverse -> [Module]
mainDslModules u = kuTypesModules u ++ kuJsonModules u ++ kuOtherModules u ++ kuLibModules u
  ++ [m | m <- kuTermsModules u, inSet dslTermNames (nameOf m)]

-- | Source modules from which term encoders and decoders are derived ('Hydra.Sources.Kernel.Manifest.mainEncodingModules')
mainEncodingModules :: KernelUniverse -> [Module]
mainEncodingModules u = kuTypesModules u ++ kuJsonModules u ++ kuOtherModules u

hydraFilesUnder :: FilePath -> IO [FilePath]
hydraFilesUnder dir = do
  isDir <- doesDirectoryExist dir
  if not isDir then return [] else do
    entries <- L.sort <$> listDirectory dir
    fmap concat $ mapM (\e -> do
      let path = dir </> e
      sub <- doesDirectoryExist path
      if sub then hydraFilesUnder path else return [path | ".hydra" `L.isSuffixOf` e]) entries
