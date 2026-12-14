-- | Write per-package manifest.json files under dist/json/<pkg>/src/main/json/.
--
-- Each package's manifest lists only the namespaces it owns. Bootstrap
-- readers (bootstrap-from-json, language hosts) walk multiple package
-- manifests in dependency order rather than reading a single monolithic
-- manifest.

module Main where

import Hydra.Generation (generateEncoderModules, generateDecoderModules)
import Hydra.ManifestGeneration (writeCoderBaselineJson, writeExpectedLibrariesJson, writeLanguagesJson, writePerPackageManifestsJson)
import Hydra.PackageProfiles (derivedSources, derivedSourcesDsl, encodingSources)
import Hydra.PackageRouting (defaultDistJsonRoot, buildRoutingMap)
import Hydra.Sources.Ext (
  mainModules, dslSourceModules,
  hydraBenchModules,
  hydraRocqModules, hydraGoModules, hydraJvmModules, hydraJavaModules, hydraTypeScriptModules,
  hydraPythonModules, hydraScalaModules, hydraLispModules,
  hydraPgModules, hydraLspModules, hydraRdfModules, hydraRustModules, hydraWasmModules,
  hydraBuildModules, hydraBuildTestModules,
  hydraPgTestModules,
  hydraExtPackageModules,
  profiledPackages, extRoutingInput)
import Hydra.Sources.Test.All (testModules)

import qualified Hydra.Kernel as Kernel
import qualified Hydra.Sources.Demos.GenPG.Transform as GenPGTransform

import qualified Data.List as L
import qualified Data.Set as S
import qualified System.Environment


-- | Deduplicate a list of modules by namespace, keeping the first occurrence.
dedupByNamespace :: [Kernel.Module] -> [Kernel.Module]
dedupByNamespace = go S.empty
  where
    go _    []     = []
    go seen (m:ms)
      | ns `S.member` seen = go seen ms
      | otherwise          = m : go (S.insert ns seen) ms
      where ns = Kernel.moduleName m

main :: IO ()
main = do
  args <- System.Environment.getArgs
  let includeBench = "--include-bench" `elem` args

  putStrLn "=== Generate per-package JSON manifests ==="
  putStrLn ""

  -- The full main-side universe mirrors update-json-main's input: every
  -- module written to JSON should appear in exactly one package's manifest.
  -- hydra-bench is opt-in: --include-bench (set by bin/sync-bench.sh) adds the
  -- synthetic inference workloads. Default sync omits them.
  let extraBench = if includeBench then hydraBenchModules else []
  let baseUniverse = dedupByNamespace $ L.concat
        [ mainModules
        , dslSourceModules
        , extraBench
        , hydraRocqModules
        , hydraGoModules
        , hydraJvmModules
        , hydraJavaModules
        , hydraTypeScriptModules
        , hydraPythonModules
        , hydraScalaModules
        , hydraLispModules
        , hydraPgModules
        , hydraRdfModules
        , hydraLspModules
        , hydraRustModules
        , hydraWasmModules
        , hydraBuildModules
        , hydraExtPackageModules
        , [GenPGTransform.module_]
        ]
  -- Derived-module source lists (#474, #851): the modules each package's package.json generation profile selects,
  -- emitted directly as the manifest's mainDslModules and mainEncodingModules fields, matching the lists
  -- update-json-main feeds to writeDerivedJsonPackageSplit.
  derived <- derivedSources "../../packages" baseUniverse profiledPackages
  encSrcMods <- encodingSources derived
  let dslSrcMods = derivedSourcesDsl derived
  encMods <- generateEncoderModules baseUniverse encSrcMods
  decMods <- generateDecoderModules baseUniverse encSrcMods
  let mainUniverse = dedupByNamespace (baseUniverse ++ encMods ++ decMods)

  let routingMap = buildRoutingMap extRoutingInput
  -- testModules folds in hydra-build's test modules (#546): they route to
  -- hydra-build's manifest via routingMap, which now maps hydra.core.test.build.*
  -- to hydra-build (see Ext.extRoutingInput). hydra-build is the first
  -- non-kernel package to contribute testModules here; hydra-pg is the second (#738).
  let allTestModules = testModules ++ hydraBuildTestModules ++ hydraPgTestModules
  writePerPackageManifestsJson routingMap defaultDistJsonRoot dslSrcMods encSrcMods mainUniverse allTestModules
  -- #416 piece 3 step 2: emit the language scope lists the build shell scripts
  -- read via jq, so they stop hardcoding language enumerations (Option A bridge).
  writeLanguagesJson defaultDistJsonRoot
  -- #416/#533: emit the expected hydra.lib.* library set so the non-Haskell host
  -- loaders can fail-fast (named culprit) when their native runtime is missing a
  -- library the kernel provides (Option A bridge, same as languages.json).
  writeExpectedLibrariesJson defaultDistJsonRoot
  -- #416: emit the coder-baseline package set so the transform + cold-seed drivers
  -- read the per-package coder-load decision as data (Option A) instead of each
  -- hardcoding a case "$PACKAGE" name-branch.
  writeCoderBaselineJson defaultDistJsonRoot
  putStrLn ""
  putStrLn "=== Done! ==="
