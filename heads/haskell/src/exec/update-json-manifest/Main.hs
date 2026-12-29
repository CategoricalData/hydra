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
import Hydra.PackageRouting (defaultDistJsonRoot, buildRoutingMap, namespaceToPackageMaybeIn)
import Hydra.Sources.Ext (
  mainModules, dslSourceModules,
  hydraRocqModules, hydraGoModules, hydraJvmModules, hydraJavaModules, hydraTypeScriptModules,
  hydraPythonModules, hydraScalaModules, hydraLispModules,
  hydraPgModules, hydraLspModules, hydraRdfModules, hydraRustModules, hydraWasmModules,
  hydraBuildModules, hydraBuildTestModules,
  hydraPgTestModules, hydraRdfTestModules,
  hydraExtTestModules,
  hydraExtPackageModules,
  profiledPackages, extRoutingInput)
import Hydra.Sources.Test.All (testModules)
import Hydra.TextualSources (AuthoredScope(..), authoredModuleNames, authoredRoutingInput, substituteTextualSourcesWithAuthored)

import qualified Hydra.Kernel as Kernel
import qualified Hydra.Core.Packaging as Packaging
import qualified Hydra.Sources.Demos.GenPG.Transform as GenPGTransform

import qualified Data.List as L
import qualified Data.Set as S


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

  putStrLn "=== Generate per-package JSON manifests ==="
  putStrLn ""

  -- The full main-side universe mirrors update-json-main's input: every
  -- module written to JSON should appear in exactly one package's manifest.
  let baseUniverseDsl = dedupByNamespace $ L.concat
        [ mainModules
        , dslSourceModules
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
  -- #837/#977/#888: source each package's "textualSources" modules from their .hydra files, and append the
  -- "hydraAuthored" main modules that have no Haskell placeholder, exactly as update-json-main does, and BEFORE the
  -- generation profiles are evaluated below. A "types" selection counts a module's type definitions, and a
  -- .hydra-only module has them only in its .hydra file (its placeholder twin, if it still has one, is empty).
  -- Evaluated on the compiled DSL alone, the manifest omitted such a module from mainDslModules and
  -- mainEncodingModules while update-json-main (which substitutes) wrote its dsl/encode/decode JSON: orphaned
  -- modules, and bin/check-generation-profiles.py failed (hydra.core.syntax, #888). The authored modules are
  -- routed through the same descriptor-derived input as in update-json-main.
  authoredRouting <- authoredRoutingInput "../../packages"
  let routingMap = buildRoutingMap (extRoutingInput ++ authoredRouting)
  baseUniverse <- substituteTextualSourcesWithAuthored (namespaceToPackageMaybeIn routingMap) "../../packages" baseUniverseDsl
  -- Derived-module source lists (#474, #851): the modules each package's package.json generation profile selects,
  -- emitted directly as the manifest's mainDslModules and mainEncodingModules fields, matching the lists
  -- update-json-main feeds to writeDerivedJsonPackageSplit.
  derived <- derivedSources "../../packages" baseUniverse profiledPackages
  encSrcMods <- encodingSources derived
  let dslSrcMods = derivedSourcesDsl derived
  encMods <- generateEncoderModules baseUniverse encSrcMods
  decMods <- generateDecoderModules baseUniverse encSrcMods
  let mainUniverse = dedupByNamespace (baseUniverse ++ encMods ++ decMods)

  -- testModules folds in hydra-build's test modules (#546): they route to
  -- hydra-build's manifest via routingMap, which now maps hydra.core.test.build.*
  -- to hydra-build (see Ext.extRoutingInput). hydra-build is the first
  -- non-kernel package to contribute testModules here; hydra-pg is the second (#738).
  -- #977: an authored TEST module with no placeholder is added by name only (an empty stub): the manifest's
  -- testModules field needs nothing but the names, so its .hydra file is not parsed here.
  authoredTest <- authoredModuleNames AuthoredTest "../../packages"
  let compiledTestModules = testModules ++ hydraBuildTestModules ++ hydraPgTestModules ++ hydraRdfTestModules ++ hydraExtTestModules
      presentTest = S.fromList (Kernel.moduleName <$> compiledTestModules)
      stub ns = Packaging.Module {Packaging.moduleName = ns, Packaging.moduleDefinitions = [],
        Packaging.moduleDependencies = [], Packaging.moduleMetadata = Nothing}
      allTestModules = compiledTestModules
        ++ [stub ns | (_, nss) <- authoredTest, ns <- nss, not (S.member ns presentTest)]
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
