-- | Layer 1 transform: Haskell DSL -> JSON, scoped to a single package and
-- source set.
--
-- Usage:
--   transform-haskell-dsl-to-json --package <pkg> --source-set <main|test>
--                                 [--dist-json-root <dir>]
--
-- Reads the named package's manifest module (via Hydra.Sources.Ext, which
-- re-exports every per-package manifest), selects the requested source set,
-- and writes that set's JSON under <dist-json-root>/<pkg>/src/<set>/json/.
--
-- The full main-side universe (all packages) is used as the type-resolution
-- context, so cross-package type references resolve correctly. Only the
-- requested package's modules are actually written to disk.
--
-- Empty source sets (e.g. 'test' on a package with no test modules) exit 0
-- cleanly with a one-line note; callers can invoke unconditionally.
--
-- This is a Layer 1 transform per the sync system design in
-- feature_290_packaging-plan.md: stateless, idempotent, single
-- (package, source-set) pair per invocation. Composition is the orchestrator's
-- job, not this exec's.

module Main where

import Hydra.Generation (writeModulesJsonPackageSplit, writeDerivedJsonPackageSplit, writeTestModulesJson, loadNativePackageModules, loadNativePackageModuleNamesTagged, generateEncoderModules, generateDecoderModules, isDerivedModule)
import Hydra.PackageRouting (RoutingMap, defaultDistJsonRoot, buildRoutingMap, namespaceToPackageIn, namespaceToPackageMaybeIn)
import Hydra.PackageProfiles (derivedSources, derivedSourcesDsl, encodingSources)
import Hydra.TextualSources (AuthoredScope(..), authoredModuleNames, authoredRoutingInput, substituteTextualSourcesWithAuthored, substituteTextualSourcesWithAuthoredIn)
import Hydra.Sources.Ext (
  mainModules, dslSourceModules,
  hydraRocqModules, hydraGoModules, hydraJvmModules, hydraJavaModules, hydraTypeScriptModules,
  hydraPythonModules, hydraScalaModules, hydraLispModules,
  hydraPgModules, hydraPgTestModules, hydraLspModules, hydraRdfModules, hydraRdfTestModules, hydraRustModules, hydraWasmModules,
  hydraBuildModules, hydraBuildTestModules,
  hydraExtPackageModules, hydraExtTestModules, profiledPackages,
  extRoutingInput)
import Hydra.Sources.Test.All (testModules)

import qualified Hydra.Kernel as Kernel
import qualified Hydra.Core.Packaging as Packaging
import qualified Hydra.Sources.Demos.GenPG.Transform as GenPGTransform

import Control.Monad (when)
import qualified Data.List as L
import qualified Data.Set as S
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import qualified System.FilePath as FP


-- | Deduplicate a list of modules by namespace, keeping the first occurrence.
dedupByNamespace :: [Kernel.Module] -> [Kernel.Module]
dedupByNamespace = go S.empty
  where
    go _    []     = []
    go seen (m:ms)
      | ns `S.member` seen = go seen ms
      | otherwise          = m : go (S.insert ns seen) ms
      where ns = Kernel.moduleName m


-- | Native hosts own the DSL→JSON path for hydra-jvm, hydra-java, and
-- hydra-python (#344, #505). Their canonical JSON is produced by the Java/Python
-- drivers (bin/generate-hydra-java-from-java.sh, Phase 0 of sync.sh).
-- We still keep their modules in 'fullMainUniverse' so they participate in the
-- inference universe and in DSL-wrapper synthesis, but we exclude them from
-- the term-level JSON write pass.
isNativeOwned :: Kernel.Module -> Bool
isNativeOwned m =
  let ns = Packaging.unModuleName (Kernel.moduleName m)
  in L.isPrefixOf "hydra.jvm." ns || L.isPrefixOf "hydra.java." ns || L.isPrefixOf "hydra.python." ns


-- | All main-side modules across all packages, deduped. Used as the type-
-- resolution universe regardless of which package is being written.
--
-- Every package's DSL sources are included here so that per-package JSON
-- output can route modules to their owning package via namespaceToPackage.
-- Encode/decode modules are synthesized in-memory (#448) rather than loaded
-- from dist/haskell Sources/Encode Sources/Decode .hs files.
--
-- Modules a package declares in package.json "textualSources" are sourced from their .hydra files (#837),
-- and the derived (DSL wrapper + encode + decode) source lists are drawn from the same substituted
-- modules (#672), exactly as in update-json-main, so that both paths write identical JSON. Returns the
-- universe together with the substituted DSL and encoding source modules.
buildFullMainUniverse :: IO ([Kernel.Module], [Kernel.Module], [Kernel.Module])
buildFullMainUniverse = do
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
  -- #977: hydraAuthored main modules without a placeholder are parsed from their .hydra files and appended.
  authoredRouting <- authoredRoutingInput "../../packages"
  baseUniverse <- substituteTextualSourcesWithAuthored (namespaceToPackageMaybeIn (buildRoutingMap (extRoutingInput ++ authoredRouting))) "../../packages" baseUniverseDsl
  -- #851: each package's package.json generation profile selects the source modules of its derived modules, taken
  -- from baseUniverse (with textual sources substituted), as in update-json-main.
  derived <- derivedSources "../../packages" baseUniverse profiledPackages
  encSrcMods <- encodingSources derived
  let dslSrcMods = derivedSourcesDsl derived
  encMods <- generateEncoderModules baseUniverse encSrcMods
  decMods <- generateDecoderModules baseUniverse encSrcMods
  return (dedupByNamespace (baseUniverse ++ encMods ++ decMods), dslSrcMods, encSrcMods)


data Options = Options
  { optPackage          :: Maybe String
  , optSourceSet        :: String
  , optDistJsonRoot     :: FilePath
  , optIncludeJavaPython :: Bool
  }

defaultOptions :: Options
defaultOptions = Options
  { optPackage          = Nothing
  , optSourceSet        = "main"
  , optDistJsonRoot     = defaultDistJsonRoot
  , optIncludeJavaPython = False
  }


parseArgs :: [String] -> Either String Options
parseArgs = go defaultOptions
  where
    go opts [] = case optPackage opts of
      Nothing -> Right opts  -- no --package means "all packages" (batch mode)
      Just _  -> Right opts
    go opts ("--package" : p : rest) = go (opts { optPackage = Just p }) rest
    go opts ("--all" : rest) = go (opts { optPackage = Nothing }) rest
    go opts ("--source-set" : s : rest)
      | s == "main" || s == "test" = go (opts { optSourceSet = s }) rest
      | otherwise                  = Left $ "--source-set must be 'main' or 'test', got: " ++ s
    go opts ("--dist-json-root" : d : rest) = go (opts { optDistJsonRoot = d }) rest
    go opts ("--include-java-python" : rest) = go (opts { optIncludeJavaPython = True }) rest
    go _    (arg : _) = Left $ "Unknown argument: " ++ arg


usage :: String
usage = unlines
  [ "Usage: transform-haskell-dsl-to-json [--package <pkg>] [OPTIONS]"
  , ""
  , "Options:"
  , "  --package <pkg>          Package to transform. If omitted (or --all"
  , "                           is passed), every package is transformed in a"
  , "                           single Haskell-universe load."
  , "                           Packages: hydra-kernel, hydra-haskell,"
  , "                           hydra-java, hydra-python, hydra-scala,"
  , "                           hydra-lisp, hydra-rocq, hydra-typescript,"
  , "                           hydra-build, hydra-pg, hydra-rdf, hydra-rust,"
  , "                           hydra-ext, hydra-wasm."
  , "  --all                    Batch mode: transform every package."
  , "  --source-set <main|test> Source set to transform (default: main)."
  , "                           'test' is non-empty for hydra-kernel and hydra-build."
  , "  --dist-json-root <dir>   Output root (default: ../../dist/json)."
  , "  --include-java-python    Force-write term-level JSON for hydra-java and"
  , "                           hydra-python. By default (#344) the native"
  , "                           generators in bin/generate-hydra-{java,python}-"
  , "                           from-{java,python}.sh own these paths; this flag"
  , "                           is for cold-start bootstrap when the native host"
  , "                           is not yet built."
  ]


-- | Every supported package (ordering matches hydra.json).
allPackages :: [String]
allPackages =
  [ "hydra-kernel"
  , "hydra-haskell"
  , "hydra-java"
  , "hydra-python"
  , "hydra-scala"
  , "hydra-go"
  , "hydra-lisp"
  , "hydra-rocq"
  , "hydra-typescript"
  , "hydra-wasm"
  , "hydra-build"
  , "hydra-pg"
  , "hydra-rdf"
  , "hydra-lsp"
  , "hydra-rust"
  , "hydra-ext"
  ]


-- | Return the test modules owned by the given package. hydra-kernel and
-- hydra-build are the only packages with test modules today (hydra-build is
-- the first non-kernel package to have any — #546); other packages return [].
packageTestModules :: String -> [Kernel.Module]
packageTestModules "hydra-kernel" = testModules
packageTestModules "hydra-build"  = hydraBuildTestModules
packageTestModules "hydra-pg"     = hydraPgTestModules
packageTestModules "hydra-rdf"    = hydraRdfTestModules
packageTestModules "hydra-ext"    = hydraExtTestModules
packageTestModules _              = []

-- | The test modules of the given packages as update-json-test sees them: a module a package declares in
-- "textualSources" is parsed from its .hydra file (#837), and a .hydra-authored test module is included even without a
-- placeholder (#977). The DSL placeholders of authored test modules are empty, so writing them as they are would empty
-- those modules' committed JSON. The parse universe leaves out the generated encode/decode/dsl modules, as the main
-- pass and the Java drivers do: the sources are written against a universe without them, and a bare name that
-- decode.model and encode.model also declare (typeScheme, ...) would otherwise be ambiguous (#1108).
textualTestModules :: RoutingMap -> [Kernel.Module] -> [String] -> IO [Kernel.Module]
textualTestModules routingMap universe pkgs = do
  let dslTests = concatMap packageTestModules pkgs
  substituted <- substituteTextualSourcesWithAuthoredIn AuthoredMainAndTest
    (namespaceToPackageMaybeIn routingMap) "../../packages" (filter (not . isDerivedModule) universe ++ dslTests)
  authoredTest <- authoredModuleNames AuthoredTest "../../packages"
  let testNames = S.fromList (Kernel.moduleName <$> dslTests)
        `S.union` S.fromList (concat [names | (p, names) <- authoredTest, p `elem` pkgs])
  return (filter (\m -> S.member (Kernel.moduleName m) testNames) substituted)


main :: IO ()
main = do
  args <- getArgs
  opts <- case parseArgs args of
    Left err -> do
      putStrLn $ "Error: " ++ err
      putStrLn ""
      putStrLn usage
      exitFailure
    Right o -> return o

  let srcSet           = optSourceSet opts
      distRoot         = optDistJsonRoot opts
      includeJavaPython = optIncludeJavaPython opts

  -- #511: native packages (hydra-jvm, hydra-java, hydra-python) are not in
  -- extRoutingInput (their module sets are read from dist/json manifests at
  -- runtime). Fold their routing rows in so cross-package by-name refs like
  -- hydra.jvm.serde resolve under the fail-loud RoutingMap. Mirrors
  -- update-json-main and digest-check; without this the on-demand
  -- sync-packages.sh path aborts with "unrouted module: hydra.jvm.serde".
  nativeRoutingInput <- loadNativePackageModuleNamesTagged distRoot
  authoredRouting <- authoredRoutingInput "../../packages"
  let routingMap        = buildRoutingMap (extRoutingInput ++ authoredRouting ++ nativeRoutingInput)

  (fullMainUniverse, dslSrcMods, encSrcMods) <- buildFullMainUniverse

  case optPackage opts of
    Just pkg -> runSinglePackage routingMap fullMainUniverse dslSrcMods encSrcMods pkg srcSet distRoot includeJavaPython
    Nothing  -> runAllPackages      routingMap fullMainUniverse dslSrcMods encSrcMods srcSet distRoot includeJavaPython

  putStrLn "=== Done. ==="

-- | Transform a single package. Historical behaviour, kept for scoped
-- callers that invoke one package at a time.
runSinglePackage :: RoutingMap -> [Kernel.Module] -> [Kernel.Module] -> [Kernel.Module] -> String -> String -> FilePath -> Bool -> IO ()
runSinglePackage routingMap fullMainUniverse dslSrcMods encSrcMods pkg srcSet distRoot includeJavaPython = do
  let outDir = distRoot FP.</> pkg FP.</> "src" FP.</> srcSet FP.</> "json"
  putStrLn $ "=== Transform Haskell DSL -> JSON: " ++ pkg ++ " (" ++ srcSet ++ ") ==="

  -- #346/#505: hydra-jvm, hydra-java, hydra-python have no Haskell DSL sources,
  -- so their types are only present as already-generated dist/json. Load them so
  -- cross-package by-name refs resolve — e.g.
  -- hydra-scala -> hydra.jvm.serde.escapeJavaString. Without this, the on-demand
  -- sync path fails per-package inference for hydra-scala. Mirrors update-json-main.
  nativeMods <- loadNativePackageModules distRoot fullMainUniverse
  let fullUniverse = dedupByNamespace (fullMainUniverse ++ nativeMods)
  pkgTestMods <- if srcSet == "test" then textualTestModules routingMap fullUniverse [pkg] else return []

  let (mods, universe) = case srcSet of
        "main" ->
          let owned = filter (\m -> namespaceToPackageIn routingMap (Kernel.moduleName m) == pkg)
                             fullUniverse
              -- #344: skip term-level JSON for hydra.java.*/hydra.python.* unless
              -- --include-java-python (cold-start bootstrap). The native generators
              -- own these paths in normal operation.
              -- #760: also exclude derived (dsl/encode/decode) modules — the
              -- synthesizer is their sole source of truth and they must go
              -- through the doInfer=False writeDerivedJsonPackageSplit pass
              -- below, never this doInfer=True main pass (which would silently
              -- serve stale on-disk JSON for them; see the doc comment there).
              kept | includeJavaPython = filter (not . isDerivedModule) owned
                   | otherwise         = filter (\m -> not (isNativeOwned m) && not (isDerivedModule m)) owned
          in (kept, fullUniverse)
        "test" ->
          let ts       = pkgTestMods
              testUniv = fullUniverse ++ ts
          in (ts, testUniv)
        _ -> ([], fullUniverse)

  -- #344: for hydra-java/hydra-python in 'main' without --include-java-python,
  -- term-level JSON is owned by the native generator, so 'mods' may be empty.
  -- We still emit DSL wrappers below, so don't exit early in that case.
  let nativeOwnedPkg = srcSet == "main"
                       && not includeJavaPython
                       && (pkg == "hydra-java" || pkg == "hydra-python")
  when (null mods && not nativeOwnedPkg) $ do
    putStrLn $ "  (no modules in " ++ pkg ++ "/" ++ srcSet ++ "; skipping)"
    exitSuccess

  if nativeOwnedPkg
    then putStrLn $ "  (" ++ pkg
           ++ ": term-level JSON owned by native generator; see #344)"
    else putStrLn $ "  Writing " ++ show (length mods) ++ " modules -> " ++ outDir

  case srcSet of
    "main" -> do
      when (not (null mods)) $
        writeModulesJsonPackageSplit routingMap True distRoot universe mods
      -- #760: the derived pass is scoped by the global derived-source lists of
      -- all packages' generation profiles (#851), exactly as in update-json-main,
      -- never by a per-package subset. writeDerivedJsonPackageSplit reconciles
      -- orphans in every package owning a written module, so a partial keep-set
      -- here would delete other packages' real derived JSON. Skip the pass only
      -- when this package owns no derived-module source at all.
      let ownsDerivedSource = any (\m -> namespaceToPackageIn routingMap (Kernel.moduleName m) == pkg)
            (dslSrcMods ++ encSrcMods)
      when ownsDerivedSource $ do
          putStrLn ""
          putStrLn $ "  Generating derived (DSL wrapper + encode + decode) modules for "
            ++ show (length dslSrcMods) ++ " type modules..."
          -- #760: writeDerivedJsonPackageSplit (doInfer=False), not
          -- writeDslJsonPackageSplit — derived modules (DSL wrappers AND
          -- encode/decode) are synthesizer-authoritative and must never be
          -- re-inferred/incrementally-cached. Routing distributes each derived
          -- module to its owning package regardless of what triggered the run.
          writeDerivedJsonPackageSplit routingMap distRoot S.empty universe dslSrcMods encSrcMods
    -- #605: route through the per-package incremental test driver rather than
    -- the flat 'writeModulesJson', which re-infers the entire main+test
    -- universe on every cache miss and drives isolated per-package invocations
    -- to unbounded memory (the same blowup #395 fixed for the batch path).
    "test" -> writeTestModulesJson routingMap distRoot fullUniverse mods
    _      -> return ()

-- | Batch mode: transform every package with one Haskell universe load.
-- writeModulesJsonPackageSplit routes modules to their owning package's
-- per-package JSON tree based on namespaceToPackage, so passing the whole
-- universe produces the same on-disk layout as per-package calls — but
-- we only pay the Haskell startup + DSL-compile cost once.
runAllPackages :: RoutingMap -> [Kernel.Module] -> [Kernel.Module] -> [Kernel.Module] -> String -> FilePath -> Bool -> IO ()
runAllPackages routingMap fullMainUniverse dslSrcMods encSrcMods srcSet distRoot includeJavaPython = do
  putStrLn $ "=== Transform Haskell DSL -> JSON: all packages (" ++ srcSet ++ ") ==="

  -- #346: load already-generated hydra-java / hydra-python JSON so their types
  -- seed the inference universe (hydraJavaModules = [] in fullMainUniverse).
  -- Without this, cross-package by-name refs (hydra-scala ->
  -- hydra.jvm.serde.escapeJavaString) fail. Mirrors update-json-main.
  nativeMods <- loadNativePackageModules distRoot fullMainUniverse
  let fullUniverse = dedupByNamespace (fullMainUniverse ++ nativeMods)

  case srcSet of
    "main" -> do
      -- #344/#505: term-level JSON for hydra.jvm.*/hydra.java.*/hydra.python.*
      -- is owned by the native generators in normal operation. Drop them from
      -- the write set unless --include-java-python (cold-start bootstrap). The
      -- full universe (incl. loaded native JSON) is still used for inference.
      -- #760: also exclude derived (dsl/encode/decode) modules from this
      -- doInfer=True pass — see the matching comment in runSinglePackage.
      let writeUniverse
            | includeJavaPython = filter (not . isDerivedModule) fullUniverse
            | otherwise         = filter (\m -> not (isNativeOwned m) && not (isDerivedModule m)) fullUniverse
          excluded = length fullUniverse - length writeUniverse
      putStrLn $ "  Writing " ++ show (length writeUniverse)
        ++ " main modules (routed per-package)..."
      when (excluded > 0) $
        putStrLn $ "  (excluded " ++ show excluded
          ++ " native-owned/derived (hydra.jvm.*/java.*/python.*, dsl/encode/decode) modules; see #344/#505/#760)"
      writeModulesJsonPackageSplit routingMap True distRoot fullUniverse writeUniverse
      -- Derived modules (DSL wrappers + encode + decode): generate for every
      -- package that has type-defining inputs, via the doInfer=False
      -- writeDerivedJsonPackageSplit pass (#760) — never writeDslJsonPackageSplit/
      -- the doInfer=True path, which silently serves stale on-disk JSON for
      -- these synthesizer-authoritative modules (no discoverable DSL source
      -- file means the incremental-inference cache always treats them as
      -- clean). The routing is derived (#474): wrapper/encode/decode
      -- namespaces like hydra.core.dsl.<pkg>.* resolve to their owning package
      -- via the RoutingMap built from each package's declared mainModules.
      -- #760: source lists come from the packages' generation profiles (#851),
      -- the same scope update-json-main uses, so this pass
      -- and Step 2 of sync-haskell.sh write the same derived set.
      putStrLn ""
      putStrLn $ "  Generating derived (DSL wrapper + encode + decode) modules for "
        ++ show (length dslSrcMods) ++ " type modules..."
      writeDerivedJsonPackageSplit routingMap distRoot S.empty fullUniverse dslSrcMods encSrcMods
    "test" -> do
      allTestMods <- textualTestModules routingMap fullUniverse allPackages
      when (null allTestMods) $ do
        putStrLn "  (no test modules in any package; skipping)"
        exitSuccess
      -- #605/#395: route through the per-package incremental test driver
      -- (writeTestModulesJson), which routes each package's test modules to
      -- its own src/test/json and bounds memory by per-package size, rather
      -- than the flat 'writeModulesJson', which re-infers the whole
      -- main+test universe in one Algorithm-W pass.
      putStrLn $ "  Writing " ++ show (length allTestMods)
        ++ " test modules (routed per-package)..."
      writeTestModulesJson routingMap distRoot fullUniverse allTestMods
    _ -> return ()
