-- | Unified executable for generating code from JSON modules.
--
-- Loads Hydra modules from pre-built JSON (no Haskell DSL compilation or type
-- inference needed) and generates code for a target language.
--
-- Used by both:
--   - sync-java.sh / sync-python.sh (repo sync, writes to hydra-java / hydra-python)
--   - haskell-to-*.sh (bootstrapping demo, writes to /tmp)
--
-- JSON sources:
--   dist/json/hydra-kernel/src/main/json/  — kernel, default lib, and other modules
--   dist/json/hydra-kernel/src/test/json/  — test modules
--   hydra-ext/../../dist/json/hydra-ext/src/main/json/      — ext coder modules (Java/Python coders)
--
-- Usage:
--   bootstrap-from-json --target <haskell|java|python|scala|go|clojure|scheme|common-lisp|emacs-lisp> [OPTIONS]
--
-- Options:
--   --output <dir>         Output base directory (default: repo target dir)
--   --include-coders       Also load and generate ext coder modules
--   --include-tests        Also load and generate kernel test modules
--   --kernel-only          Only generate kernel modules (exclude ext coder modules)
--   --types-only           Only generate modules that define at least one type; a module
--                          that also defines terms is generated whole, terms included
--   --ext-only             Only generate hydraExtDemoModules from ext manifest
--   --dist-json-root <dir> Override JSON root directory

{-# LANGUAGE ScopedTypeVariables #-}
module Main where

import Hydra.Kernel
import Hydra.Generation
import qualified Hydra.Core.Codegen as CodeGeneration
import Hydra.PackageRouting (RoutingMap, buildRoutingMap, groupByPackageIn, namespaceToPackageIn)
import Hydra.Core.Dsls (dslModuleName)
import Hydra.Core.Encoding (encodeModuleName)
import Hydra.Core.Decoding (decodeModuleName)
import qualified Hydra.TargetFilePaths as TargetFilePaths
import qualified Hydra.Digest as Digest
import qualified Hydra.DigestFormat as DigestFormat
import Hydra.Sources.All (kernelModules)
import Hydra.ExtGeneration (moduleToLispDialect, wrapLongScalaText, generateSourcesWithTransform,
  clojureOverlayLibDir, schemeOverlayLibDir, commonLispOverlayLibDir, emacsLispOverlayLibDir, pythonOverlayLibDir,
  javaOverlayLibDir)
import Hydra.Haskell.Coder (moduleToHaskell)
import Hydra.Haskell.Language (haskellLanguage)
import Hydra.Go.Coder (moduleToGo, goLanguage)
import Hydra.Java.Coder (moduleToJava)
import Hydra.Java.Language (javaLanguage)
import Hydra.Python.Coder (moduleToPython)
import Hydra.Python.Language (pythonLanguage)
import Hydra.Scala.Coder (moduleToScala)
import Hydra.Scala.Language (scalaLanguage)
import Hydra.Typescript.Coder (moduleToTypeScript)
import Hydra.Typescript.Language (typeScriptLanguage)
import Hydra.Lisp.Language (clojureLanguage, commonLispLanguage, emacsLispLanguage, lispLanguage, schemeLanguage)
import qualified Hydra.Lisp.Syntax as LispSyntax
import qualified Hydra.Sources.Test.TestSuite as TestSuite
import Hydra.Sources.Test.All (testSkipEmitModuleNames)
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing (tag_scaleDistinct)

import Control.Exception (catch, IOException)
import Control.Monad (when, forM)
import qualified Control.Monad as CM
import qualified Data.Char as C
import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import Data.List (isPrefixOf, partition)
import qualified Data.List as L
import qualified Data.List.Split as LS
import qualified Data.Map as M
import qualified Data.Maybe as Y
import qualified Data.Set as S
import Data.Time.Clock (getCurrentTime, diffUTCTime, UTCTime)
import System.Directory (listDirectory, doesFileExist)
import qualified System.Directory as SD
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure)
import System.IO (hSetBuffering, BufferMode(NoBuffering), stdout)
import qualified System.FilePath as FP


-- | True if the module contains at least one type definition.
moduleHasTypeDefinition :: Module -> Bool
moduleHasTypeDefinition m = any isType (moduleDefinitions m)
  where
    isType (DefinitionType _) = True
    isType _ = False

-- | Deduplicate a list of modules by namespace, keeping the first occurrence.
-- baselineMods (loadPackageMain "hydra-kernel") loads manifest.json's mainModules
-- verbatim, which already includes derived hydra.core.encode.*/hydra.core.decode.* namespaces
-- (update-json-manifest's mainUniverse folds encMods/decMods in by design). dslMods
-- (loadPackageDsl) independently re-derives those same namespaces from
-- mainEncodingModules via encodeModuleName/decodeModuleName. Without a dedup here,
-- allMods carries both copies through to generateSourceFiles, whose #649
-- same-path merge then concatenates the (identical) content with itself.
dedupModulesByNamespace :: [Module] -> [Module]
dedupModulesByNamespace = go S.empty
  where
    go _ [] = []
    go seen (m:ms)
      | ns `S.member` seen = go seen ms
      | otherwise          = m : go (S.insert ns seen) ms
      where ns = moduleName m

-- | Format elapsed time for display.
formatTime :: Double -> String
formatTime secs
  | secs < 1   = show (round (secs * 1000) :: Int) ++ "ms"
  | secs < 60  = show tenths ++ "s"
  | otherwise   = show mins ++ "m " ++ show remTenths ++ "s"
  where
    tenths = fromIntegral (round (secs * 10) :: Int) / 10.0 :: Double
    mins = floor secs `div` 60 :: Int
    remSecs = secs - fromIntegral (mins * 60)
    remTenths = fromIntegral (round (remSecs * 10) :: Int) / 10.0 :: Double

-- | Replace every (non-overlapping) occurrence of a substring with another.
-- Used by the #473 Step 0 consumer-pass redirect that rewrites primitive
-- invocations from hydra.lib.* (where the lowered PrimitiveDefinition modules
-- live) to the relocated native-impl namespace hydra.<lang>.lib.*.
replaceAll :: String -> String -> String -> String
replaceAll old new = L.intercalate new . LS.splitOn old

-- | Replace every occurrence of a prefix that lies inside a double-quoted string literal. Lines are scanned
-- independently (generated string literals never span lines), so a stray quote can only misjudge its own line.
replaceInStringLiterals :: String -> String -> String -> String
replaceInStringLiterals prefix new = L.intercalate "\n" . fmap (go False) . LS.splitOn "\n"
  where
    go _ [] = []
    go True ('\\':c:rest) = '\\' : c : go True rest
    go inStr ('"':rest) = '"' : go (not inStr) rest
    go True str@(c:rest)
      | prefix `L.isPrefixOf` str = new ++ go True (drop (length prefix) str)
      | otherwise = c : go True rest
    go False (c:rest) = c : go False rest

-- | Count files with a given extension in a directory tree.
countFiles :: FilePath -> String -> IO Int
countFiles dir ext = go dir
  where
    go d = do
      entries <- listDirectory d `catch` \(_ :: IOException) -> return []
      counts <- mapM (\e -> do
        let p = d FP.</> e
        isFile <- doesFileExist p
        if isFile
          then return (if FP.takeExtension p == ext then 1 else 0)
          else go p) entries
      return (sum counts)

data Options = Options
  { optTarget             :: String
  , optOutput             :: Maybe FilePath
  , optIncludeCoders      :: Bool
  , optIncludeDsls        :: Bool
  , optIncludeTests       :: Bool
  , optKernelOnly         :: Bool
  , optTypesOnly          :: Bool
  , optExtOnly            :: Bool
  , optSynthesizeSources  :: Bool
  , optDistJsonRoot       :: Maybe FilePath
  , optPackage            :: Maybe String  -- Layer 1: narrow generation to one package
  , optAllPackages        :: Bool          -- Batch mode: generate every package in one run
  , optPruneStale         :: Bool          -- #357: delete files in per-package output dirs not just-written
  , optKeepPathsFiles     :: [FilePath]    -- #357: each file lists "<sourceSetDir>\t<relPath>" pairs to keep
  }

defaultOptions :: Options
defaultOptions = Options
  { optTarget             = ""
  , optOutput             = Nothing
  , optIncludeCoders      = False
  , optIncludeDsls        = False
  , optIncludeTests       = False
  , optKernelOnly         = False
  , optTypesOnly          = False
  , optExtOnly            = False
  , optSynthesizeSources  = False
  , optDistJsonRoot       = Nothing
  , optPackage            = Nothing
  , optAllPackages        = False
  , optPruneStale         = False
  , optKeepPathsFiles     = []
  }

parseArgs :: [String] -> Either String Options
parseArgs = go defaultOptions
  where
    go opts [] = if Prelude.null (optTarget opts)
      then Left "Missing --target"
      else Right opts
    go opts ("--target" : t : rest) = go (opts { optTarget = t }) rest
    go opts ("--output" : o : rest) = go (opts { optOutput = Just o }) rest
    go opts ("--include-coders" : rest) = go (opts { optIncludeCoders = True }) rest
    go opts ("--include-dsls" : rest) = go (opts { optIncludeDsls = True }) rest
    go opts ("--include-tests" : rest) = go (opts { optIncludeTests = True }) rest
    go opts ("--kernel-only" : rest) = go (opts { optKernelOnly = True }) rest
    go opts ("--types-only" : rest) = go (opts { optTypesOnly = True }) rest
    go opts ("--ext-only" : rest) = go (opts { optExtOnly = True }) rest
    go opts ("--synthesize-sources" : rest) = go (opts { optSynthesizeSources = True }) rest
    go opts ("--dist-json-root" : d : rest) = go (opts { optDistJsonRoot = Just d }) rest
    go opts ("--package" : p : rest) = go (opts { optPackage = Just p }) rest
    go opts ("--all-packages" : rest) = go (opts { optAllPackages = True }) rest
    go opts ("--prune-stale" : rest) = go (opts { optPruneStale = True }) rest
    go opts ("--keep-paths-from" : f : rest) =
      go (opts { optKeepPathsFiles = optKeepPathsFiles opts ++ [f] }) rest
    go _ (arg : _) = Left $ "Unknown argument: " ++ arg

usage :: String
usage = L.unlines
  [ "Usage: bootstrap-from-json --target <haskell|java|python|scala|go|clojure|scheme|common-lisp|emacs-lisp> [OPTIONS]"
  , ""
  , "Options:"
  , "  --output <dir>           Output base directory"
  , "  --include-coders         Also load coder packages (hydra-java/python/scala/lisp/typescript/go)"
  , "  --include-dsls           Also load DSL wrapper modules"
  , "  --include-tests          Also generate kernel test modules"
  , "  --kernel-only            Only generate kernel modules (exclude coder packages)"
  , "  --types-only             Only generate modules that define at least one type (whole, terms included)"
  , "  --ext-only               Only generate ext demo modules from hydra-pg / hydra-rdf"
  , "  --synthesize-sources     Also synthesize decoder/encoder DSL source modules"
  , "                           (Hydra.Sources.Decode.*, Hydra.Sources.Encode.*) from"
  , "                           the loaded kernel type modules."
  , "  --dist-json-root <dir>   Override the root dist/json directory (default:"
  , "                           ../../dist/json). The tool walks"
  , "                           <root>/<package>/src/main/json/ for each package it"
  , "                           needs to load, in dependency order."
  , "  --package <pkg>          Narrow generation to modules owned by <pkg>."
  , "                           The full universe is still loaded so cross-"
  , "                           package type references resolve."
  , "  --prune-stale            After generation, delete files in each per-package"
  , "                           output dir that are not in the owned-module path set."
  , "                           Removes stale outputs left by deleted/renamed source"
  , "                           modules. See issue #357. Compatible with Stage 7"
  , "                           freshness filtering — the keep-set comes from"
  , "                           Hydra.TargetFilePaths.moduleFilePaths over the owned"
  , "                           module list, not from what was just written."
  , "  --keep-paths-from <file> Extend the prune keep-set from a manifest file. Each"
  , "                           line is '<sourceSetDir>\\t<relPath>'. Used to tell"
  , "                           the pruner about hand-written files (e.g. the"
  , "                           copy-kernel-runtime payload) that share the dir."
  , "                           May be passed multiple times."
  ]

main :: IO ()
main = do
  hSetBuffering stdout NoBuffering
  args <- getArgs

  opts <- case parseArgs args of
    Left err -> do
      putStrLn $ "Error: " ++ err
      putStrLn ""
      putStrLn usage
      exitFailure
    Right o -> return o

  let target = optTarget opts
  let ext = case target of
        "haskell"     -> ".hs"
        "java"        -> ".java"
        "python"      -> ".py"
        "scala"       -> ".scala"
        "go"          -> ".go"
        "clojure"     -> ".clj"
        "scheme"      -> ".scm"
        "common-lisp" -> ".lisp"
        "emacs-lisp"  -> ".el"
        _             -> ""

  -- Determine output directories
  --
  -- Output path convention: --output (and this default) is the PARENT of
  -- per-package dirs, e.g. ../../dist/java — each module is then routed to
  -- <outBase>/<package>/src/{main,test}/<lang>/ by packageOutMain/packageOutTest
  -- below. The default must NOT itself contain a package segment; a hardcoded
  -- "hydra-kernel" here previously produced a doubled dist/java/hydra-kernel/hydra-kernel/…
  -- segment because the per-package logic appends the package name again (#664).
  let defaultOutput = case target of
        "haskell"     -> "/tmp/hydra-bootstrapping-demo/haskell-to-haskell"
        "java"        -> "../../dist/java"
        "python"      -> "../../dist/python"
        "scala"       -> "../../dist/scala"
        "go"          -> "../../dist/go"
        "clojure"     -> "../../dist/clojure"
        "scheme"      -> "../../dist/scheme"
        "common-lisp" -> "../../dist/common-lisp"
        "emacs-lisp"  -> "../../dist/emacs-lisp"
        _             -> "/tmp/hydra-bootstrapping-demo/haskell-to-" ++ target
  let outBase = maybe defaultOutput id (optOutput opts)
  let packageOutMain pkg = outBase FP.</> pkg FP.</> ("src/main/" ++ target)
  let packageOutTest pkg = outBase FP.</> pkg FP.</> ("src/test/" ++ target)
  -- Flat outMain / outTest are used by the few legacy writers (test-mode
  -- ext injection below) that don't go through groupByPackage.
  let outMain = outBase FP.</> ("src/main/" ++ target)
  let outTest = outBase FP.</> ("src/test/" ++ target)

  -- Per-package JSON layout. Every package's main-side modules live at
  -- <root>/<pkg>/src/main/json/; the kernel's test modules live at
  -- <root>/hydra-kernel/src/test/json/.
  let distJsonRoot = maybe "../../dist/json" id (optDistJsonRoot opts)
  let pkgMainDir pkg = distJsonRoot FP.</> pkg FP.</> "src" FP.</> "main" FP.</> "json"
  let kernelJsonDir = pkgMainDir "hydra-kernel"
  let testJsonDir   = distJsonRoot FP.</> "hydra-kernel" FP.</> "src" FP.</> "test" FP.</> "json"

  -- Skew detection: read moduleFormatVersion from the kernel's shipped manifest.json
  -- and fail loud if it disagrees with the version this binary expects. A mismatch
  -- means the local kernel cannot safely decode the published package's data.
  -- Absence of the field (packages built before this check) is treated as version 1.
  --
  -- Shim exemption (#523/#415): a mode=shim build is a locally-built migration
  -- shim, legitimately AHEAD of the last published host. Its artifacts carry a
  -- moduleFormatVersion the published host doesn't know yet, so a skew here is
  -- expected, not an error — exempt it. mode is read from HYDRA_GENERATION_MODE,
  -- exported by the assembler alongside HYDRA_GENERATOR_STAMP (see
  -- assemble-common.sh:export_generation_env). Absent/"published" ⇒ enforce.
  generationMode <- lookupEnv "HYDRA_GENERATION_MODE"
  let isShim = generationMode == Just "shim"
  let expectedFmtVer = round currentModuleFormatVersion :: Int
  mKernelFmtVer <- readManifestModuleFormatVersion kernelJsonDir
  case mKernelFmtVer of
    Just v | v /= expectedFmtVer && not isShim -> do
      putStrLn $ "bootstrap-from-json: moduleFormatVersion mismatch for hydra-kernel:"
        ++ " expected " ++ show expectedFmtVer ++ ", got " ++ show v
        ++ ". Upgrade the local kernel or pin an older host version."
      exitFailure
    Just v | v /= expectedFmtVer && isShim ->
      putStrLn $ "bootstrap-from-json: moduleFormatVersion skew for hydra-kernel"
        ++ " (expected " ++ show expectedFmtVer ++ ", got " ++ show v
        ++ ") — exempted (mode=shim, artifact legitimately ahead of last published host)."
    _ -> return ()

  -- Dependency order: baseline packages (hydra-kernel + hydra-haskell) are
  -- loaded individually in Step 1. Coder packages are loaded with
  -- --include-coders. Ext demo packages are loaded with --ext-only. Other
  -- non-baseline non-coder packages (extPackages and extDemoPackages) are
  -- auto-loaded based on --package or --all-packages — see Step 2c.
  let coderPackages   = ["hydra-jvm", "hydra-java", "hydra-python", "hydra-scala", "hydra-lisp", "hydra-typescript", "hydra-go"]
  let extDemoPackages = ["hydra-pg", "hydra-rdf"]
  -- #546: hydra-build ships the promoted build system. Included as an ext
  -- package so its main modules load into the universe and route correctly, and
  -- so allRoutingPackages covers its manifest (main + test) for the routing map.
  let extPackages     = ["hydra-rocq", "hydra-ext", "hydra-wasm", "hydra-bench", "hydra-build"]

  -- Derived routing map (#474). Built from every known package's manifest
  -- (its declared mainModules + testModules + derivedMainModules), so a
  -- synthesized hydra.{encode,decode,dsl}.<x> module routes back to the
  -- package that owns its source <x>, rather than falling through to
  -- hydra-kernel and being dropped by --package scoping. Read here, before
  -- any routing, from manifests that already exist as this exec's inputs.
  let allRoutingPackages = ["hydra-kernel", "hydra-haskell"]
        ++ coderPackages ++ extDemoPackages ++ extPackages
  routingInput <- CM.forM allRoutingPackages $ \pkg -> do
    let pkgDir = pkgMainDir pkg
    mainNs    <- readManifestFieldOrEmpty pkgDir "mainModules"
    testNs    <- readManifestFieldOrEmpty pkgDir "testModules"
    -- mainDslModules + mainEncodingModules are the new fields (#474); dslModules
    -- is the legacy name. Read all so routing is correct across the transition.
    dslNs     <- readManifestFieldOrEmpty pkgDir "mainDslModules"
    encNs     <- readManifestFieldOrEmpty pkgDir "mainEncodingModules"
    legacyNs  <- readManifestFieldOrEmpty pkgDir "dslModules"
    return (pkg, mainNs ++ testNs ++ dslNs ++ encNs ++ legacyNs)
  let routingMap = buildRoutingMap routingInput

  let targetCap = case target of
        "haskell"     -> "Haskell"
        "java"        -> "Java"
        "python"      -> "Python"
        "scala"       -> "Scala"
        "go"          -> "Go"
        "typescript"  -> "TypeScript"
        "clojure"     -> "Clojure"
        "scheme"      -> "Scheme"
        "common-lisp" -> "Common Lisp"
        "emacs-lisp"  -> "Emacs Lisp"
        t             -> t

  putStrLn "=========================================="
  putStrLn $ "Mapping JSON to " ++ targetCap
  putStrLn "=========================================="
  putStrLn ""
  putStrLn $ "  Target:            " ++ targetCap
  putStrLn $ "  Output:            " ++ outBase
  putStrLn $ "  Include coders:    " ++ show (optIncludeCoders opts)
  putStrLn $ "  Include DSLs:      " ++ show (optIncludeDsls opts)
  putStrLn $ "  Include tests:     " ++ show (optIncludeTests opts)
  putStrLn ""

  -- Load a single package's mainModules from its per-package manifest.
  -- Returns the accumulated Modules; a missing field is treated as empty.
  let loadPackageMain :: String -> IO [Module]
      loadPackageMain pkg = do
        let pkgDir = pkgMainDir pkg
        allNs <- readManifestFieldOrEmpty pkgDir "mainModules"
        if Prelude.null allNs
          then return []
          else do
            putStrLn $ "  " ++ pkg ++ ": " ++ show (length allNs) ++ " modules from " ++ pkgDir
            loadModulesFromJson pkgDir kernelModules allNs

  -- Load a single package's DSL wrapper modules.
  -- Load a package's generated DERIVED modules (hydra.{dsl,encode,decode}.<x>)
  -- into the inference universe. Their namespaces are derived from the
  -- package's derivedMainModules sources via the shipped-kernel naming rules
  -- (#474); the legacy dslModules field is read as a fallback during the
  -- schema transition. Only namespaces whose JSON file actually exists on
  -- disk are loaded (a derived module may not have been generated yet on a
  -- cold tree, or may be empty and thus skipped by the writer).
  let loadPackageDsl :: String -> IO [Module]
      loadPackageDsl pkg = do
        let pkgDir = pkgMainDir pkg
        -- DSL wrappers derive from mainDslModules (broad); encode/decode from
        -- mainEncodingModules (narrower, #475). Legacy dslModules read as a
        -- fallback during the schema transition.
        dslSrcNs     <- readManifestFieldOrEmpty pkgDir "mainDslModules"
        encSrcNs     <- readManifestFieldOrEmpty pkgDir "mainEncodingModules"
        legacyDslNs  <- readManifestFieldOrEmpty pkgDir "dslModules"
        let derivedNs = legacyDslNs
              ++ fmap dslModuleName dslSrcNs
              ++ concatMap (\ns -> [encodeModuleName ns, decodeModuleName ns]) encSrcNs
        existingNs <- CM.filterM (\ns -> doesFileExist
          (pkgDir FP.</> CodeGeneration.moduleNameToPath ns ++ ".json")) derivedNs
        if Prelude.null existingNs
          then return []
          else do
            putStrLn $ "  " ++ pkg ++ ": " ++ show (length existingNs) ++ " derived modules from " ++ pkgDir
            loadModulesFromJson pkgDir kernelModules existingNs

  -- Step 1: Load baseline main modules (hydra-kernel + hydra-haskell).
  -- Both packages are part of the bootstrap baseline: hydra-haskell provides
  -- the runtime AST modules (Hydra.Haskell.Syntax, Environment, Coder, Serde,
  -- ...) that the generated DSL source modules import, so it must pass
  -- --kernel-only filtering as part of the kernel namespace set.
  putStrLn "Step 1: Loading baseline main modules from JSON..."
  loadStart <- getCurrentTime
  kernelBaselineMods <- loadPackageMain "hydra-kernel"
  haskellBaselineMods <- loadPackageMain "hydra-haskell"
  let baselineMods = kernelBaselineMods ++ haskellBaselineMods
  loadEnd <- getCurrentTime
  putStrLn $ "  Loaded " ++ show (length baselineMods) ++ " baseline modules."
  putStrLn $ "  Time: " ++ formatTime (elapsed loadEnd loadStart)
  putStrLn ""

  let allKernelNamespaces = fmap moduleName baselineMods

  -- Step 2: Optionally load coder-package main modules.
  coderMods <- if optIncludeCoders opts
    then do
      putStrLn "Step 2: Loading coder package modules from JSON..."
      loadStart2 <- getCurrentTime
      mods <- fmap concat $ CM.forM coderPackages loadPackageMain
      loadEnd2 <- getCurrentTime
      putStrLn $ "  Loaded " ++ show (length mods) ++ " coder modules."
      putStrLn $ "  Time: " ++ formatTime (elapsed loadEnd2 loadStart2)
      putStrLn ""
      return mods
    else do
      putStrLn "Step 2: Skipping coder packages"
      putStrLn ""
      return []

  -- Step 2b: Optionally load DSL wrapper modules from every loaded package.
  -- Compute which non-baseline non-coder packages need to be loaded into
  -- the universe. Each of hydra-rdf, hydra-rocq, hydra-ext, hydra-wasm is
  -- independent. hydra-pg depends on hydra-rdf
  -- (e.g. hydra.pg.rdf.environment references hydra.rdf.syntax.Iri), so
  -- loading hydra-pg implicitly loads hydra-rdf.
  --
  --   --package <p>  : load <p> + its package-level deps when it's an ext
  --                    or ext-demo package
  --   --ext-only     : load both ext-demo packages (legacy demo path)
  --   (otherwise)    : nothing extra. --all-packages alone does NOT auto-load
  --                    these — sync-haskell.sh uses --all-packages to regen
  --                    only baseline + dsl artifacts; the per-package
  --                    assemble-distribution.sh handles coder/ext packages
  --                    individually with --package <pkg>.
  let allExtPackages = extPackages ++ extDemoPackages
  let packageDeps p = case p of
        "hydra-pg"  -> ["hydra-pg", "hydra-rdf"]
        "hydra-ext" -> ["hydra-ext", "hydra-rdf"]
        _           -> [p]
  -- #546: hydra-build is always loaded when generating the full tree, even
  -- without an explicit --package. Unlike the other ext packages (assembled
  -- individually via --package), hydra-build's main modules (hydra.build.*) are
  -- a transitive dependency of the always-emitted kernel test suite
  -- (hydra.core.test.testSuite -> hydra.core.test.build.* -> hydra.build.*, Option A /
  -- #546/#547), so they must be present for the kernel test tree to compile.
  -- #546/#547: whenever the kernel test suite is emitted (--include-tests), it
  -- references hydra.core.test.build.* -> hydra.build.* (Option A), so hydra-build's
  -- main modules must be in the universe to type those refs — otherwise
  -- cross-host generation fails with "untyped term variable:
  -- hydra.build.modules.dedupPreservingOrder". This holds for the plain demo
  -- invocation (--kernel-only --include-tests, no --package/--all-packages),
  -- which previously hit the empty `otherwise` branch and dropped hydra-build.
  --
  -- #738: the emitted test set also includes hydra.pg.test.* (e.g.
  -- hydra.pg.test.subtermGraph), which references hydra.pg.* main modules, so with
  -- --include-tests hydra-pg (and its dependency hydra-rdf) must be in the universe
  -- too; otherwise Haskell-host cross-generation fails with "untyped term variable:
  -- hydra.pg.subtermGraph.termNodeIdTerm". This includes --all-packages runs (the
  -- per-host assemble-all.sh test step): checking --all-packages first dropped
  -- hydra-pg there, so sync-all.sh failed generating hydra.pg.test.* for Java.
  let extPackagesToLoad
        | optExtOnly opts                           = extDemoPackages
        | Just p <- optPackage opts, p `elem` allExtPackages = packageDeps p
        | optAllPackages opts, optIncludeTests opts = ["hydra-build", "hydra-pg", "hydra-rdf"]
        | optAllPackages opts                       = ["hydra-build"]
        | optIncludeTests opts                      = ["hydra-build", "hydra-pg", "hydra-rdf"]
        | otherwise                                 = []

  dslMods <- if optIncludeDsls opts
    then do
      putStrLn "Step 2b: Loading DSL wrapper modules from JSON..."
      loadStart3 <- getCurrentTime
      let dslPackages =
            ["hydra-kernel", "hydra-haskell"]
              ++ (if optIncludeCoders opts then coderPackages else [])
              ++ extPackagesToLoad
      mods <- fmap concat $ CM.forM dslPackages loadPackageDsl
      loadEnd3 <- getCurrentTime
      putStrLn $ "  Loaded " ++ show (length mods) ++ " DSL modules."
      putStrLn $ "  Time: " ++ formatTime (elapsed loadEnd3 loadStart3)
      putStrLn ""
      return mods
    else return []

  -- Step 2c: Load main modules for any ext / ext-demo packages selected above.
  -- Already-loaded namespaces (via --include-coders) are skipped to avoid
  -- duplicates.
  extMods <- if Prelude.null extPackagesToLoad
    then return []
    else do
      putStrLn "Step 2c: Loading ext package modules from JSON..."
      loadStart4 <- getCurrentTime
      allExtMods <- fmap concat $ CM.forM extPackagesToLoad loadPackageMain
      let coderNsSet = fmap (unModuleName . moduleName) (baselineMods ++ coderMods)
          mods = Prelude.filter
            (\m -> unModuleName (moduleName m) `notElem` coderNsSet)
            allExtMods
      loadEnd4 <- getCurrentTime
      putStrLn $ "  Loaded " ++ show (length mods) ++ " ext modules."
      putStrLn $ "  Time: " ++ formatTime (elapsed loadEnd4 loadStart4)
      putStrLn ""
      return mods

  -- Apply filters
  let allMods = dedupModulesByNamespace (baselineMods ++ coderMods ++ extMods ++ dslMods)
  let kernelNsStrings = fmap unModuleName allKernelNamespaces
  let filtered1 = if optKernelOnly opts
        then Prelude.filter (\m -> unModuleName (moduleName m) `elem` kernelNsStrings) allMods
        else allMods
  let filtered2 = if optTypesOnly opts
        then Prelude.filter moduleHasTypeDefinition filtered1
        else filtered1
  let allMainMods = filtered2

  when (optKernelOnly opts) $ do
    putStrLn $ "Filtering to kernel modules: " ++ show (length allMainMods) ++ " of " ++ show (length allMods)
    putStrLn ""
  when (optTypesOnly opts) $ do
    putStrLn $ "Filtering to type modules: " ++ show (length allMainMods) ++ " of " ++ show (length filtered1)
    putStrLn ""

  -- Optionally synthesize decoder/encoder DSL source modules over the loaded
  -- type modules, and add them to the modules-to-generate set. The
  -- synthesized modules carry no type annotations, so we run inference over
  -- them before handing them to the generator (which skips inference on the
  -- loaded modules).
  synthesizedSourceMods <- if optSynthesizeSources opts
    then do
      -- Decoder/encoder synthesis runs over EVERY loaded type module (#474),
      -- not a hand-curated kernel/pg allowlist. Each type module M produces
      -- Sources.Decode.<M> / Sources.Encode.<M> meta-sources, routed to M's
      -- owning package via the RoutingMap (so a long-tail ext type's synth
      -- output lands in hydra-ext, not the hydra-kernel fallback). The
      -- historical "references can't be resolved in batch mode" limitation
      -- did not reproduce; the gap was routing, not the generator.
      let isSynthInput m = moduleHasTypeDefinition m
      let typeMods = Prelude.filter isSynthInput allMainMods
      putStrLn $ "Synthesizing decoder/encoder source modules from "
        ++ show (length typeMods) ++ " type modules..."
      decSrc <- generateDecoderSourceModules allMainMods typeMods
      encSrc <- generateEncoderSourceModules allMainMods typeMods
      putStrLn $ "  Synthesized " ++ show (length decSrc) ++ " decoder source modules"
      putStrLn $ "  Synthesized " ++ show (length encSrc) ++ " encoder source modules"
      -- Synthesized Source modules each contain one `module_` binding whose
      -- TermDefinition is annotated with TypeScheme [] (TypeVariable _Module),
      -- so the type is statically known. Skip the full-universe inference
      -- pass that historically ran here — it consumed multi-GB of memory on
      -- CI runners while solving for a type the synthesizer already provides.
      let synthesized = decSrc ++ encSrc
      putStrLn $ "  Synthesized modules carry static TypeScheme; skipping inference."
      putStrLn ""
      return synthesized
    else return []

  -- When --ext-only is used, load the ext demo packages (hydra-pg, hydra-rdf)
  -- and generate only those, using allMainMods plus the loaded ext demo
  -- modules as the universe for type resolution.
  (modsToGenerate, allModsFinal) <- if optExtOnly opts
    then do
      putStrLn "Loading ext demo packages from JSON..."
      extMods <- fmap concat $ CM.forM extDemoPackages loadPackageMain
      -- Filter out any namespace already present in the baseline/coder set
      -- so that downstream generation doesn't see duplicates.
      let loadedNsSet = fmap (unModuleName . moduleName) allMainMods
          extMods' = Prelude.filter
            (\m -> unModuleName (moduleName m) `notElem` loadedNsSet)
            extMods
      putStrLn $ "  Loaded " ++ show (length extMods') ++ " ext demo modules"
      putStrLn ""
      return (extMods', allMainMods ++ extMods')
    else return (allMainMods, allMainMods)

  -- Layer 1 per-package scoping: if --package <pkg> is set, narrow
  -- modsToGenerate to modules owned by that package (per namespaceToPackage).
  -- The universe (allModsFinal) is unchanged, so type references across
  -- packages still resolve. Applies AFTER all other filters.
  modsToGenerateScoped <- case optPackage opts of
    Nothing  -> return modsToGenerate
    Just pkg -> do
      let owned = Prelude.filter
            (\m -> namespaceToPackageIn routingMap (moduleName m) == pkg)
            modsToGenerate
      putStrLn $ "Scoping to package " ++ pkg ++ ": "
        ++ show (length owned) ++ " of " ++ show (length modsToGenerate) ++ " modules"
      putStrLn ""
      return owned

  -- Stage 7: per-module checksum skip. For each module M whose DSL source
  -- hash matches the hash recorded in the per-target digest at
  -- <outBase>/<owning-pkg>/digest.json's inputs section, exclude M from
  -- modsToGenerate. The output already on disk reflects exactly the same
  -- DSL source content, so regeneration would produce a byte-identical
  -- result. Excluding before generation skips inference work entirely.
  --
  -- Only applied when --package is set (scoped mode). In unscoped mode
  -- the per-module digest semantics get harder to reason about because
  -- multiple packages share the same outBase tree.
  -- Source set indicator: tests are generated when --include-tests is set
  -- AND we're scoped to a single package. (In --all-packages mode, tests
  -- are generated separately via testMods.)
  let sourceSetForFilter = if optIncludeTests opts then "test" else "main"

  -- Stage 7 freshness filtering stays active with or without --prune-stale
  -- (#357). The prune step's keep-set is derived from the *owned* module
  -- set (moduleFilePaths over modsToGenerateScoped), so Stage-7-skipped
  -- modules' files are protected without re-running the coder for them.
  modsToGenerateScopedFiltered <- case optPackage opts of
    Just pkg -> filterByTargetDigest outBase pkg sourceSetForFilter modsToGenerateScoped
    Nothing  -> return modsToGenerateScoped

  -- Prepend synthesized source modules to modsToGenerate (deduping by namespace
  -- to keep ordering stable). They go into the same universe as the main modules.
  --
  -- The translingual lowerPrimitiveDefinitions rewrites Definition.primitive arms
  -- to Definition.term arms (with term-encoded PrimitiveDefinition values), so
  -- the host coder sees a uniform terms module. Applied to both the emit set
  -- and the universe to keep references consistent. Defaults from defaultImplementation
  -- are already typed (inference ran in update-json-main).
  --
  -- For now we apply the lowering only to the Haskell target, because the
  -- Java/Python/Scala/Lisp/Go coders haven't been adapted to handle the
  -- term-encoded PrimitiveDefinition record (they fail with "extraction
  -- error" in resolution). Once those coders gain support, drop this
  -- target check and apply lowering universally.
  -- Lowering of primitive modules (lowerPrimitiveDefinitions rewrites Definition.primitive
  -- arms to term-encoded PrimitiveDefinition values so a host coder can emit hydra.lib.*
  -- as ordinary data modules).
  --
  -- For HASKELL, lowering applies uniformly to every module in a single pass (the Haskell
  -- coder doesn't type-check during emission, so the lowered hydra.lib.* bindings coexist
  -- with the modules that call those primitives).
  --
  -- For the OTHER hosts (which DO reconstruct types during emission), the lowered
  -- hydra.lib.* PrimitiveDefinition bindings would shadow the same-named callable
  -- primitives and corrupt type reconstruction of consumer modules (e.g. let-hoisted
  -- higher-order functions whose parameters receive primitives). So we generate in TWO
  -- passes (#473 Step 0):
  --   (1) consumer pass: every module UN-lowered; hydra.lib.* stay Definition.primitive
  --       arms, which non-Haskell coders skip — primitive calls resolve to the primitive.
  --   (2) lib pass: ONLY the hydra.lib.* modules, lowered, with a universe that contains
  --       no consumer modules — so no consumer hoisting/inference sees the shadow.
  let isLibMod m = "hydra.core.lib." `isPrefixOf` unModuleName (moduleName m)
  -- The lib pass (#473 Step 0) emits hydra.lib.* PrimitiveDefinition def-modules for
  -- non-Haskell targets. It is enabled per-target only where the generated def-module
  -- path does NOT collide with the host's hand-written native implementations:
  --   * java: SAFE now — defs are capitalized class files (hydra/lib/Chars.java,
  --     hydra/lib/Math_.java) while impls live in lowercase subpackages
  --     (hydra/lib/chars/*.java) + Libraries.java/PrimitiveType.java; no filename clash.
  --   * python / scala / lisp dialects: the generated def path (hydra/lib/math.<ext>)
  --     collides with the native impl at the same path; those hosts need their impls
  --     relocated to hydra.<lang>.lib.* first (mirroring Haskell's Hydra.Core.Overlay.Haskell.Lib.*).
  --     Enabled here incrementally as each host's impls are relocated.
  let twoPassLib = target `elem` ["java", "python", "scala", "clojure", "scheme", "common-lisp", "emacs-lisp"]
  let applyLowering = if target == "haskell"
        then map CodeGeneration.lowerPrimitiveDefinitions
        else id
  let modsToGenerate' = applyLowering
        (modsToGenerateScopedFiltered ++ synthesizedSourceMods)
  let allModsFinal'   = applyLowering
        (allModsFinal ++ synthesizedSourceMods)
  -- Pass-2 (lib) inputs, used only when twoPassLib. The lib modules are lowered; their
  -- universe is the lowered lib modules plus the (un-lowered) rest for type-dependency
  -- resolution. Consumer modules in the universe stay un-lowered, so even if a lib
  -- default-implementation references another primitive, that reference resolves to the
  -- primitive rather than a lowered binding.
  let lowerLibOnly ms = map (\m -> if isLibMod m then CodeGeneration.lowerPrimitiveDefinitions m else m) ms
  let libModsToGenerate = Prelude.filter isLibMod (modsToGenerateScopedFiltered ++ synthesizedSourceMods)
  let libModsLowered    = map CodeGeneration.lowerPrimitiveDefinitions libModsToGenerate
  let libUniverse       = lowerLibOnly (allModsFinal ++ synthesizedSourceMods)

  -- Generate main modules
  let stepNum = if optIncludeCoders opts then "3" else "2"
  -- Stage 7: if every module was filtered out as fresh (and there's
  -- no synthesis to do), this is a no-op. The downstream loop over
  -- groupByPackage modsToGenerate' will naturally iterate zero times,
  -- but we log it for clarity.
  CM.when (Prelude.null modsToGenerate' && not (Prelude.null modsToGenerateScoped)) $ do
    putStrLn $ "Step " ++ stepNum ++ ": all "
      ++ show (length modsToGenerateScoped) ++ " main modules fresh; skipping generation."

  putStrLn $ "Step " ++ stepNum ++ ": Mapping " ++ show (length modsToGenerate') ++ " modules to " ++ targetCap ++ "..."

  genStart <- getCurrentTime
  let lispDialectAndExt = case target of
        "clojure"     -> Just (LispSyntax.DialectClojure,    "clj")
        "scheme"      -> Just (LispSyntax.DialectScheme,     "scm")
        "common-lisp" -> Just (LispSyntax.DialectCommonLisp, "lisp")
        "emacs-lisp"  -> Just (LispSyntax.DialectEmacsLisp,  "el")
        _             -> Nothing

  -- #630: each Lisp dialect's coder now emits the correct hydra.lib.<sub> vs.
  -- hydra.core.overlay.<langSeg>.lib.<sub> reference directly at coding time, driven by the
  -- on-disk overlay-existence set for its own dialect.
  lispKnownLibSubs <- case lispDialectAndExt of
        Just (LispSyntax.DialectClojure, _)    -> overlayLibSubs clojureOverlayLibDir
        Just (LispSyntax.DialectScheme, _)     -> overlayLibSubs schemeOverlayLibDir
        Just (LispSyntax.DialectCommonLisp, _) -> overlayLibSubs commonLispOverlayLibDir
        Just (LispSyntax.DialectEmacsLisp, _)  -> overlayLibSubs emacsLispOverlayLibDir
        Nothing                                -> return S.empty

  let lispGenerator = case lispDialectAndExt of
        Just (dialect, lispExt) -> Just (moduleToLispDialect dialect lispExt lispKnownLibSubs)
        Nothing -> Nothing

  -- #727: Clojure has a native BigDecimal, and Common Lisp/Scheme/Emacs Lisp have native
  -- bignums usable as a (coefficient . scale) cons pair, so all four get their own Language
  -- value with decimal in literalVariants, so adaptTerm no longer downgrades their decimals to
  -- float64. The shared lispLanguage is no longer used by any of the four dialects, but is
  -- kept as a safe fallback for the case expression's exhaustiveness.
  let lispLanguageForTarget = case target of
        "clojure"     -> clojureLanguage
        "common-lisp" -> commonLispLanguage
        "emacs-lisp"  -> emacsLispLanguage
        "scheme"      -> schemeLanguage
        _             -> lispLanguage

  -- 'mods' is the set this scoped package wants written. The full
  -- universe is passed for typing context only; generateSourceFiles
  -- emits files only for the modsToGenerate argument (per the existing
  -- typeModulesToGenerate / termModulesToGenerate filters in
  -- Hydra.Core.Codegen). No expansion, no prune.
  -- #473 Step 0 / #501 — consumer-pass redirect transform. The hydra.lib.* primitive
  -- IMPLEMENTATIONS live at hydra.core.overlay.<lang>.lib.* (the analog of Haskell's
  -- Hydra.Core.Overlay.Haskell.Lib.*), so hydra.lib.* is free for the generated PrimitiveDefinition
  -- def-modules (emitted by the lib pass). Generated CONSUMER code calls primitives as
  -- hydra.lib.<sub>.<fn>; rewrite those references to hydra.core.overlay.<lang>.lib.<sub>.<fn> so
  -- they resolve to the relocated impls. Applied ONLY to the consumer pass (the lib pass keeps
  -- its hydra.lib.* def-module names). Every hydra.lib.<sub> occurrence in generated source
  -- is a member access (verified), so this textual redirect is safe. No-op for Haskell/Java
  -- (Java's impls don't collide; Haskell uses the registry).
  let libSubs = ["chars","eithers","equality","functions","hashing","lists","literals","logic","maps","math","optionals","ordering","pairs","regex","sets","strings"]
  -- This list (and every libSubs* variant below) is an ALLOW-list, not a hydra.lib.* prefix
  -- match, and that is intentional: each entry names a sub-namespace that actually has a
  -- hydra.core.overlay.<lang>.lib.<sub> implementation to redirect to. A kernel-emitted, overlay-less
  -- hydra.lib.* module (e.g. hydra.core.lib.defaults, a generated Map constant with no host-native
  -- counterpart) has no such target and is correctly left out. Do NOT "simplify" redirectForSubs
  -- to match any hydra.lib.<x> generically -- that reintroduces the unconditional-rewrite bug
  -- fixed by name in the Haskell (#549) and TypeScript (#565) coders; #569 confirmed Scala/Lisp
  -- were never exposed to it precisely because this redirect stays allow-list-based. See #568
  -- for the longer-term structural fix (route by overlay-module existence instead of by name).
  -- The effectful lib sub-namespaces (#286) have native impls in Python only (hydra.core.overlay.python.lib.{effects,files,text});
  -- other hosts lack hydra.core.overlay.<lang>.lib.{effects,files,text}, so redirecting their call sites would dangle. Restrict the
  -- effectful redirect to Python by extending the sub-list only for the Python consumer transform.
  let libSubsPython = libSubs ++ ["effects","files","system","text"]
  -- Scala (#494) likewise provides native effectful impls at hydra.core.overlay.scala.lib.{effects,files,text},
  -- so its consumer call sites are redirected for these sub-namespaces too.
  let libSubsScala = libSubs ++ ["effects","files","system","text"]
  -- Clojure (#494) provides native effectful impls at hydra.core.overlay.clojure.lib.{effects,files,text}
  -- (overlay/clojure/.../hydra/overlay/clojure/lib/{effects,files,text}.clj), so its consumer call sites
  -- are redirected for these sub-namespaces too. The other Lisp dialects (scheme/common-lisp/
  -- emacs-lisp) do not yet have these runtimes, so they keep the baseline libSubs.
  let libSubsClojure = libSubs ++ ["effects","files","system","text"]
  -- Scheme (#494) provides native effectful impls at (hydra overlay scheme lib {effects,files,text})
  -- (overlay/scheme/.../hydra/scheme/lib/{effects,files,text}.scm), so its consumer call sites
  -- are redirected for these sub-namespaces too. The other Lisp dialects (common-lisp/emacs-lisp)
  -- do not yet have these runtimes, so they keep the baseline libSubs.
  let libSubsScheme = libSubs ++ ["effects","files","system","text"]
  -- Common Lisp and Emacs Lisp each get their own per-dialect langSeg (#501). Both now ship
  -- native effectful impls at hydra/common_lisp/lib/{effects,files,text}.lisp and
  -- hydra/emacs_lisp/lib/{effects,files,text}.el, so the effectful subs are included.
  let libSubsLisp = libSubs ++ ["effects","files","system","text"]
  -- Java routes most hydra.lib.* references to hydra.core.overlay.java.lib.* via the coder's
  -- overlayJavaLibPackageAliases (so it normally needs no string redirect). But that alias is
  -- applied only on the registered-primitive emission path; primitives that fall to the
  -- plain-variable path (e.g. the effectful hydra.core.lib.system prims via
  -- unsupportedEffectPrimitive, and -- empirically, #729 land -- hydra.core.lib.eithers.Bind/
  -- Either references emitted by decode/error modules like hydra.core.decode.error.Packaging)
  -- emit the raw hydra.core.lib.<sub> package, which has no Java home (the impls live only at
  -- hydra.core.overlay.java.lib.<sub>). Redirect the full libSubs set for Java, matching every
  -- other host's redirect scope, rather than allow-listing individual subs as each one is
  -- independently discovered broken -- the alias-routed libs are unaffected (their refs are
  -- already hydra.core.overlay.java.lib.* and never match the hydra.lib. prefix). For #501/#729.
  -- Java also ships native effectful impls at hydra.core.overlay.java.lib.{effects,files,system,text}
  -- (overlay/java/hydra-kernel/.../lib/{effects,files,system,text}/*.java), so -- unlike the stale
  -- "other hosts lack these" comment above suggested -- Java's redirect scope must include them too;
  -- generated hydra-kernel TEST sources (e.g. dist/java/.../test/lib/Files.java) reference
  -- hydra.core.lib.effects.Bind/Map and hydra.core.lib.files.Status/CreateDirectory/WriteFile
  -- directly, and without this extension javac fails with "package ... does not exist" (#729 land).
  let libSubsJava = libSubs ++ ["effects","files","system","text"]
  -- For each lib sub-namespace, redirect the CODE-REFERENCE shapes the coders emit:
  --   1. member access / qualified prefix:  hydra.lib.<sub>.<fn>   (and bare prefix uses)
  --   2. bare module import (Python/Scala):  import hydra.lib.<sub>
  --   3. from-import (Python):               from hydra.lib import <sub>
  -- but NOT primitive-NAME occurrences inside string literals: a primitive's canonical
  -- name is hydra.lib.<sub>.<fn> and is embedded in term data as Name("hydra.lib...") /
  -- bare "hydra.lib..." strings. Those must stay canonical (the graph registers
  -- primitives under hydra.lib.* names; redirecting them breaks name resolution, e.g.
  -- eta-expansion). We distinguish the two purely textually: a NAME is always preceded
  -- by a double-quote; a CODE reference never is. So we protect every quote-prefixed
  -- occurrence with a sentinel, redirect the rest, then restore the sentinel.
  -- Each sub-namespace name is matched only when followed by a non-identifier boundary
  -- ('.', ';', newline, space) so e.g. "lists" never clobbers "listsX".
  let redirectForSubs subs langSeg s =
        let old = "hydra.core.lib."
            new = "hydra.core.overlay." ++ langSeg ++ ".lib."
            sentinel = "\0HYDRALIBNAME\0"  -- cannot occur in generated source
            -- A name anywhere inside a string literal is data, not a code reference (e.g. an expected error message).
            protect   = replaceInStringLiterals "hydra.core.lib." sentinel
            restore   = replaceAll sentinel "hydra.core.lib."
            repl acc sub = replaceAll (old ++ sub ++ ".")  (new ++ sub ++ ".")    -- member access
                         $ replaceAll (old ++ sub ++ ";")  (new ++ sub ++ ";")    -- import hydra.lib.X; (java/scala)
                         $ replaceAll (old ++ sub ++ "\n") (new ++ sub ++ "\n")   -- import hydra.lib.X<newline> (python)
                         $ replaceAll (old ++ sub ++ " ")  (new ++ sub ++ " ")    -- "hydra.lib.X as Y" etc.
                         $ replaceAll ("hydra.core.lib import " ++ sub) ("hydra.core.overlay." ++ langSeg ++ ".lib import " ++ sub) acc
        in restore (L.foldl' repl (protect s) subs)
  let redirectFor = redirectForSubs libSubs
  -- Scheme (R7RS) names library modules with the space-separated form `(hydra lib <sub>)`
  -- in both `define-library` headers and `(import ...)` clauses, not dotted. Redirect those
  -- to `(hydra scheme lib <sub>)`. Call sites use the flattened identifier hydra_lib_<sub>_<fn>
  -- (unchanged — resolved via the import), and primitive NAME strings are dotted "hydra.lib..."
  -- (untouched by this space-form rewrite). Idempotent and unambiguous: "(hydra lib X" only
  -- occurs as a library/import reference.
  let redirectSchemeForSubs subs langSeg s =
        let repl acc sub = replaceAll ("(hydra lib " ++ sub ++ ")") ("(hydra overlay " ++ langSeg ++ " lib " ++ sub ++ ")") acc
        in L.foldl' repl s subs
  let redirectSchemeFor = redirectSchemeForSubs libSubsScheme
  -- Common Lisp and Emacs Lisp are flat-namespace dialects: native primitive impls are plain
  -- `defvar hydra_overlay_<lang>_lib_<sub>_<fn>` in :cl-user (no per-module package). The
  -- generated consumer modules emit a defpackage `(:use ... :hydra.lib.<sub> ...)` clause for
  -- each lib they reference. In baseline `:hydra.lib.<sub>` is an EMPTY placeholder package
  -- (the loader auto-creates it), so the `:use` is a no-op and the bare symbol resolves to the
  -- flat :cl-user impl. After Step 0 the lib pass emits a REAL
  -- `(defpackage :hydra.lib.<sub> (:export :hydra_lib_<sub>_<fn> ...))` whose symbol is a
  -- PrimitiveDefinition value — so a consumer that `:use`s it imports DATA over the impl.
  -- The fix has two parts:
  --   (1) rename consumer CALL sites hydra_lib_<sub>_ -> hydra_overlay_<lang>_lib_<sub>_ (impl
  --       defvars + registry are renamed to match, by hand), so calls hit the relocated impls; and
  --   (2) DROP the `:hydra.lib.<sub>` token from consumer defpackage (:use ...) clauses, so
  --       consumers no longer import the real def-module package.
  -- Primitive NAME strings are dotted "hydra.lib..." and untouched by the underscore rewrite.
  -- langSeg is "common_lisp" or "emacs_lisp" per #501 (each dialect gets its own namespace).
  let redirectLispFlat langSeg s =
        let renameCalls acc sub = replaceAll ("hydra_lib_" ++ sub ++ "_") ("hydra_overlay_" ++ langSeg ++ "_lib_" ++ sub ++ "_") acc
            -- drop the package token from `(:use ... :hydra.lib.<sub> ...)` (leading space form)
            dropUse acc sub = replaceAll (" :hydra.lib." ++ sub) "" acc
        in L.foldl' dropUse (L.foldl' renameCalls s libSubsLisp) libSubsLisp
  -- The hand-written test environment hydra.core.test.testEnv is skip-emitted from
  -- generated output and supplied by overlay/<lang>/ under the renamed namespace
  -- hydra.core.overlay.<lang>.test.testEnv (#501). Generated test modules still
  -- reference it by its canonical name, so redirect the code reference (NOT the
  -- quoted primitive-name strings, which never contain "test.testEnv") to the
  -- overlay namespace for the dialects whose tests resolve testEnv by module
  -- reference. Clojure uses the dotted form `hydra.core.test.testEnv`; Scheme uses the
  -- space-separated library form `(hydra test testEnv)`. Common Lisp / Emacs Lisp
  -- load the hand-written test_env explicitly via their run-tests.lisp/loader, so
  -- they need no code redirect here (their loader path is fixed separately).
  let redirectClojureTestEnv langSeg s =
        replaceAll "hydra.core.test.testEnv" ("hydra.core.overlay." ++ langSeg ++ ".test.testEnv") s
  let redirectSchemeTestEnv langSeg s =
        replaceAll "(hydra test testEnv)" ("(hydra overlay " ++ langSeg ++ " test testEnv)")
          $ replaceAll "hydra.core.test.testEnv" ("hydra.core.overlay." ++ langSeg ++ ".test.testEnv") s
  -- #630: the Haskell, TypeScript, Scala, Python, and Lisp-family coders now emit
  -- the correct hydra.lib.<sub> vs. hydra.core.overlay.<lang>.lib.<sub> reference
  -- directly at coding time, driven by the on-disk overlay-existence set threaded
  -- in as an explicit parameter (haskellKnownLibSubs / typeScriptKnownLibSubs /
  -- scalaKnownLibSubs / pythonKnownLibSubs / lispKnownLibSubs, above/below) -- no
  -- post-generation text pass needed for the lib redirect any more (superseded
  -- #568's correctHaskellLibRedirect / correctTypeScriptLibRedirect and the
  -- driver-level redirectForSubs "scala" / "python" / "clojure" / redirectSchemeFor
  -- / redirectLispFlat calls). wrapLongScalaText is unrelated (pure line-wrap
  -- formatting) and stays; redirectClojureTestEnv / redirectSchemeTestEnv are
  -- unrelated (hydra.core.test.testEnv, not hydra.lib.*) and stay too. Java remains on
  -- its pre-#630 post-pass / allow-list redirect pending its own #630 fan-out.
  haskellKnownLibSubs <- overlayLibSubs haskellOverlayLibDir
  typeScriptKnownLibSubs <- overlayLibSubs typeScriptOverlayLibDir
  scalaKnownLibSubs <- overlayLibSubs scalaOverlayLibDir
  pythonKnownLibSubs <- overlayLibSubs pythonOverlayLibDir
  -- #633: Java's coder now ALSO takes an explicit overlaySubs parameter (matching the
  -- other 5 hosts above), so moduleToJava needs javaKnownLibSubs threaded in below --
  -- required for this to compile against the regenerated dist/json/hydra-java, not a
  -- behavior change. The libSubsJava/redirectForSubs "java" post-pass is INTENTIONALLY
  -- kept as-is here (not retired): whether it's still load-bearing for the effectful
  -- hydra.core.lib.system primitives is an open, empirically-unconfirmed question (#633
  -- deliverable 1/4, tracked separately) -- retiring it prematurely here would risk
  -- silently breaking Java-hosted generation of hydra.core.lib.system if it's still needed.
  javaKnownLibSubs <- overlayLibSubs javaOverlayLibDir
  -- Main trees: lib-call redirect / line-wrap only. The testEnv redirect must NOT apply here:
  -- it is a plain text replacement and would corrupt data that merely names the module
  -- (e.g. the Python coder's overlayPythonModuleAliases key "hydra.core.test.testEnv"; #812).
  let consumerTransform = case target of
        "haskell"     -> id
        "java"        -> redirectForSubs libSubsJava "java"
        "python"      -> id
        "scala"       -> wrapLongScalaText
        "typescript"  -> id
        "clojure"     -> id
        "scheme"      -> id
        "common-lisp" -> id
        "emacs-lisp"  -> id
        _             -> id
  -- Test trees: the main transform plus the testEnv -> overlay redirect (#812).
  let testConsumerTransform = case target of
        "clojure"     -> redirectClojureTestEnv "clojure"
        "scheme"      -> redirectSchemeTestEnv "scheme"
        _             -> consumerTransform
  let genForDirT :: (String -> String) -> [Module] -> FilePath -> [Module] -> IO [FilePath]
      genForDirT xform universe dir mods = case target of
        "haskell"    -> generateSourcesWithTransform xform (moduleToHaskell haskellKnownLibSubs) haskellLanguage    False dir universe mods
        "java"       -> generateSourcesWithTransform xform (moduleToJava javaKnownLibSubs) javaLanguage       False dir universe mods
        "python"     -> generateSourcesWithTransform xform (moduleToPython pythonKnownLibSubs) pythonLanguage     False dir universe mods
        "scala"      -> generateSourcesWithTransform xform (moduleToScala scalaKnownLibSubs) scalaLanguage False dir universe mods
        "go"         -> generateSourcesWithTransform xform moduleToGo  goLanguage         False dir universe mods
        "typescript" -> generateSourcesWithTransform xform (moduleToTypeScript typeScriptKnownLibSubs) typeScriptLanguage False dir universe mods
        _ | Just g <- lispGenerator ->
              generateSourcesWithTransform xform g lispLanguageForTarget False dir universe mods
        _ -> do
          putStrLn $ "Unknown target: " ++ target
          exitFailure
  -- The consumer pass uses the standard (un-lowered, for non-Haskell) universe.
  -- Consumer pass: standard universe + the lib-call redirect transform (no-op for haskell;
  -- Java redirects only hydra.core.lib.system, the rest via the coder's package aliases).
  let genForDir :: FilePath -> [Module] -> IO [FilePath]
      genForDir = genForDirT consumerTransform allModsFinal'
  -- Lib pass: isolated lowered universe + NO redirect (def-modules keep their hydra.lib.* names).
  let genForDirLib :: FilePath -> [Module] -> IO [FilePath]
      genForDirLib = genForDirT id libUniverse

  -- Per-dir keep-set for the #357 prune step. Keys are absolute output
  -- dirs; values are relative paths joinable with the key. Populated
  -- from moduleFilePaths over the *owned* module set (BEFORE Stage 7
  -- filtering) so that fresh-skipped modules' files are protected
  -- without re-running their coder. Flat-output mode is deliberately
  -- not recorded — pruning a /tmp demo dir would be surprising.
  keepRef <- newIORef (M.empty :: M.Map FilePath (S.Set FilePath))
  let recordKeep dir paths = modifyIORef' keepRef $
        M.insertWith S.union dir (S.fromList paths)
  let recordOwnedPaths dir mods =
        recordKeep dir [p | m <- mods, p <- TargetFilePaths.moduleFilePaths target m]

  -- Populate the main-set keep-set from the OWNED modules (pre-filter),
  -- grouped by package. This runs before generation so the keep-set is
  -- exhaustive whether or not Stage 7 ends up skipping individual modules
  -- as fresh.
  --
  -- Exception: in per-package mode AND --include-tests is set, the caller
  -- is a test-only invocation (see assemble-distribution.sh: the test
  -- pass omits --include-dsls, so the loaded universe is a subset of
  -- what's on disk under the main dir). Pruning main against that subset
  -- would delete legitimate DSL files. Batch mode (--all-packages) is OK
  -- because it loads the full universe.
  let testOnlyInvocation =
        optIncludeTests opts && Y.isJust (optPackage opts) && not (optAllPackages opts)
  let ownedMainGroups = groupByPackageIn routingMap (modsToGenerateScoped ++ synthesizedSourceMods)
  CM.unless testOnlyInvocation $
    case (optPackage opts, optAllPackages opts) of
      (Just pkgArg, _) ->
        CM.forM_ ownedMainGroups $ \(pkg, pkgMods) ->
          CM.when (pkg == pkgArg) $ recordOwnedPaths (packageOutMain pkg) pkgMods
      (Nothing, True)  ->
        CM.forM_ ownedMainGroups $ \(pkg, pkgMods) ->
          recordOwnedPaths (packageOutMain pkg) pkgMods
      (Nothing, False) -> return ()  -- flat-output mode: no prune

  -- Partition modules by owning package and generate each group to its own dir.
  -- Routing via PackageRouting.groupByPackage is unconditional: every module
  -- lands at <output>/<pkg>/src/main/<lang>/... based on its namespace.
  --
  -- Three routing modes:
  --   --package <pkg>   : one package, per-package dir (scoped sync path)
  --   --all-packages    : every package, per-package dirs (batch sync path)
  --   (neither)         : flat <outBase>/src/main/<target>/ (demo path)
  mainFileCount <- case (optPackage opts, optAllPackages opts) of
    (Just pkgArg, _) -> do
      let groups = groupByPackageIn routingMap modsToGenerate'
      let scopedGroups = Prelude.filter (\(pkg, _) -> pkg == pkgArg) groups
      counts <- CM.forM scopedGroups $ \(pkg, pkgMods) -> do
        let dir = packageOutMain pkg
        putStrLn $ "  " ++ pkg ++ ": " ++ show (length pkgMods) ++ " modules → " ++ dir
        paths <- genForDir dir pkgMods
        return (length paths)
      return (sum counts)
    (Nothing, True) -> do
      let groups = groupByPackageIn routingMap modsToGenerate'
      counts <- CM.forM groups $ \(pkg, pkgMods) -> do
        let dir = packageOutMain pkg
        putStrLn $ "  " ++ pkg ++ ": " ++ show (length pkgMods) ++ " modules → " ++ dir
        paths <- genForDir dir pkgMods
        return (length paths)
      return (sum counts)
    (Nothing, False) -> do
      putStrLn $ "  " ++ show (length modsToGenerate') ++ " modules → " ++ outMain
      paths <- genForDir outMain modsToGenerate'
      return (length paths)
  -- #473 Step 0 — lib pass: for non-Haskell targets, emit the hydra.lib.* primitive
  -- definition modules from their LOWERED form, in isolation from consumer modules
  -- (libUniverse contains no consumer bindings that would shadow primitives during the
  -- coder's type reconstruction). Routes each lib module to its owning package dir, the
  -- same way the consumer pass does.
  --
  -- Skip in a test-only invocation: the hydra.lib.* def-modules are MAIN-source-set
  -- artifacts, and a test pass must leave the main dir untouched. Critically, the lib
  -- pass calls recordKeep on the MAIN dir (packageOutMain) — which would re-enter the
  -- main dir into the #357 prune walk-set with ONLY the lib files as its keep-set,
  -- defeating the testOnlyInvocation guard above (which deliberately skips recording the
  -- main type modules) and pruning every generated main type module. (Found via the CL
  -- struct-compat regression: the test pass deleted dist/.../hydra/core.lisp etc., so
  -- gen-compat then emitted an empty struct-compat.lisp.)
  libFileCount <- if twoPassLib && not (Prelude.null libModsLowered) && not testOnlyInvocation
    then do
      putStrLn $ "Step " ++ stepNum ++ " (lib pass): Mapping " ++ show (length libModsLowered)
        ++ " hydra.lib.* definition modules to " ++ targetCap ++ "..."
      let runLibGroups grps = do
            counts <- CM.forM grps $ \(pkg, pkgMods) -> do
              let dir = packageOutMain pkg
              putStrLn $ "  " ++ pkg ++ ": " ++ show (length pkgMods) ++ " lib modules → " ++ dir
              paths <- genForDirLib dir pkgMods
              -- #473: record the lib pass's actual output files in the #357 prune keep-set, so the
              -- stale-prune below doesn't delete the hydra.lib.* def-modules. The pre-generation
              -- keep-set (recordOwnedPaths over the un-lowered consumer modules) does NOT cover these:
              -- the lib pass emits LOWERED modules whose filenames differ (e.g. hydra/lib/Math_.java),
              -- so they're recorded here from the paths genForDirLib actually wrote.
              recordKeep dir paths
              return (length paths)
            return (sum counts)
      case (optPackage opts, optAllPackages opts) of
        (Just pkgArg, _) ->
          runLibGroups (Prelude.filter (\(pkg, _) -> pkg == pkgArg) (groupByPackageIn routingMap libModsLowered))
        (Nothing, True) ->
          runLibGroups (groupByPackageIn routingMap libModsLowered)
        (Nothing, False) -> do
          putStrLn $ "  " ++ show (length libModsLowered) ++ " lib modules → " ++ outMain
          paths <- genForDirLib outMain libModsLowered
          recordKeep outMain paths
          return (length paths)
    else return 0
  genEnd <- getCurrentTime

  putStrLn $ "  Generated " ++ show (mainFileCount + libFileCount) ++ " files."
  putStrLn $ "  Time: " ++ formatTime (elapsed genEnd genStart)
  putStrLn ""

  -- Optionally generate test modules
  testFileCount <- if optIncludeTests opts
    then do
      putStrLn "Loading test modules from JSON..."
      -- #546: test modules are no longer kernel-only. Load each routing
      -- package's declared testModules from its OWN src/test/json tree (the
      -- kernel test JSON is at hydra-kernel/src/test/json; hydra-build's at
      -- hydra-build/src/test/json, etc.). hydra-build is the first non-kernel
      -- package to ship test modules, but the loop is general. The kernel's
      -- generated hydra.core.test.testSuite imports every package's test modules
      -- (Option A, #546/#547), so all must be loaded and emitted here.
      let pkgTestDir pkg = distJsonRoot FP.</> pkg FP.</> "src" FP.</> "test" FP.</> "json"
      -- #962: a package's test modules import its main modules, so load tests only from
      -- packages whose main modules are in the universe (hydra-ext's tests need hydra-ext).
      let testPackages = "hydra-kernel" : extPackagesToLoad
            ++ (if optIncludeCoders opts then coderPackages else [])
      testModsAll <- fmap concat $ CM.forM (Prelude.filter (`elem` testPackages) allRoutingPackages) $ \pkg -> do
        let pkgDir = pkgMainDir pkg
        testNs <- readManifestFieldOrEmpty pkgDir "testModules"
        if Prelude.null testNs
          then return []
          else loadModulesFromJson (pkgTestDir pkg) kernelModules testNs
      putStrLn $ "  Loaded " ++ show (length testModsAll) ++ " test modules"

      -- Layer 1 per-package scoping for tests: if --package <pkg> is set,
      -- narrow testMods to modules owned by that package. The universe is
      -- unchanged so cross-package refs still resolve.
      --
      -- Additionally, filter out skip-emit namespaces (e.g. hydra.core.test.testEnv).
      -- These are type-only stubs whose hand-written per-language
      -- counterparts are the source of truth; emitting them would
      -- overwrite hand-written code.
      let notSkipEmit m = moduleName m `notElem` testSkipEmitModuleNames
      -- Package-scoped test modules including skip-emit ones — used to
      -- populate the prune keep-set (skip-emit files are hand-written and
      -- must survive prune). Generation itself filters skip-emit out via
      -- testMods below.
      let testModsForKeep = case optPackage opts of
            Nothing  -> testModsAll
            Just pkg ->
              Prelude.filter
                (\m -> namespaceToPackageIn routingMap (moduleName m) == pkg)
                testModsAll
      -- #735: which cases to drop, and which targets to drop them for, are both kernel
      -- data instead of hand-copied lists (the #719 root cause: this filter and
      -- TransformJsonToTarget.java's copy drifted out of sync). A case is scale-distinct
      -- iff it carries the hydra.core.testing.Tag "scaleDistinct" (see tag_scaleDistinct in
      -- Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing); a target drops such cases iff its
      -- Language's literalVariants omits literalVariantDecimal (i.e. Literal.decimal has
      -- no real scale field there, so scale-distinctness can't be observed). Reuses
      -- lispLanguageForTarget (defined above for codegen) rather than re-deriving the Lisp
      -- dialect dispatch, so this filter and the coder always agree on each dialect's
      -- Language -- in particular all four Lisp dialects now have their own decimal-aware
      -- Language (#727), so this auto-empties without any driver edit.
      let languageForTarget t = case t of
            "haskell"    -> haskellLanguage
            "java"       -> javaLanguage
            "python"     -> pythonLanguage
            "scala"      -> scalaLanguage
            "go"         -> goLanguage
            "typescript" -> typeScriptLanguage
            _            -> lispLanguageForTarget
      let dropsScaleDistinctTests = not $ S.member LiteralVariantDecimal
            (languageConstraintsLiteralVariants (languageConstraints (languageForTarget target)))
      let isScaleDistinctTagTerm tagTerm = case tagTerm of
            TermWrap (WrappedTerm wname (TermLiteral (LiteralString s)))
              | wname == _Tag -> s == unTag tag_scaleDistinct
            _ -> False
      let isScaleDistinctCase t = case t of
            TermRecord (Record tname fields)
              | tname == _TestCaseWithMetadata ->
                  case [tags | Field fname (TermList tags) <- fields, fname == _TestCaseWithMetadata_tags] of
                    [tags] -> Prelude.any isScaleDistinctTagTerm tags
                    _ -> False
            _ -> False
      let stripScaleDistinctCases = rewriteTerm (\recurse t -> case recurse t of
            TermList els -> TermList (Prelude.filter (not . isScaleDistinctCase) els)
            t' -> t')
      let filterScaleDistinctTests m = if dropsScaleDistinctTests
            then m { moduleDefinitions = map (\d -> case d of
                  DefinitionTerm td -> DefinitionTerm (td { termDefinitionBody = stripScaleDistinctCases (termDefinitionBody td) })
                  _ -> d) (moduleDefinitions m) }
            else m
      let testMods = map filterScaleDistinctTests $ Prelude.filter notSkipEmit testModsForKeep
      case optPackage opts of
        Just pkg | length testMods /= length testModsAll ->
          putStrLn $ "  Scoping to package " ++ pkg ++ ": "
            ++ show (length testMods) ++ " of " ++ show (length testModsAll) ++ " test modules"
        _ -> return ()
      putStrLn ""

      let allUniverse = allMods ++ testModsAll

      -- When --kernel-only is active, non-kernel modules are excluded from allMainMods.
      -- But test modules may depend on non-kernel modules (e.g. hydra.core.test.serialization
      -- depends on hydra.haskell.operators). Generate those modules to outMain
      -- so test code can reference them.
      when (optKernelOnly opts) $ do
        let testExtraDeps = Prelude.filter (\ns -> unModuleName ns `notElem` kernelNsStrings)
              $ fmap moduleDependencyModule $ concatMap moduleDependencies testMods
            extModsForTests = Prelude.filter (\m -> moduleName m `elem` testExtraDeps) allMods
        when (not (Prelude.null extModsForTests)) $ do
          putStrLn $ "Generating " ++ show (length extModsForTests) ++ " ext module(s) needed by tests..."
          -- Route through genForDirT (consumerTransform) rather than raw
          -- generateSources so these modules get the #473-Step-0 primitive
          -- redirect (hydra.lib.* -> hydra.<lang>.lib.*) that the main/test sets
          -- get. Without it, e.g. hydra.build.modules calls hydra.core.lib.lists.nub
          -- as a raw PrimitiveDefinition (uncallable at runtime on non-Haskell
          -- targets: "'PrimitiveDefinition' object is not callable"). Universe is
          -- allUniverse (main + test), matching genTestForDir below.
          _ <- genForDirT consumerTransform allUniverse outMain extModsForTests
          putStrLn ""

      putStrLn $ "Mapping test modules to " ++ targetCap ++ "..."

      -- Populate the test-set keep-set from the OWNED test modules.
      -- Use testModsForKeep (package-scoped, NOT skip-emit-filtered) so
      -- that hand-written skip-emit files (e.g. Hydra/Test/TestEnv.hs)
      -- are protected from prune. See the main-set keep-set population
      -- earlier for the Stage-7 rationale.
      let ownedTestGroups = groupByPackageIn routingMap testModsForKeep
      case (optPackage opts, optAllPackages opts) of
        (Just pkgArg, _) ->
          CM.forM_ ownedTestGroups $ \(pkg, pkgMods) ->
            CM.when (pkg == pkgArg) $ recordOwnedPaths (packageOutTest pkg) pkgMods
        (Nothing, True)  ->
          CM.forM_ ownedTestGroups $ \(pkg, pkgMods) ->
            recordOwnedPaths (packageOutTest pkg) pkgMods
        (Nothing, False) -> return ()

      -- Dispatch helper for the test source set. Uses the main-set redirect transform
      -- plus the testEnv redirect (testConsumerTransform, #812) so test code's primitive
      -- invocations are rewritten hydra.lib.* -> hydra.<lang>.lib.* too (#473 Step 0).
      -- The test universe is allUniverse (main + test modules).
      let genTestForDir :: FilePath -> [Module] -> IO [FilePath]
          genTestForDir = genForDirT testConsumerTransform allUniverse

      testStart <- getCurrentTime
      count <- case (optPackage opts, optAllPackages opts) of
        (Just pkgArg, _) -> do
          let groups = groupByPackageIn routingMap testMods
          let scopedGroups = Prelude.filter (\(pkg, _) -> pkg == pkgArg) groups
          counts <- CM.forM scopedGroups $ \(pkg, pkgMods) -> do
            let dir = packageOutTest pkg
            putStrLn $ "  " ++ pkg ++ ": " ++ show (length pkgMods) ++ " test modules → " ++ dir
            paths <- genTestForDir dir pkgMods
            return (length paths)
          return (sum counts)
        (Nothing, True) -> do
          let groups = groupByPackageIn routingMap testMods
          counts <- CM.forM groups $ \(pkg, pkgMods) -> do
            let dir = packageOutTest pkg
            putStrLn $ "  " ++ pkg ++ ": " ++ show (length pkgMods) ++ " test modules → " ++ dir
            paths <- genTestForDir dir pkgMods
            return (length paths)
          return (sum counts)
        (Nothing, False) -> do
          putStrLn $ "  " ++ show (length testMods) ++ " test modules → " ++ outTest
          paths <- genTestForDir outTest testMods
          return (length paths)
      testEnd <- getCurrentTime

      putStrLn $ "  Generated " ++ show count ++ " test files."
      putStrLn $ "  Time: " ++ formatTime (elapsed testEnd testStart)
      putStrLn ""
      return count
    else return 0

  let genTestSuccess = True

  -- (Scala line-wrap moved into the generation pipeline as a content
  -- transform on each file before write. See generateSourcesWithTransform
  -- in Hydra.Generation; the scala dispatch in genForDir/genTestForDir
  -- above passes wrapLongScalaText.)

  -- #357: After all generation passes, prune each recorded output dir.
  -- A file is considered current iff it is in the just-written set for
  -- that dir OR in a keep-paths manifest the caller passed for that dir.
  -- Anything else (a leftover from a deleted/renamed source module) is
  -- deleted. Skips the digest.json sibling in case it sits inside the
  -- source set (defensive: in the current layout it does not).
  CM.when (optPruneStale opts) $ do
    owned <- readIORef keepRef
    extra <- readKeepPathsFiles (optKeepPathsFiles opts)
    -- We walk only dirs that 'owned' (the path-set from moduleFilePaths
    -- over the owned modules) claims responsibility for. The keep-paths
    -- manifest extends what counts as "kept" within those dirs (e.g.
    -- hand-written runtime files), but it does NOT add new dirs to the
    -- walk-set. Adding manifest-only dirs would let an external caller
    -- accidentally trigger a prune of a dir whose owned-paths weren't
    -- populated — e.g. a test-only invocation whose manifest mentions
    -- the main dir, in which case the manifest is the only entry for
    -- main and prune would delete every generated main file.
    let merged = M.mapWithKey (\dir ks -> S.union ks (M.findWithDefault S.empty dir extra)) owned
    if M.null merged
      then putStrLn "Prune: no per-package output dirs recorded; skipping."
      else do
        putStrLn ""
        putStrLn "Pruning stale outputs (#357)..."
        totalDeleted <- CM.foldM (\acc (dir, keep) -> do
            n <- pruneDir dir keep
            return (acc + n)
          ) 0 (M.toList merged)
        putStrLn $ "  Pruned " ++ show totalDeleted ++ " stale file(s)."
        putStrLn ""

  putStrLn "=========================================="
  putStrLn $ "Done: " ++ show mainFileCount ++ " main"
    ++ (if optIncludeTests opts then " + " ++ show testFileCount ++ " test" else "")
    ++ " files"
  putStrLn $ "  Output: " ++ outBase
  putStrLn "=========================================="

  if not genTestSuccess
    then exitFailure
    else return ()

elapsed :: UTCTime -> UTCTime -> Double
elapsed end start = realToFrac (diffUTCTime end start)

-- | Stage 7: per-module target-side freshness filter.
--
-- For each module M in the input set, check whether its current DSL
-- source hash matches the hash recorded in the per-target digest
-- (<outBase>/<owning-pkg>/digest.json's "inputs" section). If so, the
-- target output already on disk reflects exactly the same DSL content,
-- so M can be skipped (no inference, no generation, no write).
--
-- The recorded digest is in v2 format (digest-check refresh writes it
-- after a successful regen). The "inputs" map's keys are namespace
-- strings (e.g. "hydra.core.model"); values are SHA-256 hex of the DSL
-- source file as of the last successful regen.
--
-- Modules with no recorded entry are kept (treated as dirty).
-- Modules with no current DSL source (synth modules etc.) are also
-- kept — we can't verify staleness, so we don't risk a false skip.
--
-- The per-target digest is read from
-- <outBase>/<pkg>/build/<sourceSet>/digest.json, where outBase is e.g.
-- "../../dist/java" (the parent of the per-package target dirs) and
-- sourceSet is "main" or "test".
filterByTargetDigest :: FilePath -> String -> String -> [Module] -> IO [Module]
filterByTargetDigest outBase pkg sourceSet mods = do
  let digestPath = outBase FP.</> pkg FP.</> "build" FP.</> sourceSet FP.</> "digest.json"
  exists <- SD.doesFileExist digestPath
  if not exists
    then do
      putStrLn $ "  Per-module skip: no target digest at " ++ digestPath
        ++ "; keeping all " ++ show (length mods) ++ " modules"
      return mods
    else do
      stored <- DigestFormat.readDigestV2File digestPath
      let recordedInputs = Digest.digestInputs stored
      if M.null recordedInputs
        then do
          putStrLn $ "  Per-module skip: target digest empty; keeping all "
            ++ show (length mods) ++ " modules"
          return mods
        else do
          -- Compute current DSL source hashes.
          nsFiles <- Digest.discoverModuleNameFiles
          currentDigest <- Digest.hashUniverse nsFiles mods
          let isFresh m =
                let nsStr = unModuleName (moduleName m)
                in case (M.lookup nsStr recordedInputs, M.lookup (ModuleName nsStr) currentDigest) of
                     (Just rec, Just cur) -> Digest.entryHash rec == cur
                     _                    -> False
              (fresh, dirty) = partition isFresh mods
          if Prelude.null fresh
            then do
              putStrLn $ "  Per-module skip: 0 fresh / "
                ++ show (length dirty) ++ " dirty; processing all"
              return mods
            else if Prelude.null dirty
              then do
                putStrLn $ "  Per-module skip: " ++ show (length fresh)
                  ++ " fresh / 0 dirty; nothing to generate"
                return []
              else do
                putStrLn $ "  Per-module skip: " ++ show (length fresh)
                  ++ " fresh / " ++ show (length dirty)
                  ++ " dirty; excluding fresh from generation"
                return dirty

-- | #357: Load keep-paths manifests. Each manifest file holds lines of
-- the form '<sourceSetDir>\t<relPath>'. Lines that are empty, start with
-- '#', or lack a tab are skipped. The resulting map merges all manifest
-- contents keyed by source-set dir.
readKeepPathsFiles :: [FilePath] -> IO (M.Map FilePath (S.Set FilePath))
readKeepPathsFiles paths = do
  pairs <- fmap concat $ CM.forM paths $ \p -> do
    exists <- SD.doesFileExist p
    if not exists
      then do
        putStrLn $ "Warning: --keep-paths-from file not found: " ++ p
        return []
      else do
        contents <- readFile p
        return $ Y.mapMaybe parseLine (L.lines contents)
  return $ M.fromListWith S.union [(d, S.singleton r) | (d, r) <- pairs]
  where
    parseLine s = case dropWhile (== ' ') s of
      ""         -> Nothing
      '#' : _    -> Nothing
      s'         -> case break (== '\t') s' of
                      (_, [])    -> Nothing  -- no tab
                      (d, _ : r) -> Just (d, r)

-- | #357: Walk 'dir' recursively and delete every regular file whose path
-- (relative to 'dir') is not in 'keep'. The keep set holds relative paths
-- (e.g. "Hydra/Adapt.hs"), matching what 'generateSources' returns. Empty
-- directories left behind by deleted files are also removed. Returns the
-- number of files deleted.
--
-- Safety: the caller chose 'dir' (it's an output dir we just wrote to),
-- so we don't second-guess scope here. We do skip the 'digest.json'
-- sibling at the source-set root if it happens to live inside the
-- walked dir (defensive — in the current layout digest.json sits one
-- level up from the source set, so this is belt-and-suspenders).
pruneDir :: FilePath -> S.Set FilePath -> IO Int
pruneDir dir keep = do
  exists <- SD.doesDirectoryExist dir
  if not exists
    then return 0
    else do
      onDisk <- listFilesRecursivePrune dir
      let stale = Prelude.filter (\rel -> not (S.member rel keep)) onDisk
      CM.forM_ stale $ \rel -> do
        let p = dir FP.</> rel
        putStrLn $ "  - " ++ p
        SD.removeFile p
      -- Best-effort: remove empty directories left behind.
      pruneEmptyDirs dir
      return (length stale)

-- | List regular files under 'dir', returning paths relative to 'dir'.
-- Skips a top-level 'digest.json' (cf. note in pruneDir).
listFilesRecursivePrune :: FilePath -> IO [FilePath]
listFilesRecursivePrune root = go ""
  where
    go relDir = do
      let absDir = if Prelude.null relDir then root else root FP.</> relDir
      entries <- listDirectory absDir `catch` \(_ :: IOException) -> return []
      fmap concat $ CM.forM entries $ \e -> do
        let relP = if Prelude.null relDir then e else relDir FP.</> e
            absP = absDir FP.</> e
        isFile <- doesFileExist absP
        if isFile
          then return [relP | not (Prelude.null relDir) || e /= "digest.json"]
          else do
            isDir <- SD.doesDirectoryExist absP
            if isDir then go relP else return []

-- | Remove any empty subdirectories (depth-first). 'dir' itself is left
-- alone; only its descendants are pruned.
pruneEmptyDirs :: FilePath -> IO ()
pruneEmptyDirs dir = do
  entries <- listDirectory dir `catch` \(_ :: IOException) -> return []
  CM.forM_ entries $ \e -> do
    let p = dir FP.</> e
    isDir <- SD.doesDirectoryExist p
    CM.when isDir $ do
      pruneEmptyDirs p
      children <- listDirectory p `catch` \(_ :: IOException) -> return []
      CM.when (Prelude.null children) $
        SD.removeDirectory p `catch` \(_ :: IOException) -> return ()
