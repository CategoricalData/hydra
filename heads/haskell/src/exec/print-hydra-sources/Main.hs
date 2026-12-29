-- | Print textually-sourced kernel modules from their Haskell DSL to their .hydra path (#837).
--
-- This is the SUPPORTED way to (re)generate a .hydra file from its DSL source: it mirrors
-- verify-hydra-sources's own universe construction (package.json's "textualSources"/
-- "textualSourcesExclude" fields decide which modules are in scope), so the module selection the
-- printer uses is exactly what the parser-side guard checks against. A hand-written .hydra file
-- that happens to diverge from the DSL is not a legitimate alternative to running this tool.
--
-- For each selected module: print it from the DSL (PrintPackaging.moduleDefinitionWith), parse
-- the printed text back (ParsePackaging.parseModuleWith) against the SAME universe, and re-print
-- the parsed result. Only writes the file if the two printed forms are identical (a genuine
-- print -> parse -> print fixpoint) -- a module that fails to round-trip is reported and left on
-- disk unchanged, so a bad printer/parser interaction can never silently corrupt the committed
-- .hydra corpus.
--
-- Usage (run under bin/with-stack-slot.sh or via the bin/print-hydra-sources.sh wrapper):
--   stack exec print-hydra-sources                      -- every kernel module declared textually sourced
--   stack exec print-hydra-sources -- <ns1> <ns2> ...    -- only the named modules (must be in the textual-sources scope)
--   stack exec print-hydra-sources -- --full-fields ...  -- print every record field, including none-valued ones (#877)
--   stack exec print-hydra-sources -- --from-hydra ...   -- take every textual module from its .hydra file instead of its DSL
--                                                           twin: a .hydra -> .hydra reformat with the current printer (#906)
--   stack exec print-hydra-sources -- --from-hydra --check  -- write nothing; list the .hydra files that are not a parse-then-print
--                                                           fixpoint, with how many alias prefixes the printer would drop
-- Exits non-zero if any selected module fails to round-trip.
module Main where

import Hydra.Kernel
import Hydra.Sources.All (kernelModules)
import Hydra.Generation (modulesToGraph, buildSchemaMap)
import Hydra.Sources.Ext (
  mainModules, dslSourceModules,
  hydraRocqModules, hydraGoModules, hydraJvmModules, hydraJavaModules, hydraTypeScriptModules,
  hydraPythonModules, hydraScalaModules, hydraLispModules,
  hydraPgModules, hydraPgTestModules, hydraLspModules, hydraRdfModules, hydraRdfTestModules, hydraRustModules, hydraWasmModules,
  hydraBuildModules, hydraBuildTestModules, hydraExtPackageModules, hydraExtTestModules, extRoutingInput)
import qualified Hydra.Sources.Demos.GenPG.Transform as GenPGTransform
import qualified Hydra.Sources.Test.All as TestAll
import Hydra.PackageRouting (buildRoutingMap, namespaceToPackageMaybeIn)
import Hydra.TextualSources (AuthoredScope(..), TextualSources(..), authoredRoutingInput, readTextualSources, readTextualExcludes, substituteTextualSourcesWithAuthoredIn, universeNamesOf)
import qualified Hydra.Core.Codegen as CodeGeneration
import qualified Hydra.Core.Print.Packaging as PrintPackaging
import qualified Hydra.Core.Parse.Packaging as ParsePackaging
import Hydra.Core.Packaging

import Control.Monad (forM, when, unless, filterM)
import qualified Data.List as L
import qualified Data.Map as M
import qualified Data.Set as S
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, renameFile)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath (takeDirectory, (</>))
import System.IO (hFlush, stdout, hSetEncoding, utf8)

flushPut :: String -> IO ()
flushPut s = putStrLn s >> hFlush stdout

-- | The DSL-sourced universe, as assembled by update-json-main (minus hydra-bench and the natively
-- generated coder JSON) -- the same universe verify-hydra-sources checks against.
fullDslUniverse :: [Module]
fullDslUniverse = concat
  [ mainModules, dslSourceModules, hydraRocqModules, hydraGoModules, hydraJvmModules, hydraJavaModules
  , hydraTypeScriptModules, hydraPythonModules, hydraScalaModules, hydraLispModules, hydraPgModules, hydraPgTestModules, hydraRdfTestModules
  , hydraLspModules, hydraRdfModules, hydraRustModules, hydraWasmModules, hydraBuildModules, hydraBuildTestModules, hydraExtPackageModules
  , hydraExtTestModules
  , [GenPGTransform.module_], TestAll.testModules ]

dedupByName :: [Module] -> [Module]
dedupByName = go S.empty
  where
    go _ [] = []
    go seen (m:ms)
      | moduleName m `S.member` seen = go seen ms
      | otherwise = m : go (S.insert (moduleName m) seen) ms

-- | The set of module names a package's package.json declares as textually sourced (respecting
-- "textualSources"/"textualSourcesExclude"), restricted to names actually present in 'inUniverse'
-- -- mirrors Hydra.TextualSources.substituteTextualSources's own selection logic exactly, since a
-- printer that selected a different set than the parser-side guard checks would be worse than
-- useless. In particular, "all"/"main" are gated on the .hydra file ALREADY EXISTING under this
-- package (substituteTextualSources's own 'filterM' doesFileExist' step) -- the DSL universe is
-- shared across every package (e.g. hydra-kernel's "all" scope technically ranges over the whole
-- universe, but only the modules that already have a .hydra file under hydra-kernel's tree are
-- really in scope); otherwise a brand-new, never-before-printed module from an unrelated package
-- would get swept in and printed for the first time by accident, surfacing latent round-trip gaps
-- that are real but out of scope for this run. 'TextualOnly' is explicit by construction, so it is
-- not existence-gated -- an explicitly listed module is meant to be created if missing.
packageTextualModuleNames :: FilePath -> M.Map ModuleName Module -> IO [ModuleName]
packageTextualModuleNames pkgDir inUniverse = do
  flag <- readTextualSources pkgDir
  excludes <- readTextualExcludes pkgDir
  let excluded ns = any (`L.isPrefixOf` unModuleName ns) excludes
      existing nss = filterM (doesFileExist . hydraFilePath pkgDir) nss
  case flag of
    TextualNone -> return []
    TextualMain -> existing [ns | ns <- M.keys inUniverse, not ("hydra.core.test." `L.isPrefixOf` unModuleName ns), not (excluded ns)]
    TextualAll -> existing [ns | ns <- M.keys inUniverse, not (excluded ns)]
    TextualOnly nss -> return [ns | ns <- nss, M.member ns inUniverse]

hydraFilePath :: FilePath -> ModuleName -> FilePath
hydraFilePath pkgDir ns = pkgDir </> "src/main/hydra" </> CodeGeneration.moduleNameToPath ns ++ ".hydra"

-- | Safe-write guard (#842, #888): true iff an existing '.hydra' file at 'outPath' contains an
-- ordinary '#' comment (one that is neither a '##' doc line nor the '# hydra-syntax:' marker),
-- which the parser discards and a plain DSL-print would therefore silently drop. Detected by a
-- line scan that skips string literals and backticked names; a file that does not exist has none.
-- To be replaced by the surface-AST reader ('Located' comments), which sees them exactly.
existingFileHasComments :: FilePath -> IO Bool
existingFileHasComments path = do
  exists <- doesFileExist path
  if not exists
    then return False
    else do
      text <- readFile path
      return (any lineHasHashComment (Prelude.lines text))
  where
    lineHasHashComment l = case dropWhile (== ' ') l of
      '#':'#':_ -> False
      '#':' ':rest | "hydra-syntax:" `L.isPrefixOf` rest -> False
      cs -> scan Nothing cs
    scan _ [] = False
    scan Nothing ('"':cs) = scan (Just '"') cs
    scan Nothing ('`':cs) = scan (Just '`') cs
    scan Nothing ('#':'#':_) = False
    scan Nothing ('#':_) = True
    scan Nothing (_:cs) = scan Nothing cs
    scan (Just q) ('\\':_:cs) = scan (Just q) cs
    scan (Just q) (c:cs) | c == q = scan Nothing cs
    scan (Just q) (_:cs) = scan (Just q) cs

-- | What a run does (#906). Further printer options (for example an operator-form switch) belong here, next to
-- 'fullFields', so that one reformat applies all of them and no second tool is needed.
data Options = Options
  { optFullFields :: Bool  -- ^ print every record field, including none-valued ones (#877)
  , optFromHydra :: Bool   -- ^ take each textual module from its .hydra file rather than its DSL twin
  , optCheck :: Bool       -- ^ write nothing; report the files that are not a parse-then-print fixpoint
  }

-- | The import aliases a printed module declares ('import <module> as <alias>').
importAliases :: String -> [String]
importAliases text =
  [ alias | l <- L.lines text, ("import" : _ : "as" : alias : _) <- [words l] ]

-- | How many alias-prefixed references a module text contains ('<alias>.<name>', not preceded by an identifier
-- character), as a measure of how many prefixes a reprint drops.
countPrefixed :: String -> Int
countPrefixed text = sum [ occurrences (alias ++ ".") body | alias <- importAliases text ]
  where
    body = L.unlines (filter (not . L.isPrefixOf "import ") (L.lines text))
    occurrences pat = go ' '
      where
        go prev rest = case rest of
          [] -> 0
          (c:cs) | pat `L.isPrefixOf` rest && not (isIdentChar prev) -> 1 + go c cs
                 | otherwise -> go c cs
    isIdentChar c = c `elem` ('_' : ['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9'] ++ ".")

-- | How many infix-operator tokens a module text contains (the operator forms of #711: arithmetic, comparisons and
-- the boolean connectives), as a measure of how many prefix calls a reprint turns into operators. Compared between
-- the existing text and the printed text, the difference counts the rewrites. A rewrite is also counted as a dropped
-- alias prefix, and an operator inside doc text or a string is counted too; both are heuristics.
countOperators :: String -> Int
countOperators text = sum [ length (L.filter (L.isPrefixOf op) (L.tails text)) | op <- [" + ", " - ", " * ", " / ", " == ", " < ", " <= ", " > ", " >= ", " && ", " || "] ]

-- | Print one module, round-trip check it, and write it only if the check passes AND (#842) the
-- existing file on disk (if any) carries no '#' comment that this plain DSL-print would silently
-- drop -- see 'existingFileHasComments'. A file with real comments is left untouched and
-- reported; re-printing it must go through a comment-preserving tool, never this one. By default the module is printed compactly, leaving out none-valued fields of
-- known record types (#877); with 'fullFields', every field is printed. Either way, the parsed-back
-- module must reprint to the same text, and must also print in full form to the same text as the
-- original (so the parser filled back exactly the fields the compact form left out).
printModule :: Options -> M.Map ModuleName (S.Set Name) -> M.Map Name Type -> FilePath -> Module -> IO (Bool, (Int, Int))
printModule opts universe typeEnv outPath m = do
  let fullFields = optFullFields opts
  hasComments <- existingFileHasComments outPath
  if hasComments
    then do
      flushPut $ if optCheck opts
        then "  ~ " ++ unModuleName (moduleName m) ++ " has '#' comments that a reprint would drop " ++ outPath
        else "  ✗ " ++ unModuleName (moduleName m) ++ " (existing file has '#' comments; refusing to overwrite via plain print, #842/#888)"
      return (False, (0, 0))
    else do
      let printWith = if fullFields
            then PrintPackaging.moduleDefinitionWith universe
            else PrintPackaging.moduleDefinitionWithTypes universe typeEnv
          printed = printWith m
      case ParsePackaging.parseModuleWithTypes universe typeEnv printed of
        Left err -> do
          flushPut $ "  ✗ " ++ unModuleName (moduleName m) ++ " (parse-back failed: " ++ take 300 err ++ ")"
          return (False, (0, 0))
        Right parsed ->
          let reprinted = printWith parsed
              fullMatches = PrintPackaging.moduleDefinitionWith universe parsed == PrintPackaging.moduleDefinitionWith universe m
          in if printed == reprinted && fullMatches
            then if optCheck opts
              then do
                existing <- readFile outPath
                let dropped = countPrefixed existing - countPrefixed printed
                    opsAdded = countOperators printed - countOperators existing
                if existing == printed
                  then return (True, (0, 0))
                  else do
                    flushPut $ "  ~ " ++ unModuleName (moduleName m) ++ " is not a fixpoint (" ++ show dropped ++ " prefix(es) would drop, "
                      ++ show opsAdded ++ " operator(s) would appear) " ++ outPath
                    return (False, (dropped, opsAdded))
              else do
                createDirectoryIfMissing True (takeDirectory outPath)
                -- Write beside the target and rename over it, so an interrupted run never leaves a truncated .hydra
                -- (under --from-hydra the file may have no other source).
                let tmpPath = outPath ++ ".tmp"
                writeFile tmpPath printed
                renameFile tmpPath outPath
                flushPut $ "  ✓ " ++ unModuleName (moduleName m) ++ " -> " ++ outPath
                return (True, (0, 0))
            else do
              flushPut $ "  ✗ " ++ unModuleName (moduleName m) ++ " (round-trip mismatch" ++ (if fullMatches then "" else ", optional fields not restored") ++ ", NOT written)"
              let diffs = [(i, a, b) | (i, (a, b)) <- zip [0 :: Int ..] (zip printed reprinted), a /= b]
              case diffs of
                ((i, a, b):_) -> flushPut $ "    first differing char at offset " ++ show i ++ ": " ++ show a ++ " vs " ++ show b
                [] -> flushPut "    (same prefix, differ only in trailing length)"
              return (False, (0, 0))

main :: IO ()
main = do
  hSetEncoding stdout utf8
  allArgs <- getArgs
  let flags = ["--full-fields", "--from-hydra", "--check"]
      opts = Options { optFullFields = "--full-fields" `elem` allArgs
                     , optFromHydra = "--from-hydra" `elem` allArgs
                     , optCheck = "--check" `elem` allArgs }
      args = filter (`notElem` flags) allArgs
      packagesRoot = "../../packages"
      wanted = fmap ModuleName args
  rootOk <- doesDirectoryExist packagesRoot
  unless rootOk $ flushPut ("packages root not found: " ++ packagesRoot) >> exitFailure
  pkgs <- L.sort <$> listDirectory packagesRoot
  when (optCheck opts && not (optFromHydra opts)) $
    flushPut "--check is only meaningful with --from-hydra (it compares a reprint of each .hydra with the file)" >> exitFailure
  let dslMods = dedupByName (kernelModules ++ fullDslUniverse)
  -- With --from-hydra, every module a package declares textual is replaced by the module parsed from its .hydra
  -- (the same loader update-json-main uses), so the printer works from the source and no DSL twin is involved (#906).
  allMods <- if optFromHydra opts
    then do
      -- #977: hydraAuthored modules (main and test) without a placeholder are parsed from their .hydra files too.
      authoredRouting <- authoredRoutingInput packagesRoot
      substituteTextualSourcesWithAuthoredIn AuthoredMainAndTest
        (namespaceToPackageMaybeIn (buildRoutingMap (extRoutingInput ++ authoredRouting))) packagesRoot dslMods
    else return dslMods
  let inUniverse = M.fromList [(moduleName m, m) | m <- allMods]
      universe = universeNamesOf allMods
      typeEnv = ParsePackaging.typeEnvOf allMods
  flushPut $ "=== print-hydra-sources: " ++ show (M.size inUniverse) ++ "-module universe ==="
  -- (package dir, [(module name, output path)]) per package that declares any textual sources.
  perPackage <- forM pkgs $ \pkg -> do
    let pkgDir = packagesRoot </> pkg
    textualNss <- packageTextualModuleNames pkgDir inUniverse
    let selected = if null wanted then textualNss else [ns | ns <- textualNss, ns `elem` wanted]
    return (pkgDir, [(ns, hydraFilePath pkgDir ns) | ns <- selected])
  let targets = [(pkgDir, ns, path, m) | (pkgDir, nss) <- perPackage, (ns, path) <- nss, Just m <- [M.lookup ns inUniverse]]
  when (null targets) $ do
    flushPut "no modules selected (check package.json \"textualSources\" and any requested module names)"
    exitFailure
  flushPut $ show (length targets) ++ " module(s) selected for printing."
  requestedButMissing <- return [ns | ns <- wanted, not (any (\(_, n, _, _) -> n == ns) targets)]
  mapM_ (\ns -> flushPut $ "  ✗ requested module not in textual-sources scope: " ++ unModuleName ns) requestedButMissing
  results <- forM targets $ \(_, _, path, m) -> printModule opts universe typeEnv path m
  let failures = length (filter (not . fst) results)
      droppedTotal = sum (map (fst . snd) results)
      operatorsTotal = sum (map (snd . snd) results)
  when (optCheck opts) $
    flushPut $ "=== check: " ++ show failures ++ " of " ++ show (length results) ++ " .hydra file(s) are not a parse-then-print fixpoint; "
      ++ show droppedTotal ++ " alias prefix(es) would drop; " ++ show operatorsTotal ++ " operator(s) would appear ==="
  if failures == 0 && null requestedButMissing
    then flushPut "=== SUCCESS ===" >> exitSuccess
    else do
      flushPut $ "=== FAILED === " ++ show failures ++ " module(s) failed to round-trip, " ++ show (length requestedButMissing) ++ " requested module(s) out of scope"
      exitFailure
