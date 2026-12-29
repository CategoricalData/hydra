-- | Export Hydra test-suite modules to JSON.
--
-- Migrated from the flat-universe writer ('writeModulesJson') to the
-- per-package incremental inference driver ('writeTestModulesJson', #395).
-- The flat path ran one Algorithm-W pass over the entire main+test
-- universe on every cache miss (~17 min wall, ~8 GB RSS); the incremental
-- path re-infers only the test modules against the already-typed main
-- universe loaded from dist/json/<pkg>/src/main/json. See #395 and #381.

module Main where

import Hydra.Generation (writeTestModulesJson)
import Hydra.PackageRouting (defaultDistJsonRoot, buildRoutingMap, namespaceToPackageMaybeIn)
import Hydra.Sources.All (mainModules)
import Hydra.Sources.Ext (extRoutingInput, hydraBuildModules, hydraBuildTestModules, hydraPgModules, hydraPgTestModules, hydraExtPackageModules, hydraExtTestModules, hydraRocqModules, hydraRdfModules, hydraRdfTestModules, hydraLspModules, hydraGoModules, hydraRustModules, hydraWasmModules)
import Hydra.Sources.Test.All (testModules)
import Hydra.TextualSources (AuthoredScope(..), authoredModuleNames, authoredRoutingInput, substituteTextualSourcesWithAuthoredIn)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Control.Exception (catch, SomeException)
import qualified Data.List as L
import qualified Data.Set as S
import Hydra.Core.Packaging (moduleName)


main :: IO ()
main = do
  distRoot <- parseDistRoot defaultDistJsonRoot
  -- #546: hydra-build is the first non-kernel package with test modules. Its
  -- main modules must seed the test-inference universe (loaded from
  -- dist/json/hydra-build/src/main/json) and its test modules must be written;
  -- both are folded in here since Sources.All.mainModules / Test.All.testModules
  -- no longer contain the build family after the extraction.
  -- #738: hydra-pg follows the same pattern as the second non-kernel package
  -- with test modules.
  -- hydra-rocq has no test modules of its own, but 'substituteTextualSources' below validates
  -- EVERY package's textualSources flag against this universe (not just the packages with test
  -- modules) -- hydra-rocq's own .hydra conversion (#711) needs its main modules present here too,
  -- purely so that validation can find them; it contributes nothing to allTestModulesDsl.
  let allMainModulesDsl = mainModules ++ hydraBuildModules ++ hydraPgModules ++ hydraExtPackageModules ++ hydraRocqModules
                          ++ hydraRdfModules
                          ++ hydraLspModules ++ hydraGoModules ++ hydraRustModules ++ hydraWasmModules
      allTestModulesDsl = testModules ++ hydraBuildTestModules ++ hydraPgTestModules ++ hydraRdfTestModules ++ hydraExtTestModules

  -- #837: modules a package declares in package.json "textualSources" (kernel main AND test modules) are
  -- sourced from their .hydra files; the substituted list is split back into main and test by module name afterwards.
  -- #977: authored modules without a placeholder are appended after the universe (main and test alike here, since this
  -- universe holds both), so the list is split by module name rather than by position.
  authoredRouting <- authoredRoutingInput "../../packages"
  substituted <- substituteTextualSourcesWithAuthoredIn AuthoredMainAndTest
    (namespaceToPackageMaybeIn (buildRoutingMap (extRoutingInput ++ authoredRouting))) "../../packages"
    (allMainModulesDsl ++ allTestModulesDsl)
  authoredTest <- authoredModuleNames AuthoredTest "../../packages"
  let testNames = S.fromList (moduleName <$> allTestModulesDsl) `S.union` S.fromList (concatMap snd authoredTest)
      (allTestModules, allMainModules) = L.partition (\m -> S.member (moduleName m) testNames) substituted

  putStrLn "=== Generate Hydra test modules JSON ==="
  putStrLn ""
  putStrLn $ "Generating " ++ show (length allTestModules)
    ++ " test modules to JSON (per-package incremental inference)..."
  putStrLn $ "dist-json root: " ++ distRoot
  putStrLn ""

  let routingMap = buildRoutingMap extRoutingInput
  result <- catch (writeTestModulesJson routingMap distRoot allMainModules allTestModules >> return True)
                  (\e -> do
                    putStrLn $ "Error: " ++ show (e :: SomeException)
                    return False)

  if result
    then do
      putStrLn ""
      putStrLn "=== Done! ==="
    else do
      putStrLn ""
      putStrLn "=== FAILED ==="
      exitFailure

-- | Parse the dist-json root. Accepts the new --dist-root flag and, for
-- call-site compatibility, the legacy --output-dir flag — which older
-- scripts pass as a full <root>/hydra-kernel/src/test/json path. When a
-- src/test/json suffix is present it is stripped back to the dist root,
-- since the per-package writer routes its own per-package subdirectories.
parseDistRoot :: String -> IO String
parseDistRoot defaultRoot = do
  args <- getArgs
  return $ go args
  where
    go ("--dist-root" : dir : _)  = dir
    go ("--output-dir" : dir : _) = stripTestSuffix dir
    go (_ : rest)                 = go rest
    go []                         = defaultRoot
    -- Strip a trailing "/<pkg>/src/test/json" so a legacy --output-dir
    -- pointing at the old single-tree path resolves to the dist root.
    stripTestSuffix dir =
      let parts = splitOnSlash dir
      in case reverse parts of
           ("json" : "test" : "src" : _pkg : rest) ->
             joinSlash (reverse rest)
           _ -> dir
    splitOnSlash = foldr step [[]]
      where
        step '/' acc       = [] : acc
        step c   (cur:rest) = (c:cur) : rest
        step _   []         = []  -- unreachable; seed is [[]]
    joinSlash = L.intercalate "/"
