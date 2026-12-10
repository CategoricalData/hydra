module Main where

import Hydra.Sources.All (kernelModules, mainModules)
import Hydra.Sources.Test.All (testModules)
import Hydra.ExtGeneration (writeRocq)

import Control.Monad (forM_)
import Data.List (sort)
import System.Directory (copyFile, createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import System.FilePath ((</>))

-- | Copy hand-written test-support .v files (e.g. runner.v) into the
-- generated test tree so rocq compile can see them alongside the generated modules.
-- Source path is resolved relative to the current working directory, which
-- is heads/haskell/ when generate-rocq-tests runs.
copyRocqTestFiles :: FilePath -> IO ()
copyRocqTestFiles baseDir = do
  let srcDir = "src/test/rocq" </> "hydra" </> "test"
      dstDir = baseDir </> "hydra" </> "test"
  srcExists <- doesDirectoryExist srcDir
  if not srcExists
    then return ()
    else do
      createDirectoryIfMissing True dstDir
      files <- sort <$> listDirectory srcDir
      forM_ files $ \f -> do
        copyFile (srcDir </> f) (dstDir </> f)
        putStrLn ("  hydra/test/" ++ f)

main :: IO ()
main = do
  let outputDir = "../../dist/rocq/hydra-kernel/src/test/rocq"
      universe  = mainModules ++ testModules
  putStrLn "Generating Rocq (.v) files from Hydra test modules..."
  paths <- writeRocq outputDir universe testModules
  putStrLn $ "Generated " ++ show (length paths) ++ " test .v files"
  putStrLn "Copying hand-written test support files..."
  copyRocqTestFiles outputDir
  -- Kernel modules are in dist/rocq/hydra-kernel/src/main/rocq. The generated
  -- test files Require their dependencies via fully qualified `hydra.*`
  -- module paths, so both roots need to be on rocq compile's library path. See the
  -- _CoqProject in the test runner directory (written separately).
  putStrLn $ "Output: " ++ outputDir
  putStrLn $ "(Add a _CoqProject that unions the main and test trees to rocq compile.)"
