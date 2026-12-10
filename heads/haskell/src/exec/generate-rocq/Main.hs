module Main where

import Hydra.Sources.All (kernelModules)
import Hydra.ExtGeneration (writeRocq)
import Hydra.Rocq.GenerateDriver (writeRocqProject, copyRocqLibFiles)

main :: IO ()
main = do
  let outputDir = "../../dist/rocq/hydra-kernel/src/main/rocq"
  putStrLn "Generating Rocq (.v) files from Hydra kernel modules..."
  writeRocqProject outputDir
  copyRocqLibFiles outputDir
  paths <- writeRocq outputDir kernelModules kernelModules
  putStrLn $ "Generated " ++ show (length paths) ++ " .v files"
