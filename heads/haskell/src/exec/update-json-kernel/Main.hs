module Main where

import Hydra.Generation (writeModulesJson, generateEncoderModules, generateDecoderModules)
import Hydra.PackageProfiles (derivedSources, encodingSources)
import Hydra.Sources.All (kernelModules, kernelPackageModules)
import Hydra.Sources.Ext (extRoutingInput)
import Hydra.PackageRouting (buildRoutingMap, namespaceToPackageMaybeIn)
import Hydra.TextualSources (authoredRoutingInput, substituteTextualSourcesWithAuthoredFrom)
import qualified Hydra.Kernel as Kernel
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Control.Exception (catch, SomeException)
import qualified Data.List as L
import qualified Data.Map as M
import qualified Data.Set as S


-- | Deduplicate a list of modules by namespace, keeping the first occurrence.
-- Mirrors update-json-main's dedupByNamespace: the synthesized encode/decode
-- modules must not collide with (or shadow) a kernel module of the same name.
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
  outputDir <- parseOutputDir "../../dist/json/hydra-kernel/src/main/json"
  putStrLn "=== Generate Hydra kernel JSON ==="
  putStrLn ""

  -- The write set is exactly the kernel modules; this driver is the
  -- authoritative writer for dist/json/hydra-kernel/.../ .
  -- #837: as in update-json-main, modules a package declares in package.json "textualSources" are sourced
  -- from their .hydra files, so that .hydra-only definitions are written rather than erased.
  -- The .hydra sources are parsed against the universe of the modules passed in, and they reference modules
  -- outside either list alone (the encoding sources use hydra.core.lib.*, the kernel modules use hydra.core.yaml.*).
  -- So substitute once over both lists together, then pick each list from the result by module name.
  -- The encoding sources are the modules hydra-kernel's package.json generation profile selects for encoders
  -- and decoders (#851).
  kernelEncodingSourceModules <- derivedSources "../../packages" [] [("hydra-kernel", kernelPackageModules)]
    >>= encodingSources
  -- #977: a module hydra-kernel lists under "hydraAuthored" has no Haskell placeholder; it is parsed from its .hydra
  -- file and appended to the substituted list, so it joins the kernel write set here.
  authoredRouting <- authoredRoutingInput "../../packages"
  let owner = namespaceToPackageMaybeIn (buildRoutingMap (extRoutingInput ++ authoredRouting))
      inputMods = dedupByNamespace (kernelModules ++ kernelEncodingSourceModules)
      inputNames = S.fromList (map Kernel.moduleName inputMods)
  sourced <- substituteTextualSourcesWithAuthoredFrom ["hydra-kernel"] owner "../../packages" inputMods
  let sourcedByName = M.fromList [(Kernel.moduleName m, m) | m <- sourced]
      sourcedOf ms = [M.findWithDefault m (Kernel.moduleName m) sourcedByName | m <- ms]
      kernelAuthored = [m | m <- sourced, not (S.member (Kernel.moduleName m) inputNames),
                            owner (Kernel.moduleName m) == Just "hydra-kernel"]
      writeMods = sourcedOf kernelModules ++ kernelAuthored
  -- #888: re-evaluate the encoding selection on the substituted modules. kernelEncodingSourceModules above was
  -- selected from the compiled modules, where a .hydra-only type module (hydra.core.syntax) is an empty
  -- placeholder and so not a "types" module; evaluated here, the selection agrees with update-json-main's and
  -- the manifest's, and the module's encoders and decoders join the inference universe below as they do there.
  encodingSourceMods <- derivedSources "../../packages" sourced [("hydra-kernel", kernelPackageModules)]
    >>= encodingSources

  -- The INFERENCE universe must additionally include the synthesized
  -- hydra.core.encode.*/hydra.core.decode.* modules. Several kernel modules reference
  -- decoder bindings (e.g. hydra.core.decoding's decodeType, since #740, pulls in
  -- hydra.core.decode.model.type via decoderFullResultType), and inference of the
  -- kernel write set cannot resolve those references unless the derived
  -- decode modules are present in the universe. update-json-main resolves the
  -- identical references by synthesizing these modules in-memory and adding
  -- them to its universe; this driver must do the same or inference fails with
  -- "no such binding: hydra.core.decode.model.type".
  --
  -- The synthesizer resolves each source module's type references against its
  -- universe argument, so that universe must cover every encoding-source
  -- module. kernelModules omits some encoding sources (e.g. hydra.core.yaml.model),
  -- so pass kernelModules ++ the encoding sources (deduped) as the synthesizer
  -- universe, otherwise encoder synthesis fails with e.g.
  -- "no such element: hydra.core.yaml.model.Node".
  let synthUniverse = dedupByNamespace (writeMods ++ encodingSourceMods)
  encMods <- generateEncoderModules synthUniverse encodingSourceMods
  decMods <- generateDecoderModules synthUniverse encodingSourceMods
  let synthesizedEncodeDecode = dedupByNamespace (encMods ++ decMods)
      universe = dedupByNamespace (synthUniverse ++ synthesizedEncodeDecode)

  putStrLn $ "Generating " ++ show (length writeMods) ++ " kernel modules to JSON"
    ++ " (inference universe: " ++ show (length universe) ++ " modules, incl. "
    ++ show (length synthesizedEncodeDecode) ++ " synthesized encode/decode)..."
  putStrLn ""

  result <- catch (writeModulesJson True outputDir universe writeMods >> return True)
                  (\e -> do
                    putStrLn $ "Error: " ++ show (e :: SomeException)
                    return False)

  if result
    then do
      putStrLn ""
      putStrLn "=== Done! ==="
      putStrLn ""
      putStrLn $ "Generated files are in: " ++ outputDir ++ "/"
    else do
      putStrLn ""
      putStrLn "=== FAILED ==="
      exitFailure

parseOutputDir :: String -> IO String
parseOutputDir defaultDir = do
  args <- getArgs
  return $ go args
  where
    go ("--output-dir" : dir : _) = dir
    go (_ : rest) = go rest
    go [] = defaultDir
