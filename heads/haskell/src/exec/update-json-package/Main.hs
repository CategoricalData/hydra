{-# LANGUAGE OverloadedStrings #-}

-- | Regenerate the dist/json of .hydra-sourced packages on the Haskell host (#672 C0d).
--
-- The Haskell counterpart of heads/java/src/main/java/hydra/UpdateJson.java and
-- heads/python/src/main/python/hydra/update_json.py. All of the build logic is the host-neutral
-- hydra.build.updatejson.updatePackage: this driver only reads its inputs (package.json, the dependencies'
-- dist/json modules and manifests, the .hydra sources and the package's existing dist/json paths) and writes
-- its result. It reads module sources only from packages/ and dist/json, never from the Haskell DSL.
--
-- Usage: update-json-package --hydra-root <dir> --dist-json-root <dir> [--package <pkg>]...

module Main where

import Hydra.Core.Overlay.Haskell.Bootstrap (bootstrapGraph)
import Hydra.Generation (parseJsonFile, showError)
import qualified Hydra.Build.Updatejson as Updatejson
import qualified Hydra.Core.Bootstrap as Bootstrap
import qualified Hydra.Core.Decode.Packaging as DecodePackaging
import qualified Hydra.Core.Errors as Errors
import qualified Hydra.Core.Json.Decode as JsonDecode
import qualified Hydra.Core.Json.Model as JsonModel
import qualified Hydra.Core.Model as Model
import qualified Hydra.Core.Scoping as Scoping
import qualified Hydra.Core.Strip as Strip
import qualified Hydra.Kernel as Kernel

import Control.Monad (forM, forM_, unless, when)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.List as L
import qualified Data.Map as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified System.Directory as SD
import System.Environment (getArgs)
import System.Exit (exitFailure)
import qualified System.FilePath as FP
import System.IO (hPutStrLn, stderr)

data Args = Args {argsHydraRoot :: FilePath, argsDistJsonRoot :: FilePath, argsPackages :: [String]}

fail' :: String -> IO a
fail' msg = hPutStrLn stderr ("update-json-package: " ++ msg) >> exitFailure

parseArgs :: [String] -> IO Args
parseArgs = go (Args "" "" [])
  where
    go a ("--hydra-root" : d : rest) = go a {argsHydraRoot = d} rest
    go a ("--dist-json-root" : d : rest) = go a {argsDistJsonRoot = d} rest
    go a ("--package" : p : rest) = go a {argsPackages = argsPackages a ++ [p]} rest
    go a [] = do
      when (null (argsHydraRoot a) || null (argsDistJsonRoot a)) $
        fail' "usage: update-json-package --hydra-root <dir> --dist-json-root <dir> [--package <pkg>]..."
      return a
    go _ (x : _) = fail' ("unknown argument: " ++ x)

readText :: FilePath -> IO String
readText path = T.unpack . TE.decodeUtf8 <$> BS.readFile path

-- | A package's package.json, as a JSON object.
packageDescriptor :: FilePath -> String -> IO A.Object
packageDescriptor hydraRoot pkg = do
  let path = hydraRoot FP.</> "packages" FP.</> pkg FP.</> "package.json"
  bytes <- BL.readFile path
  case A.eitherDecode bytes of
    Right (A.Object o) -> return o
    Right _ -> fail' (path ++ ": expected a JSON object")
    Left err -> fail' (path ++ ": " ++ err)

textualSourcesAll :: A.Object -> Bool
textualSourcesAll o = AKM.lookup "textualSources" o == Just (A.String "all")

-- | Whether a package.json's textualSources lists its .hydra modules ({"only": [...]}).
textualSourcesListed :: A.Object -> Bool
textualSourcesListed o = case AKM.lookup "textualSources" o of
  Just (A.Object _) -> True
  _ -> False

-- | The package's transitive dependencies, each after its own dependencies (as UpdateJson.dependencyClosure).
dependencyClosure :: FilePath -> String -> IO [String]
dependencyClosure hydraRoot pkg = reverse <$> add [] [] pkg
  where
    add visiting out p = do
      when (p `elem` visiting) $ fail' (p ++ ": package.json dependencies form a cycle")
      desc <- packageDescriptor hydraRoot p
      deps <- case AKM.lookup "dependencies" desc of
        Nothing -> return []
        Just (A.Array xs) -> forM (foldr (:) [] xs) $ \v -> case v of
          A.String s -> return (T.unpack s)
          _ -> fail' (p ++ ": package.json dependencies: expected strings")
        Just _ -> fail' (p ++ ": package.json dependencies: expected a list")
      let step acc dep
            | dep `elem` acc = return acc
            | otherwise = do
                acc' <- add (p : visiting) acc dep
                return (dep : acc')
      foldlM' step out deps
    foldlM' f z xs = case xs of
      [] -> return z
      (y : ys) -> f z y >>= \z' -> foldlM' f z' ys

-- | The files under a root with a suffix, as paths relative to the root, in sorted order (as the other drivers).
sortedFiles :: FilePath -> String -> IO [FilePath]
sortedFiles root suffix = L.sort <$> walk ""
  where
    walk rel = do
      let dir = root FP.</> rel
      names <- L.sort <$> SD.listDirectory dir
      concat <$> forM names (\name -> do
        let relName = if null rel then name else rel FP.</> name
        isDir <- SD.doesDirectoryExist (root FP.</> relName)
        if isDir
          then walk relName
          else return [relName | suffix `L.isSuffixOf` name])

-- | Every module file under a dependency's dist/json main source root, so DSL wrappers resolve too.
loadMainModules :: FilePath -> IO [Kernel.Module]
loadMainModules root = do
  exists <- SD.doesDirectoryExist root
  unless exists $ fail' (root ++ ": missing; regenerate the dependency's dist/json first")
  rels <- filter (/= "manifest.json") <$> sortedFiles root ".json"
  forM rels $ \rel -> do
    parsed <- parseJsonFile (root FP.</> rel)
    case parsed of
      Left err -> fail' (root FP.</> rel ++ ": " ++ err)
      Right v -> case decodeModule v of
        Left err -> fail' (root FP.</> rel ++ ": " ++ showError err)
        Right m -> return m

-- | Decode one module file against the bootstrap type map (hydra.core.bootstrap), as the Java and Python drivers do:
-- the schema comes from the kernel itself, not from a universe of already-loaded modules.
decodeModule :: JsonModel.Value -> Either Errors.Error Kernel.Module
decodeModule v = case JsonDecode.fromJson bootstrapSchemaMap False moduleName (Model.TypeVariable moduleName) v of
    Left err -> Left (Errors.ErrorOther (Errors.OtherError err))
    Right term -> either (Left . Errors.ErrorDecoding) Right (DecodePackaging.module_ bootstrapGraph term)
  where
    moduleName = Model.Name "hydra.core.packaging.Module"

bootstrapSchemaMap :: M.Map Model.Name Model.Type
bootstrapSchemaMap = M.map
  (Strip.deannotateTypeRecursive . Model.typeSchemeBody . Scoping.fTypeToTypeScheme) Bootstrap.typesByName

writeIfChanged :: FilePath -> String -> IO ()
writeIfChanged path content = do
  let bytes = TE.encodeUtf8 (T.pack content)
  exists <- SD.doesFileExist path
  same <- if exists then (== bytes) <$> BS.readFile path else return False
  unless same $ do
    SD.createDirectoryIfMissing True (FP.takeDirectory path)
    BS.writeFile path bytes

updatePackage :: FilePath -> FilePath -> String -> IO ()
updatePackage hydraRoot distJsonRoot pkg = do
  let pkgDir = hydraRoot FP.</> "packages" FP.</> pkg
      outRoot = distJsonRoot FP.</> pkg
  descriptor <- readText (pkgDir FP.</> "package.json")
  deps <- dependencyClosure hydraRoot pkg
  depRows <- forM deps $ \dep -> do
    let depJson = distJsonRoot FP.</> dep FP.</> "src" FP.</> "main" FP.</> "json"
    mods <- loadMainModules depJson
    manifest <- readText (depJson FP.</> "manifest.json")
    return (mods, manifest)
  let depModules = concatMap fst depRows
      depManifests = map snd depRows
  hPutStrLn stderr $ pkg ++ ": loaded " ++ show (length depModules)
    ++ " dependency modules; running hydra.build.updatejson.updatePackage"
  let sourceRoot = pkgDir FP.</> "src" FP.</> "main" FP.</> "hydra"
  sourceRels <- sortedFiles sourceRoot ".hydra"
  sources <- forM sourceRels $ \rel -> (,) rel <$> readText (sourceRoot FP.</> rel)
  existing <- fmap concat $ forM ["src/main/json", "src/test/json"] $ \sourceSet -> do
    let root = outRoot FP.</> sourceSet
    isDir <- SD.doesDirectoryExist root
    if isDir then map (sourceSet FP.</>) <$> sortedFiles root ".json" else return []
  let exemptionsFile = pkgDir FP.</> "totality-exemptions.txt"
  hasExemptions <- SD.doesFileExist exemptionsFile
  exemptions <- if hasExemptions then Just <$> readText exemptionsFile else return Nothing
  -- Under textualSources {"only": [...]}, the unlisted modules keep their current source, so updatePackage reads
  -- them from the package's own dist/json.
  desc <- packageDescriptor hydraRoot pkg
  ownModules <- if textualSourcesListed desc
    then loadMainModules (outRoot FP.</> "src" FP.</> "main" FP.</> "json")
    else return []
  case Updatejson.updatePackage bootstrapGraph descriptor depModules depManifests sources existing exemptions ownModules of
    Left err -> fail' (pkg ++ ": " ++ showError err)
    Right (writes, deletes) -> do
      forM_ writes $ \(path, content) -> writeIfChanged (outRoot FP.</> path) content
      forM_ deletes $ \path -> do
        SD.removeFile (outRoot FP.</> path)
        hPutStrLn stderr ("  pruned orphan JSON: " ++ (outRoot FP.</> path))
      hPutStrLn stderr $ pkg ++ ": wrote " ++ show (length writes) ++ " files under " ++ outRoot

-- | The default package set: the textually-sourced packages except the opt-in hydra-bench (as UpdateJson).
textualPackages :: FilePath -> IO [String]
textualPackages hydraRoot = do
  let packagesDir = hydraRoot FP.</> "packages"
  names <- L.sort <$> SD.listDirectory packagesDir
  fmap concat $ forM names $ \p -> do
    has <- SD.doesFileExist (packagesDir FP.</> p FP.</> "package.json")
    if not has then return [] else do
      desc <- packageDescriptor hydraRoot p
      return [p | textualSourcesAll desc, p /= "hydra-bench"]

main :: IO ()
main = do
  args <- getArgs >>= parseArgs
  hydraRoot <- SD.makeAbsolute (argsHydraRoot args)
  distJsonRoot <- SD.makeAbsolute (argsDistJsonRoot args)
  pkgs <- if null (argsPackages args) then textualPackages hydraRoot else return (argsPackages args)
  forM_ pkgs $ \pkg -> do
    desc <- packageDescriptor hydraRoot pkg
    unless (textualSourcesAll desc || textualSourcesListed desc) $
      fail' (pkg ++ ": package.json does not declare \"textualSources\"")
    updatePackage hydraRoot distJsonRoot pkg
  hPutStrLn stderr "done"
