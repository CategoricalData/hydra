-- | The source modules of each package's derived modules (DSL wrappers, encoders and decoders), read from the
-- package's package.json descriptor (#851).
--
-- A descriptor declares the package's module membership in its "modules" field (a scan of the package's .hydra tree,
-- or explicit lists for packages authored in a host-language DSL), and which main modules each family of derived
-- modules is generated for in its "generation" field. The JSON is decoded here into the hydra.build.format types,
-- and the selection itself is made by the translingual hydra.build.profiles evaluator, so every host that generates
-- derived modules agrees on the result. An absent family is generated for no module.
module Hydra.PackageProfiles (
  DerivedSources(..),
  derivedSources,
  encodingSources,
  packageModuleNames,
) where

import Hydra.Kernel
import Hydra.Core.Packaging
import qualified Hydra.Build.Format as Format
import qualified Hydra.Build.Profiles as Profiles
import Hydra.Generation (showError)

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.ByteString.Lazy as BL
import qualified Data.List as L
import qualified Data.Map as M
import qualified Data.Maybe as Y
import qualified Data.Text as T
import qualified Data.Vector as V
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))

-- | The source modules of each family of derived modules
data DerivedSources = DerivedSources {
  -- | The modules for which DSL wrapper modules are generated
  derivedSourcesDsl :: [Module],
  -- | The modules for which term encoder modules are generated
  derivedSourcesEncode :: [Module],
  -- | The modules for which term decoder modules are generated
  derivedSourcesDecode :: [Module]}

-- | The object's fields, failing on any field not in the given list
asObject :: [String] -> A.Value -> Either String (AKM.KeyMap A.Value)
asObject allowed v = case v of
  A.Object o -> case [AK.toString k | k <- AKM.keys o, AK.toString k `notElem` allowed] of
    [] -> Right o
    unknown -> Left $ "unknown fields " ++ L.intercalate ", " unknown ++ " (expected " ++ L.intercalate ", " allowed ++ ")"
  _ -> Left "expected an object"

decodeFamilySelection :: A.Value -> Either String Format.FamilySelection
decodeFamilySelection v = do
  o <- asObject ["select", "include", "exclude"] v
  sel <- case AKM.lookup (AK.fromString "select") o of
    Just (A.String t) | t == T.pack "none" -> Right Format.ModuleSelectorNone
    Just (A.String t) | t == T.pack "types" -> Right Format.ModuleSelectorTypes
    Just (A.String t) | t == T.pack "all" -> Right Format.ModuleSelectorAll
    _ -> Left "\"select\" must be one of none, types, all"
  inc <- optionalPatterns "include" o
  exc <- optionalPatterns "exclude" o
  return (Format.FamilySelection sel inc exc)

decodeGenerationProfile :: Maybe A.Value -> Either String Format.GenerationProfile
decodeGenerationProfile mv = case mv of
  Nothing -> Right (Format.GenerationProfile Nothing Nothing Nothing)
  Just v -> do
    o <- asObject ["dsl", "encode", "decode"] v
    let family key = traverse decodeFamilySelection (AKM.lookup (AK.fromString key) o)
    Format.GenerationProfile <$> family "dsl" <*> family "encode" <*> family "decode"

decodeModuleFilter :: A.Value -> Either String Format.ModuleFilter
decodeModuleFilter v = do
  o <- asObject ["include", "exclude"] v
  Format.ModuleFilter <$> optionalPatterns "include" o <*> optionalPatterns "exclude" o

decodeModuleSource :: A.Value -> Either String Format.ModuleSource
decodeModuleSource v = case v of
  A.Object o | [(k, body)] <- AKM.toList o -> case AK.toString k of
    "scan" -> do
      s <- asObject ["test"] body
      Format.ModuleSourceScan . Format.ModuleScan <$> traverse decodeModuleFilter (AKM.lookup (AK.fromString "test") s)
    "list" -> do
      l <- asObject ["main", "test"] body
      let names key = maybe [] (fmap ModuleName) <$> optionalPatterns key l
      Format.ModuleSourceList <$> (Format.ModuleLists <$> names "main" <*> names "test")
    other -> Left $ "unknown variant " ++ show other ++ " (expected \"scan\" or \"list\")"
  _ -> Left "expected exactly one of \"scan\" or \"list\""

-- | The source modules of each family of derived modules, for the given packages in order. 'packagesRoot' is the
-- directory holding the package directories. Each package comes with its compiled modules; a selected module is
-- taken from 'universe' when present there (so that modules substituted from their .hydra sources are used), and
-- otherwise from the package's compiled modules. Within a package, each family's modules are sorted by name.
derivedSources :: FilePath -> [Module] -> [(String, [Module])] -> IO DerivedSources
derivedSources packagesRoot universe packages = do
  perPackage <- mapM forPackage packages
  return DerivedSources {
    derivedSourcesDsl = L.concatMap (\(d, _, _) -> d) perPackage,
    derivedSourcesEncode = L.concatMap (\(_, e, _) -> e) perPackage,
    derivedSourcesDecode = L.concatMap (\(_, _, d) -> d) perPackage}
  where
    inUniverse = firstByName universe
    -- The first module of each name, as the drivers' dedupByNamespace keeps
    firstByName mods = M.fromListWith (\_ earlier -> earlier) [(moduleName m, m) | m <- mods]
    forPackage (pkg, compiled) = do
      let pkgDir = packagesRoot </> pkg
          file = pkgDir </> "package.json"
          inCompiled = firstByName compiled
          lookupModule ns = maybe (M.lookup ns inCompiled) Just (M.lookup ns inUniverse)
      desc <- readDescriptor file
      main <- mainModuleNames pkgDir file desc
      profile <- either (\err -> fail $ file ++ ": generation: " ++ err) return
        $ decodeGenerationProfile (AKM.lookup (AK.fromString "generation") desc)
      let missing = [unModuleName ns | ns <- main, Y.isNothing (lookupModule ns)]
      if not (null missing)
        then fail $ file ++ ": these main modules are declared, but no source defines them: "
          ++ L.intercalate ", " missing
        else return ()
      let mainMods = Y.mapMaybe lookupModule main
          typeNames = Profiles.typeDefiningModuleNames mainMods
          select family sel = case sel of
            Nothing -> return []
            Just s -> case Profiles.selectFamilyModules s main typeNames of
              Left err -> fail $ file ++ ": generation." ++ family ++ ": " ++ showError err
              Right names -> return (Y.mapMaybe lookupModule names)
      dsl <- select "dsl" (Format.generationProfileDsl profile)
      enc <- select "encode" (Format.generationProfileEncode profile)
      dec <- select "decode" (Format.generationProfileDecode profile)
      return (dsl, enc, dec)

-- | The single list of source modules for both encoders and decoders, which the JSON-writing drivers and
-- manifest.json's "mainEncodingModules" still require. Fails if a package selects different modules for the two
-- families; independent selection needs a separate decoder list in manifest.json.
encodingSources :: DerivedSources -> IO [Module]
encodingSources ds = if fmap moduleName enc == fmap moduleName dec
    then return enc
    else fail $ "generation profiles select different encode and decode modules, which manifest.json cannot express"
      ++ " yet (encode only: " ++ names (without dec enc) ++ "; decode only: " ++ names (without enc dec) ++ ")"
  where
    enc = derivedSourcesEncode ds
    dec = derivedSourcesDecode ds
    without xs ys = [unModuleName (moduleName m) | m <- ys, moduleName m `notElem` fmap moduleName xs]
    names ns = if null ns then "none" else L.intercalate ", " ns

-- | The (main, test) module names a package directory's package.json declares in its "modules" field, in the
-- partition the generation profiles use: a scanned package is split by its test filter, a listed package by
-- its two lists. Nothing when the descriptor or the field is absent; a malformed field is an error. Both lists
-- are sorted.
packageModuleNames :: FilePath -> IO (Maybe ([ModuleName], [ModuleName]))
packageModuleNames pkgDir = do
  let file = pkgDir </> "package.json"
  exists <- doesFileExist file
  if not exists then return Nothing else do
    desc <- readDescriptor file
    case AKM.lookup (AK.fromString "modules") desc of
      Nothing -> return Nothing
      Just v -> case decodeModuleSource v of
        Left err -> fail $ file ++ ": modules: " ++ err
        Right (Format.ModuleSourceList lists) ->
          return (Just (L.sort (Format.moduleListsMain lists), L.sort (Format.moduleListsTest lists)))
        Right (Format.ModuleSourceScan scan) -> do
          names <- scanHydraSources (pkgDir </> "src" </> "main" </> "hydra")
          let (main, test) = Profiles.partitionScannedModules scan names
          return (Just (L.sort main, L.sort test))

-- | The package's main module names, from its "modules" field
mainModuleNames :: FilePath -> FilePath -> AKM.KeyMap A.Value -> IO [ModuleName]
mainModuleNames pkgDir file desc = case AKM.lookup (AK.fromString "modules") desc of
    Nothing -> fail $ file ++ ": no \"modules\" field"
    Just v -> case decodeModuleSource v of
      Left err -> fail $ file ++ ": modules: " ++ err
      Right (Format.ModuleSourceList lists) -> return (L.sort (Format.moduleListsMain lists))
      Right (Format.ModuleSourceScan scan) -> do
        names <- scanHydraSources (pkgDir </> "src" </> "main" </> "hydra")
        return (fst (Profiles.partitionScannedModules scan names))

optionalPatterns :: String -> AKM.KeyMap A.Value -> Either String (Maybe [String])
optionalPatterns key o = case AKM.lookup (AK.fromString key) o of
  Nothing -> Right Nothing
  Just (A.Array a) -> Just <$> mapM asString (V.toList a)
  Just _ -> Left $ "\"" ++ key ++ "\" must be a list of module-name patterns"
  where
    asString x = case x of
      A.String t -> Right (T.unpack t)
      _ -> Left $ "\"" ++ key ++ "\" must be a list of module-name patterns"

readDescriptor :: FilePath -> IO (AKM.KeyMap A.Value)
readDescriptor file = do
  bytes <- BL.readFile file
  case A.eitherDecode bytes of
    Left err -> fail $ file ++ ": invalid JSON: " ++ err
    Right (A.Object km) -> return km
    Right _ -> fail $ file ++ ": expected a JSON object"

-- | Every module with a .hydra file under the given directory, named after its path
scanHydraSources :: FilePath -> IO [ModuleName]
scanHydraSources root = fmap (ModuleName . L.intercalate ".") <$> go []
  where
    go rel = do
      let dir = L.foldl (</>) root rel
      isDir <- doesDirectoryExist dir
      if not isDir then return [] else do
        entries <- L.sort <$> listDirectory dir
        fmap concat $ mapM (\e -> do
          sub <- doesDirectoryExist (dir </> e)
          if sub then go (rel ++ [e])
          else return [rel ++ [L.take (L.length e - 6) e] | ".hydra" `L.isSuffixOf` e]) entries
