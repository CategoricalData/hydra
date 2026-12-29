-- | Textual (.hydra) module sources for Phase 1 (#837).
--
-- A package declares which of its modules are sourced from .hydra text with a "textualSources" field in
-- its package.json: the string "all" (every module of the package that has a .hydra file), the string "main"
-- (like "all" but excluding the hydra.core.test.* test modules), or {"only": [...]} with an explicit list of module names
-- (the canonical JSON encoding of hydra.build.format.TextualSources, #851). 'substituteTextualSources' replaces those modules' compiled DSL
-- definitions in the universe with the modules parsed from their .hydra files; everything downstream
-- (validation, inference, routing, JSON writing) is unchanged, so a correctly flipped module yields
-- byte-identical JSON (see the verify-hydra-sources guard).
--
-- Failures are fatal: a listed module with no .hydra file, a .hydra file that does not parse, or a package
-- that declares textualSources but ends up substituting no module, stops the sync; there is no fallback to
-- the DSL copy. Each package with textual sources logs a line, because byte-identical output otherwise makes
-- a silent fall-back to the DSL undetectable.
module Hydra.TextualSources (
  TextualSources(..),
  readTextualSources,
  readTextualExcludes,
  universeNamesOf,
  substituteTextualSources,
  substituteTextualSourcesWithAuthored,
  substituteTextualSourcesWithAuthoredIn,
  substituteTextualSourcesWithAuthoredFrom,
  AuthoredScope(..),
  readHydraAuthored,
  authoredRoutingInput,
  authoredModuleNames,
) where

import Hydra.Kernel
import Hydra.Core.Packaging
import qualified Hydra.Core.Codegen as CodeGeneration
import qualified Hydra.Core.Parse.Packaging as ParsePackaging
import Hydra.PackageProfiles (packageModuleNames)

import Control.Monad (when)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.ByteString.Lazy as BL
import qualified Data.List as L
import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Vector as V
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

-- | Which of a package's modules are sourced from .hydra files.
data TextualSources
  = TextualNone
  | TextualAll
  | TextualMain
  | TextualOnly [ModuleName]
  deriving (Eq, Show)

-- | Read the "textualSources" field of a package directory's package.json. A missing file or field
-- means no textual sources; a malformed field is an error.
readTextualSources :: FilePath -> IO TextualSources
readTextualSources pkgDir = do
  let file = pkgDir </> "package.json"
  exists <- doesFileExist file
  if not exists then return TextualNone else do
    bytes <- BL.readFile file
    case A.eitherDecode bytes of
      Left err -> fail $ file ++ ": invalid JSON: " ++ err
      Right (A.Object km) -> case AKM.lookup (AK.fromString "textualSources") km of
        Nothing -> return TextualNone
        Just (A.String t) | T.unpack t == "all" -> return TextualAll
        Just (A.String t) | T.unpack t == "main" -> return TextualMain
        Just (A.Object v) | [(k, A.Array a)] <- AKM.toList v, AK.toString k == "only" ->
          TextualOnly <$> mapM (asModuleName file) (V.toList a)
        Just _ -> fail $ file ++ ": \"textualSources\" must be \"all\", \"main\" or {\"only\": [<module name>, ...]}"
      Right _ -> fail $ file ++ ": expected a JSON object"
  where
    asModuleName file v = case v of
      A.String t -> return (ModuleName (T.unpack t))
      _ -> fail $ file ++ ": \"textualSources\" entries must be strings"

-- | The optional "textualSourcesExclude" field of a package's package.json: a list of module-name prefixes that
-- stay DSL-sourced even under "all"/"main" (e.g. "hydra.core.lib." while the primitive-parameter format of the
-- textual syntax is undecided).
readTextualExcludes :: FilePath -> IO [String]
readTextualExcludes pkgDir = do
  let file = pkgDir </> "package.json"
  exists <- doesFileExist file
  if not exists then return [] else do
    bytes <- BL.readFile file
    case A.eitherDecode bytes of
      Left err -> fail $ file ++ ": invalid JSON: " ++ err
      Right (A.Object km) -> case AKM.lookup (AK.fromString "textualSourcesExclude") km of
        Nothing -> return []
        Just (A.Array a) -> mapM asPrefix (V.toList a)
        Just _ -> fail $ file ++ ": \"textualSourcesExclude\" must be a list of module-name prefixes"
      Right _ -> fail $ file ++ ": expected a JSON object"
  where
    asPrefix v = case v of
      A.String t -> return (T.unpack t)
      _ -> fail "textualSourcesExclude entries must be strings"

-- | The optional "hydraAuthored" field of a package's package.json: the modules that exist only as .hydra files (#977).
readHydraAuthored :: FilePath -> IO [ModuleName]
readHydraAuthored pkgDir = do
  let file = pkgDir </> "package.json"
  exists <- doesFileExist file
  if not exists then return [] else do
    bytes <- BL.readFile file
    case A.eitherDecode bytes of
      Left err -> fail $ file ++ ": invalid JSON: " ++ err
      Right (A.Object km) -> case AKM.lookup (AK.fromString "hydraAuthored") km of
        Nothing -> return []
        Just (A.Array a) -> mapM asName (V.toList a)
        Just _ -> fail $ file ++ ": \"hydraAuthored\" must be a list of module names"
      Right _ -> fail $ file ++ ": expected a JSON object"
  where
    asName v = case v of
      A.String t -> return (ModuleName (T.unpack t))
      _ -> fail "hydraAuthored entries must be strings"

-- | (package, its hydraAuthored modules) for every package under the packages root that lists any, in the shape
-- of the routing input; append it to the routing input so the package owns those modules without a placeholder (#977).
-- Main and test modules alike: routing needs both. Use 'authoredModuleNames' for one source set.
authoredRoutingInput :: FilePath -> IO [(String, [ModuleName])]
authoredRoutingInput packagesRoot = do
  pkgs <- L.sort <$> listDirectory packagesRoot
  fmap (filter (not . null . snd)) $ mapM (\pkg -> (,) pkg <$> readHydraAuthored (packagesRoot </> pkg)) pkgs

-- | Which of a package's hydraAuthored modules a caller's universe may gain. The drivers of the main source set
-- (update-json-main, update-json-manifest, update-json-kernel) hold main modules only, so an authored TEST module
-- (hydra.core.test.query, say) is always "missing" from their universe and must not be appended to it as a main
-- module; update-json-test holds both sets.
data AuthoredScope = AuthoredMain | AuthoredTest | AuthoredMainAndTest
  deriving (Eq, Show)

-- | 'authoredRoutingInput' restricted to one source set. Main and test are told apart by the package's "modules"
-- field (the partition the generation profiles use, 'packageModuleNames'), so a package that lists hydraAuthored
-- modules must declare "modules", and every authored module must be one of the declared ones.
authoredModuleNames :: AuthoredScope -> FilePath -> IO [(String, [ModuleName])]
authoredModuleNames scope packagesRoot = do
  authored <- authoredRoutingInput packagesRoot
  fmap (filter (not . null . snd)) $ mapM (\(pkg, nss) -> do
    let pkgDir = packagesRoot </> pkg
    sets <- packageModuleNames pkgDir
    (mainNs, testNs) <- case sets of
      Nothing -> fail $ pkgDir </> "package.json: hydraAuthored is declared, but there is no \"modules\" field to"
        ++ " tell its main modules from its test modules"
      Just s -> return s
    let unknown = [unModuleName ns | ns <- nss, ns `notElem` mainNs, ns `notElem` testNs]
    when (not (null unknown)) $ fail $ pkgDir </> "package.json: hydraAuthored lists modules that \"modules\" does"
      ++ " not declare: " ++ L.intercalate ", " unknown
    let keep ns = case scope of
          AuthoredMain -> ns `elem` mainNs
          AuthoredTest -> ns `elem` testNs
          AuthoredMainAndTest -> True
    return (pkg, filter keep nss)) authored

definitionName :: Definition -> Name
definitionName d = case d of
  DefinitionTerm td -> termDefinitionName td
  DefinitionType td -> typeDefinitionName td
  DefinitionPrimitive pd -> primitiveDefinitionName pd

-- | ModuleName -> fully-qualified names declared by that module (the parser's universe argument).
universeNamesOf :: [Module] -> M.Map ModuleName (S.Set Name)
universeNamesOf mods = M.fromList
  [(moduleName m, S.fromList (definitionName <$> moduleDefinitions m)) | m <- mods]

-- | Replace, in the given universe, every module that a package declares as textually sourced with the
-- module parsed from its .hydra file (packages/<pkg>/src/main/hydra/<module path>.hydra). 'packagesRoot'
-- is the directory holding the package directories, and 'owner' maps a module to the package that owns it
-- (its routing-map entry): a package's selection is restricted to the modules it owns, a package may not
-- list a module it does not own, and a .hydra file in a package's tree for a module the package does not own is
-- an error (it would otherwise substitute another package's module).
substituteTextualSources :: (ModuleName -> Maybe String) -> FilePath -> [Module] -> IO [Module]
substituteTextualSources = substituteWith Nothing

-- | Like 'substituteTextualSources', but a MAIN module listed under a package's "hydraAuthored" that is not in the
-- universe (no placeholder) is parsed from its .hydra file and appended to the result (#977). The caller's owner
-- function must know those modules (see 'authoredRoutingInput'); a placeholder that is present is replaced in place,
-- as before. Authored test modules are left alone: see 'AuthoredScope' and 'substituteTextualSourcesWithAuthoredIn'.
substituteTextualSourcesWithAuthored :: (ModuleName -> Maybe String) -> FilePath -> [Module] -> IO [Module]
substituteTextualSourcesWithAuthored = substituteWith (Just AuthoredMain)

-- | 'substituteTextualSourcesWithAuthored' for a caller whose universe holds the given source set(s).
substituteTextualSourcesWithAuthoredIn :: AuthoredScope -> (ModuleName -> Maybe String) -> FilePath -> [Module] -> IO [Module]
substituteTextualSourcesWithAuthoredIn scope = substituteWith (Just scope)

-- | 'substituteTextualSourcesWithAuthored' restricted to the hydraAuthored modules of the named packages. A driver
-- whose universe holds only some packages (update-json-kernel: the kernel) must not append another package's
-- .hydra-only modules, whose imports its universe cannot resolve.
substituteTextualSourcesWithAuthoredFrom :: [String] -> (ModuleName -> Maybe String) -> FilePath -> [Module] -> IO [Module]
substituteTextualSourcesWithAuthoredFrom pkgNames = substituteWithFiltered (Just pkgNames) (Just AuthoredMain)

substituteWith :: Maybe AuthoredScope -> (ModuleName -> Maybe String) -> FilePath -> [Module] -> IO [Module]
substituteWith = substituteWithFiltered Nothing

substituteWithFiltered :: Maybe [String] -> Maybe AuthoredScope -> (ModuleName -> Maybe String) -> FilePath -> [Module]
  -> IO [Module]
substituteWithFiltered mPkgs mScope owner packagesRoot universeMods = do
  pkgs <- L.sort <$> listDirectory packagesRoot
  -- authoredAll (every source set) backs the file-existence check below; authored (the caller's scope, and the
  -- caller's packages when it names them) is what may be appended.
  (authoredAll, authored0) <- case mScope of
    Nothing -> return ([], [])
    Just scope -> (,) <$> authoredRoutingInput packagesRoot <*> authoredModuleNames scope packagesRoot
  let authored = case mPkgs of
        Nothing -> authored0
        Just names -> [entry | entry@(pkg, _) <- authored0, pkg `elem` names]
  let present = S.fromList (moduleName <$> universeMods)
      missing = [ns | (_, nss) <- authored, ns <- nss, not (S.member ns present)]
      stub ns = Module {moduleName = ns, moduleDefinitions = [], moduleDependencies = [], moduleMetadata = Nothing}
      inUniverse = M.fromList [(moduleName m, m) | m <- universeMods ++ fmap stub missing]
  -- A hydraAuthored name must have its .hydra file: the module has no other source, so a missing or misspelled
  -- file would otherwise drop it silently.
  mapM_ (\(pkg, nss) -> mapM_ (\ns -> do
      exists <- doesFileExist (hydraFile pkg ns)
      when' (not exists) $ fail $ packagesRoot </> pkg </> "package.json: hydraAuthored lists " ++ unModuleName ns
        ++ " but " ++ hydraFile pkg ns ++ " does not exist") nss) authoredAll
  selected <- fmap concat $ mapM (selectPackageLogged inUniverse) pkgs
  -- Two-stage load (#887): the kernel's parseModules parses every selected source (stage 1), then resolves
  -- names against the dependency modules plus those stage-1 modules, so a definition that exists only in
  -- .hydra is visible to every other .hydra file. The dependency modules are the universe minus the modules
  -- being replaced; parseModules rejects a duplicate module name across the two.
  let selectedNames = S.fromList (fst <$> selected)
      depModules = [m | m <- universeMods, not (S.member (moduleName m) selectedNames)]
  sources <- mapM (\(_, file) -> (,) file <$> readFile file) selected
  loaded <- case ParsePackaging.parseModules depModules sources of
    Left err -> fail err
    Right ms -> return ms
  mapM_ (\((ns, file), m) -> when' (moduleName m /= ns) $ fail $ file ++ ": declares module "
    ++ unModuleName (moduleName m) ++ ", expected " ++ unModuleName ns) (zip selected loaded)
  let replacements = M.fromList [(moduleName m, m) | m <- loaded]
  return $ [M.findWithDefault m (moduleName m) replacements | m <- universeMods]
    ++ [m | m <- loaded, S.member (moduleName m) (S.fromList missing)]
  where
    hydraFile pkg ns = packagesRoot </> pkg </> "src/main/hydra" </> CodeGeneration.moduleNameToPath ns ++ ".hydra"
    selectPackageLogged inUniverse pkg = do
      flag <- readTextualSources (packagesRoot </> pkg)
      excludes <- readTextualExcludes (packagesRoot </> pkg)
      -- A package outside the caller's own universe (e.g. hydra-build, as seen by the
      -- kernel-only update-json-kernel/verify-json-kernel) is not this call's concern (#711).
      if flag /= TextualNone && not (any (ownedBy pkg) (M.keys inUniverse)) then return [] else do
        mods <- selectPackage inUniverse pkg flag excludes
        if flag == TextualNone then return mods else do
          strays <- strayFiles pkg
          when' (not (null strays)) $ fail $ packagesRoot </> pkg </> "package.json: textualSources is declared, but "
            ++ "these .hydra files are for modules the package does not own: " ++ L.intercalate ", " strays
          when' (null mods) $ fail $ packagesRoot </> pkg </> "package.json: textualSources is declared but no module was"
            ++ " substituted (is " ++ packagesRoot ++ " the right packages root?)"
          let nExcluded = length [ns | ns <- M.keys inUniverse, any (`L.isPrefixOf` unModuleName ns) excludes]
          hPutStrLn stderr $ "textual sources: " ++ pkg ++ ": " ++ show (length mods) ++ " modules from .hydra ("
            ++ show nExcluded ++ " excluded) under " ++ packagesRoot
          return mods
    when' c a = if c then a else return ()
    ownedBy pkg ns = owner ns == Just pkg
    -- .hydra files under the package's tree whose module the package does not own (owned by another package or
    -- by none: both would be modules that this package's textualSources must never substitute)
    strayFiles pkg = do
      let root = packagesRoot </> pkg </> "src/main/hydra"
      files <- hydraFilesUnder root
      return [ f | f <- files
                 , owner (ModuleName (L.map slashToDot (dropExt (drop (length root + 1) f)))) /= Just pkg ]
    slashToDot c = if c == '/' then '.' else c
    dropExt f = if ".hydra" `L.isSuffixOf` f then take (length f - length ".hydra") f else f
    hydraFilesUnder dir = do
      isDir <- doesDirectoryExist dir
      if not isDir then return [] else do
        entries <- L.sort <$> listDirectory dir
        fmap concat $ mapM (\e -> do
          let path = dir </> e
          sub <- doesDirectoryExist path
          if sub then hydraFilesUnder path else return [path | ".hydra" `L.isSuffixOf` e]) entries
    selectPackage inUniverse pkg flag excludes = do
      let excluded ns = any (`L.isPrefixOf` unModuleName ns) excludes
      case flag of
        TextualNone -> return []
        TextualMain -> do
          let mainOnly = [ns | ns <- M.keys inUniverse, ownedBy pkg ns, not ("hydra.core.test." `L.isPrefixOf` unModuleName ns), not (excluded ns)]
          present <- filterM' (doesFileExist . hydraFile pkg) mainOnly
          return [(ns, hydraFile pkg ns) | ns <- present]
        TextualAll -> do
          present <- filterM' (doesFileExist . hydraFile pkg) [ns | ns <- M.keys inUniverse, ownedBy pkg ns, not (excluded ns)]
          return [(ns, hydraFile pkg ns) | ns <- present]
        TextualOnly nss -> mapM (selectListed inUniverse pkg) nss
    selectListed inUniverse pkg ns = do
      let file = hydraFile pkg ns
      if not (M.member ns inUniverse)
        then fail $ packagesRoot </> pkg </> "package.json: textualSources lists " ++ unModuleName ns ++ ", which is not in the universe"
        else if not (ownedBy pkg ns)
        then fail $ packagesRoot </> pkg </> "package.json: textualSources lists " ++ unModuleName ns ++ ", which is owned by "
          ++ maybe "no package" id (owner ns)
        else do
          exists <- doesFileExist file
          if exists then return (ns, file)
            else fail $ packagesRoot </> pkg </> "package.json: textualSources lists " ++ unModuleName ns ++ " but " ++ file ++ " does not exist"
    filterM' p = fmap concat . mapM (\x -> (\b -> [x | b]) <$> p x)
