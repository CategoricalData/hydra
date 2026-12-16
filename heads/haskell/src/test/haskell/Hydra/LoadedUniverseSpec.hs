-- | Pins the universe loaded from the kernel's .hydra sources (Hydra.LoadedUniverse) to the one assembled from the
-- Haskell DSL twins (Hydra.Sources.All, the kernel Manifest), so the twins can be deleted without changing what
-- the executables see (#711). A module that only exists in .hydra (those listed under 'hydraAuthored' in hydra-kernel's
-- package.json, read here rather than fixed so that later additions are covered) may be missing on the DSL side or be
-- an empty placeholder there; every other module must agree on name, dependencies, definitions
-- and, last, structure. The DSL side is aligned first ('alignDependencies' is idempotent): the kernel lists align
-- their modules, except the lib modules, whose aligned dependencies are cyclic for the DSL's own purposes. Structure
-- is compared through 'show', because 'Eq' on a term holding NaN is never true (the NaN test cases of lib.math etc.).

module Hydra.LoadedUniverseSpec where

import Hydra.Kernel
import Hydra.Core.Packaging
import qualified Hydra.LoadedUniverse as LU
import qualified Hydra.Sources.All as All
import qualified Hydra.Sources.Kernel.Manifest as Manifest
import Hydra.Sources.Kernel.AlignDependencies (alignDependencies)

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.ByteString.Lazy as BL
import qualified Data.List as L
import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Vector as V
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import qualified Test.Hspec as H


packagesRoot :: FilePath
packagesRoot = "../../packages"

-- | The modules hydra-kernel's package.json lists under "hydraAuthored" (.hydra only, no DSL twin), and the subset
-- whose .hydra file exists in this tree (a listed module's file may arrive with a later batch).
readHydraAuthored :: IO (S.Set String, S.Set String)
readHydraAuthored = do
  let file = packagesRoot </> "hydra-kernel" </> "package.json"
  bytes <- BL.readFile file
  listed <- case A.eitherDecode bytes of
    Right (A.Object km) | Just (A.Array a) <- AKM.lookup (AK.fromString "hydraAuthored") km ->
      return (S.fromList [T.unpack t | A.String t <- V.toList a])
    _ -> fail $ file ++ ": no \"hydraAuthored\" array"
  present <- filterM' (\n -> doesFileExist (hydraFile n)) (S.toList listed)
  return (listed, S.fromList present)
  where
    hydraFile n = packagesRoot </> "hydra-kernel" </> "src/main/hydra" </> map (\c -> if c == '.' then '/' else c) n ++ ".hydra"
    filterM' p = fmap concat . mapM (\x -> (\b -> [x | b]) <$> p x)

moduleNameStrings :: [Module] -> [String]
moduleNameStrings = fmap (unModuleName . moduleName)

-- | The names in only one of the two lists, as (only loaded, only DSL), minus the .hydra-only modules
onlyIn :: S.Set String -> [Module] -> [Module] -> ([String], [String])
onlyIn authored loaded dsl = (S.toList (S.difference l d S.\\ authored), S.toList (S.difference d l))
  where
    l = S.fromList (moduleNameStrings loaded)
    d = S.fromList (moduleNameStrings dsl)

-- | The modules present in both lists, paired by name
common :: S.Set String -> [Module] -> [Module] -> [(Module, Module)]
common authored loaded dsl = [(m, d) | m <- loaded, not (S.member (unModuleName (moduleName m)) authored),
                       Just d <- [M.lookup (unModuleName (moduleName m)) byName]]
  where byName = M.fromList [(unModuleName (moduleName d), alignDependencies d) | d <- dsl]

-- | The names of the common modules for which the projection differs
differing :: Eq a => S.Set String -> (Module -> a) -> [Module] -> [Module] -> [String]
differing authored f loaded dsl = [unModuleName (moduleName m) | (m, d) <- common authored loaded dsl, f m /= f d]

spec :: H.Spec
spec = H.beforeAll ((,) <$> LU.loadKernelUniverse packagesRoot <*> readHydraAuthored) $
    H.describe "Hydra.LoadedUniverse (kernel .hydra vs DSL twins, #711)" $ do
  let groups u = [
        ("kernelTypesModules", LU.kuTypesModules u, All.kernelTypesModules),
        ("kernelTermsModules", LU.kuTermsModules u, All.kernelTermsModules),
        ("kernelLibModules", LU.kuLibModules u, All.kernelLibModules),
        ("jsonModules", LU.kuJsonModules u, All.jsonModules),
        ("otherModules", LU.kuOtherModules u, All.otherModules),
        ("testModules", LU.kuTestModules u, Manifest.testModules),
        ("kernelModules", LU.kernelModules u, All.kernelModules),
        ("mainModules (kernel)", LU.mainModules u, Manifest.mainModules),
        ("mainDslModules", LU.mainDslModules u, Manifest.mainDslModules),
        ("mainEncodingModules", LU.mainEncodingModules u, Manifest.mainEncodingModules)]
      allLoaded u = LU.mainModules u ++ LU.kuTestModules u

  H.it "has the same module names in every group (modulo the .hydra-only modules)" $ \(u, (listed, _)) ->
    [(g, onlyIn listed l d) | (g, l, d) <- groups u] `H.shouldBe` [(g, ([], [])) | (g, _, _) <- groups u]

  H.it "has no duplicate module within a group" $ \(u, _) ->
    [g | (g, l, _) <- groups u, length (moduleNameStrings l) /= S.size (S.fromList (moduleNameStrings l))] `H.shouldBe` []

  H.it "declares the same dependencies for every module" $ \(u, (listed, _)) ->
    [(g, differing listed moduleDependencies l d) | (g, l, d) <- groups u,
      not (null (differing listed moduleDependencies l d))] `H.shouldBe` []

  H.it "defines the same names, in the same order, in every module" $ \(u, (listed, _)) ->
    let defNames m = definitionNameOf <$> moduleDefinitions m
    in [(g, differing listed defNames l d) | (g, l, d) <- groups u, not (null (differing listed defNames l d))]
      `H.shouldBe` []

  H.it "loads every primitive with the same default implementation" $ \(u, (listed, _)) ->
    let prims m = [(primitiveDefinitionName p, primitiveDefinitionDefaultImplementation p)
                  | DefinitionPrimitive p <- moduleDefinitions m]
    in differing listed prims (LU.kuLibModules u) All.kernelLibModules `H.shouldBe` []

  H.it "loads the .hydra-only modules with their definitions" $ \(u, (listed, _)) ->
    [n | m <- allLoaded u, let n = unModuleName (moduleName m), S.member n listed, null (moduleDefinitions m)]
      `H.shouldBe` []

  -- A listed module whose .hydra file is not in this tree yet (it arrives with a later batch) is not required
  H.it "loads every .hydra-only module whose .hydra file exists" $ \(u, (_, present)) ->
    S.toList (S.difference present (S.fromList (moduleNameStrings (allLoaded u)))) `H.shouldBe` []

  H.it "has structurally equal modules" $ \(u, (listed, _)) ->
    [(g, differing listed show l d) | (g, l, d) <- groups u, not (null (differing listed show l d))] `H.shouldBe` []

definitionNameOf :: Definition -> Name
definitionNameOf d = case d of
  DefinitionTerm td -> termDefinitionName td
  DefinitionType td -> typeDefinitionName td
  DefinitionPrimitive pd -> primitiveDefinitionName pd
