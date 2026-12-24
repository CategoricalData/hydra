-- | Placeholder for the .hydra-only module hydra.build.updatejson (#672). It registers the module in the Haskell universe so
-- that the package owns it; all definitions come from packages/hydra-build/src/main/hydra/hydra/build/updatejson.hydra (see
-- hydraAuthored in the package descriptor). Approved as an interim registration placeholder.

module Hydra.Sources.Build.Updatejson where

import Hydra.Kernel
import qualified Hydra.Core.Overlay.Haskell.Bootstrap as Bootstrap

ns :: ModuleName
ns = ModuleName "hydra.build.updatejson"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = [],
            moduleDependencies = [],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Host-neutral regeneration of a .hydra-sourced package's dist/json (#672)")}
