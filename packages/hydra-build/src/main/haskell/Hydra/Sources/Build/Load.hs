-- | Placeholder for the .hydra-only module hydra.build.load (#711, #977). It registers the module in the Haskell
-- universe so that the package owns it; all definitions come from
-- packages/hydra-build/src/main/hydra/hydra/build/load.hydra (see hydraAuthored in the package descriptor).

module Hydra.Sources.Build.Load where

import Hydra.Kernel
import qualified Hydra.Core.Overlay.Haskell.Bootstrap as Bootstrap

ns :: ModuleName
ns = ModuleName "hydra.build.load"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = [],
            moduleDependencies = [],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Host-neutral loading and printing of a package's .hydra sources")}
