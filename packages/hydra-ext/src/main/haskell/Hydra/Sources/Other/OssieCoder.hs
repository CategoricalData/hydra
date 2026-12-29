-- | Placeholder for the .hydra-only module hydra.ext.ossie.coder (#962). It registers the module in the Haskell
-- universe so that the package owns it; all definitions come from
-- packages/hydra-ext/src/main/hydra/hydra/ext/ossie/coder.hydra (see hydraAuthored in the package descriptor).

module Hydra.Sources.Other.OssieCoder where

import Hydra.Kernel
import qualified Hydra.Core.Overlay.Haskell.Bootstrap as Bootstrap

ns :: ModuleName
ns = ModuleName "hydra.ext.ossie.coder"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = [],
            moduleDependencies = [],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Reading and writing Apache Ossie documents as terms of the Ossie model")}
