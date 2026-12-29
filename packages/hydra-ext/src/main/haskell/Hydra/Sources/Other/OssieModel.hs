-- | Placeholder for the .hydra-only module hydra.ext.ossie.model (#962). It registers the module in the Haskell
-- universe so that the package owns it; all definitions come from
-- packages/hydra-ext/src/main/hydra/hydra/ext/ossie/model.hydra (see hydraAuthored in the package descriptor).

module Hydra.Sources.Other.OssieModel where

import Hydra.Kernel
import qualified Hydra.Core.Overlay.Haskell.Bootstrap as Bootstrap

ns :: ModuleName
ns = ModuleName "hydra.ext.ossie.model"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = [],
            moduleDependencies = [],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "A model of the Apache Ossie core specification, Layer 1")}
