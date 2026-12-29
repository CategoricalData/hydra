-- | Placeholder for the .hydra-only module hydra.ext.ossie.test.coder (#962). It registers the module in the Haskell
-- universe so that the package owns it; all definitions come from
-- packages/hydra-ext/src/main/hydra/hydra.ext.ossie.test.coder.hydra (see hydraAuthored in the package descriptor).

module Hydra.Sources.Other.OssieTestCoder where

import Hydra.Kernel
import qualified Hydra.Core.Overlay.Haskell.Bootstrap as Bootstrap

ns :: ModuleName
ns = ModuleName "hydra.ext.ossie.test.coder"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = [],
            moduleDependencies = [],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Tests for the Ossie coder")}
