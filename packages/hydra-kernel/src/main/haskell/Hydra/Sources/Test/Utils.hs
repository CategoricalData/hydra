-- | Registration placeholder for the .hydra-only module hydra.core.test.utils (#952). It registers the module in the
-- kernel's Haskell universe so that the package owns it; all definitions come from
-- packages/hydra-kernel/src/main/hydra/hydra/core/test/utils.hydra (see hydraAuthored in the package descriptor).

module Hydra.Sources.Test.Utils where

import Hydra.Kernel
import qualified Hydra.Core.Overlay.Haskell.Bootstrap as Bootstrap

ns :: ModuleName
ns = ModuleName "hydra.core.test.utils"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = [],
            moduleDependencies = [],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Shared utility functions for test code generation codecs")}
