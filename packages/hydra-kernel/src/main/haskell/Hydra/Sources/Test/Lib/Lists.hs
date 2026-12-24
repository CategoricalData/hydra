-- | Placeholder for the .hydra-only module hydra.core.test.lib.lists (#952). It registers the module in the kernel's
-- Haskell universe; all definitions come from
-- packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/lists.hydra (see hydraAuthored in the package descriptor).

module Hydra.Sources.Test.Lib.Lists where

import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (descriptionMetadata)

ns :: ModuleName
ns = ModuleName "hydra.core.test.lib.lists"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = [],
            moduleDependencies = [],
            moduleMetadata = descriptionMetadata (Just "Test cases for hydra.core.lib.lists primitives")}
