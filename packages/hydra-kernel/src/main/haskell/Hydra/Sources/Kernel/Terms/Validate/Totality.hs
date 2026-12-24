-- | Placeholder for the .hydra-only module hydra.core.validate.totality (#908). It registers the module in the kernel's
-- Haskell universe so that the package owns it; all definitions come from
-- packages/hydra-kernel/src/main/hydra/hydra/core/validate/totality.hydra (see hydraAuthored in the package descriptor).

module Hydra.Sources.Kernel.Terms.Validate.Totality where

import Hydra.Kernel
import qualified Hydra.Core.Overlay.Haskell.Bootstrap as Bootstrap

ns :: ModuleName
ns = ModuleName "hydra.core.validate.totality"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = [],
            moduleDependencies = [],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "The totality rule: recursive term definitions must be structural or bounded by a decreasing fuel parameter")}
