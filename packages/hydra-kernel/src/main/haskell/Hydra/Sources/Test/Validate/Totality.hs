-- | Registration stub for the .hydra-only test module hydra.core.test.validate.totality (#908). It registers the module
-- in the kernel's Haskell universe; all definitions come from
-- packages/hydra-kernel/src/main/hydra/hydra/core/test/validate/totality.hydra (see hydraAuthored in the package descriptor).
-- It is not yet wired into hydra.core.test.validate.all: a twinned aggregator cannot reference a .hydra-only test module
-- in the DSL-only verification (verify-hydra-sources --dsl); see the plan of #908.

module Hydra.Sources.Test.Validate.Totality where

import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (descriptionMetadata)

ns :: ModuleName
ns = ModuleName "hydra.core.test.validate.totality"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = [],
            moduleDependencies = [],
            moduleMetadata = descriptionMetadata (Just "Test cases for the totality rule: accepted and rejected recursive definitions")}
