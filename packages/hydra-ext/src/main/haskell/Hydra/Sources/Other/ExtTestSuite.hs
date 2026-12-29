-- | Placeholder for the .hydra-only module hydra.ext.test.testSuite (#962). It registers the module in the Haskell
-- universe so that the package owns it; all definitions come from
-- packages/hydra-ext/src/main/hydra/hydra.ext.test.testSuite.hydra (see hydraAuthored in the package descriptor).

module Hydra.Sources.Other.ExtTestSuite where

import Hydra.Kernel
import qualified Hydra.Core.Overlay.Haskell.Bootstrap as Bootstrap

ns :: ModuleName
ns = ModuleName "hydra.ext.test.testSuite"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = [],
            moduleDependencies = [],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "The test suite for hydra-ext")}
