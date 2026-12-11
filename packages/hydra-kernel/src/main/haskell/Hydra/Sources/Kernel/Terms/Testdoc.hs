-- | Placeholder for the .hydra-only module hydra.core.testdoc (#891). It registers the module in the kernel's Haskell
-- universe so that the package owns it; all definitions come from
-- packages/hydra-kernel/src/main/hydra/hydra/core/testdoc.hydra (see hydraAuthored in the package descriptor).

module Hydra.Sources.Kernel.Terms.Testdoc where

import Hydra.Kernel
import qualified Hydra.Core.Overlay.Haskell.Bootstrap as Bootstrap

ns :: ModuleName
ns = ModuleName "hydra.core.testdoc"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = [],
            moduleDependencies = [],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Generation of Markdown documentation pages from the kernel's test modules")}
