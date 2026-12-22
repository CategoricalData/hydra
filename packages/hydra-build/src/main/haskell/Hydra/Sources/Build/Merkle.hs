-- | Placeholder for the .hydra-only module hydra.build.merkle (#958). It registers the module in the Haskell universe so that
-- the package owns it; all definitions come from packages/hydra-build/src/main/hydra/hydra/build/merkle.hydra (see
-- hydraAuthored in the package descriptor). Approved as an interim registration placeholder.

module Hydra.Sources.Build.Merkle where

import Hydra.Kernel
import qualified Hydra.Core.Overlay.Haskell.Bootstrap as Bootstrap

ns :: ModuleName
ns = ModuleName "hydra.build.merkle"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = [],
            moduleDependencies = [],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Host-neutral Merkle closure hashing of modules, for change detection (#958; shared with #672 and #711)")}
