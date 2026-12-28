-- | Placeholder for the .hydra-only module hydra.rdf.test.testSuite (#1048). It registers the module in the Haskell
-- universe so that the package owns it; all definitions come from
-- packages/hydra-rdf/src/main/hydra/hydra/rdf/test/testSuite.hydra (see hydraAuthored in the package descriptor).

module Hydra.Sources.Rdf.Test.Suite where

import Hydra.Kernel
import qualified Hydra.Core.Overlay.Haskell.Bootstrap as Bootstrap

ns :: ModuleName
ns = ModuleName "hydra.rdf.test.testSuite"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = [],
            moduleDependencies = [],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "The test suite for hydra-rdf, combining its test groups")}
