-- | Placeholder for the .hydra-only module hydra.rdf.test.literals (#1048). It registers the module in the Haskell
-- universe so that the package owns it; all definitions come from
-- packages/hydra-rdf/src/main/hydra/hydra/rdf/test/literals.hydra (see hydraAuthored in the package descriptor).

module Hydra.Sources.Rdf.Test.Literals where

import Hydra.Kernel
import qualified Hydra.Core.Overlay.Haskell.Bootstrap as Bootstrap

ns :: ModuleName
ns = ModuleName "hydra.rdf.test.literals"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = [],
            moduleDependencies = [],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Test cases for the mapping from Hydra literals to RDF literals")}
