{-# LANGUAGE FlexibleContexts #-}

-- | Registration stub for the matching of query fragments against a graph, for query answering (#867).
-- The definitions are authored in packages/hydra-kernel/src/main/hydra/hydra/core/matching.hydra, which replaces this
-- module wholesale when textual sources are substituted. Do not run print-hydra-sources on this module.
module Hydra.Sources.Kernel.Terms.Matching where

import Hydra.Kernel
import qualified Hydra.Core.Overlay.Haskell.Bootstrap as Bootstrap
import           Hydra.Sources.Kernel.Types.All


ns :: ModuleName
ns = ModuleName "hydra.core.matching"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = [],
            moduleDependencies = Bootstrap.unqualifiedDep <$> (kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Matching of query fragments against graph elements, for query answering (not case or pattern matching on terms)")}
