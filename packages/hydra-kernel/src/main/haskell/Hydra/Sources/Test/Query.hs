{-# LANGUAGE FlexibleContexts #-}

-- | Registration stub for the graph pattern query answering tests (#867).
-- The tests are authored in packages/hydra-kernel/src/main/hydra/hydra/core/test/query.hydra, which replaces this
-- module wholesale when textual sources are substituted. Do not run print-hydra-sources on this module.
module Hydra.Sources.Test.Query where

-- Standard imports for tests
import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                 as Testing
import Hydra.Sources.Kernel.Types.All
import qualified Hydra.Core.Overlay.Haskell.Dsl.Phantoms      as Phantoms


ns :: ModuleName
ns = ModuleName "hydra.core.test.query"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> kernelTypesModuleNames,
            moduleMetadata = descriptionMetadata (Just "Test cases for graph pattern query answering with fragments")}
  where
    definitions = [Phantoms.toDefinition allTests]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = Phantoms.definitionInModule module_

allTests :: TypedTermDefinition TestGroup
allTests = define "allTests" $
    Phantoms.doc "Test cases for graph pattern query answering with fragments" $
    supergroup "query" ([] :: [TypedTerm TestGroup])
