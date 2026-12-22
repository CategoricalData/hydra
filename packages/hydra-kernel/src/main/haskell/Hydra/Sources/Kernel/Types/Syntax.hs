-- | Placeholder for the .hydra-only module hydra.core.syntax (#888). It registers the module in the kernel's Haskell
-- universe so that the package owns it; all definitions come from
-- packages/hydra-kernel/src/main/hydra/hydra/core/syntax.hydra (see hydraAuthored in the package descriptor).

module Hydra.Sources.Kernel.Types.Syntax where

import Hydra.Kernel
import qualified Hydra.Core.Overlay.Haskell.Bootstrap as Bootstrap

ns :: ModuleName
ns = ModuleName "hydra.core.syntax"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = [],
            moduleDependencies = [],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "A model of parsed .hydra text, before name resolution: modules, imports, doc blocks and comments as the author wrote them. Not to be confused with hydra.core.ast, the generic serialization AST which printers target.")}
