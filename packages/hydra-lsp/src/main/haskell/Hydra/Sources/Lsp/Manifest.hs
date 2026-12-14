-- | Package manifest for hydra-lsp: DSL sources for the Hydra language server (#836).

module Hydra.Sources.Lsp.Manifest (
  mainModules,
  testModules,
) where

import Hydra.Kernel

import qualified Hydra.Sources.Lsp.Analysis as LspAnalysis
import qualified Hydra.Sources.Lsp.Protocol as LspProtocol
import qualified Hydra.Sources.Lsp.Wire     as LspWire

mainModules :: [Module]
mainModules = [
  LspAnalysis.module_,
  LspProtocol.module_,
  LspWire.module_]

testModules :: [Module]
testModules = []
