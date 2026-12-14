-- | Package manifest for hydra-rocq.
--
-- Owns the Rocq coder DSL sources. See feature_290_packaging-plan.md,
-- "Sync system redesign / Package manifests".
--
-- As of #337 (feature_326_coq), the entire Rocq code generator lives in
-- DSL form under `Sources/Rocq/`: Coder, Environment, Generate, Language,
-- Serde, Syntax, and Utils. Only a 36-line host-side driver remains in
-- `heads/haskell/.../Hydra/Rocq/GenerateDriver.hs` for the
-- `generateSources` signature adaptation and the `_CoqProject` writer.

module Hydra.Sources.Rocq.Manifest (
  mainModules,
  testModules,
) where

import Hydra.Kernel

import qualified Hydra.Sources.Rocq.Coder as RocqCoder
import qualified Hydra.Sources.Rocq.Environment as RocqEnvironmentSource
import qualified Hydra.Sources.Rocq.Generate as RocqGenerate
import qualified Hydra.Sources.Rocq.Language as RocqLanguage
import qualified Hydra.Sources.Rocq.Serde as RocqSerdeSource
import qualified Hydra.Sources.Rocq.Syntax as RocqSyntax
import qualified Hydra.Sources.Rocq.Utils as RocqUtils

mainModules :: [Module]
mainModules = [
  RocqCoder.module_,
  RocqEnvironmentSource.module_,
  RocqGenerate.module_,
  RocqLanguage.module_,
  RocqSerdeSource.module_,
  RocqSyntax.module_,
  RocqUtils.module_]

testModules :: [Module]
testModules = []
