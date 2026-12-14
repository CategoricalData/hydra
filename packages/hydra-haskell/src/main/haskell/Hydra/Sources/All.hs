-- | Aggregates Hydra source modules via per-package manifest modules.
--
-- The per-package sublists (kernelModules, haskellModules, jsonModules,
-- otherModules) are defined in terms of imports from each package's
-- Manifest module. See feature_290_packaging-plan.md, "Sync system redesign
-- / Package manifests".

module Hydra.Sources.All(
  module Hydra.Sources.All,
  module Hydra.Sources.Kernel.Terms.All,
  module Hydra.Sources.Kernel.Types.All,
) where

import Hydra.Kernel
import Hydra.Sources.Kernel.Terms.All
import Hydra.Sources.Kernel.Types.All

import qualified Hydra.Sources.Kernel.Manifest as KernelManifest
import qualified Hydra.Sources.Haskell.Manifest as HaskellManifest



mainModules :: [Module]
mainModules = kernelModules ++ haskellModules ++ jsonModules ++ otherModules

-- | The DSL source module (hydra.core.dsls) must be generated separately from mainModules
-- because including it in the main generation causes a stack overflow due to the
-- complexity of its term definitions (which reference decoders, the full type graph, etc.)
dslSourceModules :: [Module]
dslSourceModules = []  -- hydra.core.dsls now a normal kernelPrimaryTermsModule (no special-casing; #555)

-- | Every compiled hydra-kernel main module, for looking up the modules its generation profile selects
-- (packages/hydra-kernel/package.json; see Hydra.PackageProfiles, #851). The lookup takes the first module of each
-- name, so the hydra.core.lib.* modules are taken unaligned, as the derived-module passes have always used them.
kernelPackageModules :: [Module]
kernelPackageModules = kernelTypesModules ++ jsonModules ++ otherModules ++ kernelLibModules ++ kernelTermsModules

-- | Kernel types and terms plus JSON runtime.
--
-- Note: this is the subset used by update-json-kernel. It is a strict subset
-- of KernelManifest.mainModules (which also includes otherModules).
kernelModules :: [Module]
kernelModules = kernelTypesModules ++ kernelTermsModules ++ jsonModules

haskellModules :: [Module]
haskellModules = HaskellManifest.mainModules

jsonModules :: [Module]
jsonModules = KernelManifest.jsonModules

otherModules :: [Module]
otherModules = KernelManifest.otherModules
