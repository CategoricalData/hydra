-- | Package manifest for hydra-rust: DSL sources for the Rust coder.

module Hydra.Sources.Rust.Manifest (
  mainModules,
  testModules,
) where

import Hydra.Kernel

import qualified Hydra.Sources.Rust.Coder     as RustCoder
import qualified Hydra.Sources.Rust.Language  as RustLanguageSource
import qualified Hydra.Sources.Rust.Operators as RustOperators
import qualified Hydra.Sources.Rust.Serde     as RustSerdeSource
import qualified Hydra.Sources.Rust.Syntax    as RustSyntax

mainModules :: [Module]
mainModules = [
  RustCoder.module_,
  RustLanguageSource.module_,
  RustOperators.module_,
  RustSerdeSource.module_,
  RustSyntax.module_]

testModules :: [Module]
testModules = []
