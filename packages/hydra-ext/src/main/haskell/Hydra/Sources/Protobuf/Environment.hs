-- | Type definitions for the Protobuf code generation environment.

module Hydra.Sources.Protobuf.Environment where

import           Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Dsl.Annotations
import           Hydra.Core.Overlay.Haskell.Bootstrap
import           Hydra.Core.Overlay.Haskell.Dsl.Types                    ((>:))
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types                    as T
import qualified Hydra.Sources.Kernel.Types.Core    as CoreTypes
import qualified Hydra.Sources.Kernel.Types.Typing  as TypingTypes

ns :: ModuleName
ns = ModuleName "hydra.ext.protobuf.environment"

define :: String -> Type -> TypeDefinition
define = defineType ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = (DefinitionType <$> definitions),
            moduleDependencies = unqualifiedDep <$> [
              ModuleName "hydra.core.model", ModuleName "hydra.core.typing"],
            moduleMetadata = descriptionMetadata (Just "Type definitions for the Protobuf code generation environment")}
  where
    definitions = [
      encoderStateType,
      structuralTypeRefType]

coreType :: String -> Type
coreType = typeref CoreTypes.ns

-- | State threaded through Protobuf encoding: the InferenceContext used by
-- kernel helpers (annotation reads, dependency analysis) plus a per-message
-- field-index counter.
encoderStateType :: TypeDefinition
encoderStateType = define "EncoderState" $
  doc "State threaded through Protobuf encoding: inference context plus field-index counter" $
  T.record [
    "context" >:
      doc "Inference context used by kernel utilities (annotations, dependency analysis)" $
      typingType "InferenceContext",
    "fieldIndex" >:
      doc "Counter used to assign the next Protobuf field index within the current message" $
      T.int32]

-- | A reference to a structural type (Either or Pair) with its component types
structuralTypeRefType :: TypeDefinition
structuralTypeRefType = define "StructuralTypeRef" $
  doc "A reference to a structural type (Either or Pair) with its component types" $
  T.union [
    "either" >:
      doc "An Either type with left and right component types" $
      T.pair (coreType "Type") (coreType "Type"),
    "pair" >:
      doc "A Pair type with first and second component types" $
      T.pair (coreType "Type") (coreType "Type")]

typingType :: String -> Type
typingType = typeref TypingTypes.ns
