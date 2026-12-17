module Hydra.Sources.Wasm.Language where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
import Hydra.Core.File (_FileExtension)
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                   as Phantoms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Annotations                     as Annotations
import qualified Hydra.Core.Overlay.Haskell.Bootstrap                       as Bootstrap
import qualified Hydra.Core.Overlay.Haskell.Dsl.LiteralTypes                    as LiteralTypes
import qualified Hydra.Core.Overlay.Haskell.Dsl.Literals                        as Literals
import qualified Hydra.Core.Dsl.Paths                      as Paths
import qualified Hydra.Core.Dsl.Ast                        as Ast
import qualified Hydra.Core.Overlay.Haskell.Dsl.Base                       as MetaBase
import qualified Hydra.Core.Dsl.Coders                     as Coders
import qualified Hydra.Core.Dsl.Util                    as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core                       as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Graph                      as Graph
import qualified Hydra.Core.Dsl.Json.Model                       as Json
import qualified Hydra.Core.Dsl.Lib.Chars                  as Chars
import qualified Hydra.Core.Dsl.Lib.Eithers                as Eithers
import qualified Hydra.Core.Dsl.Lib.Equality               as Equality
import qualified Hydra.Core.Dsl.Lib.Lists                  as Lists
import qualified Hydra.Core.Dsl.Lib.Literals               as Literals
import qualified Hydra.Core.Dsl.Lib.Logic                  as Logic
import qualified Hydra.Core.Dsl.Lib.Maps                   as Maps
import qualified Hydra.Core.Dsl.Lib.Math                   as Math
import qualified Hydra.Core.Dsl.Lib.Optionals                 as Optionals
import qualified Hydra.Core.Dsl.Lib.Pairs                  as Pairs
import qualified Hydra.Core.Dsl.Lib.Sets                   as Sets
import qualified Hydra.Core.Dsl.Packaging                     as Packaging
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms                      as MetaTerms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                    as Testing
import qualified Hydra.Core.Dsl.Topology                   as Topology
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types                      as MetaTypes
import qualified Hydra.Core.Dsl.Typing                     as Typing
import qualified Hydra.Core.Dsl.Util                       as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants                   as Variants
import qualified Hydra.Core.Overlay.Haskell.Dsl.Prims                           as Prims
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Tabular                         as Tabular
import qualified Hydra.Core.Overlay.Haskell.Dsl.Terms                           as Terms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Tests                           as Tests
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types                           as Types
import qualified Hydra.Sources.Kernel.Terms.Adapt           as Adapt
import qualified Hydra.Sources.Kernel.Terms.All            as KernelTerms
import qualified Hydra.Sources.Kernel.Terms.Annotations    as Annotations
import qualified Hydra.Sources.Kernel.Terms.Arity          as Arity
import qualified Hydra.Sources.Kernel.Terms.Checking       as Checking
import qualified Hydra.Sources.Kernel.Terms.Constants      as Constants
import qualified Hydra.Sources.Kernel.Terms.Extract.Core   as ExtractCore
import qualified Hydra.Sources.Kernel.Terms.Extract.Util   as ExtractUtil
import qualified Hydra.Sources.Kernel.Terms.Formatting     as Formatting
import qualified Hydra.Sources.Kernel.Terms.Inference      as Inference
import qualified Hydra.Sources.Kernel.Terms.Languages      as Languages
import qualified Hydra.Sources.Kernel.Terms.Lexical        as Lexical
import qualified Hydra.Sources.Kernel.Terms.Literals       as Literals
import qualified Hydra.Sources.Kernel.Terms.Names          as Names
import qualified Hydra.Sources.Kernel.Terms.Reduction      as Reduction
import qualified Hydra.Sources.Kernel.Terms.Reflect        as Reflect
import qualified Hydra.Sources.Kernel.Terms.Serialization  as Serialization
import qualified Hydra.Sources.Kernel.Terms.Print.Paths as PrintPaths
import qualified Hydra.Sources.Kernel.Terms.Print.Core      as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Print.Graph     as PrintGraph
import qualified Hydra.Sources.Kernel.Terms.Print.Variants  as PrintVariants
import qualified Hydra.Sources.Kernel.Terms.Print.Typing    as PrintTyping
import qualified Hydra.Sources.Kernel.Terms.Sorting        as Sorting
import qualified Hydra.Sources.Kernel.Terms.Substitution   as Substitution
import qualified Hydra.Sources.Kernel.Terms.Templates      as Templates
import qualified Hydra.Sources.Kernel.Terms.Unification    as Unification
import qualified Hydra.Sources.Kernel.Types.All            as KernelTypes
import           Prelude hiding ((++))
import qualified Data.Int                                  as I
import qualified Data.List                                 as L
import qualified Data.Map                                  as M
import qualified Data.Set                                  as S
import qualified Data.Maybe                                as Y


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

module_ :: Module
module_ = Module {
            moduleName = (ModuleName "hydra.wasm.language"),
            moduleDefinitions = [toDefinition wasmLanguage, toDefinition wasmReservedWords],
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.coders", ModuleName "hydra.core.file", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.model", ModuleName "hydra.core.util", ModuleName "hydra.core.variants"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Language constraints and reserved words for WebAssembly (WAT text format)")}
wasmLanguage :: TypedTermDefinition Language
wasmLanguage = define "wasmLanguage" $
    doc "Language constraints for WebAssembly" $ lets [
    "literalVariants">: Sets.fromList $ list [
      Variants.literalVariantBoolean, -- i32 (0/1)
      Variants.literalVariantFloat, -- f32, f64
      Variants.literalVariantInteger, -- i32, i64
      Variants.literalVariantString], -- i32 (memory pointer)
    "floatTypes">: Sets.fromList $ list [
      Core.floatTypeFloat32, -- f32
      Core.floatTypeFloat64], -- f64
    "integerTypes">: Sets.fromList $ list [
      Core.integerTypeInt8,   -- i32
      Core.integerTypeInt16,  -- i32
      Core.integerTypeInt32,  -- i32
      Core.integerTypeInt64,  -- i64
      Core.integerTypeUint8,  -- i32
      Core.integerTypeUint16, -- i32
      Core.integerTypeUint32, -- i32
      Core.integerTypeUint64], -- i64
    "termVariants">: Sets.fromList $ list [
      Variants.termVariantAnnotated,
      Variants.termVariantApplication,
      Variants.termVariantCases,
      Variants.termVariantEither,
      Variants.termVariantInject,
      Variants.termVariantLambda,
      Variants.termVariantLet,
      Variants.termVariantList,
      Variants.termVariantLiteral,
      Variants.termVariantMap,
      Variants.termVariantOptional,
      Variants.termVariantPair,
      Variants.termVariantProject,
      Variants.termVariantRecord,
      Variants.termVariantSet,
      Variants.termVariantTypeApplication,
      Variants.termVariantTypeLambda,
      Variants.termVariantUnit,
      Variants.termVariantUnwrap,
      Variants.termVariantVariable,
      Variants.termVariantWrap],
    "typeVariants">: Sets.fromList $ list [
      Variants.typeVariantAnnotated,
      Variants.typeVariantApplication,
      Variants.typeVariantEither,
      Variants.typeVariantFunction,
      Variants.typeVariantForall,
      Variants.typeVariantList,
      Variants.typeVariantLiteral,
      Variants.typeVariantMap,
      Variants.typeVariantOptional,
      Variants.typeVariantPair,
      Variants.typeVariantRecord,
      Variants.typeVariantSet,
      Variants.typeVariantUnion,
      Variants.typeVariantUnit,
      Variants.typeVariantVariable,
      Variants.typeVariantVoid,
      Variants.typeVariantWrap],
    "typePredicate">: constant true] $
    Coders.language
      (Coders.languageName2 $ string "hydra.wasm")
      (Coders.languageConstraints2
        (var "literalVariants")
        (var "floatTypes")
        (var "integerTypes")
        (var "termVariants")
        (var "typeVariants")
        (var "typePredicate"))
      (Sets.fromList $ list [
        Coders.languageFeaturePartialApplication,
        Coders.languageFeatureNestedCaseStatements,
        Coders.languageFeatureNestedPolymorphicLetBindings])
      (Coders.caseConventions
        Util.caseConventionUpperSnake Util.caseConventionLowerSnake Util.caseConventionPascal
        Util.caseConventionCamel Util.caseConventionLowerSnake Util.caseConventionLowerSnake
        Util.caseConventionCamel Util.caseConventionCamel Util.caseConventionPascal
        Util.caseConventionPascal)
      (wrap _FileExtension (string "wat"))

wasmReservedWords :: TypedTermDefinition (S.Set String)
wasmReservedWords = define "wasmReservedWords" $
  doc "A set of reserved words in WebAssembly text format" $
  lets [
    "keywords">:
      doc "WAT keywords (section and instruction keywords)" $
      list $ string <$> [
        "module", "type", "func", "param", "result", "local", "global",
        "table", "memory", "elem", "data", "start", "import", "export",
        "block", "loop", "if", "then", "else", "end", "br", "br_if",
        "br_table", "return", "call", "call_indirect", "drop", "select",
        "unreachable", "nop", "mut", "offset", "align"],
    "valueTypes">:
      doc "WAT value type keywords" $
      list $ string <$> [
        "i32", "i64", "f32", "f64", "v128", "funcref", "externref"],
    "instructionPrefixes">:
      doc "Common WAT instruction prefixes" $
      list $ string <$> [
        "i32", "i64", "f32", "f64",
        "local.get", "local.set", "local.tee",
        "global.get", "global.set",
        "memory.size", "memory.grow"]] $
    Sets.fromList $ Lists.concat $ list [
      var "keywords",
      var "valueTypes",
      var "instructionPrefixes"]
