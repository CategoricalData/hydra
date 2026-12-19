-- | Language constraints and reserved words for TypeScript 5.x
--   (ECMAScript 2024 base + the TypeScript type system).

module Hydra.Sources.TypeScript.Language where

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
            moduleName = (ModuleName "hydra.typescript.language"),
            moduleDefinitions = [toDefinition typeScriptLanguage, toDefinition typeScriptReservedWords],
            moduleDependencies = Bootstrap.unqualifiedDep <$> [
              ModuleName "hydra.core.coders", ModuleName "hydra.core.file", ModuleName "hydra.core.lib.lists",
              ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.model", ModuleName "hydra.core.util",
              ModuleName "hydra.core.variants"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Language constraints and reserved words for TypeScript 5.x (ECMAScript 2024 base)")}
typeScriptLanguage :: TypedTermDefinition Language
typeScriptLanguage = define "typeScriptLanguage" $
    doc "Language constraints for TypeScript 5.x" $ lets [
    "literalVariants">: Sets.fromList $ list [
      Variants.literalVariantBinary, -- Uint8Array
      Variants.literalVariantBoolean, -- boolean
      Variants.literalVariantDecimal, -- arbitrary-precision, scale-preserving ({coefficient: bigint, scale: number})
      Variants.literalVariantFloat, -- number (see float types)
      Variants.literalVariantInteger, -- number/BigInt (see integer types)
      Variants.literalVariantString], -- string
    "floatTypes">: Sets.fromList $ list [
      -- TypeScript's number is IEEE 754 double precision (float64)
      Core.floatTypeFloat64],
    "integerTypes">: Sets.fromList $ list [
      -- TypeScript number can safely represent integers up to 2^53-1
      -- For larger integers, BigInt must be used
      Core.integerTypeInt32, -- Most integer operations use 32-bit
      Core.integerTypeBigint], -- BigInt for arbitrary precision
    "termVariants">: Sets.fromList $ list [
      Variants.termVariantAnnotated,
      Variants.termVariantApplication,
      Variants.termVariantEither,

      Variants.termVariantCases,

      Variants.termVariantLambda,

      Variants.termVariantProject,

      Variants.termVariantUnwrap,
      Variants.termVariantLet,
      Variants.termVariantList,
      Variants.termVariantLiteral,
      Variants.termVariantMap,
      Variants.termVariantOptional,
      Variants.termVariantPair,
      Variants.termVariantRecord,
      Variants.termVariantSet,
      Variants.termVariantTypeApplication,
      Variants.termVariantTypeLambda,
      Variants.termVariantInject,
      Variants.termVariantUnit,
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
    "typePredicate">: constant true] $ -- All types supported via runtime representation
    Coders.language
      (Coders.languageName2 $ string "hydra.typeScript")
      (Coders.languageConstraints2
        (var "literalVariants")
        (var "floatTypes")
        (var "integerTypes")
        (var "termVariants")
        (var "typeVariants")
        (var "typePredicate"))
      (Sets.fromList $ list [
        Coders.languageFeatureNestedPolymorphicLetBindings])
      (Coders.caseConventions
        Util.caseConventionUpperSnake Util.caseConventionLowerSnake Util.caseConventionPascal
        Util.caseConventionCamel Util.caseConventionLowerSnake Util.caseConventionLowerSnake
        Util.caseConventionCamel Util.caseConventionCamel Util.caseConventionPascal
        Util.caseConventionPascal)
      (wrap _FileExtension (string "ts"))

typeScriptReservedWords :: TypedTermDefinition (S.Set String)
typeScriptReservedWords = define "typeScriptReservedWords" $
  doc "A set of reserved words in TypeScript" $
  lets [
    "keywords">:
      doc "TypeScript 5.x keywords (ECMAScript 2024 base + TypeScript-only keywords)" $
      list $ string <$> [
        -- Keywords
        "await", "break", "case", "catch", "class", "const", "continue",
        "debugger", "default", "delete", "do", "else", "enum", "export",
        "extends", "false", "finally", "for", "function", "if", "import",
        "in", "instanceof", "let", "new", "null", "return", "super",
        "switch", "this", "throw", "true", "try", "typeof", "undefined",
        "var", "void", "while", "with", "yield"],
    "futureReserved">:
      doc "Future reserved words (strict mode)" $
      list $ string <$> [
        "implements", "interface", "package", "private", "protected", "public"],
    "strictModeReserved">:
      doc "Additional words reserved in strict mode" $
      list $ string <$> [
        "arguments", "eval", "static", "yield"],
    "typeScriptKeywords">:
      doc "TypeScript-only keywords and contextual keywords (TS 5.x)" $
      list $ string <$> [
        "abstract", "as", "asserts", "assert", "any", "boolean", "constructor",
        "declare", "from", "get", "global", "infer", "intrinsic", "is", "keyof",
        "module", "namespace", "never", "object", "of", "out", "override",
        "readonly", "require", "satisfies", "set", "string", "symbol", "type",
        "unique", "unknown", "using"],
    "builtIns">:
      doc "Common built-in identifiers we should avoid" $
      list $ string <$> [
        -- Global objects
        "Array", "ArrayBuffer", "BigInt", "Boolean", "DataView", "Date",
        "Error", "Float32Array", "Float64Array", "Function", "Int8Array",
        "Int16Array", "Int32Array", "JSON", "Map", "Math", "Number",
        "Object", "Promise", "Proxy", "Reflect", "RegExp", "Set", "String",
        "Symbol", "Uint8Array", "Uint8ClampedArray", "Uint16Array",
        "Uint32Array", "WeakMap", "WeakSet",
        -- Global functions
        "decodeURI", "decodeURIComponent", "encodeURI", "encodeURIComponent",
        "eval", "isFinite", "isNaN", "parseFloat", "parseInt",
        -- Common identifiers in Node.js and browsers
        "console", "document", "global", "globalThis", "module", "process",
        "require", "window"],
    "hydraTypeScriptKeywords">:
      doc "Reserved words specific to Hydra-TypeScript" $
      list $ string <$> [
        -- Core utilities
        "Name", "FrozenMap",
        -- Tag constants
        "TERM_ANNOTATED", "TERM_APPLICATION", "TERM_EITHER", "TERM_FUNCTION",
        "TERM_LET", "TERM_LIST", "TERM_LITERAL", "TERM_MAP", "TERM_MAYBE",
        "TERM_PAIR", "TERM_RECORD", "TERM_SET", "TERM_TYPE_APPLICATION",
        "TERM_TYPE_LAMBDA", "TERM_UNION", "TERM_UNIT", "TERM_VARIABLE", "TERM_WRAP"]] $
    Sets.fromList $ Lists.concat $ list [
      var "keywords",
      var "futureReserved",
      var "strictModeReserved",
      var "typeScriptKeywords",
      var "builtIns",
      var "hydraTypeScriptKeywords"]
