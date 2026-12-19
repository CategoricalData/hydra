{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Protobuf.Serde where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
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

-- Additional imports
import Hydra.Core.Ast
import qualified Hydra.Ext.Protobuf.Proto3 as P3
import qualified Hydra.Sources.Protobuf.Proto3 as Proto3Syntax


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.ext.protobuf.serde"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [
              ModuleName "hydra.core.formatting", ModuleName "hydra.core.lib.equality",
              ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.literals",
              ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.optionals",
              ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.serialization",
              ModuleName "hydra.ext.protobuf.proto3"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Serialization functions for converting Protocol Buffers v3 AST to abstract expressions")}
  where
    definitions = [
      toDefinition definitionToExpr,
      toDefinition deprecatedOptionName,
      toDefinition descriptionOptionName,
      toDefinition enumDefinitionToExpr,
      toDefinition enumValueToExpr,
      toDefinition excludeInternalOptions,
      toDefinition fieldOptionToExpr,
      toDefinition fieldOptionsToExpr,
      toDefinition fieldToExpr,
      toDefinition fieldTypeToExpr,
      toDefinition fileOptionToExpr,
      toDefinition fileOptionsToExpr,
      toDefinition importToExpr,
      toDefinition messageDefinitionToExpr,
      toDefinition optDesc,
      toDefinition protoBlock,
      toDefinition protoFileToExpr,
      toDefinition scalarTypeToExpr,
      toDefinition semi,
      toDefinition simpleTypeToExpr,
      toDefinition valueToExpr]


definitionToExpr :: TypedTermDefinition (P3.Definition -> Expr)
definitionToExpr = define "definitionToExpr" $
  doc "Convert a definition to an expression" $
  lambda "def" $
    match P3._Definition (var "def") Nothing [
      P3._Definition_enum>>: lambda "e" $ enumDefinitionToExpr @@ var "e",
      P3._Definition_message>>: lambda "m" $ messageDefinitionToExpr @@ var "m"]

deprecatedOptionName :: TypedTermDefinition String
deprecatedOptionName = define "deprecatedOptionName" $
  doc "The name of the deprecated option" $
  string "deprecated"

descriptionOptionName :: TypedTermDefinition String
descriptionOptionName = define "descriptionOptionName" $
  doc "A special Protobuf option name for descriptions (documentation)" $
  string "_description"

enumDefinitionToExpr :: TypedTermDefinition (P3.EnumDefinition -> Expr)
enumDefinitionToExpr = define "enumDefinitionToExpr" $
  doc "Convert an enum definition to an expression" $
  lambda "ed" $ lets [
    "name">: project P3._EnumDefinition P3._EnumDefinition_name @@ var "ed",
    "values">: project P3._EnumDefinition P3._EnumDefinition_values @@ var "ed",
    "options">: project P3._EnumDefinition P3._EnumDefinition_options @@ var "ed"] $
    optDesc @@ false @@ var "options" @@
      (Serialization.spaceSep @@ list [
        Serialization.cst @@ string "enum",
        Serialization.cst @@ (unwrap P3._TypeName @@ var "name"),
        protoBlock @@ (Lists.map (asTerm enumValueToExpr) (var "values"))])

enumValueToExpr :: TypedTermDefinition (P3.EnumValue -> Expr)
enumValueToExpr = define "enumValueToExpr" $
  doc "Convert an enum value to an expression" $
  lambda "ev" $ lets [
    "name">: project P3._EnumValue P3._EnumValue_name @@ var "ev",
    "number">: project P3._EnumValue P3._EnumValue_number @@ var "ev",
    "options">: project P3._EnumValue P3._EnumValue_options @@ var "ev"] $
    optDesc @@ false @@ var "options" @@
      (semi @@ (Serialization.spaceSep @@ list [
        Serialization.cst @@ (unwrap P3._EnumValueName @@ var "name"),
        Serialization.cst @@ string "=",
        Serialization.cst @@ (Literals.printInt32 (var "number"))]))

excludeInternalOptions :: TypedTermDefinition ([P3.Option] -> [P3.Option])
excludeInternalOptions = define "excludeInternalOptions" $
  doc "Filter out internal options (those whose names start with underscore)" $
  lambda "opts" $
    Lists.filter
      (lambda "opt" $ Logic.not $
        Equality.equal
          (Optionals.withDefault (int32 0) (Strings.charAt (int32 0) (project P3._Option P3._Option_name @@ var "opt")))
          (int32 95))  -- 95 = '_'
      (var "opts")

fieldOptionToExpr :: TypedTermDefinition (P3.Option -> Expr)
fieldOptionToExpr = define "fieldOptionToExpr" $
  doc "Convert a field option to an expression" $
  lambda "opt" $ lets [
    "name">: project P3._Option P3._Option_name @@ var "opt",
    "value">: project P3._Option P3._Option_value @@ var "opt"] $
    Serialization.spaceSep @@ list [
      Serialization.cst @@ var "name",
      Serialization.cst @@ string "=",
      valueToExpr @@ var "value"]

fieldOptionsToExpr :: TypedTermDefinition ([P3.Option] -> Maybe Expr)
fieldOptionsToExpr = define "fieldOptionsToExpr" $
  doc "Convert field options to an optional bracket-enclosed expression" $
  lambda "opts0" $ lets [
    "opts">: excludeInternalOptions @@ var "opts0"] $
    Logic.ifElse (Lists.isEmpty (var "opts"))
      nothing
      (Optionals.given (Serialization.bracketList @@ Serialization.inlineStyle @@
        (Lists.map (asTerm fieldOptionToExpr) (var "opts"))))

fieldToExpr :: TypedTermDefinition (P3.Field -> Expr)
fieldToExpr = define "fieldToExpr" $
  doc "Convert a field to an expression" $
  lambda "f" $ lets [
    "name">: project P3._Field P3._Field_name @@ var "f",
    "typ">: project P3._Field P3._Field_type @@ var "f",
    "num">: project P3._Field P3._Field_number @@ var "f",
    "options">: project P3._Field P3._Field_options @@ var "f"] $
    optDesc @@ false @@ var "options" @@
      (match P3._FieldType (var "typ") Nothing [
        P3._FieldType_oneof>>: lambda "fields" $
          Serialization.spaceSep @@ list [
            Serialization.cst @@ string "oneof",
            Serialization.cst @@ (unwrap P3._FieldName @@ var "name"),
            protoBlock @@ (Lists.map (asTerm fieldToExpr) (var "fields"))],
        P3._FieldType_map>>: lambda "mt" $ lets [
          "kt">: project P3._MapType P3._MapType_keys @@ var "mt",
          "vt">: project P3._MapType P3._MapType_values @@ var "mt"] $
          semi @@ (Serialization.spaceSep @@ (Optionals.givens $ list [
            Optionals.given (fieldTypeToExpr @@ var "typ"),
            Optionals.given (Serialization.cst @@ (unwrap P3._FieldName @@ var "name")),
            Optionals.given (Serialization.cst @@ string "="),
            Optionals.given (Serialization.cst @@ (Literals.printInt32 (var "num"))),
            fieldOptionsToExpr @@ var "options"])),
        P3._FieldType_repeated>>: lambda "st" $
          semi @@ (Serialization.spaceSep @@ (Optionals.givens $ list [
            Optionals.given (fieldTypeToExpr @@ var "typ"),
            Optionals.given (Serialization.cst @@ (unwrap P3._FieldName @@ var "name")),
            Optionals.given (Serialization.cst @@ string "="),
            Optionals.given (Serialization.cst @@ (Literals.printInt32 (var "num"))),
            fieldOptionsToExpr @@ var "options"])),
        P3._FieldType_simple>>: lambda "st" $
          semi @@ (Serialization.spaceSep @@ (Optionals.givens $ list [
            Optionals.given (fieldTypeToExpr @@ var "typ"),
            Optionals.given (Serialization.cst @@ (unwrap P3._FieldName @@ var "name")),
            Optionals.given (Serialization.cst @@ string "="),
            Optionals.given (Serialization.cst @@ (Literals.printInt32 (var "num"))),
            fieldOptionsToExpr @@ var "options"]))])

fieldTypeToExpr :: TypedTermDefinition (P3.FieldType -> Expr)
fieldTypeToExpr = define "fieldTypeToExpr" $
  doc "Convert a field type to an expression" $
  lambda "ftyp" $
    match P3._FieldType (var "ftyp") Nothing [
      P3._FieldType_map>>: lambda "mt" $ lets [
        "kt">: project P3._MapType P3._MapType_keys @@ var "mt",
        "vt">: project P3._MapType P3._MapType_values @@ var "mt"] $
        Serialization.noSep @@ list [
          Serialization.cst @@ string "map",
          Serialization.angleBracesList @@ Serialization.inlineStyle @@ list [
            simpleTypeToExpr @@ var "kt",
            simpleTypeToExpr @@ var "vt"]],
      P3._FieldType_repeated>>: lambda "st" $
        Serialization.spaceSep @@ list [
          Serialization.cst @@ string "repeated",
          simpleTypeToExpr @@ var "st"],
      P3._FieldType_simple>>: lambda "st" $ simpleTypeToExpr @@ var "st",
      P3._FieldType_oneof>>: lambda "fields" $
        Serialization.cst @@ string "oneof"]

fileOptionToExpr :: TypedTermDefinition (P3.Option -> Expr)
fileOptionToExpr = define "fileOptionToExpr" $
  doc "Convert a file-level option to an expression" $
  lambda "opt" $ lets [
    "name">: project P3._Option P3._Option_name @@ var "opt",
    "value">: project P3._Option P3._Option_value @@ var "opt"] $
    semi @@ (Serialization.spaceSep @@ list [
      Serialization.cst @@ string "option",
      Serialization.cst @@ var "name",
      Serialization.cst @@ string "=",
      valueToExpr @@ var "value"])

fileOptionsToExpr :: TypedTermDefinition ([P3.Option] -> Maybe Expr)
fileOptionsToExpr = define "fileOptionsToExpr" $
  doc "Convert file-level options to an optional newline-separated expression" $
  lambda "opts0" $ lets [
    "opts">: excludeInternalOptions @@ var "opts0"] $
    Logic.ifElse (Lists.isEmpty (var "opts"))
      nothing
      (Optionals.given (Serialization.newlineSep @@ (Lists.map (asTerm fileOptionToExpr) (var "opts"))))

importToExpr :: TypedTermDefinition (P3.FileReference -> Expr)
importToExpr = define "importToExpr" $
  doc "Convert a file reference to an import expression" $
  lambda "ref" $
    semi @@ (Serialization.spaceSep @@ list [
      Serialization.cst @@ string "import",
      Serialization.cst @@ (Literals.printString (unwrap P3._FileReference @@ var "ref"))])

messageDefinitionToExpr :: TypedTermDefinition (P3.MessageDefinition -> Expr)
messageDefinitionToExpr = define "messageDefinitionToExpr" $
  doc "Convert a message definition to an expression" $
  lambda "md" $ lets [
    "name">: project P3._MessageDefinition P3._MessageDefinition_name @@ var "md",
    "fields">: project P3._MessageDefinition P3._MessageDefinition_fields @@ var "md",
    "options">: project P3._MessageDefinition P3._MessageDefinition_options @@ var "md"] $
    optDesc @@ false @@ var "options" @@
      (Serialization.spaceSep @@ list [
        Serialization.cst @@ string "message",
        Serialization.cst @@ (unwrap P3._TypeName @@ var "name"),
        protoBlock @@ (Lists.map (asTerm fieldToExpr) (var "fields"))])

optDesc :: TypedTermDefinition (Bool -> [P3.Option] -> Expr -> Expr)
optDesc = define "optDesc" $
  doc "Prepend an optional description comment to an expression" $
  lambda "doubleNewline" $ lambda "opts" $ lambda "expr" $ lets [
    "descs">: Lists.filter
      (lambda "opt" $ Equality.equal (project P3._Option P3._Option_name @@ var "opt") (string "_description"))
      (var "opts")] $
    Optionals.match (Lists.head (var "descs")) (var "expr") (lambda "firstDesc" $ lets [
        "descValue">: project P3._Option P3._Option_value @@ var "firstDesc",
        "descStr">: match P3._Value (var "descValue") Nothing [
          P3._Value_boolean>>: lambda "b" $ Logic.ifElse (var "b") (string "true") (string "false"),
          P3._Value_string>>: lambda "s" $ var "s"],
        "commentLines">: Lists.map
          (lambda "line" $ Logic.ifElse (Equality.equal (var "line") (string ""))
            (string "//")
            (Strings.concat2 (string "// ") (var "line")))
          (Formatting.lines @@ (var "descStr")),
        "comment">: Serialization.cst @@ (Strings.join (string "\n") (var "commentLines")),
        "sep">: Logic.ifElse (var "doubleNewline")
          (Serialization.doubleNewlineSep @@ list [var "comment", var "expr"])
          (Serialization.newlineSep @@ list [var "comment", var "expr"])] $
        var "sep")

protoBlock :: TypedTermDefinition ([Expr] -> Expr)
protoBlock = define "protoBlock" $
  doc "Wrap expressions in a curly-braced block with double-newline separation" $
  lambda "exprs" $
    Serialization.brackets @@ Serialization.curlyBraces @@ Serialization.fullBlockStyle @@
      (Serialization.doubleNewlineSep @@ var "exprs")

protoFileToExpr :: TypedTermDefinition (P3.ProtoFile -> Expr)
protoFileToExpr = define "protoFileToExpr" $
  doc "Convert a proto file to an expression" $
  lambda "pf" $ lets [
    "pkg">: project P3._ProtoFile P3._ProtoFile_package @@ var "pf",
    "imports">: project P3._ProtoFile P3._ProtoFile_imports @@ var "pf",
    "defs">: project P3._ProtoFile P3._ProtoFile_types @@ var "pf",
    "options">: project P3._ProtoFile P3._ProtoFile_options @@ var "pf",
    "headerSec">: Optionals.given (Serialization.newlineSep @@ list [
      semi @@ (Serialization.cst @@ string "syntax = \"proto3\""),
      semi @@ (Serialization.spaceSep @@ list [
        Serialization.cst @@ string "package",
        Serialization.cst @@ (unwrap P3._PackageName @@ var "pkg")])]),
    "importsSec">: Logic.ifElse (Lists.isEmpty (var "imports"))
      nothing
      (Optionals.given (Serialization.newlineSep @@ (Lists.map (asTerm importToExpr) (var "imports")))),
    "options1">: Lists.filter
      (lambda "opt" $ Logic.not $ Equality.equal (project P3._Option P3._Option_name @@ var "opt") (string "_description"))
      (var "options"),
    "optionsSec">: fileOptionsToExpr @@ var "options1",
    "defsSec">: Logic.ifElse (Lists.isEmpty (var "defs"))
      nothing
      (Optionals.given (Serialization.doubleNewlineSep @@ (Lists.map (asTerm definitionToExpr) (var "defs"))))] $
    optDesc @@ true @@ var "options" @@
      (Serialization.doubleNewlineSep @@ (Optionals.givens $ list [
        var "headerSec", var "importsSec", var "optionsSec", var "defsSec"]))

scalarTypeToExpr :: TypedTermDefinition (P3.ScalarType -> Expr)
scalarTypeToExpr = define "scalarTypeToExpr" $
  doc "Convert a scalar type to an expression" $
  lambda "sct" $ Serialization.cst @@
    (match P3._ScalarType (var "sct") Nothing [
      P3._ScalarType_bool>>: constant $ string "bool",
      P3._ScalarType_bytes>>: constant $ string "bytes",
      P3._ScalarType_double>>: constant $ string "double",
      P3._ScalarType_fixed32>>: constant $ string "fixed32",
      P3._ScalarType_fixed64>>: constant $ string "fixed64",
      P3._ScalarType_float>>: constant $ string "float",
      P3._ScalarType_int32>>: constant $ string "int32",
      P3._ScalarType_int64>>: constant $ string "int64",
      P3._ScalarType_sfixed32>>: constant $ string "sfixed32",
      P3._ScalarType_sfixed64>>: constant $ string "sfixed64",
      P3._ScalarType_sint32>>: constant $ string "sint32",
      P3._ScalarType_sint64>>: constant $ string "sint64",
      P3._ScalarType_string>>: constant $ string "string",
      P3._ScalarType_uint32>>: constant $ string "uint32",
      P3._ScalarType_uint64>>: constant $ string "uint64"])

semi :: TypedTermDefinition (Expr -> Expr)
semi = define "semi" $
  doc "Append a semicolon to an expression" $
  lambda "e" $ Serialization.noSep @@ list [var "e", Serialization.cst @@ string ";"]

simpleTypeToExpr :: TypedTermDefinition (P3.SimpleType -> Expr)
simpleTypeToExpr = define "simpleTypeToExpr" $
  doc "Convert a simple type to an expression" $
  lambda "st" $
    match P3._SimpleType (var "st") Nothing [
      P3._SimpleType_reference>>: lambda "name" $
        Serialization.cst @@ (unwrap P3._TypeName @@ var "name"),
      P3._SimpleType_scalar>>: lambda "sct" $ scalarTypeToExpr @@ var "sct"]

valueToExpr :: TypedTermDefinition (P3.Value -> Expr)
valueToExpr = define "valueToExpr" $
  doc "Convert a value to an expression" $
  lambda "v" $ Serialization.cst @@
    (match P3._Value (var "v") Nothing [
      P3._Value_boolean>>: lambda "b" $ Logic.ifElse (var "b") (string "true") (string "false"),
      P3._Value_string>>: lambda "s" $ Literals.printString (var "s")])
