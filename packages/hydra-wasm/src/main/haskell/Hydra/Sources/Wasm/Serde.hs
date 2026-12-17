{-# LANGUAGE ScopedTypeVariables #-}

-- | WebAssembly serializer: converts WAT AST to concrete WAT text format.
-- Serializes the WASM syntax model (Hydra.Wasm.Syntax) into properly formatted WAT source code.

module Hydra.Sources.Wasm.Serde where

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
import qualified Hydra.Wasm.Syntax as W
import qualified Hydra.Sources.Wasm.Syntax as WasmSyntax


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.wasm.serde"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.serialization", ModuleName "hydra.wasm.syntax"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "WebAssembly serializer: converts WAT AST to concrete WAT text format")}
  where
    -- Alphabetical order by local name, per the definition-ordering style guide
    -- (Validate.Packaging.checkDefinitionOrdering has no section-boundary awareness,
    -- so the semantic grouping formerly used here cannot be preserved in this list).
    definitions = [
      toDefinition blockInstructionToExpr,
      toDefinition blockTypeToExpr,
      toDefinition constValueToExpr,
      toDefinition dataSegmentToExpr,
      toDefinition exportDefToExpr,
      toDefinition exportDescToExpr,
      toDefinition funcLocalToExpr,
      toDefinition funcToExpr,
      toDefinition funcTypeToExpr,
      toDefinition globalDefToExpr,
      toDefinition globalTypeToExpr,
      toDefinition ifInstructionToExpr,
      toDefinition importDefToExpr,
      toDefinition importDescToExpr,
      toDefinition instructionToExpr,
      toDefinition limitsToExpr,
      toDefinition memoryDefToExpr,
      toDefinition moduleFieldToExpr,
      toDefinition moduleToExpr,
      toDefinition paramToExpr,
      toDefinition refTypeToStr,
      toDefinition tableDefToExpr,
      toDefinition toWatComment,
      toDefinition typeDefToExpr,
      toDefinition typeUseToExpr,
      toDefinition valTypeToStr]


-- =============================================================================
-- Top-level serialization
-- =============================================================================

blockInstructionToExpr :: TypedTermDefinition (String -> W.BlockInstruction -> Expr)
blockInstructionToExpr = define "blockInstructionToExpr" $
  doc "Serialize a block or loop instruction to WAT" $
  lambda "keyword" $ lambda "b" $ lets [
    "label">: project W._BlockInstruction W._BlockInstruction_label @@ var "b",
    "bt">: project W._BlockInstruction W._BlockInstruction_blockType @@ var "b",
    "body">: project W._BlockInstruction W._BlockInstruction_body @@ var "b",
    "labelStr">: Optionals.match (var "label") (string "") (lambda "l" $ Strings.concat2 (string " $") (var "l")),
    "btPart">: blockTypeToExpr @@ var "bt",
    "bodyParts">: Lists.map (asTerm instructionToExpr) (var "body"),
    "header">: Serialization.spaceSep @@ Optionals.givens (list [
      just (Serialization.cst @@ Strings.concat (list [string "(", var "keyword", var "labelStr"])),
      var "btPart"])] $
    Serialization.newlineSep @@ Lists.concat (list [
      list [var "header"],
      Lists.map (lambda "p" $ Serialization.cst @@ Strings.concat2 (string "  ") (Serialization.printExpr @@ var "p")) (var "bodyParts"),
      list [Serialization.cst @@ string ")"]])

blockTypeToExpr :: TypedTermDefinition (W.BlockType -> Maybe Expr)
blockTypeToExpr = define "blockTypeToExpr" $
  doc "Serialize a block type to WAT" $
  lambda "bt" $
    match W._BlockType (var "bt") Nothing [
      W._BlockType_empty>>: constant nothing,
      W._BlockType_value>>: lambda "vt" $
        just (Serialization.cst @@ Strings.concat (list [string "(result ", valTypeToStr @@ var "vt", string ")"])),
      W._BlockType_typeUse>>: lambda "tu" $
        just (typeUseToExpr @@ var "tu")]

constValueToExpr :: TypedTermDefinition (W.ConstValue -> Expr)
constValueToExpr = define "constValueToExpr" $
  doc "Serialize a constant value instruction to WAT" $
  lambda "c" $
    match W._ConstValue (var "c") Nothing [
      W._ConstValue_i32>>: lambda "v" $
        Serialization.cst @@ Strings.concat2 (string "i32.const ") (Literals.printInt32 (var "v")),
      W._ConstValue_i64>>: lambda "v" $
        Serialization.cst @@ Strings.concat2 (string "i64.const ") (Literals.printInt64 (var "v")),
      W._ConstValue_f32>>: lambda "v" $
        Serialization.cst @@ Strings.concat2 (string "f32.const ") (Literals.printFloat32 (var "v")),
      W._ConstValue_f64>>: lambda "v" $
        Serialization.cst @@ Strings.concat2 (string "f64.const ") (Literals.printFloat64 (var "v"))]


-- =============================================================================
-- Helpers
-- =============================================================================

dataSegmentToExpr :: TypedTermDefinition (W.DataSegment -> Expr)
dataSegmentToExpr = define "dataSegmentToExpr" $
  doc "Serialize a data segment to WAT" $
  lambda "d" $ lets [
    "name">: project W._DataSegment W._DataSegment_name @@ var "d",
    "mode">: project W._DataSegment W._DataSegment_mode @@ var "d",
    "bytes">: project W._DataSegment W._DataSegment_bytes @@ var "d",
    "nameStr">: Optionals.match (var "name") (string "") (lambda "n" $ Strings.concat2 (string " $") (var "n"))] $
    match W._DataMode (var "mode") Nothing [
      W._DataMode_active>>: lambda "offset" $
        Serialization.spaceSep @@ list [
          Serialization.cst @@ Strings.concat2 (string "(data") (var "nameStr"),
          Serialization.spaceSep @@ list [
            Serialization.cst @@ string "(offset",
            Serialization.spaceSep @@ Lists.map (asTerm instructionToExpr) (var "offset"),
            Serialization.cst @@ string ")"],
          Serialization.cst @@ Strings.concat (list [string "\"", var "bytes", string "\")"]) ],
      W._DataMode_passive>>: constant $
        Serialization.spaceSep @@ list [
          Serialization.cst @@ Strings.concat2 (string "(data") (var "nameStr"),
          Serialization.cst @@ Strings.concat (list [string "\"", var "bytes", string "\")"])]]

exportDefToExpr :: TypedTermDefinition (W.ExportDef -> Expr)
exportDefToExpr = define "exportDefToExpr" $
  doc "Serialize an export declaration to WAT" $
  lambda "e" $ lets [
    "name">: project W._ExportDef W._ExportDef_name @@ var "e",
    "desc">: project W._ExportDef W._ExportDef_desc @@ var "e"] $
    Serialization.spaceSep @@ list [
      Serialization.cst @@ string "(export",
      Serialization.cst @@ Strings.concat (list [string "\"", var "name", string "\""]),
      exportDescToExpr @@ var "desc",
      Serialization.cst @@ string ")"]

exportDescToExpr :: TypedTermDefinition (W.ExportDesc -> Expr)
exportDescToExpr = define "exportDescToExpr" $
  doc "Serialize an export descriptor to WAT" $
  lambda "desc" $
    match W._ExportDesc (var "desc") Nothing [
      W._ExportDesc_func>>: lambda "f" $
        Serialization.cst @@ Strings.concat (list [string "(func $", var "f", string ")"]),
      W._ExportDesc_memory>>: lambda "m" $
        Serialization.cst @@ Strings.concat (list [string "(memory $", var "m", string ")"]),
      W._ExportDesc_table>>: lambda "t" $
        Serialization.cst @@ Strings.concat (list [string "(table $", var "t", string ")"]),
      W._ExportDesc_global>>: lambda "g" $
        Serialization.cst @@ Strings.concat (list [string "(global $", var "g", string ")"])]


-- =============================================================================
-- Constants
-- =============================================================================

funcLocalToExpr :: TypedTermDefinition (W.FuncLocal -> Expr)
funcLocalToExpr = define "funcLocalToExpr" $
  doc "Serialize a local variable declaration to WAT" $
  lambda "l" $ lets [
    "name">: project W._FuncLocal W._FuncLocal_name @@ var "l",
    "typ">: project W._FuncLocal W._FuncLocal_type @@ var "l",
    "nameStr">: Optionals.match (var "name") (string "") (lambda "n" $ Strings.concat2 (string " $") (var "n"))] $
    Serialization.cst @@ Strings.concat (list [
      string "(local", var "nameStr", string " ", valTypeToStr @@ var "typ", string ")"])


-- =============================================================================
-- Instructions
-- =============================================================================

funcToExpr :: TypedTermDefinition (W.Func -> Expr)
funcToExpr = define "funcToExpr" $
  doc "Serialize a function definition to WAT" $
  lambda "f" $ lets [
    "name">: project W._Func W._Func_name @@ var "f",
    "typeUse">: project W._Func W._Func_typeUse @@ var "f",
    "locals">: project W._Func W._Func_locals @@ var "f",
    "body">: project W._Func W._Func_body @@ var "f",
    "nameStr">: Optionals.match (var "name") (string "") (lambda "n" $ Strings.concat2 (string " $") (var "n")),
    "headerStr">: Strings.concat2 (string "(func") (var "nameStr"),
    "typeUsePart">: typeUseToExpr @@ var "typeUse",
    "localParts">: Lists.map (asTerm funcLocalToExpr) (var "locals"),
    "bodyParts">: Lists.map (asTerm instructionToExpr) (var "body"),
    "innerParts">: Lists.concat2 (var "localParts") (var "bodyParts")] $
    Logic.ifElse (Lists.isEmpty (var "innerParts"))
      (Serialization.spaceSep @@ list [
        Serialization.cst @@ var "headerStr",
        var "typeUsePart",
        Serialization.cst @@ string ")"])
      (Serialization.newlineSep @@ Lists.concat (list [
        list [Serialization.spaceSep @@ list [Serialization.cst @@ var "headerStr", var "typeUsePart"]],
        Lists.map (lambda "p" $ Serialization.cst @@ Strings.concat2 (string "  ") (Serialization.printExpr @@ var "p")) (var "innerParts"),
        list [Serialization.cst @@ string ")"]]))

funcTypeToExpr :: TypedTermDefinition (W.FuncType -> Expr)
funcTypeToExpr = define "funcTypeToExpr" $
  doc "Serialize a function type to WAT" $
  lambda "ft" $ lets [
    "params">: project W._FuncType W._FuncType_params @@ var "ft",
    "results">: project W._FuncType W._FuncType_results @@ var "ft",
    "paramParts">: Lists.map
      (lambda "p" $ Serialization.cst @@ Strings.concat (list [string "(param ", valTypeToStr @@ var "p", string ")"]))
      (var "params"),
    "resultParts">: Lists.map
      (lambda "r" $ Serialization.cst @@ Strings.concat (list [string "(result ", valTypeToStr @@ var "r", string ")"]))
      (var "results")] $
    Serialization.spaceSep @@ Optionals.givens (list [
      just (Serialization.cst @@ string "(func"),
      Logic.ifElse (Lists.isEmpty (var "paramParts")) nothing (just (Serialization.spaceSep @@ var "paramParts")),
      Logic.ifElse (Lists.isEmpty (var "resultParts")) nothing (just (Serialization.spaceSep @@ var "resultParts")),
      just (Serialization.cst @@ string ")")])

globalDefToExpr :: TypedTermDefinition (W.GlobalDef -> Expr)
globalDefToExpr = define "globalDefToExpr" $
  doc "Serialize a global definition to WAT" $
  lambda "g" $ lets [
    "name">: project W._GlobalDef W._GlobalDef_name @@ var "g",
    "gt">: project W._GlobalDef W._GlobalDef_type @@ var "g",
    "init">: project W._GlobalDef W._GlobalDef_init @@ var "g",
    "nameStr">: Optionals.match (var "name") (string "") (lambda "n" $ Strings.concat2 (string " $") (var "n"))] $
    Serialization.spaceSep @@ list [
      Serialization.cst @@ Strings.concat2 (string "(global") (var "nameStr"),
      globalTypeToExpr @@ var "gt",
      Serialization.spaceSep @@ Lists.map (asTerm instructionToExpr) (var "init"),
      Serialization.cst @@ string ")"]

globalTypeToExpr :: TypedTermDefinition (W.GlobalType -> Expr)
globalTypeToExpr = define "globalTypeToExpr" $
  doc "Serialize a global type to WAT" $
  lambda "gt" $ lets [
    "vt">: project W._GlobalType W._GlobalType_valType @@ var "gt",
    "mut">: project W._GlobalType W._GlobalType_mutable @@ var "gt"] $
    Logic.ifElse (var "mut")
      (Serialization.cst @@ Strings.concat (list [string "(mut ", valTypeToStr @@ var "vt", string ")"]))
      (Serialization.cst @@ (valTypeToStr @@ var "vt"))


-- =============================================================================
-- Tables
-- =============================================================================

ifInstructionToExpr :: TypedTermDefinition (W.IfInstruction -> Expr)
ifInstructionToExpr = define "ifInstructionToExpr" $
  doc "Serialize an if instruction to WAT" $
  lambda "i" $ lets [
    "label">: project W._IfInstruction W._IfInstruction_label @@ var "i",
    "bt">: project W._IfInstruction W._IfInstruction_blockType @@ var "i",
    "thenBranch">: project W._IfInstruction W._IfInstruction_then @@ var "i",
    "elseBranch">: project W._IfInstruction W._IfInstruction_else @@ var "i",
    "labelStr">: Optionals.match (var "label") (string "") (lambda "l" $ Strings.concat2 (string " $") (var "l")),
    "btPart">: blockTypeToExpr @@ var "bt",
    "thenParts">: Lists.map (asTerm instructionToExpr) (var "thenBranch"),
    "elseParts">: Lists.map (asTerm instructionToExpr) (var "elseBranch"),
    "header">: Serialization.spaceSep @@ Optionals.givens (list [
      just (Serialization.cst @@ Strings.concat (list [string "(if", var "labelStr"])),
      var "btPart"]),
    "thenBlock">: Serialization.newlineSep @@ Lists.concat (list [
      list [Serialization.cst @@ string "(then"],
      Lists.map (lambda "p" $ Serialization.cst @@ Strings.concat2 (string "  ") (Serialization.printExpr @@ var "p")) (var "thenParts"),
      list [Serialization.cst @@ string ")"]]),
    "elseBlock">: Serialization.newlineSep @@ Lists.concat (list [
      list [Serialization.cst @@ string "(else"],
      Lists.map (lambda "p" $ Serialization.cst @@ Strings.concat2 (string "  ") (Serialization.printExpr @@ var "p")) (var "elseParts"),
      list [Serialization.cst @@ string ")"]])] $
    Logic.ifElse (Lists.isEmpty (var "elseParts"))
      (Serialization.newlineSep @@ list [var "header", var "thenBlock", Serialization.cst @@ string ")"])
      (Serialization.newlineSep @@ list [var "header", var "thenBlock", var "elseBlock", Serialization.cst @@ string ")"])


-- =============================================================================
-- Memory
-- =============================================================================

importDefToExpr :: TypedTermDefinition (W.ImportDef -> Expr)
importDefToExpr = define "importDefToExpr" $
  doc "Serialize an import declaration to WAT" $
  lambda "i" $ lets [
    "modName">: project W._ImportDef W._ImportDef_module @@ var "i",
    "name">: project W._ImportDef W._ImportDef_name @@ var "i",
    "desc">: project W._ImportDef W._ImportDef_desc @@ var "i"] $
    Serialization.spaceSep @@ list [
      Serialization.cst @@ string "(import",
      Serialization.cst @@ Strings.concat (list [string "\"", var "modName", string "\""]),
      Serialization.cst @@ Strings.concat (list [string "\"", var "name", string "\""]),
      importDescToExpr @@ var "desc",
      Serialization.cst @@ string ")"]

importDescToExpr :: TypedTermDefinition (W.ImportDesc -> Expr)
importDescToExpr = define "importDescToExpr" $
  doc "Serialize an import descriptor to WAT" $
  lambda "desc" $
    match W._ImportDesc (var "desc") Nothing [
      W._ImportDesc_func>>: lambda "f" $ lets [
        "name">: project W._ImportFunc W._ImportFunc_name @@ var "f",
        "tu">: project W._ImportFunc W._ImportFunc_typeUse @@ var "f",
        "nameStr">: Optionals.match (var "name") (string "") (lambda "n" $ Strings.concat2 (string " $") (var "n"))] $
        Serialization.spaceSep @@ list [
          Serialization.cst @@ Strings.concat2 (string "(func") (var "nameStr"),
          typeUseToExpr @@ var "tu",
          Serialization.cst @@ string ")"],
      W._ImportDesc_memory>>: lambda "m" $ lets [
        "name">: project W._ImportMemory W._ImportMemory_name @@ var "m",
        "lim">: project W._ImportMemory W._ImportMemory_limits @@ var "m",
        "nameStr">: Optionals.match (var "name") (string "") (lambda "n" $ Strings.concat2 (string " $") (var "n"))] $
        Serialization.spaceSep @@ list [
          Serialization.cst @@ Strings.concat2 (string "(memory") (var "nameStr"),
          limitsToExpr @@ var "lim",
          Serialization.cst @@ string ")"],
      W._ImportDesc_table>>: lambda "t" $ lets [
        "name">: project W._ImportTable W._ImportTable_name @@ var "t",
        "rt">: project W._ImportTable W._ImportTable_refType @@ var "t",
        "lim">: project W._ImportTable W._ImportTable_limits @@ var "t",
        "nameStr">: Optionals.match (var "name") (string "") (lambda "n" $ Strings.concat2 (string " $") (var "n"))] $
        Serialization.spaceSep @@ list [
          Serialization.cst @@ Strings.concat2 (string "(table") (var "nameStr"),
          limitsToExpr @@ var "lim",
          Serialization.cst @@ (refTypeToStr @@ var "rt"),
          Serialization.cst @@ string ")"],
      W._ImportDesc_global>>: lambda "g" $ lets [
        "name">: project W._ImportGlobal W._ImportGlobal_name @@ var "g",
        "gt">: project W._ImportGlobal W._ImportGlobal_type @@ var "g",
        "nameStr">: Optionals.match (var "name") (string "") (lambda "n" $ Strings.concat2 (string " $") (var "n"))] $
        Serialization.spaceSep @@ list [
          Serialization.cst @@ Strings.concat2 (string "(global") (var "nameStr"),
          globalTypeToExpr @@ var "gt",
          Serialization.cst @@ string ")"]]

instructionToExpr :: TypedTermDefinition (W.Instruction -> Expr)
instructionToExpr = define "instructionToExpr" $
  doc "Serialize an instruction to WAT" $
  lambda "instr" $
    match W._Instruction (var "instr") Nothing [
      W._Instruction_const>>: lambda "c" $ constValueToExpr @@ var "c",
      W._Instruction_localGet>>: lambda "v" $
        Serialization.cst @@ Strings.concat (list [string "local.get $", var "v"]),
      W._Instruction_localSet>>: lambda "v" $
        Serialization.cst @@ Strings.concat (list [string "local.set $", var "v"]),
      W._Instruction_localTee>>: lambda "v" $
        Serialization.cst @@ Strings.concat (list [string "local.tee $", var "v"]),
      W._Instruction_globalGet>>: lambda "v" $
        Serialization.cst @@ Strings.concat (list [string "global.get $", var "v"]),
      W._Instruction_globalSet>>: lambda "v" $
        Serialization.cst @@ Strings.concat (list [string "global.set $", var "v"]),
      W._Instruction_load>>: lambda "ld" $ lets [
        "vt">: project W._MemoryInstruction W._MemoryInstruction_type @@ var "ld",
        "ma">: project W._MemoryInstruction W._MemoryInstruction_memArg @@ var "ld",
        "off">: project W._MemArg W._MemArg_offset @@ var "ma",
        "offStr">: Logic.ifElse (Equality.equal (var "off") (int32 0))
          (string "")
          (Strings.concat2 (string " offset=") (Literals.printInt32 (var "off")))] $
        Serialization.cst @@ Strings.concat (list [
          valTypeToStr @@ var "vt", string ".load", var "offStr"]),
      W._Instruction_store>>: lambda "st" $ lets [
        "vt">: project W._MemoryInstruction W._MemoryInstruction_type @@ var "st",
        "ma">: project W._MemoryInstruction W._MemoryInstruction_memArg @@ var "st",
        "off">: project W._MemArg W._MemArg_offset @@ var "ma",
        "offStr">: Logic.ifElse (Equality.equal (var "off") (int32 0))
          (string "")
          (Strings.concat2 (string " offset=") (Literals.printInt32 (var "off")))] $
        Serialization.cst @@ Strings.concat (list [
          valTypeToStr @@ var "vt", string ".store", var "offStr"]),
      W._Instruction_unop>>: lambda "op" $ lets [
        "vt">: project W._NumericOp W._NumericOp_type @@ var "op",
        "nm">: project W._NumericOp W._NumericOp_name @@ var "op"] $
        Serialization.cst @@ Strings.concat (list [
          valTypeToStr @@ var "vt", string ".", var "nm"]),
      W._Instruction_binop>>: lambda "op" $ lets [
        "vt">: project W._NumericOp W._NumericOp_type @@ var "op",
        "nm">: project W._NumericOp W._NumericOp_name @@ var "op"] $
        Serialization.cst @@ Strings.concat (list [
          valTypeToStr @@ var "vt", string ".", var "nm"]),
      W._Instruction_testop>>: lambda "op" $ lets [
        "vt">: project W._NumericOp W._NumericOp_type @@ var "op",
        "nm">: project W._NumericOp W._NumericOp_name @@ var "op"] $
        Serialization.cst @@ Strings.concat (list [
          valTypeToStr @@ var "vt", string ".", var "nm"]),
      W._Instruction_relop>>: lambda "op" $ lets [
        "vt">: project W._NumericOp W._NumericOp_type @@ var "op",
        "nm">: project W._NumericOp W._NumericOp_name @@ var "op"] $
        Serialization.cst @@ Strings.concat (list [
          valTypeToStr @@ var "vt", string ".", var "nm"]),
      W._Instruction_convert>>: lambda "c" $
        Serialization.cst @@ var "c",
      W._Instruction_call>>: lambda "f" $
        Serialization.cst @@ Strings.concat (list [string "call $", var "f"]),
      W._Instruction_callIndirect>>: lambda "tu" $
        Serialization.spaceSep @@ list [
          Serialization.cst @@ string "call_indirect",
          typeUseToExpr @@ var "tu"],
      W._Instruction_block>>: lambda "b" $
        blockInstructionToExpr @@ string "block" @@ var "b",
      W._Instruction_loop>>: lambda "b" $
        blockInstructionToExpr @@ string "loop" @@ var "b",
      W._Instruction_if>>: lambda "i" $
        ifInstructionToExpr @@ var "i",
      W._Instruction_br>>: lambda "l" $
        Serialization.cst @@ Strings.concat (list [string "br $", var "l"]),
      W._Instruction_brIf>>: lambda "l" $
        Serialization.cst @@ Strings.concat (list [string "br_if $", var "l"]),
      W._Instruction_brTable>>: lambda "bt" $ lets [
        "labels">: project W._BrTableArgs W._BrTableArgs_labels @@ var "bt",
        "def">: project W._BrTableArgs W._BrTableArgs_default @@ var "bt"] $
        Serialization.cst @@ Strings.concat (list [
          string "br_table ",
          Strings.join (string " ") (Lists.map (lambda "l" $ Strings.concat2 (string "$") (var "l")) (var "labels")),
          string " $", var "def"]),
      W._Instruction_return>>: constant $ Serialization.cst @@ string "return",
      W._Instruction_drop>>: constant $ Serialization.cst @@ string "drop",
      W._Instruction_select>>: constant $ Serialization.cst @@ string "select",
      W._Instruction_unreachable>>: constant $ Serialization.cst @@ string "unreachable",
      W._Instruction_nop>>: constant $ Serialization.cst @@ string "nop",
      W._Instruction_memorySize>>: constant $ Serialization.cst @@ string "memory.size",
      W._Instruction_memoryGrow>>: constant $ Serialization.cst @@ string "memory.grow",
      W._Instruction_refNull>>: lambda "rt" $
        Serialization.cst @@ Strings.concat (list [string "ref.null ", refTypeToStr @@ var "rt"]),
      W._Instruction_refIsNull>>: constant $ Serialization.cst @@ string "ref.is_null",
      W._Instruction_raw>>: lambda "s" $
        Serialization.cst @@ var "s"]

limitsToExpr :: TypedTermDefinition (W.Limits -> Expr)
limitsToExpr = define "limitsToExpr" $
  doc "Serialize limits to WAT" $
  lambda "l" $ lets [
    "mn">: project W._Limits W._Limits_min @@ var "l",
    "mx">: project W._Limits W._Limits_max @@ var "l"] $
    Serialization.spaceSep @@ Optionals.givens (list [
      just (Serialization.cst @@ Literals.printInt32 (var "mn")),
      Optionals.map (lambda "m" $ Serialization.cst @@ Literals.printInt32 (var "m")) (var "mx")])


-- =============================================================================
-- Globals
-- =============================================================================

memoryDefToExpr :: TypedTermDefinition (W.MemoryDef -> Expr)
memoryDefToExpr = define "memoryDefToExpr" $
  doc "Serialize a memory definition to WAT" $
  lambda "m" $ lets [
    "name">: project W._MemoryDef W._MemoryDef_name @@ var "m",
    "lim">: project W._MemoryDef W._MemoryDef_limits @@ var "m",
    "nameStr">: Optionals.match (var "name") (string "") (lambda "n" $ Strings.concat2 (string " $") (var "n"))] $
    Serialization.spaceSep @@ list [
      Serialization.cst @@ Strings.concat2 (string "(memory") (var "nameStr"),
      limitsToExpr @@ var "lim",
      Serialization.cst @@ string ")"]

moduleFieldToExpr :: TypedTermDefinition (W.ModuleField -> Expr)
moduleFieldToExpr = define "moduleFieldToExpr" $
  doc "Serialize a module field to a WAT expression" $
  lambda "field" $
    match W._ModuleField (var "field") Nothing [
      W._ModuleField_type>>: lambda "t" $ typeDefToExpr @@ var "t",
      W._ModuleField_func>>: lambda "f" $ funcToExpr @@ var "f",
      W._ModuleField_memory>>: lambda "m" $ memoryDefToExpr @@ var "m",
      W._ModuleField_table>>: lambda "t" $ tableDefToExpr @@ var "t",
      W._ModuleField_global>>: lambda "g" $ globalDefToExpr @@ var "g",
      W._ModuleField_import>>: lambda "i" $ importDefToExpr @@ var "i",
      W._ModuleField_export>>: lambda "e" $ exportDefToExpr @@ var "e",
      W._ModuleField_data>>: lambda "d" $ dataSegmentToExpr @@ var "d",
      W._ModuleField_elem>>: lambda "_" $ Serialization.cst @@ string ";; elem segment (not yet supported)",
      W._ModuleField_start>>: lambda "s" $
        Serialization.cst @@ Strings.concat (list [string "(start $", var "s", string ")"])]


-- =============================================================================
-- Types
-- =============================================================================

moduleToExpr :: TypedTermDefinition (W.Module -> Expr)
moduleToExpr = define "moduleToExpr" $
  doc "Serialize a WebAssembly module to a WAT expression" $
  lambda "mod" $ lets [
    "name">: project W._Module W._Module_name @@ var "mod",
    "fields">: project W._Module W._Module_fields @@ var "mod",
    "nameStr">: Optionals.match (var "name") (string "") (lambda "n" $ Strings.concat2 (string " $") (var "n")),
    "fieldExprs">: Lists.map (asTerm moduleFieldToExpr) (var "fields")] $
    Serialization.newlineSep @@ Lists.concat (list [
      list [Serialization.cst @@ Strings.concat2 (string "(module") (var "nameStr")],
      Lists.map (lambda "fe" $ Serialization.cst @@ Strings.concat2 (string "  ") (Serialization.printExpr @@ var "fe")) (var "fieldExprs"),
      list [Serialization.cst @@ string ")"]])

paramToExpr :: TypedTermDefinition (W.Param -> Expr)
paramToExpr = define "paramToExpr" $
  doc "Serialize a function parameter to WAT" $
  lambda "p" $ lets [
    "name">: project W._Param W._Param_name @@ var "p",
    "typ">: project W._Param W._Param_type @@ var "p",
    "nameStr">: Optionals.match (var "name") (string "") (lambda "n" $ Strings.concat2 (string " $") (var "n"))] $
    Serialization.cst @@ Strings.concat (list [string "(param", var "nameStr", string " ", valTypeToStr @@ var "typ", string ")"])


-- =============================================================================
-- Functions
-- =============================================================================

refTypeToStr :: TypedTermDefinition (W.RefType -> String)
refTypeToStr = define "refTypeToStr" $
  doc "Convert a reference type to its WAT string" $
  lambda "rt" $
    match W._RefType (var "rt") Nothing [
      W._RefType_funcref>>: constant $ string "funcref",
      W._RefType_externref>>: constant $ string "externref"]

tableDefToExpr :: TypedTermDefinition (W.TableDef -> Expr)
tableDefToExpr = define "tableDefToExpr" $
  doc "Serialize a table definition to WAT" $
  lambda "t" $ lets [
    "name">: project W._TableDef W._TableDef_name @@ var "t",
    "rt">: project W._TableDef W._TableDef_refType @@ var "t",
    "lim">: project W._TableDef W._TableDef_limits @@ var "t",
    "nameStr">: Optionals.match (var "name") (string "") (lambda "n" $ Strings.concat2 (string " $") (var "n"))] $
    Serialization.spaceSep @@ list [
      Serialization.cst @@ Strings.concat2 (string "(table") (var "nameStr"),
      limitsToExpr @@ var "lim",
      Serialization.cst @@ (refTypeToStr @@ var "rt"),
      Serialization.cst @@ string ")"]


-- =============================================================================
-- Imports and exports
-- =============================================================================

toWatComment :: TypedTermDefinition (String -> String)
toWatComment = define "toWatComment" $
  doc "Convert a string to a WAT comment" $
  lambda "s" $
    Strings.concat (list [string ";; ", var "s"])

typeDefToExpr :: TypedTermDefinition (W.TypeDef -> Expr)
typeDefToExpr = define "typeDefToExpr" $
  doc "Serialize a type definition to WAT" $
  lambda "td" $ lets [
    "name">: project W._TypeDef W._TypeDef_name @@ var "td",
    "ft">: project W._TypeDef W._TypeDef_type @@ var "td",
    "nameStr">: Optionals.match (var "name") (string "") (lambda "n" $ Strings.concat2 (string " $") (var "n"))] $
    Serialization.spaceSep @@ list [
      Serialization.cst @@ Strings.concat2 (string "(type") (var "nameStr"),
      funcTypeToExpr @@ var "ft",
      Serialization.cst @@ string ")"]

typeUseToExpr :: TypedTermDefinition (W.TypeUse -> Expr)
typeUseToExpr = define "typeUseToExpr" $
  doc "Serialize a type use clause to WAT" $
  lambda "tu" $ lets [
    "idx">: project W._TypeUse W._TypeUse_index @@ var "tu",
    "params">: project W._TypeUse W._TypeUse_params @@ var "tu",
    "results">: project W._TypeUse W._TypeUse_results @@ var "tu",
    "idxPart">: Optionals.map
      (lambda "i" $ Serialization.cst @@ Strings.concat (list [string "(type $", var "i", string ")"]))
      (var "idx"),
    "paramParts">: Lists.map (asTerm paramToExpr) (var "params"),
    "resultParts">: Lists.map
      (lambda "r" $ Serialization.cst @@ Strings.concat (list [string "(result ", valTypeToStr @@ var "r", string ")"]))
      (var "results")] $
    Serialization.spaceSep @@ Optionals.givens (Lists.concat (list [
      list [var "idxPart"],
      Lists.map (lambda "p" $ just (var "p")) (var "paramParts"),
      Lists.map (lambda "r" $ just (var "r")) (var "resultParts")]))

valTypeToStr :: TypedTermDefinition (W.ValType -> String)
valTypeToStr = define "valTypeToStr" $
  doc "Convert a value type to its WAT string representation" $
  lambda "vt" $
    match W._ValType (var "vt") Nothing [
      W._ValType_i32>>: constant $ string "i32",
      W._ValType_i64>>: constant $ string "i64",
      W._ValType_f32>>: constant $ string "f32",
      W._ValType_f64>>: constant $ string "f64",
      W._ValType_funcref>>: constant $ string "funcref",
      W._ValType_externref>>: constant $ string "externref"]
