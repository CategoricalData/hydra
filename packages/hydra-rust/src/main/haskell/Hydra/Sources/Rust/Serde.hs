{-# LANGUAGE ScopedTypeVariables #-}

-- | Rust serializer: converts Rust AST to concrete syntax (source code).
-- Serializes the Rust syntax model (Hydra.Rust.Syntax) into properly formatted Rust source code.

module Hydra.Sources.Rust.Serde where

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
import qualified Hydra.Rust.Syntax as R
import qualified Hydra.Sources.Rust.Syntax as RustSyntax
import qualified Hydra.Sources.Rust.Operators as RustOperators


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.rust.serde"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.formatting", ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.serialization", ModuleName "hydra.rust.syntax"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Rust serializer: converts Rust AST to concrete syntax")}
  where
    -- Definitions in alphabetical order by local (unqualified) term name. Originally grouped by
    -- section (top-level serialization, use declarations, struct/enum/function definitions, type
    -- aliases, const/static/module, impl blocks, trait definitions, generics/where clauses, types,
    -- expressions, statements, patterns, literals, visibility/attributes, comments); see the
    -- section comments below for the grouping.
    definitions = [
      toDefinition arrayExprToExpr,
      toDefinition assignExprToExpr,
      toDefinition attributeToExpr,
      toDefinition binaryExprToExpr,
      toDefinition binaryOpToExpr,
      toDefinition blockToExpr,
      toDefinition callExprToExpr,
      toDefinition castExprToExpr,
      toDefinition closureExprToExpr,
      toDefinition closureParamToStr,
      toDefinition compoundAssignExprToExpr,
      toDefinition constDefToExpr,
      toDefinition crateToExpr,
      toDefinition derivesToExpr,
      toDefinition enumDefToExpr,
      toDefinition enumVariantBodyToExpr,
      toDefinition enumVariantToExpr,
      toDefinition exprPathToExpr,
      toDefinition expressionToExpr,
      toDefinition fieldAccessExprToExpr,
      toDefinition fieldPatternToExpr,
      toDefinition fieldValueToExpr,
      toDefinition floatLiteralToExpr,
      toDefinition fnDefToExpr,
      toDefinition fnParamToExpr,
      toDefinition forExprToExpr,
      toDefinition genericArgToExpr,
      toDefinition genericArgumentsToExpr,
      toDefinition genericParamToExpr,
      toDefinition genericParamsToExpr,
      toDefinition identifierPatternToExpr,
      toDefinition ifExprToExpr,
      toDefinition implBlockToExpr,
      toDefinition implItemToExpr,
      toDefinition implMethodToExpr,
      toDefinition indexExprToExpr,
      toDefinition integerLiteralToExpr,
      toDefinition itemToExpr,
      toDefinition itemWithCommentsToExpr,
      toDefinition letStatementToExpr,
      toDefinition literalToExpr,
      toDefinition loopExprToExpr,
      toDefinition macroInvocationToExpr,
      toDefinition matchArmToExpr,
      toDefinition matchExprToExpr,
      toDefinition methodCallExprToExpr,
      toDefinition methodParamToExpr,
      toDefinition modDefToExpr,
      toDefinition pathSegmentToExpr,
      toDefinition patternToExpr,
      toDefinition rangeExprToExpr,
      toDefinition rangePatternToExpr,
      toDefinition refExprToExpr,
      toDefinition refPatternToExpr,
      toDefinition referenceTypeToExpr,
      toDefinition statementToExpr,
      toDefinition staticDefToExpr,
      toDefinition structBodyToExpr,
      toDefinition structDefToExpr,
      toDefinition structExprToExpr,
      toDefinition structFieldToExpr,
      toDefinition structPatternToExpr,
      toDefinition toRustComment,
      toDefinition toRustDocComment,
      toDefinition traitConstToExpr,
      toDefinition traitDefToExpr,
      toDefinition traitItemToExpr,
      toDefinition traitMethodToExpr,
      toDefinition traitTypeToExpr,
      toDefinition tupleIndexExprToExpr,
      toDefinition tupleStructPatternToExpr,
      toDefinition typeAliasToExpr,
      toDefinition typeAscriptionExprToExpr,
      toDefinition typeParamBoundToExpr,
      toDefinition typePathToExpr,
      toDefinition typeToExpr,
      toDefinition unaryExprToExpr,
      toDefinition useDeclarationToExpr,
      toDefinition useTreeToExpr,
      toDefinition visibilityToExpr,
      toDefinition whereClauseToExpr,
      toDefinition whileExprToExpr]

-- =============================================================================
-- Top-level serialization
-- =============================================================================

arrayExprToExpr :: TypedTermDefinition (R.ArrayExpr -> Expr)
arrayExprToExpr = define "arrayExprToExpr" $
  doc "Serialize an array expression" $
  lambda "a" $
    match R._ArrayExpr (var "a") Nothing [
      R._ArrayExpr_elements>>: lambda "es" $ Serialization.bracketList @@ Serialization.halfBlockStyle @@ (Lists.map (asTerm expressionToExpr) (var "es")),
      R._ArrayExpr_repeat>>: lambda "r" $ lets [
        "elem">: project R._ArrayRepeat R._ArrayRepeat_element @@ var "r",
        "len">: project R._ArrayRepeat R._ArrayRepeat_length @@ var "r"] $
        Serialization.cst @@ (Strings.concat (list [
          string "[",
          Serialization.printExpr @@ (expressionToExpr @@ var "elem"),
          string "; ",
          Serialization.printExpr @@ (expressionToExpr @@ var "len"),
          string "]"]))]

assignExprToExpr :: TypedTermDefinition (R.AssignExpr -> Expr)
assignExprToExpr = define "assignExprToExpr" $
  doc "Serialize an assignment expression" $
  lambda "a" $ lets [
    "target">: project R._AssignExpr R._AssignExpr_target @@ var "a",
    "val">: project R._AssignExpr R._AssignExpr_value @@ var "a"] $
    Serialization.spaceSep @@ list [
      expressionToExpr @@ var "target",
      Serialization.cst @@ string "=",
      expressionToExpr @@ var "val"]

attributeToExpr :: TypedTermDefinition (R.Attribute -> Expr)
attributeToExpr = define "attributeToExpr" $
  doc "Serialize an attribute" $
  lambda "attr" $ lets [
    "inner">: project R._Attribute R._Attribute_inner @@ var "attr",
    "path">: project R._Attribute R._Attribute_path @@ var "attr",
    "tokens">: project R._Attribute R._Attribute_tokens @@ var "attr",
    "prefix">: Logic.ifElse (var "inner") (string "#![") (string "#["),
    "pathStr">: Strings.join (string "::") (var "path"),
    "tokensPart">: Optionals.match (var "tokens") (string "") (lambda "t" $ Strings.concat (list [string "(", var "t", string ")"]))] $
    Serialization.cst @@ (Strings.concat (list [var "prefix", var "pathStr", var "tokensPart", string "]"]))

binaryExprToExpr :: TypedTermDefinition (R.BinaryExpr -> Expr)
binaryExprToExpr = define "binaryExprToExpr" $
  doc "Serialize a binary expression" $
  lambda "b" $ lets [
    "left">: project R._BinaryExpr R._BinaryExpr_left @@ var "b",
    "op">: project R._BinaryExpr R._BinaryExpr_op @@ var "b",
    "right">: project R._BinaryExpr R._BinaryExpr_right @@ var "b"] $
    Serialization.spaceSep @@ list [
      expressionToExpr @@ var "left",
      binaryOpToExpr @@ var "op",
      expressionToExpr @@ var "right"]

binaryOpToExpr :: TypedTermDefinition (R.BinaryOp -> Expr)
binaryOpToExpr = define "binaryOpToExpr" $
  doc "Serialize a binary operator" $
  lambda "op" $
    Serialization.cst @@ (match R._BinaryOp (var "op") Nothing [
      R._BinaryOp_add>>: constant $ string "+",
      R._BinaryOp_sub>>: constant $ string "-",
      R._BinaryOp_mul>>: constant $ string "*",
      R._BinaryOp_div>>: constant $ string "/",
      R._BinaryOp_rem>>: constant $ string "%",
      R._BinaryOp_and>>: constant $ string "&&",
      R._BinaryOp_or>>: constant $ string "||",
      R._BinaryOp_bitAnd>>: constant $ string "&",
      R._BinaryOp_bitOr>>: constant $ string "|",
      R._BinaryOp_bitXor>>: constant $ string "^",
      R._BinaryOp_shl>>: constant $ string "<<",
      R._BinaryOp_shr>>: constant $ string ">>",
      R._BinaryOp_eq>>: constant $ string "==",
      R._BinaryOp_ne>>: constant $ string "!=",
      R._BinaryOp_lt>>: constant $ string "<",
      R._BinaryOp_le>>: constant $ string "<=",
      R._BinaryOp_gt>>: constant $ string ">",
      R._BinaryOp_ge>>: constant $ string ">="])

blockToExpr :: TypedTermDefinition (R.Block -> Expr)
blockToExpr = define "blockToExpr" $
  doc "Serialize a block" $
  lambda "b" $ lets [
    "stmts">: project R._Block R._Block_statements @@ var "b",
    "expr">: project R._Block R._Block_expression @@ var "b",
    "stmtExprs">: Lists.map (asTerm statementToExpr) (var "stmts"),
    "exprPart">: Optionals.match (var "expr") (list ([] :: [TypedTerm Expr])) (lambda "e" $ list [expressionToExpr @@ var "e"]),
    "allParts">: Lists.concat2 (var "stmtExprs") (var "exprPart")] $
    Serialization.curlyBracesList @@ nothing @@ Serialization.halfBlockStyle @@ var "allParts"

-- =============================================================================
-- Patterns
-- =============================================================================

callExprToExpr :: TypedTermDefinition (R.CallExpr -> Expr)
callExprToExpr = define "callExprToExpr" $
  doc "Serialize a function call expression" $
  lambda "c" $ lets [
    "func">: project R._CallExpr R._CallExpr_function @@ var "c",
    "args">: project R._CallExpr R._CallExpr_args @@ var "c"] $
    Serialization.spaceSep @@ list [
      expressionToExpr @@ var "func",
      Serialization.parenListAdaptive @@ (Lists.map (asTerm expressionToExpr) (var "args"))]

castExprToExpr :: TypedTermDefinition (R.CastExpr -> Expr)
castExprToExpr = define "castExprToExpr" $
  doc "Serialize a cast expression" $
  lambda "c" $ lets [
    "expr">: project R._CastExpr R._CastExpr_expr @@ var "c",
    "typ">: project R._CastExpr R._CastExpr_type @@ var "c"] $
    Serialization.spaceSep @@ list [
      expressionToExpr @@ var "expr",
      Serialization.cst @@ string "as",
      typeToExpr @@ var "typ"]

closureExprToExpr :: TypedTermDefinition (R.ClosureExpr -> Expr)
closureExprToExpr = define "closureExprToExpr" $
  doc "Serialize a closure expression" $
  lambda "c" $ lets [
    "move">: project R._ClosureExpr R._ClosureExpr_move @@ var "c",
    "params">: project R._ClosureExpr R._ClosureExpr_params @@ var "c",
    "retType">: project R._ClosureExpr R._ClosureExpr_returnType @@ var "c",
    "body">: project R._ClosureExpr R._ClosureExpr_body @@ var "c",
    "moveKw">: Logic.ifElse (var "move") (just $ Serialization.cst @@ string "move") nothing,
    "paramsStr">: Strings.concat (list [
      string "|",
      Strings.join (string ", ") (Lists.map (asTerm closureParamToStr) (var "params")),
      string "|"]),
    "retPart">: Optionals.match (var "retType") nothing (lambda "t" $ just $ Serialization.spaceSep @@ list [
      Serialization.cst @@ string "->",
      typeToExpr @@ var "t"])] $
    Serialization.spaceSep @@ Optionals.givens (list [
      var "moveKw",
      just $ Serialization.cst @@ var "paramsStr",
      var "retPart",
      just $ expressionToExpr @@ var "body"])

closureParamToStr :: TypedTermDefinition (R.ClosureParam -> String)
closureParamToStr = define "closureParamToStr" $
  doc "Serialize a closure parameter to string" $
  lambda "cp" $ lets [
    "pat">: project R._ClosureParam R._ClosureParam_pattern @@ var "cp",
    "typ">: project R._ClosureParam R._ClosureParam_type @@ var "cp",
    "patStr">: Serialization.printExpr @@ (patternToExpr @@ var "pat")] $
    Optionals.match (var "typ") (var "patStr") (lambda "t" $ Strings.concat (list [var "patStr", string ": ", Serialization.printExpr @@ (typeToExpr @@ var "t")]))

compoundAssignExprToExpr :: TypedTermDefinition (R.CompoundAssignExpr -> Expr)
compoundAssignExprToExpr = define "compoundAssignExprToExpr" $
  doc "Serialize a compound assignment expression" $
  lambda "c" $ lets [
    "target">: project R._CompoundAssignExpr R._CompoundAssignExpr_target @@ var "c",
    "op">: project R._CompoundAssignExpr R._CompoundAssignExpr_op @@ var "c",
    "val">: project R._CompoundAssignExpr R._CompoundAssignExpr_value @@ var "c",
    "opStr">: match R._CompoundAssignOp (var "op") Nothing [
      R._CompoundAssignOp_addAssign>>: constant $ string "+=",
      R._CompoundAssignOp_subAssign>>: constant $ string "-=",
      R._CompoundAssignOp_mulAssign>>: constant $ string "*=",
      R._CompoundAssignOp_divAssign>>: constant $ string "/=",
      R._CompoundAssignOp_remAssign>>: constant $ string "%=",
      R._CompoundAssignOp_bitAndAssign>>: constant $ string "&=",
      R._CompoundAssignOp_bitOrAssign>>: constant $ string "|=",
      R._CompoundAssignOp_bitXorAssign>>: constant $ string "^=",
      R._CompoundAssignOp_shlAssign>>: constant $ string "<<=",
      R._CompoundAssignOp_shrAssign>>: constant $ string ">>="]] $
    Serialization.spaceSep @@ list [
      expressionToExpr @@ var "target",
      Serialization.cst @@ var "opStr",
      expressionToExpr @@ var "val"]

constDefToExpr :: TypedTermDefinition (R.ConstDef -> Expr)
constDefToExpr = define "constDefToExpr" $
  doc "Serialize a const definition" $
  lambda "c" $ lets [
    "name">: project R._ConstDef R._ConstDef_name @@ var "c",
    "typ">: project R._ConstDef R._ConstDef_type @@ var "c",
    "val">: project R._ConstDef R._ConstDef_value @@ var "c"] $
    Serialization.spaceSep @@ list [
      Serialization.cst @@ string "const",
      Serialization.cst @@ (Strings.concat2 (var "name") (string ":")),
      typeToExpr @@ var "typ",
      Serialization.cst @@ string "=",
      expressionToExpr @@ var "val",
      Serialization.cst @@ string ";"]

crateToExpr :: TypedTermDefinition (R.Crate -> Expr)
crateToExpr = define "crateToExpr" $
  doc "Serialize a Rust crate to an AST expression" $
  lambda "crate" $
    Serialization.doubleNewlineSep @@ (Lists.map (asTerm itemWithCommentsToExpr)
      (project R._Crate R._Crate_items @@ var "crate"))

derivesToExpr :: TypedTermDefinition ([String] -> Maybe Expr)
derivesToExpr = define "derivesToExpr" $
  doc "Serialize derive macros to an attribute expression" $
  lambda "derives" $
    Logic.ifElse (Lists.isEmpty $ var "derives")
      nothing
      (just $ Serialization.cst @@ (Strings.concat (list [
        string "#[derive(",
        Strings.join (string ", ") (var "derives"),
        string ")]"])))

-- =============================================================================
-- Comments
-- =============================================================================

enumDefToExpr :: TypedTermDefinition (R.EnumDef -> Expr)
enumDefToExpr = define "enumDefToExpr" $
  doc "Serialize an enum definition" $
  lambda "e" $ lets [
    "name">: project R._EnumDef R._EnumDef_name @@ var "e",
    "generics">: project R._EnumDef R._EnumDef_generics @@ var "e",
    "whereC">: project R._EnumDef R._EnumDef_whereClause @@ var "e",
    "variants">: project R._EnumDef R._EnumDef_variants @@ var "e",
    "derives">: project R._EnumDef R._EnumDef_derives @@ var "e",
    "docC">: project R._EnumDef R._EnumDef_doc @@ var "e",
    "derivesAttr">: derivesToExpr @@ var "derives",
    "docPart">: Optionals.match (var "docC") (list ([] :: [TypedTerm Expr])) (lambda "d" $ list [Serialization.cst @@ (toRustDocComment @@ var "d")]),
    "header">: Serialization.spaceSep @@ Optionals.givens (list [
      just $ Serialization.cst @@ string "enum",
      just $ Serialization.cst @@ var "name",
      genericParamsToExpr @@ var "generics"]),
    "wherePart">: Optionals.match (var "whereC") nothing (lambda "w" $ just $ whereClauseToExpr @@ var "w"),
    "body">: Serialization.curlyBracesList @@ nothing @@ Serialization.halfBlockStyle @@
      (Lists.map (asTerm enumVariantToExpr) (var "variants"))] $
    Serialization.newlineSep @@ Lists.concat (list [
      var "docPart",
      Optionals.match (var "derivesAttr") (list ([] :: [TypedTerm Expr])) (lambda "d" $ list [var "d"]),
      list [Serialization.spaceSep @@ Optionals.givens (list [
        just $ var "header",
        var "wherePart",
        just $ var "body"])]])

enumVariantBodyToExpr :: TypedTermDefinition (R.EnumVariantBody -> Expr)
enumVariantBodyToExpr = define "enumVariantBodyToExpr" $
  doc "Serialize an enum variant body" $
  lambda "body" $
    match R._EnumVariantBody (var "body") Nothing [
      R._EnumVariantBody_unit>>: constant $ Serialization.cst @@ string "",
      R._EnumVariantBody_tuple>>: lambda "types" $
        Serialization.parenListAdaptive @@ (Lists.map (asTerm typeToExpr) (var "types")),
      R._EnumVariantBody_struct>>: lambda "fields" $
        Serialization.curlyBracesList @@ nothing @@ Serialization.halfBlockStyle @@
          (Lists.map (asTerm structFieldToExpr) (var "fields"))]

-- =============================================================================
-- Function definitions
-- =============================================================================

enumVariantToExpr :: TypedTermDefinition (R.EnumVariant -> Expr)
enumVariantToExpr = define "enumVariantToExpr" $
  doc "Serialize an enum variant" $
  lambda "v" $ lets [
    "name">: project R._EnumVariant R._EnumVariant_name @@ var "v",
    "body">: project R._EnumVariant R._EnumVariant_body @@ var "v",
    "docC">: project R._EnumVariant R._EnumVariant_doc @@ var "v",
    "docPart">: Optionals.match (var "docC") (list ([] :: [TypedTerm Expr])) (lambda "d" $ list [Serialization.cst @@ (toRustDocComment @@ var "d")])] $
    Serialization.newlineSep @@ Lists.concat (list [
      var "docPart",
      list [Serialization.spaceSep @@ list [
        Serialization.cst @@ var "name",
        enumVariantBodyToExpr @@ var "body"]]])

exprPathToExpr :: TypedTermDefinition (R.ExprPath -> Expr)
exprPathToExpr = define "exprPathToExpr" $
  doc "Serialize an expression path" $
  lambda "ep" $ lets [
    "global">: project R._ExprPath R._ExprPath_global @@ var "ep",
    "segs">: project R._ExprPath R._ExprPath_segments @@ var "ep",
    "prefix">: Logic.ifElse (var "global") (string "::") (string ""),
    "segStrs">: Lists.map (lambda "s" $ Serialization.printExpr @@ (pathSegmentToExpr @@ var "s")) (var "segs")] $
    Serialization.cst @@ (Strings.concat2 (var "prefix") (Strings.join (string "::") (var "segStrs")))

expressionToExpr :: TypedTermDefinition (R.Expression -> Expr)
expressionToExpr = define "expressionToExpr" $
  doc "Serialize a Rust expression" $
  lambda "expr" $
    match R._Expression (var "expr") Nothing [
      R._Expression_literal>>: lambda "l" $ literalToExpr @@ var "l",
      R._Expression_path>>: lambda "p" $ exprPathToExpr @@ var "p",
      R._Expression_block>>: lambda "b" $ blockToExpr @@ var "b",
      R._Expression_call>>: lambda "c" $ callExprToExpr @@ var "c",
      R._Expression_methodCall>>: lambda "m" $ methodCallExprToExpr @@ var "m",
      R._Expression_fieldAccess>>: lambda "f" $ fieldAccessExprToExpr @@ var "f",
      R._Expression_tupleIndex>>: lambda "t" $ tupleIndexExprToExpr @@ var "t",
      R._Expression_closure>>: lambda "c" $ closureExprToExpr @@ var "c",
      R._Expression_if>>: lambda "i" $ ifExprToExpr @@ var "i",
      R._Expression_match>>: lambda "m" $ matchExprToExpr @@ var "m",
      R._Expression_loop>>: lambda "l" $ loopExprToExpr @@ var "l",
      R._Expression_while>>: lambda "w" $ whileExprToExpr @@ var "w",
      R._Expression_for>>: lambda "f" $ forExprToExpr @@ var "f",
      R._Expression_binary>>: lambda "b" $ binaryExprToExpr @@ var "b",
      R._Expression_unary>>: lambda "u" $ unaryExprToExpr @@ var "u",
      R._Expression_reference>>: lambda "r" $ refExprToExpr @@ var "r",
      R._Expression_dereference>>: lambda "d" $ Serialization.prefix @@ (string "*") @@ (expressionToExpr @@ var "d"),
      R._Expression_struct>>: lambda "s" $ structExprToExpr @@ var "s",
      R._Expression_tuple>>: lambda "es" $ Serialization.parenListAdaptive @@ (Lists.map (asTerm expressionToExpr) (var "es")),
      R._Expression_array>>: lambda "a" $ arrayExprToExpr @@ var "a",
      R._Expression_index>>: lambda "i" $ indexExprToExpr @@ var "i",
      R._Expression_range>>: lambda "r" $ rangeExprToExpr @@ var "r",
      R._Expression_return>>: lambda "mr" $ Optionals.match (var "mr") (Serialization.cst @@ string "return") (lambda "e" $ Serialization.spaceSep @@ list [Serialization.cst @@ string "return", expressionToExpr @@ var "e"]),
      R._Expression_break>>: lambda "mb" $ Optionals.match (var "mb") (Serialization.cst @@ string "break") (lambda "e" $ Serialization.spaceSep @@ list [Serialization.cst @@ string "break", expressionToExpr @@ var "e"]),
      R._Expression_continue>>: constant $ Serialization.cst @@ string "continue",
      R._Expression_try>>: lambda "e" $ Serialization.cst @@ (Strings.concat2 (Serialization.printExpr @@ (expressionToExpr @@ var "e")) (string "?")),
      R._Expression_cast>>: lambda "c" $ castExprToExpr @@ var "c",
      R._Expression_typeAscription>>: lambda "t" $ typeAscriptionExprToExpr @@ var "t",
      R._Expression_await>>: lambda "e" $ Serialization.cst @@ (Strings.concat2 (Serialization.printExpr @@ (expressionToExpr @@ var "e")) (string ".await")),
      R._Expression_assign>>: lambda "a" $ assignExprToExpr @@ var "a",
      R._Expression_compoundAssign>>: lambda "c" $ compoundAssignExprToExpr @@ var "c",
      R._Expression_macro>>: lambda "m" $ macroInvocationToExpr @@ var "m",
      R._Expression_paren>>: lambda "e" $ Serialization.parenthesize @@ (expressionToExpr @@ var "e")]

fieldAccessExprToExpr :: TypedTermDefinition (R.FieldAccessExpr -> Expr)
fieldAccessExprToExpr = define "fieldAccessExprToExpr" $
  doc "Serialize a field access expression" $
  lambda "f" $ lets [
    "obj">: project R._FieldAccessExpr R._FieldAccessExpr_object @@ var "f",
    "field">: project R._FieldAccessExpr R._FieldAccessExpr_field @@ var "f"] $
    Serialization.cst @@ (Strings.concat (list [
      Serialization.printExpr @@ (expressionToExpr @@ var "obj"),
      string ".",
      var "field"]))

fieldPatternToExpr :: TypedTermDefinition (R.FieldPattern -> Expr)
fieldPatternToExpr = define "fieldPatternToExpr" $
  doc "Serialize a field pattern" $
  lambda "fp" $ lets [
    "name">: project R._FieldPattern R._FieldPattern_name @@ var "fp",
    "pat">: project R._FieldPattern R._FieldPattern_pattern @@ var "fp"] $
    Optionals.match (var "pat") (Serialization.cst @@ var "name") (lambda "p" $ Serialization.spaceSep @@ list [
        Serialization.cst @@ (Strings.concat2 (var "name") (string ":")),
        patternToExpr @@ var "p"])

fieldValueToExpr :: TypedTermDefinition (R.FieldValue -> Expr)
fieldValueToExpr = define "fieldValueToExpr" $
  doc "Serialize a field-value pair" $
  lambda "fv" $ lets [
    "name">: project R._FieldValue R._FieldValue_name @@ var "fv",
    "val">: project R._FieldValue R._FieldValue_value @@ var "fv"] $
    Optionals.match (var "val") (Serialization.cst @@ var "name") (lambda "v" $ Serialization.spaceSep @@ list [
        Serialization.cst @@ (Strings.concat2 (var "name") (string ":")),
        expressionToExpr @@ var "v"])

floatLiteralToExpr :: TypedTermDefinition (R.FloatLiteral -> Expr)
floatLiteralToExpr = define "floatLiteralToExpr" $
  doc "Serialize a float literal" $
  lambda "fl" $ lets [
    "val">: project R._FloatLiteral R._FloatLiteral_value @@ var "fl",
    "suf">: project R._FloatLiteral R._FloatLiteral_suffix @@ var "fl",
    "valStr">: Literals.printFloat64 $ var "val",
    "sufStr">: Optionals.match (var "suf") (string "") (lambda "s" $ var "s")] $
    Serialization.cst @@ (Strings.concat2 (var "valStr") (var "sufStr"))

-- =============================================================================
-- Visibility and attributes
-- =============================================================================

fnDefToExpr :: TypedTermDefinition (R.FnDef -> Expr)
fnDefToExpr = define "fnDefToExpr" $
  doc "Serialize a function definition" $
  lambda "f" $ lets [
    "name">: project R._FnDef R._FnDef_name @@ var "f",
    "generics">: project R._FnDef R._FnDef_generics @@ var "f",
    "whereC">: project R._FnDef R._FnDef_whereClause @@ var "f",
    "params">: project R._FnDef R._FnDef_params @@ var "f",
    "retType">: project R._FnDef R._FnDef_returnType @@ var "f",
    "body">: project R._FnDef R._FnDef_body @@ var "f",
    "isAsync">: project R._FnDef R._FnDef_async @@ var "f",
    "isConst">: project R._FnDef R._FnDef_const @@ var "f",
    "isUnsafe">: project R._FnDef R._FnDef_unsafe @@ var "f",
    "docC">: project R._FnDef R._FnDef_doc @@ var "f",
    "docPart">: Optionals.match (var "docC") (list ([] :: [TypedTerm Expr])) (lambda "d" $ list [Serialization.cst @@ (toRustDocComment @@ var "d")]),
    "asyncKw">: Logic.ifElse (var "isAsync") (just $ Serialization.cst @@ string "async") nothing,
    "constKw">: Logic.ifElse (var "isConst") (just $ Serialization.cst @@ string "const") nothing,
    "unsafeKw">: Logic.ifElse (var "isUnsafe") (just $ Serialization.cst @@ string "unsafe") nothing,
    "fnKw">: Serialization.cst @@ string "fn",
    "nameExpr">: Serialization.cst @@ var "name",
    "genericsExpr">: genericParamsToExpr @@ var "generics",
    "paramsExpr">: Serialization.parenListAdaptive @@ (Lists.map (asTerm fnParamToExpr) (var "params")),
    "retTypeExpr">: Optionals.match (var "retType") nothing (lambda "t" $ just $ Serialization.spaceSep @@ list [
      Serialization.cst @@ string "->",
      typeToExpr @@ var "t"]),
    "whereExpr">: Optionals.match (var "whereC") nothing (lambda "w" $ just $ whereClauseToExpr @@ var "w"),
    "header">: Serialization.spaceSep @@ Optionals.givens (list [
      var "asyncKw", var "constKw", var "unsafeKw",
      just $ var "fnKw", just $ var "nameExpr", var "genericsExpr",
      just $ var "paramsExpr", var "retTypeExpr", var "whereExpr"])] $
    Serialization.newlineSep @@ Lists.concat (list [
      var "docPart",
      list [Serialization.spaceSep @@ list [var "header", blockToExpr @@ var "body"]]])

fnParamToExpr :: TypedTermDefinition (R.FnParam -> Expr)
fnParamToExpr = define "fnParamToExpr" $
  doc "Serialize a function parameter" $
  lambda "param" $ lets [
    "pat">: project R._FnParam R._FnParam_pattern @@ var "param",
    "typ">: project R._FnParam R._FnParam_type @@ var "param"] $
    Serialization.spaceSep @@ list [
      Serialization.cst @@ (Strings.concat2 (Serialization.printExpr @@ (patternToExpr @@ var "pat")) (string ":")),
      typeToExpr @@ var "typ"]

forExprToExpr :: TypedTermDefinition (R.ForExpr -> Expr)
forExprToExpr = define "forExprToExpr" $
  doc "Serialize a for expression" $
  lambda "f" $ lets [
    "label">: project R._ForExpr R._ForExpr_label @@ var "f",
    "pat">: project R._ForExpr R._ForExpr_pattern @@ var "f",
    "iter">: project R._ForExpr R._ForExpr_iter @@ var "f",
    "body">: project R._ForExpr R._ForExpr_body @@ var "f",
    "labelPart">: Optionals.match (var "label") nothing (lambda "lbl" $ just $ Serialization.cst @@ (Strings.concat2 (string "'") (Strings.concat2 (var "lbl") (string ":"))))] $
    Serialization.spaceSep @@ Optionals.givens (list [
      var "labelPart",
      just $ Serialization.cst @@ string "for",
      just $ patternToExpr @@ var "pat",
      just $ Serialization.cst @@ string "in",
      just $ expressionToExpr @@ var "iter",
      just $ blockToExpr @@ var "body"])

genericArgToExpr :: TypedTermDefinition (R.GenericArg -> Expr)
genericArgToExpr = define "genericArgToExpr" $
  doc "Serialize a generic argument" $
  lambda "arg" $
    match R._GenericArg (var "arg") Nothing [
      R._GenericArg_type>>: lambda "t" $ typeToExpr @@ var "t",
      R._GenericArg_lifetime>>: lambda "lt" $
        Serialization.cst @@ (Strings.concat2 (string "'") (project R._Lifetime R._Lifetime_name @@ var "lt")),
      R._GenericArg_const>>: lambda "e" $ expressionToExpr @@ var "e",
      R._GenericArg_binding>>: lambda "tb" $ lets [
        "name">: project R._TypeBinding R._TypeBinding_name @@ var "tb",
        "typ">: project R._TypeBinding R._TypeBinding_type @@ var "tb"] $
        Serialization.spaceSep @@ list [
          Serialization.cst @@ var "name",
          Serialization.cst @@ string "=",
          typeToExpr @@ var "typ"]]

genericArgumentsToExpr :: TypedTermDefinition (R.GenericArguments -> Maybe Expr)
genericArgumentsToExpr = define "genericArgumentsToExpr" $
  doc "Serialize generic arguments" $
  lambda "args" $
    match R._GenericArguments (var "args") Nothing [
      R._GenericArguments_none>>: constant nothing,
      R._GenericArguments_angleBracketed>>: lambda "ab" $ lets [
        "args">: project R._AngleBracketedArgs R._AngleBracketedArgs_args @@ var "ab"] $
        just $ Serialization.angleBracesList @@ Serialization.inlineStyle @@ (Lists.map (asTerm genericArgToExpr) (var "args")),
      R._GenericArguments_parenthesized>>: lambda "pa" $ lets [
        "inputs">: project R._ParenthesizedArgs R._ParenthesizedArgs_inputs @@ var "pa",
        "output">: project R._ParenthesizedArgs R._ParenthesizedArgs_output @@ var "pa",
        "inputPart">: Serialization.parenListAdaptive @@ (Lists.map (asTerm typeToExpr) (var "inputs")),
        "outputPart">: Optionals.match (var "output") nothing (lambda "t" $ just $ Serialization.spaceSep @@ list [
          Serialization.cst @@ string "->",
          typeToExpr @@ var "t"])] $
        just $ Serialization.spaceSep @@ Optionals.givens (list [just $ var "inputPart", var "outputPart"])]

genericParamToExpr :: TypedTermDefinition (R.GenericParam -> Expr)
genericParamToExpr = define "genericParamToExpr" $
  doc "Serialize a generic parameter" $
  lambda "gp" $ lets [
    "name">: project R._GenericParam R._GenericParam_name @@ var "gp",
    "bounds">: project R._GenericParam R._GenericParam_bounds @@ var "gp"] $
    Logic.ifElse (Lists.isEmpty $ var "bounds")
      (Serialization.cst @@ var "name")
      (Serialization.spaceSep @@ list [
        Serialization.cst @@ (Strings.concat2 (var "name") (string ":")),
        Serialization.cst @@ (Strings.join (string " + ") (Lists.map (lambda "b" $ Serialization.printExpr @@ (typeParamBoundToExpr @@ var "b")) (var "bounds")))])

genericParamsToExpr :: TypedTermDefinition ([R.GenericParam] -> Maybe Expr)
genericParamsToExpr = define "genericParamsToExpr" $
  doc "Serialize a list of generic parameters" $
  lambda "gps" $
    Logic.ifElse (Lists.isEmpty $ var "gps")
      nothing
      (just $ Serialization.angleBracesList @@ Serialization.inlineStyle @@ (Lists.map (asTerm genericParamToExpr) (var "gps")))

identifierPatternToExpr :: TypedTermDefinition (R.IdentifierPattern -> Expr)
identifierPatternToExpr = define "identifierPatternToExpr" $
  doc "Serialize an identifier pattern" $
  lambda "ip" $ lets [
    "name">: project R._IdentifierPattern R._IdentifierPattern_name @@ var "ip",
    "mut">: project R._IdentifierPattern R._IdentifierPattern_mutable @@ var "ip",
    "atPat">: project R._IdentifierPattern R._IdentifierPattern_atPattern @@ var "ip",
    "mutKw">: Logic.ifElse (var "mut") (just $ Serialization.cst @@ string "mut") nothing,
    "atPart">: Optionals.match (var "atPat") nothing (lambda "p" $ just $ Serialization.spaceSep @@ list [
      Serialization.cst @@ string "@",
      patternToExpr @@ var "p"])] $
    Serialization.spaceSep @@ Optionals.givens (list [
      var "mutKw",
      just $ Serialization.cst @@ var "name",
      var "atPart"])

ifExprToExpr :: TypedTermDefinition (R.IfExpr -> Expr)
ifExprToExpr = define "ifExprToExpr" $
  doc "Serialize an if expression" $
  lambda "i" $ lets [
    "cond">: project R._IfExpr R._IfExpr_condition @@ var "i",
    "thenB">: project R._IfExpr R._IfExpr_thenBlock @@ var "i",
    "elseB">: project R._IfExpr R._IfExpr_elseBranch @@ var "i",
    "condExpr">: match R._IfCondition (var "cond") Nothing [
      R._IfCondition_bool>>: lambda "e" $ expressionToExpr @@ var "e",
      R._IfCondition_let>>: lambda "lc" $ lets [
        "pat">: project R._LetCondition R._LetCondition_pattern @@ var "lc",
        "expr">: project R._LetCondition R._LetCondition_expr @@ var "lc"] $
        Serialization.spaceSep @@ list [
          Serialization.cst @@ string "let",
          patternToExpr @@ var "pat",
          Serialization.cst @@ string "=",
          expressionToExpr @@ var "expr"]],
    "elsePart">: Optionals.match (var "elseB") nothing (lambda "e" $ just $ Serialization.spaceSep @@ list [
      Serialization.cst @@ string "else",
      expressionToExpr @@ var "e"])] $
    Serialization.spaceSep @@ Optionals.givens (list [
      just $ Serialization.cst @@ string "if",
      just $ var "condExpr",
      just $ blockToExpr @@ var "thenB",
      var "elsePart"])

implBlockToExpr :: TypedTermDefinition (R.ImplBlock -> Expr)
implBlockToExpr = define "implBlockToExpr" $
  doc "Serialize an impl block" $
  lambda "i" $ lets [
    "generics">: project R._ImplBlock R._ImplBlock_generics @@ var "i",
    "whereC">: project R._ImplBlock R._ImplBlock_whereClause @@ var "i",
    "trait">: project R._ImplBlock R._ImplBlock_trait @@ var "i",
    "selfType">: project R._ImplBlock R._ImplBlock_selfType @@ var "i",
    "items">: project R._ImplBlock R._ImplBlock_items @@ var "i",
    "genericsExpr">: genericParamsToExpr @@ var "generics",
    "traitPart">: Optionals.match (var "trait") nothing (lambda "t" $ just $ Serialization.spaceSep @@ list [
      typePathToExpr @@ var "t",
      Serialization.cst @@ string "for"]),
    "wherePart">: Optionals.match (var "whereC") nothing (lambda "w" $ just $ whereClauseToExpr @@ var "w"),
    "header">: Serialization.spaceSep @@ Optionals.givens (list [
      just $ Serialization.cst @@ string "impl",
      var "genericsExpr",
      var "traitPart",
      just $ typeToExpr @@ var "selfType",
      var "wherePart"]),
    "body">: Serialization.curlyBracesList @@ nothing @@ Serialization.halfBlockStyle @@
      (Lists.map (asTerm implItemToExpr) (var "items"))] $
    Serialization.spaceSep @@ list [var "header", var "body"]

implItemToExpr :: TypedTermDefinition (R.ImplItem -> Expr)
implItemToExpr = define "implItemToExpr" $
  doc "Serialize an impl item" $
  lambda "item" $
    match R._ImplItem (var "item") Nothing [
      R._ImplItem_method>>: lambda "m" $ implMethodToExpr @@ var "m",
      R._ImplItem_type>>: lambda "t" $ typeAliasToExpr @@ var "t",
      R._ImplItem_const>>: lambda "c" $ constDefToExpr @@ var "c"]

implMethodToExpr :: TypedTermDefinition (R.ImplMethod -> Expr)
implMethodToExpr = define "implMethodToExpr" $
  doc "Serialize an impl method" $
  lambda "m" $ lets [
    "name">: project R._ImplMethod R._ImplMethod_name @@ var "m",
    "generics">: project R._ImplMethod R._ImplMethod_generics @@ var "m",
    "whereC">: project R._ImplMethod R._ImplMethod_whereClause @@ var "m",
    "params">: project R._ImplMethod R._ImplMethod_params @@ var "m",
    "retType">: project R._ImplMethod R._ImplMethod_returnType @@ var "m",
    "body">: project R._ImplMethod R._ImplMethod_body @@ var "m",
    "pub">: project R._ImplMethod R._ImplMethod_public @@ var "m",
    "docC">: project R._ImplMethod R._ImplMethod_doc @@ var "m",
    "docPart">: Optionals.match (var "docC") (list ([] :: [TypedTerm Expr])) (lambda "d" $ list [Serialization.cst @@ (toRustDocComment @@ var "d")]),
    "pubKw">: Logic.ifElse (var "pub") (just $ Serialization.cst @@ string "pub") nothing,
    "genericsExpr">: genericParamsToExpr @@ var "generics",
    "paramsExpr">: Serialization.parenListAdaptive @@ (Lists.map (asTerm methodParamToExpr) (var "params")),
    "retTypeExpr">: Optionals.match (var "retType") nothing (lambda "t" $ just $ Serialization.spaceSep @@ list [
      Serialization.cst @@ string "->",
      typeToExpr @@ var "t"]),
    "whereExpr">: Optionals.match (var "whereC") nothing (lambda "w" $ just $ whereClauseToExpr @@ var "w"),
    "header">: Serialization.spaceSep @@ Optionals.givens (list [
      var "pubKw",
      just $ Serialization.cst @@ string "fn",
      just $ Serialization.cst @@ var "name",
      var "genericsExpr",
      just $ var "paramsExpr",
      var "retTypeExpr",
      var "whereExpr"])] $
    Serialization.newlineSep @@ Lists.concat (list [
      var "docPart",
      list [Serialization.spaceSep @@ list [var "header", blockToExpr @@ var "body"]]])

-- =============================================================================
-- Trait definitions
-- =============================================================================

indexExprToExpr :: TypedTermDefinition (R.IndexExpr -> Expr)
indexExprToExpr = define "indexExprToExpr" $
  doc "Serialize an index expression" $
  lambda "i" $ lets [
    "obj">: project R._IndexExpr R._IndexExpr_object @@ var "i",
    "idx">: project R._IndexExpr R._IndexExpr_index @@ var "i"] $
    Serialization.cst @@ (Strings.concat (list [
      Serialization.printExpr @@ (expressionToExpr @@ var "obj"),
      string "[",
      Serialization.printExpr @@ (expressionToExpr @@ var "idx"),
      string "]"]))

integerLiteralToExpr :: TypedTermDefinition (R.IntegerLiteral -> Expr)
integerLiteralToExpr = define "integerLiteralToExpr" $
  doc "Serialize an integer literal" $
  lambda "il" $ lets [
    "val">: project R._IntegerLiteral R._IntegerLiteral_value @@ var "il",
    "suf">: project R._IntegerLiteral R._IntegerLiteral_suffix @@ var "il",
    "valStr">: Literals.printBigint $ var "val",
    "sufStr">: Optionals.match (var "suf") (string "") (lambda "s" $ var "s")] $
    Serialization.cst @@ (Strings.concat2 (var "valStr") (var "sufStr"))

itemToExpr :: TypedTermDefinition (R.Item -> Expr)
itemToExpr = define "itemToExpr" $
  doc "Serialize a Rust item to an AST expression" $
  lambda "item" $
    match R._Item (var "item") Nothing [
      R._Item_use>>: lambda "u" $ useDeclarationToExpr @@ var "u",
      R._Item_struct>>: lambda "s" $ structDefToExpr @@ var "s",
      R._Item_enum>>: lambda "e" $ enumDefToExpr @@ var "e",
      R._Item_fn>>: lambda "f" $ fnDefToExpr @@ var "f",
      R._Item_typeAlias>>: lambda "t" $ typeAliasToExpr @@ var "t",
      R._Item_impl>>: lambda "i" $ implBlockToExpr @@ var "i",
      R._Item_trait>>: lambda "t" $ traitDefToExpr @@ var "t",
      R._Item_mod>>: lambda "m" $ modDefToExpr @@ var "m",
      R._Item_const>>: lambda "c" $ constDefToExpr @@ var "c",
      R._Item_static>>: lambda "s" $ staticDefToExpr @@ var "s",
      R._Item_macro>>: lambda "m" $ macroInvocationToExpr @@ var "m"]

-- =============================================================================
-- Use declarations
-- =============================================================================

itemWithCommentsToExpr :: TypedTermDefinition (R.ItemWithComments -> Expr)
itemWithCommentsToExpr = define "itemWithCommentsToExpr" $
  doc "Serialize an item with optional doc comments and visibility" $
  lambda "iwc" $ lets [
    "doc">: project R._ItemWithComments R._ItemWithComments_doc @@ var "iwc",
    "vis">: project R._ItemWithComments R._ItemWithComments_visibility @@ var "iwc",
    "item">: project R._ItemWithComments R._ItemWithComments_item @@ var "iwc",
    "docPart">: Optionals.match (var "doc") (list ([] :: [TypedTerm Expr])) (lambda "d" $ list [Serialization.cst @@ (toRustDocComment @@ var "d")]),
    "visPart">: visibilityToExpr @@ var "vis",
    "itemPart">: itemToExpr @@ var "item"] $
    Serialization.newlineSep @@ Lists.concat (list [var "docPart", list [
      Serialization.spaceSep @@ Optionals.givens (list [var "visPart", just (var "itemPart")])]])

letStatementToExpr :: TypedTermDefinition (R.LetStatement -> Expr)
letStatementToExpr = define "letStatementToExpr" $
  doc "Serialize a let statement" $
  lambda "l" $ lets [
    "pat">: project R._LetStatement R._LetStatement_pattern @@ var "l",
    "mut">: project R._LetStatement R._LetStatement_mutable @@ var "l",
    "typ">: project R._LetStatement R._LetStatement_type @@ var "l",
    "init">: project R._LetStatement R._LetStatement_init @@ var "l",
    "mutKw">: Logic.ifElse (var "mut") (just $ Serialization.cst @@ string "mut") nothing,
    "typPart">: Optionals.match (var "typ") nothing (lambda "t" $ just $ Serialization.spaceSep @@ list [
      Serialization.cst @@ string ":",
      typeToExpr @@ var "t"]),
    "initPart">: Optionals.match (var "init") nothing (lambda "e" $ just $ Serialization.spaceSep @@ list [
      Serialization.cst @@ string "=",
      expressionToExpr @@ var "e"])] $
    Serialization.spaceSep @@ Optionals.givens (list [
      just $ Serialization.cst @@ string "let",
      var "mutKw",
      just $ patternToExpr @@ var "pat",
      var "typPart",
      var "initPart",
      just $ Serialization.cst @@ string ";"])

literalToExpr :: TypedTermDefinition (R.Literal -> Expr)
literalToExpr = define "literalToExpr" $
  doc "Serialize a literal" $
  lambda "lit" $
    match R._Literal (var "lit") Nothing [
      R._Literal_integer>>: lambda "il" $ integerLiteralToExpr @@ var "il",
      R._Literal_float>>: lambda "fl" $ floatLiteralToExpr @@ var "fl",
      R._Literal_string>>: lambda "s" $ Serialization.cst @@ (Literals.printString $ var "s"),
      R._Literal_rawString>>: lambda "s" $ Serialization.cst @@ (Strings.concat (list [string "r\"", var "s", string "\""])),
      R._Literal_byteString>>: lambda "bs" $ Serialization.cst @@ string "b\"...\"", -- TODO: Proper binary encoding
      R._Literal_char>>: lambda "c" $ Serialization.cst @@ (Strings.concat (list [string "'", Literals.printUint32 $ var "c", string "'"])),
      R._Literal_byte>>: lambda "b" $ Serialization.cst @@ (Strings.concat (list [string "b'", Literals.printUint8 $ var "b", string "'"])),
      R._Literal_bool>>: lambda "b" $ Serialization.cst @@ (Logic.ifElse (var "b") (string "true") (string "false"))]

loopExprToExpr :: TypedTermDefinition (R.LoopExpr -> Expr)
loopExprToExpr = define "loopExprToExpr" $
  doc "Serialize a loop expression" $
  lambda "l" $ lets [
    "label">: project R._LoopExpr R._LoopExpr_label @@ var "l",
    "body">: project R._LoopExpr R._LoopExpr_body @@ var "l",
    "labelPart">: Optionals.match (var "label") nothing (lambda "lbl" $ just $ Serialization.cst @@ (Strings.concat2 (string "'") (Strings.concat2 (var "lbl") (string ":"))))] $
    Serialization.spaceSep @@ Optionals.givens (list [
      var "labelPart",
      just $ Serialization.cst @@ string "loop",
      just $ blockToExpr @@ var "body"])

macroInvocationToExpr :: TypedTermDefinition (R.MacroInvocation -> Expr)
macroInvocationToExpr = define "macroInvocationToExpr" $
  doc "Serialize a macro invocation" $
  lambda "m" $ lets [
    "path">: project R._MacroInvocation R._MacroInvocation_path @@ var "m",
    "delim">: project R._MacroInvocation R._MacroInvocation_delimiter @@ var "m",
    "tokens">: project R._MacroInvocation R._MacroInvocation_tokens @@ var "m",
    "pathStr">: Strings.join (string "::") (var "path"),
    "open">: match R._MacroDelimiter (var "delim") Nothing [
      R._MacroDelimiter_paren>>: constant $ string "(",
      R._MacroDelimiter_bracket>>: constant $ string "[",
      R._MacroDelimiter_brace>>: constant $ string "{"],
    "close">: match R._MacroDelimiter (var "delim") Nothing [
      R._MacroDelimiter_paren>>: constant $ string ")",
      R._MacroDelimiter_bracket>>: constant $ string "]",
      R._MacroDelimiter_brace>>: constant $ string "}"]] $
    Serialization.cst @@ (Strings.concat (list [var "pathStr", string "!", var "open", var "tokens", var "close"]))

-- =============================================================================
-- Statements
-- =============================================================================

matchArmToExpr :: TypedTermDefinition (R.MatchArm -> Expr)
matchArmToExpr = define "matchArmToExpr" $
  doc "Serialize a match arm" $
  lambda "arm" $ lets [
    "pat">: project R._MatchArm R._MatchArm_pattern @@ var "arm",
    "guard">: project R._MatchArm R._MatchArm_guard @@ var "arm",
    "body">: project R._MatchArm R._MatchArm_body @@ var "arm",
    "guardPart">: Optionals.match (var "guard") nothing (lambda "g" $ just $ Serialization.spaceSep @@ list [
      Serialization.cst @@ string "if",
      expressionToExpr @@ var "g"])] $
    Serialization.spaceSep @@ Optionals.givens (list [
      just $ patternToExpr @@ var "pat",
      var "guardPart",
      just $ Serialization.cst @@ string "=>",
      just $ expressionToExpr @@ var "body",
      just $ Serialization.cst @@ string ","])

matchExprToExpr :: TypedTermDefinition (R.MatchExpr -> Expr)
matchExprToExpr = define "matchExprToExpr" $
  doc "Serialize a match expression" $
  lambda "m" $ lets [
    "scrut">: project R._MatchExpr R._MatchExpr_scrutinee @@ var "m",
    "arms">: project R._MatchExpr R._MatchExpr_arms @@ var "m"] $
    Serialization.spaceSep @@ list [
      Serialization.cst @@ string "match",
      expressionToExpr @@ var "scrut",
      Serialization.curlyBracesList @@ nothing @@ Serialization.halfBlockStyle @@
        (Lists.map (asTerm matchArmToExpr) (var "arms"))]

methodCallExprToExpr :: TypedTermDefinition (R.MethodCallExpr -> Expr)
methodCallExprToExpr = define "methodCallExprToExpr" $
  doc "Serialize a method call expression" $
  lambda "m" $ lets [
    "recv">: project R._MethodCallExpr R._MethodCallExpr_receiver @@ var "m",
    "method">: project R._MethodCallExpr R._MethodCallExpr_method @@ var "m",
    "turbo">: project R._MethodCallExpr R._MethodCallExpr_turbofish @@ var "m",
    "args">: project R._MethodCallExpr R._MethodCallExpr_args @@ var "m",
    "turboPart">: Logic.ifElse (Lists.isEmpty $ var "turbo")
      (string "")
      (Strings.concat (list [
        string "::<",
        Strings.join (string ", ") (Lists.map (lambda "t" $ Serialization.printExpr @@ (typeToExpr @@ var "t")) (var "turbo")),
        string ">"]))] $
    Serialization.cst @@ (Strings.concat (list [
      Serialization.printExpr @@ (expressionToExpr @@ var "recv"),
      string ".",
      var "method",
      var "turboPart",
      string "(",
      Strings.join (string ", ") (Lists.map (lambda "a" $ Serialization.printExpr @@ (expressionToExpr @@ var "a")) (var "args")),
      string ")"]))

methodParamToExpr :: TypedTermDefinition (R.MethodParam -> Expr)
methodParamToExpr = define "methodParamToExpr" $
  doc "Serialize a method parameter" $
  lambda "param" $
    match R._MethodParam (var "param") Nothing [
      R._MethodParam_self>>: lambda "sp" $
        match R._SelfParam (var "sp") Nothing [
          R._SelfParam_owned>>: constant $ Serialization.cst @@ string "self",
          R._SelfParam_ref>>: constant $ Serialization.cst @@ string "&self",
          R._SelfParam_refMut>>: constant $ Serialization.cst @@ string "&mut self"],
      R._MethodParam_regular>>: lambda "fp" $ fnParamToExpr @@ var "fp"]

-- =============================================================================
-- Type aliases
-- =============================================================================

modDefToExpr :: TypedTermDefinition (R.ModDef -> Expr)
modDefToExpr = define "modDefToExpr" $
  doc "Serialize a module definition" $
  lambda "m" $ lets [
    "name">: project R._ModDef R._ModDef_name @@ var "m",
    "body">: project R._ModDef R._ModDef_body @@ var "m"] $
    Optionals.match (var "body") (Serialization.spaceSep @@ list [
        Serialization.cst @@ string "mod",
        Serialization.cst @@ var "name",
        Serialization.cst @@ string ";"]) (lambda "items" $ Serialization.spaceSep @@ list [
        Serialization.cst @@ string "mod",
        Serialization.cst @@ var "name",
        Serialization.curlyBracesList @@ nothing @@ Serialization.halfBlockStyle @@
          (Lists.map (asTerm itemToExpr) (var "items"))])

-- =============================================================================
-- Impl blocks
-- =============================================================================

pathSegmentToExpr :: TypedTermDefinition (R.PathSegment -> Expr)
pathSegmentToExpr = define "pathSegmentToExpr" $
  doc "Serialize a path segment" $
  lambda "seg" $ lets [
    "name">: project R._PathSegment R._PathSegment_name @@ var "seg",
    "args">: project R._PathSegment R._PathSegment_arguments @@ var "seg"] $
    Serialization.spaceSep @@ Optionals.givens (list [
      just $ Serialization.cst @@ var "name",
      genericArgumentsToExpr @@ var "args"])

patternToExpr :: TypedTermDefinition (R.Pattern -> Expr)
patternToExpr = define "patternToExpr" $
  doc "Serialize a pattern" $
  lambda "pat" $
    match R._Pattern (var "pat") Nothing [
      R._Pattern_wildcard>>: constant $ Serialization.cst @@ string "_",
      R._Pattern_identifier>>: lambda "ip" $ identifierPatternToExpr @@ var "ip",
      R._Pattern_literal>>: lambda "l" $ literalToExpr @@ var "l",
      R._Pattern_reference>>: lambda "rp" $ refPatternToExpr @@ var "rp",
      R._Pattern_struct>>: lambda "sp" $ structPatternToExpr @@ var "sp",
      R._Pattern_tupleStruct>>: lambda "tsp" $ tupleStructPatternToExpr @@ var "tsp",
      R._Pattern_tuple>>: lambda "ps" $ Serialization.parenListAdaptive @@ (Lists.map (asTerm patternToExpr) (var "ps")),
      R._Pattern_slice>>: lambda "ps" $ Serialization.bracketList @@ Serialization.halfBlockStyle @@ (Lists.map (asTerm patternToExpr) (var "ps")),
      R._Pattern_or>>: lambda "ps" $ Serialization.cst @@ (Strings.join (string " | ") (Lists.map (lambda "p" $ Serialization.printExpr @@ (patternToExpr @@ var "p")) (var "ps"))),
      R._Pattern_path>>: lambda "ep" $ exprPathToExpr @@ var "ep",
      R._Pattern_range>>: lambda "rp" $ rangePatternToExpr @@ var "rp",
      R._Pattern_rest>>: constant $ Serialization.cst @@ string "..",
      R._Pattern_paren>>: lambda "p" $ Serialization.parenthesize @@ (patternToExpr @@ var "p")]

rangeExprToExpr :: TypedTermDefinition (R.RangeExpr -> Expr)
rangeExprToExpr = define "rangeExprToExpr" $
  doc "Serialize a range expression" $
  lambda "r" $ lets [
    "from">: project R._RangeExpr R._RangeExpr_from @@ var "r",
    "to">: project R._RangeExpr R._RangeExpr_to @@ var "r",
    "incl">: project R._RangeExpr R._RangeExpr_inclusive @@ var "r",
    "fromStr">: Optionals.match (var "from") (string "") (lambda "f" $ Serialization.printExpr @@ (expressionToExpr @@ var "f")),
    "toStr">: Optionals.match (var "to") (string "") (lambda "t" $ Serialization.printExpr @@ (expressionToExpr @@ var "t")),
    "op">: Logic.ifElse (var "incl") (string "..=") (string "..")] $
    Serialization.cst @@ (Strings.concat (list [var "fromStr", var "op", var "toStr"]))

rangePatternToExpr :: TypedTermDefinition (R.RangePattern -> Expr)
rangePatternToExpr = define "rangePatternToExpr" $
  doc "Serialize a range pattern" $
  lambda "rp" $ lets [
    "from">: project R._RangePattern R._RangePattern_from @@ var "rp",
    "to">: project R._RangePattern R._RangePattern_to @@ var "rp",
    "incl">: project R._RangePattern R._RangePattern_inclusive @@ var "rp",
    "fromStr">: Optionals.match (var "from") (string "") (lambda "p" $ Serialization.printExpr @@ (patternToExpr @@ var "p")),
    "toStr">: Optionals.match (var "to") (string "") (lambda "p" $ Serialization.printExpr @@ (patternToExpr @@ var "p")),
    "op">: Logic.ifElse (var "incl") (string "..=") (string "..")] $
    Serialization.cst @@ (Strings.concat (list [var "fromStr", var "op", var "toStr"]))

-- =============================================================================
-- Literals
-- =============================================================================

refExprToExpr :: TypedTermDefinition (R.RefExpr -> Expr)
refExprToExpr = define "refExprToExpr" $
  doc "Serialize a reference expression" $
  lambda "r" $ lets [
    "mut">: project R._RefExpr R._RefExpr_mutable @@ var "r",
    "expr">: project R._RefExpr R._RefExpr_expr @@ var "r",
    "prefix">: Logic.ifElse (var "mut") (string "&mut ") (string "&")] $
    Serialization.cst @@ (Strings.concat2 (var "prefix") (Serialization.printExpr @@ (expressionToExpr @@ var "expr")))

refPatternToExpr :: TypedTermDefinition (R.RefPattern -> Expr)
refPatternToExpr = define "refPatternToExpr" $
  doc "Serialize a reference pattern" $
  lambda "rp" $ lets [
    "mut">: project R._RefPattern R._RefPattern_mutable @@ var "rp",
    "pat">: project R._RefPattern R._RefPattern_pattern @@ var "rp",
    "prefix">: Logic.ifElse (var "mut") (string "&mut ") (string "&")] $
    Serialization.cst @@ (Strings.concat2 (var "prefix") (Serialization.printExpr @@ (patternToExpr @@ var "pat")))

referenceTypeToExpr :: TypedTermDefinition (R.ReferenceType -> Expr)
referenceTypeToExpr = define "referenceTypeToExpr" $
  doc "Serialize a reference type" $
  lambda "rt" $ lets [
    "lt">: project R._ReferenceType R._ReferenceType_lifetime @@ var "rt",
    "mut">: project R._ReferenceType R._ReferenceType_mutable @@ var "rt",
    "t">: project R._ReferenceType R._ReferenceType_type @@ var "rt",
    "ltPart">: Optionals.match (var "lt") (string "") (lambda "l" $ Strings.concat2 (string "'") (Strings.concat2 (project R._Lifetime R._Lifetime_name @@ var "l") (string " "))),
    "mutPart">: Logic.ifElse (var "mut") (string "mut ") (string "")] $
    Serialization.cst @@ (Strings.concat (list [
      string "&",
      var "ltPart",
      var "mutPart",
      Serialization.printExpr @@ (typeToExpr @@ var "t")]))

-- =============================================================================
-- Expressions
-- =============================================================================

statementToExpr :: TypedTermDefinition (R.Statement -> Expr)
statementToExpr = define "statementToExpr" $
  doc "Serialize a statement" $
  lambda "stmt" $
    match R._Statement (var "stmt") Nothing [
      R._Statement_let>>: lambda "l" $ letStatementToExpr @@ var "l",
      R._Statement_expression>>: lambda "e" $ Serialization.spaceSep @@ list [expressionToExpr @@ var "e", Serialization.cst @@ string ";"],
      R._Statement_item>>: lambda "i" $ itemToExpr @@ var "i",
      R._Statement_empty>>: constant $ Serialization.cst @@ string ";"]

staticDefToExpr :: TypedTermDefinition (R.StaticDef -> Expr)
staticDefToExpr = define "staticDefToExpr" $
  doc "Serialize a static definition" $
  lambda "s" $ lets [
    "name">: project R._StaticDef R._StaticDef_name @@ var "s",
    "typ">: project R._StaticDef R._StaticDef_type @@ var "s",
    "val">: project R._StaticDef R._StaticDef_value @@ var "s",
    "mut">: project R._StaticDef R._StaticDef_mutable @@ var "s",
    "mutKw">: Logic.ifElse (var "mut") (just $ Serialization.cst @@ string "mut") nothing] $
    Serialization.spaceSep @@ Optionals.givens (list [
      just $ Serialization.cst @@ string "static",
      var "mutKw",
      just $ Serialization.cst @@ (Strings.concat2 (var "name") (string ":")),
      just $ typeToExpr @@ var "typ",
      just $ Serialization.cst @@ string "=",
      just $ expressionToExpr @@ var "val",
      just $ Serialization.cst @@ string ";"])

structBodyToExpr :: TypedTermDefinition (R.StructBody -> Expr)
structBodyToExpr = define "structBodyToExpr" $
  doc "Serialize a struct body" $
  lambda "body" $
    match R._StructBody (var "body") Nothing [
      R._StructBody_named>>: lambda "fields" $
        Serialization.curlyBracesList @@ nothing @@ Serialization.halfBlockStyle @@
          (Lists.map (asTerm structFieldToExpr) (var "fields")),
      R._StructBody_tuple>>: lambda "fields" $
        Serialization.spaceSep @@ list [
          Serialization.parenListAdaptive @@ (Lists.map (lambda "f" $ typeToExpr @@ (project R._TupleField R._TupleField_type @@ var "f")) (var "fields")),
          Serialization.cst @@ string ";"],
      R._StructBody_unit>>: constant $ Serialization.cst @@ string ";"]

structDefToExpr :: TypedTermDefinition (R.StructDef -> Expr)
structDefToExpr = define "structDefToExpr" $
  doc "Serialize a struct definition" $
  lambda "s" $ lets [
    "name">: project R._StructDef R._StructDef_name @@ var "s",
    "generics">: project R._StructDef R._StructDef_generics @@ var "s",
    "whereC">: project R._StructDef R._StructDef_whereClause @@ var "s",
    "body">: project R._StructDef R._StructDef_body @@ var "s",
    "derives">: project R._StructDef R._StructDef_derives @@ var "s",
    "docC">: project R._StructDef R._StructDef_doc @@ var "s",
    "derivesAttr">: derivesToExpr @@ var "derives",
    "docPart">: Optionals.match (var "docC") (list ([] :: [TypedTerm Expr])) (lambda "d" $ list [Serialization.cst @@ (toRustDocComment @@ var "d")]),
    "header">: Serialization.spaceSep @@ Optionals.givens (list [
      just $ Serialization.cst @@ string "struct",
      just $ Serialization.cst @@ var "name",
      genericParamsToExpr @@ var "generics"]),
    "wherePart">: Optionals.match (var "whereC") nothing (lambda "w" $ just $ whereClauseToExpr @@ var "w")] $
    Serialization.newlineSep @@ Lists.concat (list [
      var "docPart",
      Optionals.match (var "derivesAttr") (list ([] :: [TypedTerm Expr])) (lambda "d" $ list [var "d"]),
      list [Serialization.spaceSep @@ Optionals.givens (list [
        just $ var "header",
        var "wherePart",
        just $ structBodyToExpr @@ var "body"])]])

structExprToExpr :: TypedTermDefinition (R.StructExpr -> Expr)
structExprToExpr = define "structExprToExpr" $
  doc "Serialize a struct literal expression" $
  lambda "s" $ lets [
    "path">: project R._StructExpr R._StructExpr_path @@ var "s",
    "fields">: project R._StructExpr R._StructExpr_fields @@ var "s",
    "rest">: project R._StructExpr R._StructExpr_rest @@ var "s",
    "fieldExprs">: Lists.map (asTerm fieldValueToExpr) (var "fields"),
    "restExpr">: Optionals.match (var "rest") (list ([] :: [TypedTerm Expr])) (lambda "r" $ list [
      Serialization.spaceSep @@ list [
        Serialization.cst @@ string "..",
        expressionToExpr @@ var "r"]]),
    "allFields">: Lists.concat2 (var "fieldExprs") (var "restExpr")] $
    Serialization.spaceSep @@ list [
      exprPathToExpr @@ var "path",
      Serialization.curlyBracesList @@ nothing @@ Serialization.halfBlockStyle @@ var "allFields"]

structFieldToExpr :: TypedTermDefinition (R.StructField -> Expr)
structFieldToExpr = define "structFieldToExpr" $
  doc "Serialize a struct field" $
  lambda "field" $ lets [
    "name">: project R._StructField R._StructField_name @@ var "field",
    "typ">: project R._StructField R._StructField_type @@ var "field",
    "pub">: project R._StructField R._StructField_public @@ var "field",
    "docC">: project R._StructField R._StructField_doc @@ var "field",
    "pubKw">: Logic.ifElse (var "pub") (just $ Serialization.cst @@ string "pub") nothing,
    "docPart">: Optionals.match (var "docC") (list ([] :: [TypedTerm Expr])) (lambda "d" $ list [Serialization.cst @@ (toRustDocComment @@ var "d")])] $
    Serialization.newlineSep @@ Lists.concat (list [
      var "docPart",
      list [Serialization.spaceSep @@ Optionals.givens (list [
        var "pubKw",
        just $ Serialization.cst @@ (Strings.concat2 (var "name") (string ":")),
        just $ typeToExpr @@ var "typ"])]])

-- =============================================================================
-- Enum definitions
-- =============================================================================

structPatternToExpr :: TypedTermDefinition (R.StructPattern -> Expr)
structPatternToExpr = define "structPatternToExpr" $
  doc "Serialize a struct pattern" $
  lambda "sp" $ lets [
    "path">: project R._StructPattern R._StructPattern_path @@ var "sp",
    "fields">: project R._StructPattern R._StructPattern_fields @@ var "sp",
    "rest">: project R._StructPattern R._StructPattern_rest @@ var "sp",
    "fieldExprs">: Lists.map (asTerm fieldPatternToExpr) (var "fields"),
    "restExpr">: Logic.ifElse (var "rest") (list [Serialization.cst @@ string ".."]) (list ([] :: [TypedTerm Expr])),
    "allFields">: Lists.concat2 (var "fieldExprs") (var "restExpr")] $
    Serialization.spaceSep @@ list [
      exprPathToExpr @@ var "path",
      Serialization.curlyBracesList @@ nothing @@ Serialization.halfBlockStyle @@ var "allFields"]

toRustComment :: TypedTermDefinition (String -> String)
toRustComment = define "toRustComment" $
  doc ("Convert a string to Rust line comments. Empty source lines emit `//`"
    <> " (no trailing space).") $
  lambda "c" $ Strings.join (string "\n") $ Lists.map
    (lambda "s" $ Logic.ifElse (Equality.equal (var "s") (string ""))
      (string "//")
      (Strings.concat2 (string "// ") (var "s")))
    (Formatting.lines @@ var "c")

toRustDocComment :: TypedTermDefinition (String -> String)
toRustDocComment = define "toRustDocComment" $
  doc ("Convert a string to Rust doc comments. Empty source lines emit `///`"
    <> " (no trailing space) so blank doc lines don't carry trailing whitespace.") $
  lambda "c" $ Strings.join (string "\n") $ Lists.map
    (lambda "s" $ Logic.ifElse (Equality.equal (var "s") (string ""))
      (string "///")
      (Strings.concat2 (string "/// ") (var "s")))
    (Formatting.lines @@ var "c")

traitConstToExpr :: TypedTermDefinition (R.TraitConst -> Expr)
traitConstToExpr = define "traitConstToExpr" $
  doc "Serialize a trait associated constant" $
  lambda "c" $ lets [
    "name">: project R._TraitConst R._TraitConst_name @@ var "c",
    "typ">: project R._TraitConst R._TraitConst_type @@ var "c",
    "def">: project R._TraitConst R._TraitConst_default @@ var "c",
    "defPart">: Optionals.match (var "def") nothing (lambda "d" $ just $ Serialization.spaceSep @@ list [
      Serialization.cst @@ string "=",
      expressionToExpr @@ var "d"])] $
    Serialization.spaceSep @@ Optionals.givens (list [
      just $ Serialization.cst @@ string "const",
      just $ Serialization.cst @@ (Strings.concat2 (var "name") (string ":")),
      just $ typeToExpr @@ var "typ",
      var "defPart",
      just $ Serialization.cst @@ string ";"])

-- =============================================================================
-- Generics and where clauses
-- =============================================================================

traitDefToExpr :: TypedTermDefinition (R.TraitDef -> Expr)
traitDefToExpr = define "traitDefToExpr" $
  doc "Serialize a trait definition" $
  lambda "t" $ lets [
    "name">: project R._TraitDef R._TraitDef_name @@ var "t",
    "generics">: project R._TraitDef R._TraitDef_generics @@ var "t",
    "whereC">: project R._TraitDef R._TraitDef_whereClause @@ var "t",
    "supers">: project R._TraitDef R._TraitDef_superTraits @@ var "t",
    "items">: project R._TraitDef R._TraitDef_items @@ var "t",
    "isUnsafe">: project R._TraitDef R._TraitDef_unsafe @@ var "t",
    "docC">: project R._TraitDef R._TraitDef_doc @@ var "t",
    "docPart">: Optionals.match (var "docC") (list ([] :: [TypedTerm Expr])) (lambda "d" $ list [Serialization.cst @@ (toRustDocComment @@ var "d")]),
    "unsafeKw">: Logic.ifElse (var "isUnsafe") (just $ Serialization.cst @@ string "unsafe") nothing,
    "genericsExpr">: genericParamsToExpr @@ var "generics",
    "superPart">: Logic.ifElse (Lists.isEmpty $ var "supers") nothing
      (just $ Serialization.spaceSep @@ list [
        Serialization.cst @@ string ":",
        Serialization.cst @@ (Strings.join (string " + ") (Lists.map (lambda "b" $ Serialization.printExpr @@ (typeParamBoundToExpr @@ var "b")) (var "supers")))]),
    "wherePart">: Optionals.match (var "whereC") nothing (lambda "w" $ just $ whereClauseToExpr @@ var "w"),
    "header">: Serialization.spaceSep @@ Optionals.givens (list [
      var "unsafeKw",
      just $ Serialization.cst @@ string "trait",
      just $ Serialization.cst @@ var "name",
      var "genericsExpr",
      var "superPart",
      var "wherePart"]),
    "body">: Serialization.curlyBracesList @@ nothing @@ Serialization.halfBlockStyle @@
      (Lists.map (asTerm traitItemToExpr) (var "items"))] $
    Serialization.newlineSep @@ Lists.concat (list [
      var "docPart",
      list [Serialization.spaceSep @@ list [var "header", var "body"]]])

traitItemToExpr :: TypedTermDefinition (R.TraitItem -> Expr)
traitItemToExpr = define "traitItemToExpr" $
  doc "Serialize a trait item" $
  lambda "item" $
    match R._TraitItem (var "item") Nothing [
      R._TraitItem_method>>: lambda "m" $ traitMethodToExpr @@ var "m",
      R._TraitItem_type>>: lambda "t" $ traitTypeToExpr @@ var "t",
      R._TraitItem_const>>: lambda "c" $ traitConstToExpr @@ var "c"]

traitMethodToExpr :: TypedTermDefinition (R.TraitMethod -> Expr)
traitMethodToExpr = define "traitMethodToExpr" $
  doc "Serialize a trait method" $
  lambda "m" $ lets [
    "name">: project R._TraitMethod R._TraitMethod_name @@ var "m",
    "generics">: project R._TraitMethod R._TraitMethod_generics @@ var "m",
    "params">: project R._TraitMethod R._TraitMethod_params @@ var "m",
    "retType">: project R._TraitMethod R._TraitMethod_returnType @@ var "m",
    "defBody">: project R._TraitMethod R._TraitMethod_defaultBody @@ var "m",
    "genericsExpr">: genericParamsToExpr @@ var "generics",
    "paramsExpr">: Serialization.parenListAdaptive @@ (Lists.map (asTerm methodParamToExpr) (var "params")),
    "retTypeExpr">: Optionals.match (var "retType") nothing (lambda "t" $ just $ Serialization.spaceSep @@ list [
      Serialization.cst @@ string "->",
      typeToExpr @@ var "t"]),
    "header">: Serialization.spaceSep @@ Optionals.givens (list [
      just $ Serialization.cst @@ string "fn",
      just $ Serialization.cst @@ var "name",
      var "genericsExpr",
      just $ var "paramsExpr",
      var "retTypeExpr"])] $
    Optionals.match (var "defBody") (Serialization.spaceSep @@ list [var "header", Serialization.cst @@ string ";"]) (lambda "body" $ Serialization.spaceSep @@ list [var "header", blockToExpr @@ var "body"])

traitTypeToExpr :: TypedTermDefinition (R.TraitType -> Expr)
traitTypeToExpr = define "traitTypeToExpr" $
  doc "Serialize a trait associated type" $
  lambda "t" $ lets [
    "name">: project R._TraitType R._TraitType_name @@ var "t",
    "bounds">: project R._TraitType R._TraitType_bounds @@ var "t",
    "def">: project R._TraitType R._TraitType_default @@ var "t",
    "boundsPart">: Logic.ifElse (Lists.isEmpty $ var "bounds") nothing
      (just $ Serialization.spaceSep @@ list [
        Serialization.cst @@ string ":",
        Serialization.cst @@ (Strings.join (string " + ") (Lists.map (lambda "b" $ Serialization.printExpr @@ (typeParamBoundToExpr @@ var "b")) (var "bounds")))]),
    "defPart">: Optionals.match (var "def") nothing (lambda "d" $ just $ Serialization.spaceSep @@ list [
      Serialization.cst @@ string "=",
      typeToExpr @@ var "d"])] $
    Serialization.spaceSep @@ Optionals.givens (list [
      just $ Serialization.cst @@ string "type",
      just $ Serialization.cst @@ var "name",
      var "boundsPart",
      var "defPart",
      just $ Serialization.cst @@ string ";"])

tupleIndexExprToExpr :: TypedTermDefinition (R.TupleIndexExpr -> Expr)
tupleIndexExprToExpr = define "tupleIndexExprToExpr" $
  doc "Serialize a tuple index expression" $
  lambda "t" $ lets [
    "tuple">: project R._TupleIndexExpr R._TupleIndexExpr_tuple @@ var "t",
    "idx">: project R._TupleIndexExpr R._TupleIndexExpr_index @@ var "t"] $
    Serialization.cst @@ (Strings.concat (list [
      Serialization.printExpr @@ (expressionToExpr @@ var "tuple"),
      string ".",
      Literals.printInt32 $ var "idx"]))

tupleStructPatternToExpr :: TypedTermDefinition (R.TupleStructPattern -> Expr)
tupleStructPatternToExpr = define "tupleStructPatternToExpr" $
  doc "Serialize a tuple struct pattern" $
  lambda "tsp" $ lets [
    "path">: project R._TupleStructPattern R._TupleStructPattern_path @@ var "tsp",
    "elems">: project R._TupleStructPattern R._TupleStructPattern_elements @@ var "tsp"] $
    Serialization.spaceSep @@ list [
      exprPathToExpr @@ var "path",
      Serialization.parenListAdaptive @@ (Lists.map (asTerm patternToExpr) (var "elems"))]

typeAliasToExpr :: TypedTermDefinition (R.TypeAlias -> Expr)
typeAliasToExpr = define "typeAliasToExpr" $
  doc "Serialize a type alias" $
  lambda "ta" $ lets [
    "name">: project R._TypeAlias R._TypeAlias_name @@ var "ta",
    "generics">: project R._TypeAlias R._TypeAlias_generics @@ var "ta",
    "typ">: project R._TypeAlias R._TypeAlias_type @@ var "ta",
    "docC">: project R._TypeAlias R._TypeAlias_doc @@ var "ta",
    "docPart">: Optionals.match (var "docC") (list ([] :: [TypedTerm Expr])) (lambda "d" $ list [Serialization.cst @@ (toRustDocComment @@ var "d")])] $
    Serialization.newlineSep @@ Lists.concat (list [
      var "docPart",
      list [Serialization.spaceSep @@ Optionals.givens (list [
        just $ Serialization.cst @@ string "type",
        just $ Serialization.cst @@ var "name",
        genericParamsToExpr @@ var "generics",
        just $ Serialization.cst @@ string "=",
        just $ typeToExpr @@ var "typ",
        just $ Serialization.cst @@ string ";"])]])

-- =============================================================================
-- Const, static, module definitions
-- =============================================================================

typeAscriptionExprToExpr :: TypedTermDefinition (R.TypeAscriptionExpr -> Expr)
typeAscriptionExprToExpr = define "typeAscriptionExprToExpr" $
  doc "Serialize a type ascription expression" $
  lambda "t" $ lets [
    "expr">: project R._TypeAscriptionExpr R._TypeAscriptionExpr_expr @@ var "t",
    "typ">: project R._TypeAscriptionExpr R._TypeAscriptionExpr_type @@ var "t"] $
    Serialization.spaceSep @@ list [
      expressionToExpr @@ var "expr",
      Serialization.cst @@ string ":",
      typeToExpr @@ var "typ"]

typeParamBoundToExpr :: TypedTermDefinition (R.TypeParamBound -> Expr)
typeParamBoundToExpr = define "typeParamBoundToExpr" $
  doc "Serialize a type parameter bound" $
  lambda "bound" $
    match R._TypeParamBound (var "bound") Nothing [
      R._TypeParamBound_trait>>: lambda "tp" $ typePathToExpr @@ var "tp",
      R._TypeParamBound_lifetime>>: lambda "lt" $
        Serialization.cst @@ (Strings.concat2 (string "'") (project R._Lifetime R._Lifetime_name @@ var "lt"))]

typePathToExpr :: TypedTermDefinition (R.PathType -> Expr)
typePathToExpr = define "typePathToExpr" $
  doc "Serialize a type path" $
  lambda "tp" $ lets [
    "global">: project R._PathType R._PathType_global @@ var "tp",
    "segs">: project R._PathType R._PathType_segments @@ var "tp",
    "prefix">: Logic.ifElse (var "global") (string "::") (string ""),
    "segStrs">: Lists.map (lambda "s" $ Serialization.printExpr @@ (pathSegmentToExpr @@ var "s")) (var "segs")] $
    Serialization.cst @@ (Strings.concat2 (var "prefix") (Strings.join (string "::") (var "segStrs")))

typeToExpr :: TypedTermDefinition (R.Type -> Expr)
typeToExpr = define "typeToExpr" $
  doc "Serialize a Rust type" $
  lambda "typ" $
    match R._Type (var "typ") Nothing [
      R._Type_path>>: lambda "tp" $ typePathToExpr @@ var "tp",
      R._Type_reference>>: lambda "rt" $ referenceTypeToExpr @@ var "rt",
      R._Type_slice>>: lambda "t" $ Serialization.bracketList @@ Serialization.inlineStyle @@ list [typeToExpr @@ var "t"],
      R._Type_array>>: lambda "at" $ lets [
        "elem">: project R._ArrayType R._ArrayType_element @@ var "at",
        "len">: project R._ArrayType R._ArrayType_length @@ var "at"] $
        Serialization.cst @@ (Strings.concat (list [
          string "[",
          Serialization.printExpr @@ (typeToExpr @@ var "elem"),
          string "; ",
          Serialization.printExpr @@ (expressionToExpr @@ var "len"),
          string "]"])),
      R._Type_tuple>>: lambda "ts" $ Serialization.parenListAdaptive @@ (Lists.map (asTerm typeToExpr) (var "ts")),
      R._Type_fnPointer>>: lambda "fp" $ lets [
        "params">: project R._FnPointerType R._FnPointerType_params @@ var "fp",
        "ret">: project R._FnPointerType R._FnPointerType_returnType @@ var "fp"] $
        Serialization.spaceSep @@ list [
          Serialization.cst @@ string "fn",
          Serialization.parenListAdaptive @@ (Lists.map (asTerm typeToExpr) (var "params")),
          Serialization.cst @@ string "->",
          typeToExpr @@ var "ret"],
      R._Type_implTrait>>: lambda "bounds" $
        Serialization.spaceSep @@ list [
          Serialization.cst @@ string "impl",
          Serialization.cst @@ (Strings.join (string " + ") (Lists.map (lambda "b" $ Serialization.printExpr @@ (typeParamBoundToExpr @@ var "b")) (var "bounds")))],
      R._Type_dynTrait>>: lambda "bounds" $
        Serialization.spaceSep @@ list [
          Serialization.cst @@ string "dyn",
          Serialization.cst @@ (Strings.join (string " + ") (Lists.map (lambda "b" $ Serialization.printExpr @@ (typeParamBoundToExpr @@ var "b")) (var "bounds")))],
      R._Type_inferred>>: constant $ Serialization.cst @@ string "_",
      R._Type_unit>>: constant $ Serialization.cst @@ string "()",
      R._Type_never>>: constant $ Serialization.cst @@ string "!",
      R._Type_rawPointer>>: lambda "rp" $ lets [
        "mut">: project R._RawPointerType R._RawPointerType_mutable @@ var "rp",
        "t">: project R._RawPointerType R._RawPointerType_type @@ var "rp",
        "kw">: Logic.ifElse (var "mut") (string "*mut") (string "*const")] $
        Serialization.spaceSep @@ list [
          Serialization.cst @@ var "kw",
          typeToExpr @@ var "t"],
      R._Type_macro>>: lambda "m" $ macroInvocationToExpr @@ var "m"]

unaryExprToExpr :: TypedTermDefinition (R.UnaryExpr -> Expr)
unaryExprToExpr = define "unaryExprToExpr" $
  doc "Serialize a unary expression" $
  lambda "u" $ lets [
    "op">: project R._UnaryExpr R._UnaryExpr_op @@ var "u",
    "operand">: project R._UnaryExpr R._UnaryExpr_operand @@ var "u",
    "opStr">: match R._UnaryOp (var "op") Nothing [
      R._UnaryOp_neg>>: constant $ string "-",
      R._UnaryOp_not>>: constant $ string "!"]] $
    Serialization.cst @@ (Strings.concat2 (var "opStr") (Serialization.printExpr @@ (expressionToExpr @@ var "operand")))

useDeclarationToExpr :: TypedTermDefinition (R.UseDeclaration -> Expr)
useDeclarationToExpr = define "useDeclarationToExpr" $
  doc "Serialize a use declaration" $
  lambda "use" $ lets [
    "pub">: project R._UseDeclaration R._UseDeclaration_public @@ var "use",
    "tree">: project R._UseDeclaration R._UseDeclaration_tree @@ var "use",
    "pubKw">: Logic.ifElse (var "pub") (just $ Serialization.cst @@ string "pub") nothing] $
    Serialization.spaceSep @@ Optionals.givens (list [
      var "pubKw",
      just $ Serialization.cst @@ string "use",
      just $ useTreeToExpr @@ var "tree",
      just $ Serialization.cst @@ string ";"])

useTreeToExpr :: TypedTermDefinition (R.UseTree -> Expr)
useTreeToExpr = define "useTreeToExpr" $
  doc "Serialize a use tree" $
  lambda "tree" $
    match R._UseTree (var "tree") Nothing [
      R._UseTree_path>>: lambda "p" $
        Serialization.cst @@ (Strings.join (string "::") (project R._UsePath R._UsePath_segments @@ var "p")),
      R._UseTree_rename>>: lambda "r" $ lets [
        "path">: project R._UseRename R._UseRename_path @@ var "r",
        "alias">: project R._UseRename R._UseRename_alias @@ var "r"] $
        Serialization.spaceSep @@ list [
          Serialization.cst @@ (Strings.join (string "::") (var "path")),
          Serialization.cst @@ string "as",
          Serialization.cst @@ var "alias"],
      R._UseTree_glob>>: lambda "segs" $
        Serialization.cst @@ (Strings.concat2 (Strings.join (string "::") (var "segs")) (string "::*")),
      R._UseTree_group>>: lambda "g" $ lets [
        "prefix">: project R._UseGroup R._UseGroup_prefix @@ var "g",
        "trees">: project R._UseGroup R._UseGroup_trees @@ var "g",
        "prefixStr">: Logic.ifElse (Lists.isEmpty $ var "prefix")
          (string "")
          (Strings.concat2 (Strings.join (string "::") (var "prefix")) (string "::"))] $
        Serialization.cst @@ (Strings.concat (list [
          var "prefixStr",
          string "{",
          Strings.join (string ", ") (Lists.map (lambda "t" $ Serialization.printExpr @@ (useTreeToExpr @@ var "t")) (var "trees")),
          string "}"]))]

-- =============================================================================
-- Struct definitions
-- =============================================================================

visibilityToExpr :: TypedTermDefinition (R.Visibility -> Maybe Expr)
visibilityToExpr = define "visibilityToExpr" $
  doc "Serialize visibility to an optional expression" $
  lambda "vis" $
    match R._Visibility (var "vis") Nothing [
      R._Visibility_public>>: constant $ just $ Serialization.cst @@ string "pub",
      R._Visibility_crate>>: constant $ just $ Serialization.cst @@ string "pub(crate)",
      R._Visibility_restricted>>: lambda "path" $
        just $ Serialization.cst @@ (Strings.concat (list [
          string "pub(in ",
          Strings.join (string "::") (var "path"),
          string ")"])),
      R._Visibility_private>>: constant nothing]

whereClauseToExpr :: TypedTermDefinition (R.WhereClause -> Expr)
whereClauseToExpr = define "whereClauseToExpr" $
  doc "Serialize a where clause" $
  lambda "wc" $ lets [
    "preds">: project R._WhereClause R._WhereClause_predicates @@ var "wc",
    "predExprs">: Lists.map (lambda "p" $ lets [
      "typ">: project R._WherePredicate R._WherePredicate_type @@ var "p",
      "bounds">: project R._WherePredicate R._WherePredicate_bounds @@ var "p"] $
      Serialization.spaceSep @@ list [
        typeToExpr @@ var "typ",
        Serialization.cst @@ string ":",
        Serialization.cst @@ (Strings.join (string " + ") (Lists.map (lambda "b" $ Serialization.printExpr @@ (typeParamBoundToExpr @@ var "b")) (var "bounds")))]) (var "preds")] $
    Serialization.spaceSep @@ list [
      Serialization.cst @@ string "where",
      Serialization.commaSep @@ Serialization.inlineStyle @@ var "predExprs"]

-- =============================================================================
-- Types
-- =============================================================================

whileExprToExpr :: TypedTermDefinition (R.WhileExpr -> Expr)
whileExprToExpr = define "whileExprToExpr" $
  doc "Serialize a while expression" $
  lambda "w" $ lets [
    "label">: project R._WhileExpr R._WhileExpr_label @@ var "w",
    "cond">: project R._WhileExpr R._WhileExpr_condition @@ var "w",
    "body">: project R._WhileExpr R._WhileExpr_body @@ var "w",
    "labelPart">: Optionals.match (var "label") nothing (lambda "lbl" $ just $ Serialization.cst @@ (Strings.concat2 (string "'") (Strings.concat2 (var "lbl") (string ":")))),
    "condExpr">: match R._IfCondition (var "cond") Nothing [
      R._IfCondition_bool>>: lambda "e" $ expressionToExpr @@ var "e",
      R._IfCondition_let>>: lambda "lc" $ lets [
        "pat">: project R._LetCondition R._LetCondition_pattern @@ var "lc",
        "expr">: project R._LetCondition R._LetCondition_expr @@ var "lc"] $
        Serialization.spaceSep @@ list [
          Serialization.cst @@ string "let",
          patternToExpr @@ var "pat",
          Serialization.cst @@ string "=",
          expressionToExpr @@ var "expr"]]] $
    Serialization.spaceSep @@ Optionals.givens (list [
      var "labelPart",
      just $ Serialization.cst @@ string "while",
      just $ var "condExpr",
      just $ blockToExpr @@ var "body"])
