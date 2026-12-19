{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Pegasus.Serde where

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
import qualified Hydra.Ext.Pegasus.Pdl as PDL
import qualified Hydra.Sources.Pegasus.Pdl as PdlSyntax


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.ext.pegasus.serde"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [
              ModuleName "hydra.core.formatting", ModuleName "hydra.core.lib.lists",
              ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.optionals",
              ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.serialization",
              ModuleName "hydra.ext.pegasus.pdl"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Serialization functions for converting Pegasus PDL AST to abstract expressions")}
  where
    definitions = [
      toDefinition annotationsToExpr,
      toDefinition enumFieldToExpr,
      toDefinition importToExpr,
      toDefinition namedSchemaToExpr,
      toDefinition primitiveTypeToExpr,
      toDefinition qualifiedNameToExpr,
      toDefinition recordFieldToExpr,
      toDefinition schemaFileToExpr,
      toDefinition schemaToExpr,
      toDefinition unionMemberToExpr,
      toDefinition withAnnotations]


annotationsToExpr :: TypedTermDefinition (PDL.Annotations -> Maybe Expr)
annotationsToExpr = define "annotationsToExpr" $
  doc "Convert PDL annotations to an optional expression (doc comment)" $
  lambda "anns" $ lets [
    "d">: project PDL._Annotations PDL._Annotations_doc @@ var "anns"] $
    Optionals.map (lambda "s" $ Serialization.cst @@ (Formatting.javaStyleComment @@ var "s")) (var "d")

enumFieldToExpr :: TypedTermDefinition (PDL.EnumField -> Expr)
enumFieldToExpr = define "enumFieldToExpr" $
  doc "Convert a PDL enum field to an expression" $
  lambda "ef" $ lets [
    "name">: unwrap PDL._EnumFieldName @@ (project PDL._EnumField PDL._EnumField_name @@ var "ef"),
    "anns">: project PDL._EnumField PDL._EnumField_annotations @@ var "ef"] $
    withAnnotations @@ var "anns" @@ (Serialization.cst @@ var "name")

importToExpr :: TypedTermDefinition (PDL.QualifiedName -> Expr)
importToExpr = define "importToExpr" $
  doc "Convert a qualified name to an import expression" $
  lambda "qn" $ Serialization.spaceSep @@ list [
    Serialization.cst @@ string "import",
    qualifiedNameToExpr @@ var "qn"]

namedSchemaToExpr :: TypedTermDefinition (PDL.NamedSchema -> Expr)
namedSchemaToExpr = define "namedSchemaToExpr" $
  doc "Convert a named schema to an expression" $
  lambda "ns" $ lets [
    "qn">: project PDL._NamedSchema PDL._NamedSchema_qualifiedName @@ var "ns",
    "t">: project PDL._NamedSchema PDL._NamedSchema_type @@ var "ns",
    "anns">: project PDL._NamedSchema PDL._NamedSchema_annotations @@ var "ns"] $
    withAnnotations @@ var "anns" @@
      (match PDL._NamedSchemaType (var "t") Nothing [
        PDL._NamedSchemaType_record>>: lambda "rs" $ lets [
          "fields">: project PDL._RecordSchema PDL._RecordSchema_fields @@ var "rs"] $
          Serialization.spaceSep @@ list [
            Serialization.cst @@ string "record",
            qualifiedNameToExpr @@ var "qn",
            Serialization.curlyBracesList @@ nothing @@ Serialization.fullBlockStyle @@
              (Lists.map (asTerm recordFieldToExpr) (var "fields"))],
        PDL._NamedSchemaType_enum>>: lambda "es" $ lets [
          "fields">: project PDL._EnumSchema PDL._EnumSchema_fields @@ var "es"] $
          Serialization.spaceSep @@ list [
            Serialization.cst @@ string "enum",
            qualifiedNameToExpr @@ var "qn",
            Serialization.curlyBracesList @@ nothing @@ Serialization.fullBlockStyle @@
              (Lists.map (asTerm enumFieldToExpr) (var "fields"))],
        PDL._NamedSchemaType_typeref>>: lambda "schema" $
          Serialization.spaceSep @@ list [
            Serialization.cst @@ string "typeref",
            qualifiedNameToExpr @@ var "qn",
            Serialization.cst @@ string "=",
            schemaToExpr @@ var "schema"]])

primitiveTypeToExpr :: TypedTermDefinition (PDL.PrimitiveType -> Expr)
primitiveTypeToExpr = define "primitiveTypeToExpr" $
  doc "Convert a primitive type to an expression" $
  lambda "pt" $ Serialization.cst @@
    (match PDL._PrimitiveType (var "pt") Nothing [
      PDL._PrimitiveType_boolean>>: constant $ string "boolean",
      PDL._PrimitiveType_bytes>>: constant $ string "bytes",
      PDL._PrimitiveType_double>>: constant $ string "double",
      PDL._PrimitiveType_float>>: constant $ string "float",
      PDL._PrimitiveType_int>>: constant $ string "int",
      PDL._PrimitiveType_long>>: constant $ string "long",
      PDL._PrimitiveType_string>>: constant $ string "string"])

qualifiedNameToExpr :: TypedTermDefinition (PDL.QualifiedName -> Expr)
qualifiedNameToExpr = define "qualifiedNameToExpr" $
  doc "Convert a qualified name to an expression" $
  lambda "qn" $ lets [
    "name">: unwrap PDL._Name @@ (project PDL._QualifiedName PDL._QualifiedName_name @@ var "qn"),
    "ns">: project PDL._QualifiedName PDL._QualifiedName_namespace @@ var "qn",
    "parts">: Optionals.givens $ list [
      Optionals.map (lambda "n" $ unwrap PDL._Namespace @@ var "n") (var "ns"),
      Optionals.given (var "name")]] $
    Serialization.cst @@ (Strings.join (string ".") (var "parts"))

recordFieldToExpr :: TypedTermDefinition (PDL.RecordField -> Expr)
recordFieldToExpr = define "recordFieldToExpr" $
  doc "Convert a record field to an expression" $
  lambda "rf" $ lets [
    "name">: unwrap PDL._FieldName @@ (project PDL._RecordField PDL._RecordField_name @@ var "rf"),
    "schema">: project PDL._RecordField PDL._RecordField_value @@ var "rf",
    "optional">: project PDL._RecordField PDL._RecordField_optional @@ var "rf",
    "anns">: project PDL._RecordField PDL._RecordField_annotations @@ var "rf"] $
    withAnnotations @@ var "anns" @@
      (Serialization.spaceSep @@ (Optionals.givens $ list [
        Optionals.given (Serialization.cst @@ (Strings.concat2 (var "name") (string ":"))),
        Logic.ifElse (var "optional")
          (Optionals.given (Serialization.cst @@ string "optional"))
          nothing,
        Optionals.given (schemaToExpr @@ var "schema")]))

schemaFileToExpr :: TypedTermDefinition (PDL.SchemaFile -> Expr)
schemaFileToExpr = define "schemaFileToExpr" $
  doc "Convert a schema file to an expression" $
  lambda "sf" $ lets [
    "ns">: unwrap PDL._Namespace @@ (project PDL._SchemaFile PDL._SchemaFile_namespace @@ var "sf"),
    "pkg">: project PDL._SchemaFile PDL._SchemaFile_package @@ var "sf",
    "imports">: project PDL._SchemaFile PDL._SchemaFile_imports @@ var "sf",
    "schemas">: project PDL._SchemaFile PDL._SchemaFile_schemas @@ var "sf",
    "namespaceSec">: Optionals.given (Serialization.spaceSep @@ list [
      Serialization.cst @@ string "namespace",
      Serialization.cst @@ var "ns"]),
    "packageSec">: Optionals.map
      (lambda "p" $ Serialization.spaceSep @@ list [
        Serialization.cst @@ string "package",
        Serialization.cst @@ (unwrap PDL._Package @@ var "p")])
      (var "pkg"),
    "importsSec">: Logic.ifElse (Lists.isEmpty (var "imports"))
      nothing
      (Optionals.given (Serialization.newlineSep @@ (Lists.map (asTerm importToExpr) (var "imports")))),
    "schemaSecs">: Lists.map (lambda "s" $ Optionals.given (namedSchemaToExpr @@ var "s")) (var "schemas")] $
    Serialization.doubleNewlineSep @@ (Optionals.givens $
      Lists.concat $ list [
        list [var "namespaceSec", var "packageSec", var "importsSec"],
        var "schemaSecs"])

schemaToExpr :: TypedTermDefinition (PDL.Schema -> Expr)
schemaToExpr = define "schemaToExpr" $
  doc "Convert a schema to an expression" $
  lambda "schema" $
    match PDL._Schema (var "schema") Nothing [
      PDL._Schema_array>>: lambda "s" $ Serialization.noSep @@ list [
        Serialization.cst @@ string "array",
        Serialization.bracketList @@ Serialization.inlineStyle @@ list [schemaToExpr @@ var "s"]],
      PDL._Schema_map>>: lambda "s" $ Serialization.noSep @@ list [
        Serialization.cst @@ string "map",
        Serialization.bracketList @@ Serialization.inlineStyle @@ list [
          Serialization.cst @@ string "string",
          schemaToExpr @@ var "s"]],
      PDL._Schema_named>>: lambda "qn" $ qualifiedNameToExpr @@ var "qn",
      PDL._Schema_null>>: constant $ Serialization.cst @@ string "null",
      PDL._Schema_primitive>>: lambda "pt" $ primitiveTypeToExpr @@ var "pt",
      PDL._Schema_union>>: lambda "us" $
        Serialization.noSep @@ list [
          Serialization.cst @@ string "union",
          Serialization.bracketList @@ Serialization.fullBlockStyle @@
            (Lists.map (asTerm unionMemberToExpr) (unwrap PDL._UnionSchema @@ var "us"))]]

unionMemberToExpr :: TypedTermDefinition (PDL.UnionMember -> Expr)
unionMemberToExpr = define "unionMemberToExpr" $
  doc "Convert a union member to an expression" $
  lambda "um" $ lets [
    "alias">: project PDL._UnionMember PDL._UnionMember_alias @@ var "um",
    "schema">: project PDL._UnionMember PDL._UnionMember_value @@ var "um",
    "anns">: project PDL._UnionMember PDL._UnionMember_annotations @@ var "um"] $
    withAnnotations @@ var "anns" @@
      (Serialization.spaceSep @@ (Optionals.givens $ list [
        Optionals.map (lambda "fn" $
          Serialization.cst @@ (Strings.concat2 (unwrap PDL._FieldName @@ var "fn") (string ":")))
          (var "alias"),
        Optionals.given (schemaToExpr @@ var "schema")]))

withAnnotations :: TypedTermDefinition (PDL.Annotations -> Expr -> Expr)
withAnnotations = define "withAnnotations" $
  doc "Prepend annotations (doc comment) to an expression" $
  lambda "anns" $ lambda "expr" $
    Serialization.newlineSep @@ (Optionals.givens $ list [
      annotationsToExpr @@ var "anns",
      Optionals.given (var "expr")])
