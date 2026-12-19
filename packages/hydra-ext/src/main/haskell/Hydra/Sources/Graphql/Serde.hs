{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Graphql.Serde where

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
import qualified Hydra.Ext.Graphql.Syntax as G
import qualified Hydra.Sources.Graphql.Syntax as GraphqlSyntax


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.ext.graphql.serde"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [
              ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.optionals",
              ModuleName "hydra.core.serialization", ModuleName "hydra.ext.graphql.syntax"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Serialization functions for converting GraphQL AST to abstract expressions")}
  where
    definitions = [
      toDefinition definitionToExpr,
      toDefinition descriptionToExpr,
      toDefinition documentToExpr,
      toDefinition enumTypeDefinitionToExpr,
      toDefinition enumValueDefinitionToExpr,
      toDefinition enumValueToExpr,
      toDefinition fieldDefinitionToExpr,
      toDefinition listTypeToExpr,
      toDefinition nameToExpr,
      toDefinition namedTypeToExpr,
      toDefinition nonNullTypeToExpr,
      toDefinition objectTypeDefinitionToExpr,
      toDefinition typeDefinitionToExpr,
      toDefinition typeSystemDefinitionOrExtensionToExpr,
      toDefinition typeSystemDefinitionToExpr,
      toDefinition typeToExpr,
      toDefinition withDescription]


definitionToExpr :: TypedTermDefinition (G.Definition -> Expr)
definitionToExpr = define "definitionToExpr" $
  doc "Convert a GraphQL definition to an expression" $
  lambda "def" $
    match G._Definition (var "def") Nothing [
      G._Definition_executable>>: constant $
        Serialization.cst @@ string "Unsupported: executable definition",
      G._Definition_typeSystem>>: lambda "de" $
        typeSystemDefinitionOrExtensionToExpr @@ var "de"]

descriptionToExpr :: TypedTermDefinition (G.Description -> Expr)
descriptionToExpr = define "descriptionToExpr" $
  doc "Convert a GraphQL description to a triple-quoted comment" $
  lambda "desc" $ lets [
    "delim">: Serialization.cst @@ string "\"\"\"",
    "text">: unwrap G._StringValue @@ (unwrap G._Description @@ var "desc")] $
    Serialization.newlineSep @@ list [var "delim", Serialization.cst @@ var "text", var "delim"]

documentToExpr :: TypedTermDefinition (G.Document -> Expr)
documentToExpr = define "documentToExpr" $
  doc "Convert a GraphQL document to an expression" $
  lambda "d" $ Serialization.doubleNewlineSep @@
    (Lists.map (asTerm definitionToExpr) (unwrap G._Document @@ var "d"))

enumTypeDefinitionToExpr :: TypedTermDefinition (G.EnumTypeDefinition -> Expr)
enumTypeDefinitionToExpr = define "enumTypeDefinitionToExpr" $
  doc "Convert a GraphQL enum type definition to an expression" $
  lambda "def" $ lets [
    "desc">: project G._EnumTypeDefinition G._EnumTypeDefinition_Description @@ var "def",
    "name">: project G._EnumTypeDefinition G._EnumTypeDefinition_Name @@ var "def",
    "values">: project G._EnumTypeDefinition G._EnumTypeDefinition_EnumValuesDefinition @@ var "def",
    "valuesExpr">: Optionals.match (var "values") (list ([] :: [TypedTerm Expr])) (lambda "vs" $ Lists.map (asTerm enumValueDefinitionToExpr) (unwrap G._EnumValuesDefinition @@ var "vs"))] $
    withDescription @@ var "desc" @@
      (Serialization.spaceSep @@ list [
        Serialization.cst @@ string "enum",
        nameToExpr @@ var "name",
        Serialization.curlyBracesList @@ nothing @@ Serialization.fullBlockStyle @@ var "valuesExpr"])

enumValueDefinitionToExpr :: TypedTermDefinition (G.EnumValueDefinition -> Expr)
enumValueDefinitionToExpr = define "enumValueDefinitionToExpr" $
  doc "Convert a GraphQL enum value definition to an expression" $
  lambda "def" $ lets [
    "desc">: project G._EnumValueDefinition G._EnumValueDefinition_Description @@ var "def",
    "ev">: project G._EnumValueDefinition G._EnumValueDefinition_EnumValue @@ var "def"] $
    withDescription @@ var "desc" @@ (enumValueToExpr @@ var "ev")

enumValueToExpr :: TypedTermDefinition (G.EnumValue -> Expr)
enumValueToExpr = define "enumValueToExpr" $
  doc "Convert a GraphQL enum value to an expression" $
  lambda "ev" $ nameToExpr @@ (unwrap G._EnumValue @@ var "ev")

fieldDefinitionToExpr :: TypedTermDefinition (G.FieldDefinition -> Expr)
fieldDefinitionToExpr = define "fieldDefinitionToExpr" $
  doc "Convert a GraphQL field definition to an expression" $
  lambda "def" $ lets [
    "desc">: project G._FieldDefinition G._FieldDefinition_Description @@ var "def",
    "name">: project G._FieldDefinition G._FieldDefinition_Name @@ var "def",
    "typ">: project G._FieldDefinition G._FieldDefinition_Type @@ var "def",
    "namePart">: Serialization.noSep @@ list [nameToExpr @@ var "name", Serialization.cst @@ string ":"],
    "typePart">: typeToExpr @@ var "typ"] $
    withDescription @@ var "desc" @@
      (Serialization.spaceSep @@ list [var "namePart", var "typePart"])

listTypeToExpr :: TypedTermDefinition (G.ListType -> Expr)
listTypeToExpr = define "listTypeToExpr" $
  doc "Convert a GraphQL list type to an expression" $
  lambda "lt" $ Serialization.noSep @@ list [
    Serialization.cst @@ string "[",
    typeToExpr @@ (unwrap G._ListType @@ var "lt"),
    Serialization.cst @@ string "]"]

nameToExpr :: TypedTermDefinition (G.Name -> Expr)
nameToExpr = define "nameToExpr" $
  doc "Convert a GraphQL name to an expression" $
  lambda "n" $ Serialization.cst @@ (unwrap G._Name @@ var "n")

namedTypeToExpr :: TypedTermDefinition (G.NamedType -> Expr)
namedTypeToExpr = define "namedTypeToExpr" $
  doc "Convert a GraphQL named type to an expression" $
  lambda "nt" $ nameToExpr @@ (unwrap G._NamedType @@ var "nt")

nonNullTypeToExpr :: TypedTermDefinition (G.NonNullType -> Expr)
nonNullTypeToExpr = define "nonNullTypeToExpr" $
  doc "Convert a GraphQL non-null type to an expression" $
  lambda "nnt" $ lets [
    "typeExpr">: match G._NonNullType (var "nnt") Nothing [
      G._NonNullType_named>>: lambda "nt" $ namedTypeToExpr @@ var "nt",
      G._NonNullType_list>>: lambda "lt" $ listTypeToExpr @@ var "lt"]] $
    Serialization.noSep @@ list [var "typeExpr", Serialization.cst @@ string "!"]

objectTypeDefinitionToExpr :: TypedTermDefinition (G.ObjectTypeDefinition -> Expr)
objectTypeDefinitionToExpr = define "objectTypeDefinitionToExpr" $
  doc "Convert a GraphQL object type definition to an expression" $
  lambda "def" $ lets [
    "desc">: project G._ObjectTypeDefinition G._ObjectTypeDefinition_Description @@ var "def",
    "name">: project G._ObjectTypeDefinition G._ObjectTypeDefinition_Name @@ var "def",
    "fields">: project G._ObjectTypeDefinition G._ObjectTypeDefinition_FieldsDefinition @@ var "def",
    "fieldsExpr">: Optionals.match (var "fields") (list ([] :: [TypedTerm Expr])) (lambda "fs" $ Lists.map (asTerm fieldDefinitionToExpr) (unwrap G._FieldsDefinition @@ var "fs"))] $
    withDescription @@ var "desc" @@
      (Serialization.spaceSep @@ list [
        Serialization.cst @@ string "type",
        nameToExpr @@ var "name",
        Serialization.curlyBracesList @@ nothing @@ Serialization.fullBlockStyle @@ var "fieldsExpr"])

typeDefinitionToExpr :: TypedTermDefinition (G.TypeDefinition -> Expr)
typeDefinitionToExpr = define "typeDefinitionToExpr" $
  doc "Convert a GraphQL type definition to an expression" $
  lambda "def" $
    match G._TypeDefinition (var "def") Nothing [
      G._TypeDefinition_scalar>>: constant $
        Serialization.cst @@ string "Unsupported: scalar type definition",
      G._TypeDefinition_object>>: lambda "od" $ objectTypeDefinitionToExpr @@ var "od",
      G._TypeDefinition_interface>>: constant $
        Serialization.cst @@ string "Unsupported: interface type definition",
      G._TypeDefinition_union>>: constant $
        Serialization.cst @@ string "Unsupported: union type definition",
      G._TypeDefinition_enum>>: lambda "ed" $ enumTypeDefinitionToExpr @@ var "ed",
      G._TypeDefinition_inputObject>>: constant $
        Serialization.cst @@ string "Unsupported: input object type definition"]

typeSystemDefinitionOrExtensionToExpr :: TypedTermDefinition (G.TypeSystemDefinitionOrExtension -> Expr)
typeSystemDefinitionOrExtensionToExpr = define "typeSystemDefinitionOrExtensionToExpr" $
  doc "Convert a GraphQL type system definition or extension to an expression" $
  lambda "de" $
    match G._TypeSystemDefinitionOrExtension (var "de") Nothing [
      G._TypeSystemDefinitionOrExtension_definition>>: lambda "d" $
        typeSystemDefinitionToExpr @@ var "d",
      G._TypeSystemDefinitionOrExtension_extension>>: constant $
        Serialization.cst @@ string "Unsupported: type system extension"]

typeSystemDefinitionToExpr :: TypedTermDefinition (G.TypeSystemDefinition -> Expr)
typeSystemDefinitionToExpr = define "typeSystemDefinitionToExpr" $
  doc "Convert a GraphQL type system definition to an expression" $
  lambda "def" $
    match G._TypeSystemDefinition (var "def") Nothing [
      G._TypeSystemDefinition_schema>>: constant $
        Serialization.cst @@ string "Unsupported: schema definition",
      G._TypeSystemDefinition_type>>: lambda "dt" $ typeDefinitionToExpr @@ var "dt",
      G._TypeSystemDefinition_directive>>: constant $
        Serialization.cst @@ string "Unsupported: directive definition"]

typeToExpr :: TypedTermDefinition (G.Type -> Expr)
typeToExpr = define "typeToExpr" $
  doc "Convert a GraphQL type to an expression" $
  lambda "typ" $
    match G._Type (var "typ") Nothing [
      G._Type_named>>: lambda "nt" $ namedTypeToExpr @@ var "nt",
      G._Type_list>>: lambda "lt" $ listTypeToExpr @@ var "lt",
      G._Type_nonNull>>: lambda "nnt" $ nonNullTypeToExpr @@ var "nnt"]

withDescription :: TypedTermDefinition (Maybe G.Description -> Expr -> Expr)
withDescription = define "withDescription" $
  doc "Prepend an optional description to an expression" $
  lambda "mdesc" $ lambda "expr" $
    Serialization.newlineSep @@ (Optionals.givens $ list [
      Optionals.map (asTerm descriptionToExpr) (var "mdesc"),
      Optionals.given (var "expr")])
