{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Graphql.Coder where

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
import qualified Hydra.Sources.Kernel.Terms.Rewriting      as Rewriting
import qualified Hydra.Sources.Kernel.Terms.Strip          as Strip
import qualified Hydra.Sources.Kernel.Terms.Predicates    as Predicates
import qualified Hydra.Sources.Kernel.Terms.Environment   as Environment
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
import qualified Hydra.Ext.Graphql.Syntax as G
import qualified Hydra.Sources.Graphql.Syntax as GraphqlSyntax
import qualified Hydra.Sources.Graphql.Language as GraphqlLanguage
import qualified Hydra.Sources.Graphql.Serde as GraphqlSerde
import qualified Hydra.Core.Dsl.Errors as Error


ns :: ModuleName
ns = ModuleName "hydra.ext.graphql.coder"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [
              ModuleName "hydra.core.annotations", ModuleName "hydra.core.environment",
              ModuleName "hydra.core.errors", ModuleName "hydra.core.file", ModuleName "hydra.core.formatting",
              ModuleName "hydra.core.lib.eithers", ModuleName "hydra.core.lib.equality",
              ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps",
              ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.pairs",
              ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.model",
              ModuleName "hydra.core.names", ModuleName "hydra.core.packaging", ModuleName "hydra.core.predicates",
              ModuleName "hydra.core.print.model", ModuleName "hydra.core.rewriting",
              ModuleName "hydra.core.serialization", ModuleName "hydra.core.strip", ModuleName "hydra.core.util",
              ModuleName "hydra.ext.graphql.language", ModuleName "hydra.ext.graphql.serde",
              ModuleName "hydra.ext.graphql.syntax"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "GraphQL code generator: converts Hydra modules to GraphQL schema definitions")}
  where
    definitions = [
      toDefinition checkMapKeyRepresentable,
      toDefinition descriptionFromType,
      toDefinition encodeEnumFieldName,
      toDefinition encodeEnumFieldType,
      toDefinition encodeFieldName,
      toDefinition encodeFieldType,
      toDefinition encodeLiteralType,
      toDefinition encodeNamedType,
      toDefinition encodeType,
      toDefinition encodeTypeDefinition,
      toDefinition encodeTypeName,
      toDefinition encodeUnionFieldType,
      toDefinition moduleToGraphql,
      toDefinition sanitize]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

-- | Check whether a map key type is representable in GraphQL. GraphQL has no anonymous/inline
-- object type, so a Map(K, V) can only preserve K if K is a literal scalar (encodable as a
-- GraphQL scalar reference); any other key type (record, union, pair, either, map, etc.) would
-- require synthesizing a named {key, value} object type, which this coder does not yet do (#744).
-- Stopgap: fail explicitly rather than silently drop the key type from the schema.
checkMapKeyRepresentable :: TypedTermDefinition (Type -> Either Error ())
checkMapKeyRepresentable = define "checkMapKeyRepresentable" $
  doc ("Check whether a map key type is representable in GraphQL as of this coder. Only literal "
    <> "scalar key types are supported; any other key type fails explicitly rather than being "
    <> "silently dropped from the generated schema (#744).") $
  lambda "kt" $
    match _Type (Strip.deannotateType @@ var "kt")
      (Just $ left (Error.errorOther $ Error.otherError $ Strings.concat2
        (string "Map key types other than literals are not yet supported for GraphQL encoding (dropping the key type would silently corrupt the schema); found: ")
        (PrintCore.type_ @@ var "kt"))) [
      _Type_literal>>: constant $ right unit]

-- | Get the description from a type as a GraphQL Description
descriptionFromType :: TypedTermDefinition (InferenceContext -> Graph -> Type -> Either Error (Maybe G.Description))
descriptionFromType = define "descriptionFromType" $
  doc "Get the description from a type as a GraphQL Description" $
  "cx" ~> "g" ~> lambda "typ" $
    Eithers.map
      (lambda "mval" $ Optionals.map
        (lambda "s" $ wrap G._Description (wrap G._StringValue (var "s")))
        (var "mval"))
      (Annotations.getTypeDescription @@ var "cx" @@ var "g" @@ var "typ")

-- | Encode a field name to a GraphQL EnumValue
encodeEnumFieldName :: TypedTermDefinition (Name -> G.EnumValue)
encodeEnumFieldName = define "encodeEnumFieldName" $
  doc "Encode a field name to a GraphQL EnumValue" $
  lambda "name" $ wrap G._EnumValue (wrap G._Name (sanitize @@ (Core.unName $ var "name")))

-- | Encode an enum field type to a GraphQL EnumValueDefinition
encodeEnumFieldType :: TypedTermDefinition (InferenceContext -> Graph -> FieldType -> Either Error G.EnumValueDefinition)
encodeEnumFieldType = define "encodeEnumFieldType" $
  doc "Encode an enum field type to a GraphQL EnumValueDefinition" $
  "cx" ~> "g" ~> lambda "ft" $
    "desc" <<~ (descriptionFromType @@ var "cx" @@ var "g" @@ (Core.fieldTypeType $ var "ft")) $
    right (record G._EnumValueDefinition [
      G._EnumValueDefinition_Description>>: var "desc",
      G._EnumValueDefinition_EnumValue>>: (encodeEnumFieldName @@ (Core.fieldTypeName $ var "ft")),
      G._EnumValueDefinition_Directives>>: nothing])

-- | Encode a field name to a GraphQL Name
encodeFieldName :: TypedTermDefinition (Name -> G.Name)
encodeFieldName = define "encodeFieldName" $
  doc "Encode a field name to a GraphQL Name" $
  lambda "name" $ wrap G._Name (sanitize @@ (Core.unName $ var "name"))

-- | Encode a field type to a GraphQL FieldDefinition
encodeFieldType :: TypedTermDefinition (InferenceContext -> Graph -> M.Map ModuleName String -> FieldType -> Either Error G.FieldDefinition)
encodeFieldType = define "encodeFieldType" $
  doc "Encode a field type to a GraphQL FieldDefinition" $
  "cx" ~> "g" ~> lambda "prefixes" $ lambda "ft" $
    "gtype" <<~ (encodeType @@ var "cx" @@ var "g" @@ var "prefixes" @@ (Core.fieldTypeType $ var "ft")) $
    "desc" <<~ (descriptionFromType @@ var "cx" @@ var "g" @@ (Core.fieldTypeType $ var "ft")) $
    right (record G._FieldDefinition [
      G._FieldDefinition_Description>>: var "desc",
      G._FieldDefinition_Name>>: (encodeFieldName @@ (Core.fieldTypeName $ var "ft")),
      G._FieldDefinition_ArgumentsDefinition>>: nothing,
      G._FieldDefinition_Type>>: var "gtype",
      G._FieldDefinition_Directives>>: nothing])

-- | Encode a literal type to a GraphQL NamedType
encodeLiteralType :: TypedTermDefinition (InferenceContext -> LiteralType -> Either Error G.NamedType)
encodeLiteralType = define "encodeLiteralType" $
  doc "Encode a literal type to a GraphQL NamedType" $
  "cx" ~> lambda "lt" $
    match _LiteralType (var "lt")
      (Just $ left (Error.errorOther $ Error.otherError $ Strings.concat2 (string "Expected GraphQL-compatible literal type, found: ") (PrintCore.literalType @@ var "lt"))) [
      _LiteralType_boolean>>: constant $
        right (wrap G._NamedType (wrap G._Name (string "Boolean"))),
      _LiteralType_float>>: lambda "ft_" $
        match _FloatType (var "ft_")
          (Just $ left (Error.errorOther $ Error.otherError $ Strings.concat2 (string "Expected 64-bit float type, found: ") (PrintCore.floatType @@ var "ft_"))) [
          _FloatType_float64>>: constant $
            right (wrap G._NamedType (wrap G._Name (string "Float")))],
      _LiteralType_integer>>: lambda "it_" $
        match _IntegerType (var "it_")
          (Just $ left (Error.errorOther $ Error.otherError $ Strings.concat2 (string "Expected 32-bit signed integer type, found: ") (PrintCore.integerType @@ var "it_"))) [
          _IntegerType_int32>>: constant $
            right (wrap G._NamedType (wrap G._Name (string "Int")))],
      _LiteralType_string>>: constant $
        right (wrap G._NamedType (wrap G._Name (string "String")))]

-- | Encode a named type to a GraphQL type definition.
encodeNamedType :: TypedTermDefinition (InferenceContext -> Graph -> M.Map ModuleName String -> Name -> Type -> Either Error G.TypeDefinition)
encodeNamedType = define "encodeNamedType" $
  doc "Encode a named type to a GraphQL type definition." $
  "cx" ~> "g" ~> lambda "prefixes" $ lambda "name" $ lambda "typ" $
    match _Type (Strip.deannotateType @@ var "typ")
      (Just $ left (Error.errorOther $ Error.otherError $ Strings.concat2 (string "Expected record or union type, found: ") (PrintCore.type_ @@ var "typ"))) [
      _Type_record>>: lambda "rt" $
        "gfields" <<~ (Eithers.mapList (lambda "f" $ encodeFieldType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "f") (var "rt")) $
        "desc" <<~ (descriptionFromType @@ var "cx" @@ var "g" @@ var "typ") $
        right (inject G._TypeDefinition G._TypeDefinition_object $ record G._ObjectTypeDefinition [
          G._ObjectTypeDefinition_Description>>: var "desc",
          G._ObjectTypeDefinition_Name>>: (encodeTypeName @@ var "prefixes" @@ var "name"),
          G._ObjectTypeDefinition_ImplementsInterfaces>>: nothing,
          G._ObjectTypeDefinition_Directives>>: nothing,
          G._ObjectTypeDefinition_FieldsDefinition>>: just (wrap G._FieldsDefinition (var "gfields"))]),
      _Type_union>>: lambda "rt" $
        Logic.ifElse (Predicates.isEnumRowType @@ var "rt")
          -- Pure enum: all variants are unit-typed
          ("values" <<~ (Eithers.mapList (lambda "f" $ encodeEnumFieldType @@ var "cx" @@ var "g" @@ var "f") (var "rt")) $
           "desc" <<~ (descriptionFromType @@ var "cx" @@ var "g" @@ var "typ") $
           right (inject G._TypeDefinition G._TypeDefinition_enum $ record G._EnumTypeDefinition [
             G._EnumTypeDefinition_Description>>: var "desc",
             G._EnumTypeDefinition_Name>>: (encodeTypeName @@ var "prefixes" @@ var "name"),
             G._EnumTypeDefinition_Directives>>: nothing,
             G._EnumTypeDefinition_EnumValuesDefinition>>: just (wrap G._EnumValuesDefinition (var "values"))]))
          -- Data-carrying union: encode as object type with nullable fields (one per variant)
          ("gfields" <<~ (Eithers.mapList (lambda "f" $ encodeUnionFieldType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "f") (var "rt")) $
           "desc" <<~ (descriptionFromType @@ var "cx" @@ var "g" @@ var "typ") $
           right (inject G._TypeDefinition G._TypeDefinition_object $ record G._ObjectTypeDefinition [
             G._ObjectTypeDefinition_Description>>: var "desc",
             G._ObjectTypeDefinition_Name>>: (encodeTypeName @@ var "prefixes" @@ var "name"),
             G._ObjectTypeDefinition_ImplementsInterfaces>>: nothing,
             G._ObjectTypeDefinition_Directives>>: nothing,
             G._ObjectTypeDefinition_FieldsDefinition>>: just (wrap G._FieldsDefinition (var "gfields"))])),
      _Type_either>>: lambda "et" $
        encodeNamedType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "name" @@
          (inject _Type _Type_record $ list [
            Core.fieldType (Core.name $ string "left") (MetaTypes.optional (project _EitherType _EitherType_left @@ var "et")),
            Core.fieldType (Core.name $ string "right") (MetaTypes.optional (project _EitherType _EitherType_right @@ var "et"))]),
      _Type_pair>>: lambda "pt" $
        encodeNamedType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "name" @@
          (inject _Type _Type_record $ list [
            Core.fieldType (Core.name $ string "first") (project _PairType _PairType_first @@ var "pt"),
            Core.fieldType (Core.name $ string "second") (project _PairType _PairType_second @@ var "pt")]),
      _Type_list>>: lambda "lt_" $
        encodeNamedType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "name" @@
          (Rewriting.wrapTypeToRecord @@ (inject _Type _Type_list (var "lt_"))),
      _Type_set>>: lambda "st" $
        encodeNamedType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "name" @@
          (Rewriting.wrapTypeToRecord @@ (inject _Type _Type_list (var "st"))),
      _Type_map>>: lambda "mt" $
        encodeNamedType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "name" @@
          (inject _Type _Type_record $ list [
            Core.fieldType (Core.name $ string "key") (Core.mapTypeKeys (var "mt")),
            Core.fieldType (Core.name $ string "value") (Core.mapTypeValues (var "mt"))]),
      _Type_literal>>: lambda "lt_" $
        encodeNamedType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "name" @@
          (Rewriting.wrapTypeToRecord @@ (inject _Type _Type_literal (var "lt_"))),
      _Type_variable>>: lambda "vn" $
        encodeNamedType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "name" @@
          (Rewriting.wrapTypeToRecord @@ (inject _Type _Type_variable (var "vn"))),
      _Type_wrap>>: lambda "wt" $
        encodeNamedType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "name" @@
          (Rewriting.wrapTypeToRecord @@ var "wt"),
      _Type_unit>>: constant $
        encodeNamedType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "name" @@
          (Rewriting.wrapTypeToRecord @@ (inject _Type _Type_literal (inject _LiteralType _LiteralType_boolean unit))),
      -- Forall: strip the quantifier and encode the body type
      _Type_forall>>: lambda "ft" $
        encodeNamedType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "name" @@ (Core.forallTypeBody (var "ft")),
      -- Type application: use the function type (strip the argument)
      _Type_application>>: lambda "at" $
        encodeNamedType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "name" @@ (Core.applicationTypeFunction (var "at")),
      -- Function types: encode as a record with domain and codomain fields
      _Type_function>>: lambda "ft" $
        encodeNamedType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "name" @@
          (inject _Type _Type_record $ list [
            Core.fieldType (Core.name $ string "domain") (Core.functionTypeDomain (var "ft")),
            Core.fieldType (Core.name $ string "codomain") (Core.functionTypeCodomain (var "ft"))])]

-- | Encode a Hydra type as a GraphQL type reference
encodeType :: TypedTermDefinition (InferenceContext -> Graph -> M.Map ModuleName String -> Type -> Either Error G.Type)
encodeType = define "encodeType" $
  doc "Encode a Hydra type as a GraphQL type reference" $
  "cx" ~> "g" ~> lambda "prefixes" $ lambda "typ" $
    match _Type (Strip.deannotateType @@ var "typ")
      (Just $ left (Error.errorOther $ Error.otherError $ Strings.concat2 (string "Expected GraphQL-compatible type, found: ") (PrintCore.type_ @@ var "typ"))) [
      _Type_optional>>: lambda "et" $
        match _Type (Strip.deannotateType @@ var "et")
          (Just $ left (Error.errorOther $ Error.otherError $ Strings.concat2 (string "Expected GraphQL-compatible type, found: ") (PrintCore.type_ @@ var "et"))) [
          _Type_list>>: lambda "et2" $
            Eithers.map (lambda "gt" $ inject G._Type G._Type_list (wrap G._ListType (var "gt")))
              (encodeType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "et2"),
          _Type_set>>: lambda "st" $
            Eithers.map (lambda "gt" $ inject G._Type G._Type_list (wrap G._ListType (var "gt")))
              (encodeType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "st"),
          _Type_map>>: lambda "mt" $
            Eithers.bind (checkMapKeyRepresentable @@ (Core.mapTypeKeys (var "mt")))
              (constant $ Eithers.map (lambda "gt" $ inject G._Type G._Type_list (wrap G._ListType (var "gt")))
                (encodeType @@ var "cx" @@ var "g" @@ var "prefixes" @@ (Core.mapTypeValues (var "mt")))),
          _Type_literal>>: lambda "lt_" $
            Eithers.map (lambda "nt" $ inject G._Type G._Type_named (var "nt"))
              (encodeLiteralType @@ var "cx" @@ var "lt_"),
          _Type_pair>>: constant $
            right (inject G._Type G._Type_named (wrap G._NamedType (encodeTypeName @@ var "prefixes" @@ (Core.name $ string "hydra.core.util.Pair")))),
          _Type_either>>: constant $
            right (inject G._Type G._Type_named (wrap G._NamedType (encodeTypeName @@ var "prefixes" @@ (Core.name $ string "hydra.core.util.Either")))),
          _Type_record>>: constant $
            left (Error.errorOther $ Error.otherError (string "unexpected anonymous record type")),
          _Type_union>>: constant $
            left (Error.errorOther $ Error.otherError (string "unexpected anonymous union type")),
          _Type_wrap>>: lambda "wt" $
            encodeType @@ var "cx" @@ var "g" @@ var "prefixes" @@ (MetaTypes.optional (var "wt")),
          _Type_variable>>: lambda "n" $
            right (inject G._Type G._Type_named (wrap G._NamedType (encodeTypeName @@ var "prefixes" @@ (var "n")))),
          _Type_forall>>: lambda "ft" $
            encodeType @@ var "cx" @@ var "g" @@ var "prefixes" @@ (MetaTypes.optional (Core.forallTypeBody (var "ft"))),
          _Type_application>>: lambda "at" $
            encodeType @@ var "cx" @@ var "g" @@ var "prefixes" @@ (MetaTypes.optional (Core.applicationTypeFunction (var "at"))),
          _Type_function>>: constant $
            right (inject G._Type G._Type_named (wrap G._NamedType (wrap G._Name (string "String")))),
          _Type_unit>>: constant $
            right (inject G._Type G._Type_named (wrap G._NamedType (wrap G._Name (string "Boolean"))))],
      -- Non-optional types become non-null
      _Type_list>>: lambda "et" $
        Eithers.map (lambda "gt" $ inject G._Type G._Type_nonNull (inject G._NonNullType G._NonNullType_list (wrap G._ListType (var "gt"))))
          (encodeType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "et"),
      _Type_set>>: lambda "st" $
        Eithers.map (lambda "gt" $ inject G._Type G._Type_nonNull (inject G._NonNullType G._NonNullType_list (wrap G._ListType (var "gt"))))
          (encodeType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "st"),
      _Type_map>>: lambda "mt" $
        Eithers.bind (checkMapKeyRepresentable @@ (Core.mapTypeKeys (var "mt")))
          (constant $ Eithers.map (lambda "gt" $ inject G._Type G._Type_nonNull (inject G._NonNullType G._NonNullType_list (wrap G._ListType (var "gt"))))
            (encodeType @@ var "cx" @@ var "g" @@ var "prefixes" @@ (Core.mapTypeValues (var "mt")))),
      _Type_literal>>: lambda "lt_" $
        Eithers.map (lambda "nt" $ inject G._Type G._Type_nonNull (inject G._NonNullType G._NonNullType_named (var "nt")))
          (encodeLiteralType @@ var "cx" @@ var "lt_"),
      _Type_pair>>: constant $
        right (inject G._Type G._Type_nonNull (inject G._NonNullType G._NonNullType_named
          (wrap G._NamedType (encodeTypeName @@ var "prefixes" @@ (Core.name $ string "hydra.core.util.Pair"))))),
      _Type_either>>: constant $
        right (inject G._Type G._Type_nonNull (inject G._NonNullType G._NonNullType_named
          (wrap G._NamedType (encodeTypeName @@ var "prefixes" @@ (Core.name $ string "hydra.core.util.Either"))))),
      _Type_record>>: constant $
        left (Error.errorOther $ Error.otherError (string "unexpected anonymous record type")),
      _Type_union>>: constant $
        left (Error.errorOther $ Error.otherError (string "unexpected anonymous union type")),
      _Type_variable>>: lambda "n" $
        right (inject G._Type G._Type_nonNull (inject G._NonNullType G._NonNullType_named
          (wrap G._NamedType (encodeTypeName @@ var "prefixes" @@ (var "n"))))),
      _Type_wrap>>: lambda "wt" $
        encodeType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "wt",
      _Type_forall>>: lambda "ft" $
        encodeType @@ var "cx" @@ var "g" @@ var "prefixes" @@ (Core.forallTypeBody (var "ft")),
      _Type_application>>: lambda "at" $
        encodeType @@ var "cx" @@ var "g" @@ var "prefixes" @@ (Core.applicationTypeFunction (var "at")),
      _Type_function>>: lambda "ft" $
        right (inject G._Type G._Type_nonNull (inject G._NonNullType G._NonNullType_named
          (wrap G._NamedType (wrap G._Name (string "String"))))),
      _Type_unit>>: constant $
        right (inject G._Type G._Type_nonNull (inject G._NonNullType G._NonNullType_named
          (wrap G._NamedType (wrap G._Name (string "Boolean")))))]

-- | Encode a TypeDefinition to a GraphQL TypeDefinition
encodeTypeDefinition :: TypedTermDefinition (InferenceContext -> Graph -> M.Map ModuleName String -> TypeDefinition -> Either Error G.TypeDefinition)
encodeTypeDefinition = define "encodeTypeDefinition" $
  doc "Encode a TypeDefinition to a GraphQL TypeDefinition" $
  "cx" ~> "g" ~> lambda "prefixes" $ lambda "tdef" $
    encodeNamedType @@ var "cx" @@ var "g" @@ var "prefixes"
      @@ (Packaging.typeDefinitionName $ var "tdef")
      @@ (Core.typeSchemeBody $ Packaging.typeDefinitionBody $ var "tdef")

-- | Encode a Hydra Name as a GraphQL Name with namespace prefix
encodeTypeName :: TypedTermDefinition (M.Map ModuleName String -> Name -> G.Name)
encodeTypeName = define "encodeTypeName" $
  doc "Encode a Hydra Name as a GraphQL Name with namespace prefix" $
  lambda "prefixes" $ lambda "name" $ lets [
    "qualName">: Names.qualifyName @@ var "name",
    "local">: Util.qualifiedNameLocal (var "qualName"),
    "mns">: Util.qualifiedNameModuleName (var "qualName"),
    "prefix">: Optionals.match (var "mns") (string "") (lambda "ns_" $ Optionals.match (Maps.lookup (var "ns_") (var "prefixes" :: TypedTerm (M.Map ModuleName String))) (string "") ("p" ~> var "p"))] $
    wrap G._Name (Strings.concat2 (var "prefix") (sanitize @@ var "local"))

-- | Encode a union variant field type to a nullable GraphQL FieldDefinition.
-- Unit-typed variants become Boolean fields; data-carrying variants use their actual type, made nullable.
encodeUnionFieldType :: TypedTermDefinition (InferenceContext -> Graph -> M.Map ModuleName String -> FieldType -> Either Error G.FieldDefinition)
encodeUnionFieldType = define "encodeUnionFieldType" $
  doc "Encode a union variant field type to a nullable GraphQL FieldDefinition. Unit-typed variants become Boolean fields; data-carrying variants use their actual type, made nullable." $
  "cx" ~> "g" ~> lambda "prefixes" $ lambda "ft" $ lets [
    "innerType">: Core.fieldTypeType $ var "ft",
    "isUnit">: Predicates.isUnitType @@ (Strip.deannotateType @@ var "innerType"),
    -- Unit variants use nullable Boolean; data-carrying variants use Maybe<innerType>
    "effectiveType">: Logic.ifElse (var "isUnit")
      (MetaTypes.optional (inject _Type _Type_literal (inject _LiteralType _LiteralType_boolean unit)))
      (MetaTypes.optional (var "innerType"))] $
    "gtype" <<~ (encodeType @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "effectiveType") $
    "desc" <<~ (descriptionFromType @@ var "cx" @@ var "g" @@ var "innerType") $
    right (record G._FieldDefinition [
      G._FieldDefinition_Description>>: var "desc",
      G._FieldDefinition_Name>>: (encodeFieldName @@ (Core.fieldTypeName $ var "ft")),
      G._FieldDefinition_ArgumentsDefinition>>: nothing,
      G._FieldDefinition_Type>>: var "gtype",
      G._FieldDefinition_Directives>>: nothing])

-- | Helper: find namespace prefixes from type definitions
findPrefixes :: TypedTerm (ModuleName -> [TypeDefinition] -> M.Map ModuleName String)
findPrefixes = lambda "modNs" $ lambda "tdefs" $ lets [
  "namespaces">: (Lists.distinct :: TypedTerm [ModuleName] -> TypedTerm [ModuleName]) $ Optionals.givens $ Lists.map
    (lambda "td" $ Names.moduleNameOf @@ (Packaging.typeDefinitionName $ var "td"))
    (var "tdefs")] $
  (Maps.fromList $ Lists.map
    (lambda "ns_" $ pair (var "ns_")
      (Logic.ifElse (Equality.equal (var "ns_") (var "modNs"))
        (string "")
        (Strings.concat2 (Formatting.sanitizeWithUnderscores @@ Sets.empty @@ (Packaging.unModuleName $ var "ns_")) (string "_"))))
    (var "namespaces") :: TypedTerm (M.Map ModuleName String))

-- | Top-level entry point: convert a module to GraphQL schema files.
moduleToGraphql :: TypedTermDefinition (Module -> [Definition] -> InferenceContext -> Graph -> Either Error (M.Map FilePath String))
moduleToGraphql = define "moduleToGraphql" $
  doc "Top-level entry point: convert a module to GraphQL schema files." $
  lambda "mod" $ lambda "defs" $
    "cx" ~> "g" ~> lets [
    "partitioned">: Environment.partitionDefinitions @@ var "defs",
    "typeDefs">: Pairs.first (var "partitioned"),
    "prefixes">: findPrefixes @@ Packaging.moduleName (var "mod") @@ var "typeDefs",
    "filePath">: Names.moduleNameToFilePath @@ Util.caseConventionCamel @@ (wrap _FileExtension (string "graphql")) @@ Packaging.moduleName (var "mod")] $
    "gtdefs" <<~ (Eithers.mapList (lambda "td" $ encodeTypeDefinition @@ var "cx" @@ var "g" @@ var "prefixes" @@ var "td") (var "typeDefs")) $
    right ((Maps.fromList $ Lists.singleton $ pair (var "filePath")
      (Serialization.printExpr @@ (Serialization.parenthesize @@
        (GraphqlSerde.documentToExpr @@ (wrap G._Document
          (Lists.map
            (lambda "gtdef" $
              inject G._Definition G._Definition_typeSystem
                (inject G._TypeSystemDefinitionOrExtension G._TypeSystemDefinitionOrExtension_definition
                  (inject G._TypeSystemDefinition G._TypeSystemDefinition_type (var "gtdef"))))
            (var "gtdefs")))))) :: TypedTerm (M.Map FilePath String)))

-- | Sanitize a string for use as a GraphQL identifier
sanitize :: TypedTermDefinition (String -> String)
sanitize = define "sanitize" $
  doc "Sanitize a string for use as a GraphQL identifier" $
  lambda "s" $ Formatting.sanitizeWithUnderscores @@ GraphqlLanguage.graphqlReservedWords @@ var "s"
