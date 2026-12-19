{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Pegasus.Coder where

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
import qualified Hydra.Core.Dsl.Errors                      as Error
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Graph                      as Graph
import qualified Hydra.Core.Dsl.Json.Model                       as Json
import qualified Hydra.Core.Dsl.Lib.Chars                  as Chars
import qualified Hydra.Core.Dsl.Lib.Eithers                as Eithers
import qualified Hydra.Core.Dsl.Lib.Equality               as Equality
import qualified Hydra.Core.Dsl.Lib.Ordering as Ordering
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
import qualified Hydra.Sources.Kernel.Terms.Strip          as Strip
import qualified Hydra.Sources.Kernel.Terms.Analysis      as Analysis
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
import qualified Hydra.Ext.Pegasus.Pdl as PDL
import qualified Hydra.Sources.Pegasus.Pdl as PdlSyntax
import qualified Hydra.Sources.Pegasus.Language as PegasusLanguageSource
import qualified Hydra.Sources.Pegasus.Serde as PegasusSerdeSource
import qualified Hydra.Sources.Kernel.Terms.Dependencies as Dependencies


ns :: ModuleName
ns = ModuleName "hydra.ext.pegasus.coder"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [
              ModuleName "hydra.core.analysis", ModuleName "hydra.core.annotations",
              ModuleName "hydra.core.dependencies", ModuleName "hydra.core.environment",
              ModuleName "hydra.core.errors", ModuleName "hydra.core.file", ModuleName "hydra.core.formatting",
              ModuleName "hydra.core.lib.eithers", ModuleName "hydra.core.lib.equality",
              ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps",
              ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.ordering",
              ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.lib.sets",
              ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.model", ModuleName "hydra.core.names",
              ModuleName "hydra.core.packaging", ModuleName "hydra.core.print.model",
              ModuleName "hydra.core.serialization", ModuleName "hydra.core.strip", ModuleName "hydra.core.util",
              ModuleName "hydra.ext.pegasus.pdl", ModuleName "hydra.ext.pegasus.serde"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Pegasus PDL code generator: converts Hydra modules to PDL schema files")}
  where
    definitions = [
      toDefinition constructModule,
      toDefinition doc_,
      toDefinition encode,
      toDefinition encodeEnumField,
      toDefinition encodePossiblyOptionalType,
      toDefinition encodeRecordField,
      toDefinition encodeType_,
      toDefinition encodeUnionField,
      toDefinition getAnns,
      toDefinition importAliasesForModule,
      toDefinition moduleToPdl,
      toDefinition moduleToPegasusSchemas,
      toDefinition noAnnotations_,
      toDefinition pdlNameForElement,
      toDefinition pdlNameForModule,
      toDefinition simpleUnionMember,
      toDefinition slashesToDots,
      toDefinition toPair,
      toDefinition typeToSchema]


constructModule :: TypedTermDefinition (InferenceContext -> Graph -> M.Map ModuleName String -> Module -> [TypeDefinition] -> Either Error (M.Map FilePath PDL.SchemaFile))
constructModule = def "constructModule" $
  doc "Construct PDL schema files from type definitions, with topological sorting and cycle detection" $
  "cx" ~> "g" ~> "aliases" ~> "mod" ~> "typeDefs" ~>
    "groups" <~ (Dependencies.topologicalSortTypeDefinitions @@ var "typeDefs") $
    -- Check for cycles: if any group has more than one element, it's a cycle
    Optionals.match (Lists.find (lambda "grp" $ Ordering.gt (Lists.length (var "grp")) (int32 1)) (var "groups"))
      -- No cycle found: flatten and process
      ("sortedDefs" <~ Lists.concat (var "groups") $
       "schemas" <<~ (Eithers.mapList (lambda "typeDef" $ typeToSchema @@ var "cx" @@ var "g" @@ var "aliases" @@ var "mod" @@ var "typeDef") (var "sortedDefs")) $
       right (Maps.fromList (Lists.map (toPair @@ var "mod" @@ var "aliases") (var "schemas"))))
      -- Cycle found
      (lambda "cycle" $
        err (var "cx") (Strings.concat2 (string "types form a cycle (unsupported in PDL): [") (Strings.concat2 (Strings.join (string ", ") (Lists.map (lambda "td" $ Core.unName (Packaging.typeDefinitionName (var "td"))) (var "cycle"))) (string "]"))))

def :: String -> TypedTerm a -> TypedTermDefinition a
def = definitionInModule module_


doc_ :: TypedTermDefinition (Maybe String -> PDL.Annotations)
doc_ = def "doc" $
  doc "Create PDL annotations from an optional doc string" $
  "s" ~> record PDL._Annotations [
    PDL._Annotations_doc>>: var "s",
    PDL._Annotations_deprecated>>: false]

encode :: TypedTermDefinition (InferenceContext -> Graph -> M.Map ModuleName String -> Type -> Either Error PDL.Schema)
encode = def "encode" $
  doc "Encode a Hydra type as a PDL schema, failing if it resolves to a nested named schema" $
      "cx" ~> "g" ~> "aliases" ~> "t" ~>
        match _Type (Strip.deannotateType @@ var "t")
          (Just $
            "res" <<~ (encodeType_ @@ var "cx" @@ var "g" @@ var "aliases" @@ var "t") $
            Eithers.either
              (lambda "schema" $ right (var "schema"))
              (lambda "_" $ err (var "cx") (Strings.concat2 (string "type resolved to an unsupported nested named schema: ") (PrintCore.type_ @@ var "t")))
              (var "res")) [
          -- special case for the unit type
          _Type_record>>: lambda "rt" $
            Logic.ifElse (Lists.isEmpty (var "rt"))
              (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ MetaTypes.int32)
              ("res" <<~ (encodeType_ @@ var "cx" @@ var "g" @@ var "aliases" @@ var "t") $
               Eithers.either
                 (lambda "schema" $ right (var "schema"))
                 (lambda "_" $ err (var "cx") (Strings.concat2 (string "type resolved to an unsupported nested named schema: ") (PrintCore.type_ @@ var "t")))
                 (var "res"))]

encodeEnumField :: TypedTermDefinition (InferenceContext -> Graph -> FieldType -> Either Error PDL.EnumField)
encodeEnumField = def "encodeEnumField" $
  doc "Encode a Hydra field type as a PDL enum field, converting the name to upper snake case" $
  "cx" ~> "g" ~> "ft" ~>
    "name" <~ Core.fieldTypeName (var "ft") $
    "typ" <~ Core.fieldTypeType (var "ft") $
    "anns" <<~ (getAnns @@ var "cx" @@ var "g" @@ var "typ") $
    right (record PDL._EnumField [
      PDL._EnumField_name>>: wrap PDL._EnumFieldName (Formatting.convertCase @@ Util.caseConventionCamel @@ Util.caseConventionUpperSnake @@ Core.unName (var "name")),
      PDL._EnumField_annotations>>: var "anns"])

encodePossiblyOptionalType :: TypedTermDefinition (InferenceContext -> Graph -> M.Map ModuleName String -> Type -> Either Error (PDL.Schema, Bool))
encodePossiblyOptionalType = def "encodePossiblyOptionalType" $
  doc "Encode a type as a PDL schema together with a flag indicating whether it was optional" $
  "cx" ~> "g" ~> "aliases" ~> "typ" ~>
    match _Type (Strip.deannotateType @@ var "typ") Nothing [
      _Type_optional>>: lambda "ot" $
        "t" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ var "ot") $
        right (pair (var "t") true),
      _Type_record>>: lambda "rt" $
        "t" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ var "typ") $
        right (pair (var "t") false),
      _Type_union>>: lambda "ut" $
        "t" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ var "typ") $
        right (pair (var "t") false),
      _Type_literal>>: lambda "lt" $
        "t" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ var "typ") $
        right (pair (var "t") false),
      _Type_list>>: lambda "lt" $
        "t" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ var "typ") $
        right (pair (var "t") false),
      _Type_map>>: lambda "mt" $
        "t" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ var "typ") $
        right (pair (var "t") false),
      _Type_set>>: lambda "st" $
        "t" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ var "typ") $
        right (pair (var "t") false),
      _Type_variable>>: lambda "name" $
        "t" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ var "typ") $
        right (pair (var "t") false),
      _Type_wrap>>: lambda "wt" $
        "t" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ var "typ") $
        right (pair (var "t") false),
      _Type_either>>: lambda "et" $
        "t" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ var "typ") $
        right (pair (var "t") false),
      _Type_pair>>: lambda "pt" $
        "t" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ var "typ") $
        right (pair (var "t") false),
      _Type_void>>: constant $
        "t" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ var "typ") $
        right (pair (var "t") false),
      _Type_annotated>>: lambda "at" $
        encodePossiblyOptionalType @@ var "cx" @@ var "g" @@ var "aliases" @@ Core.annotatedTypeBody (var "at")]

encodeRecordField :: TypedTermDefinition (InferenceContext -> Graph -> M.Map ModuleName String -> FieldType -> Either Error PDL.RecordField)
encodeRecordField = def "encodeRecordField" $
  doc "Encode a Hydra field type as a PDL record field" $
  "cx" ~> "g" ~> "aliases" ~> "ft" ~>
    "name" <~ Core.fieldTypeName (var "ft") $
    "typ" <~ Core.fieldTypeType (var "ft") $
    "anns" <<~ (getAnns @@ var "cx" @@ var "g" @@ var "typ") $
    "optResult" <<~ (encodePossiblyOptionalType @@ var "cx" @@ var "g" @@ var "aliases" @@ var "typ") $
    "schema" <~ Pairs.first (var "optResult") $
    "optional" <~ Pairs.second (var "optResult") $
    right (record PDL._RecordField [
      PDL._RecordField_name>>: wrap PDL._FieldName (Core.unName (var "name")),
      PDL._RecordField_value>>: var "schema",
      PDL._RecordField_optional>>: var "optional",
      PDL._RecordField_default>>: nothing,
      PDL._RecordField_annotations>>: var "anns"])

encodeType_ :: TypedTermDefinition (InferenceContext -> Graph -> M.Map ModuleName String -> Type -> Either Error (Either PDL.Schema PDL.NamedSchemaType))
encodeType_ = def "encodeType" $
  doc "Encode a Hydra type as either a PDL Schema (Left) or a PDL NamedSchemaType (Right)" $
  "cx" ~> "g" ~> "aliases" ~> "typ" ~>
    match _Type (var "typ")
      (Just $ unexpectedE (var "cx") (string "PDL-supported type") (PrintCore.type_ @@ var "typ")) [
      _Type_annotated>>: lambda "at" $
        encodeType_ @@ var "cx" @@ var "g" @@ var "aliases" @@ Core.annotatedTypeBody (var "at"),
      _Type_either>>: lambda "et" $
        "leftSchema" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ Core.eitherTypeLeft (var "et")) $
        "rightSchema" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ Core.eitherTypeRight (var "et")) $
        "leftMember" <~ record PDL._UnionMember [
          PDL._UnionMember_alias>>: just (wrap PDL._FieldName (string "left")),
          PDL._UnionMember_value>>: var "leftSchema",
          PDL._UnionMember_annotations>>: noAnnotations_] $
        "rightMember" <~ record PDL._UnionMember [
          PDL._UnionMember_alias>>: just (wrap PDL._FieldName (string "right")),
          PDL._UnionMember_value>>: var "rightSchema",
          PDL._UnionMember_annotations>>: noAnnotations_] $
        right (left (inject PDL._Schema PDL._Schema_union (wrap PDL._UnionSchema (list [var "leftMember", var "rightMember"])))),
      _Type_list>>: lambda "lt" $
        "inner" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ var "lt") $
        right (left (inject PDL._Schema PDL._Schema_array (var "inner"))),
      _Type_literal>>: lambda "lt" $
        match _LiteralType (var "lt")
          (Just $ unexpectedE (var "cx") (string "PDL-supported literal type") (PrintCore.type_ @@ var "typ")) [
          _LiteralType_binary>>: constant $
            right (left (inject PDL._Schema PDL._Schema_primitive (inject PDL._PrimitiveType PDL._PrimitiveType_bytes (unit)))),
          _LiteralType_boolean>>: constant $
            right (left (inject PDL._Schema PDL._Schema_primitive (inject PDL._PrimitiveType PDL._PrimitiveType_boolean (unit)))),
          _LiteralType_float>>: lambda "ft" $
            match _FloatType (var "ft")
              (Just $ unexpectedE (var "cx") (string "float32 or float64") (PrintCore.type_ @@ var "typ")) [
              _FloatType_float32>>: constant $
                right (left (inject PDL._Schema PDL._Schema_primitive (inject PDL._PrimitiveType PDL._PrimitiveType_float (unit)))),
              _FloatType_float64>>: constant $
                right (left (inject PDL._Schema PDL._Schema_primitive (inject PDL._PrimitiveType PDL._PrimitiveType_double (unit))))],
          _LiteralType_integer>>: lambda "it" $
            match _IntegerType (var "it")
              (Just $ unexpectedE (var "cx") (string "int32 or int64") (PrintCore.type_ @@ var "typ")) [
              _IntegerType_int32>>: constant $
                right (left (inject PDL._Schema PDL._Schema_primitive (inject PDL._PrimitiveType PDL._PrimitiveType_int (unit)))),
              _IntegerType_int64>>: constant $
                right (left (inject PDL._Schema PDL._Schema_primitive (inject PDL._PrimitiveType PDL._PrimitiveType_long (unit))))],
          _LiteralType_string>>: constant $
            right (left (inject PDL._Schema PDL._Schema_primitive (inject PDL._PrimitiveType PDL._PrimitiveType_string (unit))))],
      _Type_map>>: lambda "mt" $
        -- note: we simply assume string as a key type
        "inner" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ Core.mapTypeValues (var "mt")) $
        right (left (inject PDL._Schema PDL._Schema_map (var "inner"))),
      _Type_pair>>: lambda "pt" $
        "firstSchema" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ Core.pairTypeFirst (var "pt")) $
        "secondSchema" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ Core.pairTypeSecond (var "pt")) $
        "firstField" <~ record PDL._RecordField [
          PDL._RecordField_name>>: wrap PDL._FieldName (string "first"),
          PDL._RecordField_value>>: var "firstSchema",
          PDL._RecordField_optional>>: false,
          PDL._RecordField_default>>: nothing,
          PDL._RecordField_annotations>>: noAnnotations_] $
        "secondField" <~ record PDL._RecordField [
          PDL._RecordField_name>>: wrap PDL._FieldName (string "second"),
          PDL._RecordField_value>>: var "secondSchema",
          PDL._RecordField_optional>>: false,
          PDL._RecordField_default>>: nothing,
          PDL._RecordField_annotations>>: noAnnotations_] $
        right (right (inject PDL._NamedSchemaType PDL._NamedSchemaType_record (record PDL._RecordSchema [
          PDL._RecordSchema_fields>>: list [var "firstField", var "secondField"],
          PDL._RecordSchema_includes>>: list ([] :: [TypedTerm PDL.NamedSchema])]))),
      _Type_set>>: lambda "st" $
        -- Encode Set as array (PDL has no native set type)
        "inner" <<~ (encode @@ var "cx" @@ var "g" @@ var "aliases" @@ var "st") $
        right (left (inject PDL._Schema PDL._Schema_array (var "inner"))),
      _Type_variable>>: lambda "name" $
        right (left (inject PDL._Schema PDL._Schema_named (pdlNameForElement @@ var "aliases" @@ true @@ var "name"))),
      _Type_wrap>>: lambda "wt" $
        -- Unwrap to inner type
        encodeType_ @@ var "cx" @@ var "g" @@ var "aliases" @@ var "wt",
      _Type_optional>>: lambda "ot" $
        err (var "cx") (string "optionals unexpected at top level"),
      _Type_record>>: lambda "rt" $
        "rfields" <<~ (Eithers.mapList (encodeRecordField @@ var "cx" @@ var "g" @@ var "aliases") (var "rt")) $
        right (right (inject PDL._NamedSchemaType PDL._NamedSchemaType_record (record PDL._RecordSchema [
          PDL._RecordSchema_fields>>: var "rfields",
          PDL._RecordSchema_includes>>: list ([] :: [TypedTerm PDL.NamedSchema])]))),
      _Type_union>>: lambda "rt" $
        Logic.ifElse (Lists.foldl (lambda "b" $ lambda "t" $
            Logic.and (var "b") (Equality.equal (Strip.deannotateType @@ var "t") (MetaTypes.unit)))
          true (Lists.map (lambda "f" $ Core.fieldTypeType (var "f")) (var "rt")))
          -- Enum case
          ("fs" <<~ (Eithers.mapList (encodeEnumField @@ var "cx" @@ var "g") (var "rt")) $
           right (right (inject PDL._NamedSchemaType PDL._NamedSchemaType_enum (record PDL._EnumSchema [
             PDL._EnumSchema_fields>>: var "fs"]))))
          -- Union case
          ("members" <<~ (Eithers.mapList (encodeUnionField @@ var "cx" @@ var "g" @@ var "aliases") (var "rt")) $
           right (left (inject PDL._Schema PDL._Schema_union (wrap PDL._UnionSchema (var "members")))))]

encodeUnionField :: TypedTermDefinition (InferenceContext -> Graph -> M.Map ModuleName String -> FieldType -> Either Error PDL.UnionMember)
encodeUnionField = def "encodeUnionField" $
  doc "Encode a Hydra field type as a PDL union member, wrapping optional types in a null union" $
  "cx" ~> "g" ~> "aliases" ~> "ft" ~>
    "name" <~ Core.fieldTypeName (var "ft") $
    "typ" <~ Core.fieldTypeType (var "ft") $
    "anns" <<~ (getAnns @@ var "cx" @@ var "g" @@ var "typ") $
    "optResult" <<~ (encodePossiblyOptionalType @@ var "cx" @@ var "g" @@ var "aliases" @@ var "typ") $
    "s" <~ Pairs.first (var "optResult") $
    "optional" <~ Pairs.second (var "optResult") $
    "schema" <~ Logic.ifElse (var "optional")
      (inject PDL._Schema PDL._Schema_union (wrap PDL._UnionSchema (Lists.map (lambda "ms" $ simpleUnionMember @@ var "ms") (list [inject PDL._Schema PDL._Schema_null (unit), var "s"]))))
      (var "s") $
    right (record PDL._UnionMember [
      PDL._UnionMember_alias>>: just (wrap PDL._FieldName (Core.unName (var "name"))),
      PDL._UnionMember_value>>: var "schema",
      PDL._UnionMember_annotations>>: var "anns"])

-- | err cx msg = Left (ErrorOther (OtherError msg))
err :: TypedTerm InferenceContext -> TypedTerm String -> TypedTerm (Either Error a)
err _cx msg = left (Error.errorOther $ Error.otherError msg)

getAnns :: TypedTermDefinition (InferenceContext -> Graph -> Type -> Either Error PDL.Annotations)
getAnns = def "getAnns" $
  doc "Get PDL annotations for a type by looking up its description in the graph" $
  "cx" ~> "g" ~> "typ" ~>
    "r" <<~ (Annotations.getTypeDescription @@ var "cx" @@ var "g" @@ var "typ") $
    right (doc_ @@ var "r")

importAliasesForModule :: TypedTermDefinition (InferenceContext -> Graph -> Module -> Either Error (M.Map ModuleName String))
importAliasesForModule = def "importAliasesForModule" $
  doc "Compute import aliases for a module's dependencies" $
  "cx" ~> "g" ~> "mod" ~>
    "nss" <<~ (Analysis.moduleDependencyModuleNames @@ var "cx" @@ var "g" @@ false @@ true @@ true @@ false @@ var "mod") $
    right (Maps.fromList (Lists.map
      (lambda "ns_" $ pair (var "ns_") (slashesToDots @@ (unwrap _ModuleName @@ var "ns_")))
      (Sets.toList (var "nss") :: TypedTerm [ModuleName])) :: TypedTerm (M.Map ModuleName String))

moduleToPdl :: TypedTermDefinition (Module -> [Definition] -> InferenceContext -> Graph -> Either Error (M.Map FilePath String))
moduleToPdl = def "moduleToPdl" $
  doc "Convert a Hydra module to a map of file paths to PDL schema strings" $
  "mod" ~> "defs" ~> "cx" ~> "g" ~>
    "files" <<~ (moduleToPegasusSchemas @@ var "cx" @@ var "g" @@ var "mod" @@ var "defs") $
    right (Maps.fromList (Lists.map
      (lambda "pair" $
        pair
          (Pairs.first (var "pair"))
          (Serialization.printExpr @@ (Serialization.parenthesize @@ (PegasusSerdeSource.schemaFileToExpr @@ Pairs.second (var "pair")))))
      (Maps.toList (var "files") :: TypedTerm [(FilePath, PDL.SchemaFile)])) :: TypedTerm (M.Map FilePath String))

moduleToPegasusSchemas :: TypedTermDefinition (InferenceContext -> Graph -> Module -> [Definition] -> Either Error (M.Map FilePath PDL.SchemaFile))
moduleToPegasusSchemas = def "moduleToPegasusSchemas" $
  doc "Convert a Hydra module and its definitions to PDL schema files" $
  "cx" ~> "g" ~> "mod" ~> "defs" ~>
    "partitioned" <~ (Environment.partitionDefinitions @@ var "defs") $
    "typeDefs" <~ Pairs.first (var "partitioned") $
    "aliases" <<~ (importAliasesForModule @@ var "cx" @@ var "g" @@ var "mod") $
    constructModule @@ var "cx" @@ var "g" @@ var "aliases" @@ var "mod" @@ var "typeDefs"

noAnnotations_ :: TypedTermDefinition (PDL.Annotations)
noAnnotations_ = def "noAnnotations" $
  doc "Empty PDL annotations" $
  record PDL._Annotations [
    PDL._Annotations_doc>>: nothing,
    PDL._Annotations_deprecated>>: false]

pdlNameForElement :: TypedTermDefinition (M.Map ModuleName String -> Bool -> Name -> PDL.QualifiedName)
pdlNameForElement = def "pdlNameForElement" $
  doc "Convert a Hydra element name to a PDL qualified name" $
  "aliases" ~> "withNs" ~> "name" ~>
    "qn" <~ (Names.qualifyName @@ var "name") $
    "ns_" <~ project _QualifiedName _QualifiedName_moduleName @@ var "qn" $
    "local" <~ project _QualifiedName _QualifiedName_local @@ var "qn" $
    "alias" <~ Optionals.bind (var "ns_") (lambda "n" $ (Maps.lookup (var "n") (var "aliases" :: TypedTerm (M.Map ModuleName String)))) $
    record PDL._QualifiedName [
      PDL._QualifiedName_name>>: wrap PDL._Name (var "local"),
      PDL._QualifiedName_namespace>>: Logic.ifElse (var "withNs")
        (Optionals.map (lambda "a" $ wrap PDL._Namespace (var "a")) (var "alias"))
        nothing]

pdlNameForModule :: TypedTermDefinition (Module -> PDL.Namespace)
pdlNameForModule = def "pdlNameForModule" $
  doc "Convert a module's namespace to a PDL namespace" $
  "mod" ~> wrap PDL._Namespace (slashesToDots @@ (unwrap _ModuleName @@ Packaging.moduleName (var "mod")))

simpleUnionMember :: TypedTermDefinition (PDL.Schema -> PDL.UnionMember)
simpleUnionMember = def "simpleUnionMember" $
  doc "Create a simple union member without an alias" $
  "schema" ~> record PDL._UnionMember [
    PDL._UnionMember_alias>>: nothing,
    PDL._UnionMember_value>>: var "schema",
    PDL._UnionMember_annotations>>: noAnnotations_]

slashesToDots :: TypedTermDefinition (String -> String)
slashesToDots = def "slashesToDots" $
  doc "Replace all forward slashes with dots in a string" $
  "s" ~> Strings.join (string ".") (Strings.splitOn (string "/") (var "s"))

toPair :: TypedTermDefinition (Module -> M.Map ModuleName String -> (PDL.NamedSchema, [PDL.QualifiedName]) -> (FilePath, PDL.SchemaFile))
toPair = def "toPair" $
  doc "Pair a file path derived from a module and schema name with the resulting PDL schema file" $
  "mod" ~> "aliases" ~> "schemaPair" ~>
    "schema" <~ Pairs.first (var "schemaPair") $
    "imports" <~ Pairs.second (var "schemaPair") $
    "ns_" <~ (pdlNameForModule @@ var "mod") $
    "local" <~ (unwrap PDL._Name @@ (project PDL._QualifiedName PDL._QualifiedName_name @@ (project PDL._NamedSchema PDL._NamedSchema_qualifiedName @@ var "schema"))) $
    "path" <~ (Names.moduleNameToFilePath @@ Util.caseConventionCamel @@ wrap _FileExtension (string "pdl") @@ (wrap _ModuleName (Strings.concat2 (unwrap _ModuleName @@ Packaging.moduleName (var "mod")) (Strings.concat2 (string "/") (var "local"))))) $
    pair (var "path") (record PDL._SchemaFile [
      PDL._SchemaFile_namespace>>: var "ns_",
      PDL._SchemaFile_package>>: nothing,
      PDL._SchemaFile_imports>>: var "imports",
      PDL._SchemaFile_schemas>>: list [var "schema"]])

typeToSchema :: TypedTermDefinition (InferenceContext -> Graph -> M.Map ModuleName String -> Module -> TypeDefinition -> Either Error (PDL.NamedSchema, [PDL.QualifiedName]))
typeToSchema = def "typeToSchema" $
  doc "Convert a Hydra type definition into a named PDL schema together with its imports" $
  "cx" ~> "g" ~> "aliases" ~> "mod" ~> "typeDef" ~>
    "typ" <~ (Core.typeSchemeBody $ Packaging.typeDefinitionBody (var "typeDef")) $
    "res" <<~ (encodeType_ @@ var "cx" @@ var "g" @@ var "aliases" @@ var "typ") $
    "ptype" <~ (Eithers.either
      (lambda "schema" $ inject PDL._NamedSchemaType PDL._NamedSchemaType_typeref (var "schema"))
      (lambda "t" $ var "t")
      (var "res")) $
    "descr" <<~ (Annotations.getTypeDescription @@ var "cx" @@ var "g" @@ var "typ") $
    "anns" <~ (doc_ @@ var "descr") $
    "qname" <~ (pdlNameForElement @@ var "aliases" @@ false @@ Packaging.typeDefinitionName (var "typeDef")) $
    right (pair (record PDL._NamedSchema [
      PDL._NamedSchema_qualifiedName>>: var "qname",
      PDL._NamedSchema_type>>: var "ptype",
      PDL._NamedSchema_annotations>>: var "anns"])
      (list ([] :: [TypedTerm PDL.QualifiedName])))

-- | unexpectedE cx expected found = err cx $ "Expected " ++ expected ++ ", found: " ++ found
unexpectedE :: TypedTerm InferenceContext -> TypedTerm String -> TypedTerm String -> TypedTerm (Either Error a)
unexpectedE cx expected found = err cx (Strings.concat2 (string "Expected ") (Strings.concat2 expected (Strings.concat2 (string ", found: ") found)))

