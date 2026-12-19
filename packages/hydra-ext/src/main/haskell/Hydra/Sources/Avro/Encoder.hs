{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Avro.Encoder where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel hiding (Result)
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
import qualified Hydra.Core.Dsl.Errors                      as Error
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
import qualified Hydra.Sources.Kernel.Terms.Strip          as Strip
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
import qualified Data.Scientific                           as Sci
import qualified Data.Set                                  as S
import qualified Data.Maybe                                as Y

-- Additional imports
import qualified Hydra.Ext.Avro.Schema as Avro
import qualified Hydra.Core.Json.Model as JM
import qualified Hydra.Sources.Avro.Schema as AvroSchema
import qualified Hydra.Ext.Avro.Environment as AvroEnv

-- Local type aliases
type Result a = Either Error a
type HydraAvroAdapter = Adapter Type Avro.Schema Term JM.Value Error


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.ext.avro.encoder"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [
              ModuleName "hydra.core.annotations", ModuleName "hydra.core.coders", ModuleName "hydra.core.errors",
              ModuleName "hydra.core.extract.model", ModuleName "hydra.core.graph",
              ModuleName "hydra.core.json.model", ModuleName "hydra.core.lib.eithers",
              ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists",
              ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.logic",
              ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.optionals",
              ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.lib.sets",
              ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.model", ModuleName "hydra.core.strip",
              ModuleName "hydra.ext.avro.environment", ModuleName "hydra.ext.avro.schema"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Hydra-to-Avro encoder: converts Hydra types and terms to Avro schemas and JSON values")}
  where
    definitions = [
      toDefinition buildAvroField,
      toDefinition emptyEncodeEnvironment,
      toDefinition encodeType,
      toDefinition encodeTypeInner,
      toDefinition encodeTypeWithEnv,
      toDefinition enumAdapter,
      toDefinition err,
      toDefinition extractAnnotations,
      toDefinition floatAdapter,
      toDefinition floatValueToDouble,
      toDefinition foldFieldAdapters,
      toDefinition hydraAnnotationsToAvro,
      toDefinition hydraAvroAdapter,
      toDefinition hydraNameToAvroName,
      toDefinition integerAdapter,
      toDefinition integerValueToDouble,
      toDefinition literalAdapter,
      toDefinition localName,
      toDefinition nameNamespace,
      toDefinition namedTypeAdapter,
      toDefinition recordTermCoder,
      toDefinition termToJsonValue,
      toDefinition typeToName,
      toDefinition unionAsRecordAdapter]


avroEnvironmentNs :: ModuleName
avroEnvironmentNs = ModuleName "hydra.ext.avro.environment"

avroSchemaPhantomNs :: ModuleName
avroSchemaPhantomNs = ModuleName "hydra.ext.avro.schema"

buildAvroField :: TypedTermDefinition ((Name, HydraAvroAdapter) -> Avro.Field)
buildAvroField = define "buildAvroField" $
  doc "Build an Avro field from a name-adapter pair" $
  lambda "nameAd" $ lets [
    "name_">: Pairs.first (var "nameAd"),
    "ad">: Pairs.second (var "nameAd")] $
    record Avro._Field [
      Avro._Field_name>>: localName @@ var "name_",
      Avro._Field_doc>>: nothing,
      Avro._Field_type>>: Coders.adapterTarget (var "ad"),
      Avro._Field_default>>: nothing,
      Avro._Field_order>>: nothing,
      Avro._Field_aliases>>: nothing,
      Avro._Field_annotations>>: (Maps.empty :: TypedTerm (M.Map String JM.Value))]

emptyEncodeEnvironment :: TypedTermDefinition (M.Map Name Type -> AvroEnv.EncodeEnvironment)
emptyEncodeEnvironment = define "emptyEncodeEnvironment" $
  doc "Create an empty encode environment with the given type map" $
  lambda "typeMap" $
    record AvroEnv._EncodeEnvironment [
      AvroEnv._EncodeEnvironment_typeMap>>: var "typeMap",
      AvroEnv._EncodeEnvironment_emitted>>: (Maps.empty :: TypedTerm (M.Map Name HydraAvroAdapter))]

encodeType :: TypedTermDefinition (InferenceContext -> M.Map Name Type -> Name -> Result HydraAvroAdapter)
encodeType = define "encodeType" $
  doc "Encode a Hydra type to an Avro schema adapter, given the type map and a root name" $
  lambda "cx" $ lambda "typeMap" $ lambda "name_" $
    Eithers.map (lambda "adEnv" $ Pairs.first (var "adEnv"))
      (encodeTypeWithEnv @@ var "cx" @@ var "name_" @@ (emptyEncodeEnvironment @@ var "typeMap"))

encodeTypeInner :: TypedTermDefinition (InferenceContext -> Maybe Name -> Type -> AvroEnv.EncodeEnvironment -> Result (HydraAvroAdapter, AvroEnv.EncodeEnvironment))
encodeTypeInner = define "encodeTypeInner" $
  doc "Core encoding logic: recursively encode a Hydra type to an Avro schema" $
  lambda "cx" $ lambda "mName" $ lambda "typ" $ lambda "env" $ lets [
    "annResult">: extractAnnotations @@ var "typ",
    "annotations">: Pairs.first (var "annResult"),
    "bareType">: Pairs.second (var "annResult"),
    "simpleAdapter">: lambda "target" $ lambda "lossy" $ lambda "encode" $ lambda "decode" $
      right (pair
        (Coders.adapter (var "lossy") (var "typ") (var "target") (Coders.coder (var "encode") (var "decode")))
        (var "env"))] $
    match _Type (var "bareType") (Just (err @@ var "cx" @@ string "unsupported Hydra type for Avro encoding")) [
      _Type_unit>>: constant $
        var "simpleAdapter"
          @@ inject Avro._Schema Avro._Schema_primitive (injectUnit Avro._Primitive Avro._Primitive_null)
          @@ boolean False
          @@ (lambda "_t" $ right (injectUnit JM._Value JM._Value_null))
          @@ (lambda "_j" $ right Core.termUnit),
      _Type_literal>>: lambda "lt" $
        Eithers.map (lambda "ad" $ pair (var "ad") (var "env"))
          (literalAdapter @@ var "cx" @@ var "typ" @@ var "lt"),
      _Type_list>>: lambda "innerType" $
        Eithers.bind (encodeTypeInner @@ var "cx" @@ (nothing :: TypedTerm (Maybe Name)) @@ var "innerType" @@ var "env") (lambda "adEnv" $ lets [
          "innerAd">: Pairs.first (var "adEnv"),
          "env1">: Pairs.second (var "adEnv")] $
          right (pair
            (Coders.adapter (Coders.adapterIsLossy (var "innerAd")) (var "typ")
              (inject Avro._Schema Avro._Schema_array (record Avro._Array [
                Avro._Array_items>>: Coders.adapterTarget (var "innerAd")]))
              (Coders.coder
                (lambda "t" $
                  match _Term (var "t") Nothing [
                    _Term_list>>: lambda "elements" $
                      Eithers.map (lambda "jvs" $ inject JM._Value JM._Value_array (var "jvs"))
                        (Eithers.mapList (lambda "el" $ Coders.coderEncode (Coders.adapterCoder (var "innerAd")) @@ var "el") (var "elements"))])
                (lambda "j" $
                  match JM._Value (var "j") Nothing [
                    JM._Value_array>>: lambda "elements" $
                      Eithers.map (lambda "ts" $ Core.termList (var "ts"))
                        (Eithers.mapList (lambda "el" $ Coders.coderDecode (Coders.adapterCoder (var "innerAd")) @@ var "el") (var "elements"))])))
            (var "env1"))),
      _Type_map>>: lambda "mt" $ lets [
        "keyType">: project _MapType _MapType_keys @@ var "mt",
        "valType">: project _MapType _MapType_values @@ var "mt"] $
        match _Type (Strip.deannotateType @@ var "keyType")
          (Just (err @@ var "cx" @@ string "Avro maps require string keys")) [
          _Type_literal>>: lambda "lt" $
            match _LiteralType (var "lt") (Just (err @@ var "cx" @@ string "Avro maps require string keys")) [
              _LiteralType_string>>: constant $
                Eithers.bind (encodeTypeInner @@ var "cx" @@ (nothing :: TypedTerm (Maybe Name)) @@ var "valType" @@ var "env") (lambda "adEnv" $ lets [
                  "valAd">: Pairs.first (var "adEnv"),
                  "env1">: Pairs.second (var "adEnv")] $
                  right (pair
                    (Coders.adapter (Coders.adapterIsLossy (var "valAd")) (var "typ")
                      (inject Avro._Schema Avro._Schema_map (record Avro._Map [
                        Avro._Map_values>>: Coders.adapterTarget (var "valAd")]))
                      (Coders.coder
                        (lambda "t" $
                          match _Term (var "t") Nothing [
                            _Term_map>>: lambda "entries" $ lets [
                              "encodeEntry">: lambda "entry" $ lets [
                                "k">: Pairs.first (var "entry"),
                                "v">: Pairs.second (var "entry")] $
                                Eithers.bind (ExtractCore.string @@ Graph.emptyGraph @@ var "k") (lambda "kStr" $
                                Eithers.map (lambda "vJson" $ pair (var "kStr") (var "vJson"))
                                  (Coders.coderEncode (Coders.adapterCoder (var "valAd")) @@ var "v"))] $
                              Eithers.map (lambda "pairs" $ inject JM._Value JM._Value_object (var "pairs"))
                                (Eithers.mapList (var "encodeEntry") (Maps.toList (var "entries" :: TypedTerm (M.Map Term Term))))])
                        (lambda "j" $
                          match JM._Value (var "j") Nothing [
                            JM._Value_object>>: lambda "m" $ lets [
                              "decodeEntry">: lambda "entry" $ lets [
                                "k">: Pairs.first (var "entry"),
                                "v">: Pairs.second (var "entry")] $
                                Eithers.map (lambda "vTerm" $ pair (MetaTerms.stringLift (var "k")) (var "vTerm"))
                                  (Coders.coderDecode (Coders.adapterCoder (var "valAd")) @@ var "v")] $
                              Eithers.map (lambda "pairs" $ Core.termMap (Maps.fromList (var "pairs")))
                                (Eithers.mapList (var "decodeEntry") (var "m"))])))
                    (var "env1")))]],
      _Type_record>>: lambda "fieldTypes" $
        namedTypeAdapter @@ var "cx" @@ var "typ" @@ var "mName" @@ var "annotations" @@ var "fieldTypes" @@ var "env"
          @@ (lambda "avroFields" $ inject Avro._NamedType Avro._NamedType_record (record Avro._Record [
            Avro._Record_fields>>: var "avroFields"]))
          @@ recordTermCoder,
      _Type_union>>: lambda "fieldTypes" $ lets [
        "allUnit">: Lists.foldl
          (lambda "b" $ lambda "ft" $ Logic.and (var "b")
            (match _Type (project _FieldType _FieldType_type @@ var "ft") (Just (boolean False)) [
              _Type_unit>>: constant (boolean True)]))
          (boolean True) (var "fieldTypes")] $
        Logic.ifElse (var "allUnit")
          (enumAdapter @@ var "cx" @@ var "typ" @@ var "mName" @@ var "annotations" @@ var "fieldTypes" @@ var "env")
          (unionAsRecordAdapter @@ var "cx" @@ var "typ" @@ var "mName" @@ var "annotations" @@ var "fieldTypes" @@ var "env"),
      _Type_optional>>: lambda "innerType" $
        Eithers.bind (encodeTypeInner @@ var "cx" @@ (nothing :: TypedTerm (Maybe Name)) @@ var "innerType" @@ var "env") (lambda "adEnv" $ lets [
          "innerAd">: Pairs.first (var "adEnv"),
          "env1">: Pairs.second (var "adEnv")] $
          right (pair
            (Coders.adapter (Coders.adapterIsLossy (var "innerAd")) (var "typ")
              (inject Avro._Schema Avro._Schema_union (wrap Avro._Union (list [
                inject Avro._Schema Avro._Schema_primitive (injectUnit Avro._Primitive Avro._Primitive_null),
                Coders.adapterTarget (var "innerAd")])))
              (Coders.coder
                (lambda "t" $
                  match _Term (var "t") Nothing [
                    _Term_optional>>: lambda "ot" $
                      Optionals.match (var "ot") (right (injectUnit JM._Value JM._Value_null)) (lambda "inner" $ Coders.coderEncode (Coders.adapterCoder (var "innerAd")) @@ var "inner")])
                (lambda "j" $
                  match JM._Value (var "j") (Just (
                    Eithers.map (lambda "t" $ Core.termOptional (just (var "t")))
                      (Coders.coderDecode (Coders.adapterCoder (var "innerAd")) @@ var "j"))) [
                    JM._Value_null>>: constant (right (Core.termOptional nothing))])))
            (var "env1"))),
      _Type_wrap>>: lambda "inner" $
        encodeTypeInner @@ var "cx" @@ var "mName" @@ var "inner" @@ var "env",
      _Type_variable>>: lambda "name_" $
        Optionals.match (Maps.lookup (var "name_") (project AvroEnv._EncodeEnvironment AvroEnv._EncodeEnvironment_emitted @@ var "env" :: TypedTerm (M.Map Name HydraAvroAdapter))) (Optionals.match (Maps.lookup (var "name_") (project AvroEnv._EncodeEnvironment AvroEnv._EncodeEnvironment_typeMap @@ var "env" :: TypedTerm (M.Map Name Type))) (err @@ var "cx" @@ Strings.concat2 (string "referenced type not found: ") (unwrap _Name @@ var "name_")) (lambda "refType" $ encodeTypeInner @@ var "cx" @@ just (var "name_") @@ var "refType" @@ var "env")) (lambda "existingAd" $
            right (pair
              (Coders.adapterWithTarget (var "existingAd") (inject Avro._Schema Avro._Schema_reference (localName @@ var "name_")))
              (var "env")))
    ]

encodeTypeWithEnv :: TypedTermDefinition (InferenceContext -> Name -> AvroEnv.EncodeEnvironment -> Result (HydraAvroAdapter, AvroEnv.EncodeEnvironment))
encodeTypeWithEnv = define "encodeTypeWithEnv" $
  doc "Encode with full environment threading. Returns the adapter and updated environment" $
  lambda "cx" $ lambda "name_" $ lambda "env" $
    Optionals.match (Maps.lookup (var "name_") (project AvroEnv._EncodeEnvironment AvroEnv._EncodeEnvironment_typeMap @@ var "env" :: TypedTerm (M.Map Name Type))) (err @@ var "cx" @@ Strings.concat2 (string "type not found in type map: ") (Literals.printString (unwrap _Name @@ var "name_"))) (lambda "typ" $ encodeTypeInner @@ var "cx" @@ just (var "name_") @@ var "typ" @@ var "env")

enumAdapter :: TypedTermDefinition (InferenceContext -> Type -> Maybe Name -> M.Map Name Term -> [FieldType] -> AvroEnv.EncodeEnvironment -> Result (HydraAvroAdapter, AvroEnv.EncodeEnvironment))
enumAdapter = define "enumAdapter" $
  doc "Adapter for all-unit union types (enums)" $
  lambda "cx" $ lambda "typ" $ lambda "mName" $ lambda "annotations" $ lambda "fieldTypes" $ lambda "env0" $ lets [
    "symbols">: Lists.map (lambda "ft" $ localName @@ (project _FieldType _FieldType_name @@ var "ft")) (var "fieldTypes"),
    "typeName">: Optionals.withDefault (typeToName @@ var "typ") (var "mName"),
    "avroAnnotations">: hydraAnnotationsToAvro @@ var "annotations",
    "avroSchema">: inject Avro._Schema Avro._Schema_named (record Avro._Named [
      Avro._Named_name>>: localName @@ var "typeName",
      Avro._Named_namespace>>: nameNamespace @@ var "typeName",
      Avro._Named_aliases>>: nothing,
      Avro._Named_doc>>: nothing,
      Avro._Named_type>>: inject Avro._NamedType Avro._NamedType_enum (record Avro._Enum [
        Avro._Enum_symbols>>: var "symbols",
        Avro._Enum_default>>: nothing]),
      Avro._Named_annotations>>: var "avroAnnotations"]),
    "adapter_">: Coders.adapter (boolean False) (var "typ") (var "avroSchema")
      (Coders.coder
        (lambda "t" $
          match _Term (var "t") (Just (left (Error.errorOther (Error.otherError (string "expected union term for enum"))))) [
            _Term_inject>>: lambda "inj" $ lets [
              "fname">: project _Injection _Injection_field @@ var "inj"] $
              right (inject JM._Value JM._Value_string (localName @@ (project _Field _Field_name @@ var "fname")))])
        (lambda "j" $
          match JM._Value (var "j") Nothing [
            JM._Value_string>>: lambda "s" $
              right (Core.termInject (Core.injection (var "typeName") (Core.field (Core.name (var "s")) Core.termUnit)))])),
    "env1">: record AvroEnv._EncodeEnvironment [
      AvroEnv._EncodeEnvironment_typeMap>>: project AvroEnv._EncodeEnvironment AvroEnv._EncodeEnvironment_typeMap @@ var "env0",
      AvroEnv._EncodeEnvironment_emitted>>: Maps.insert (var "typeName") (var "adapter_")
        (project AvroEnv._EncodeEnvironment AvroEnv._EncodeEnvironment_emitted @@ var "env0" :: TypedTerm (M.Map Name HydraAvroAdapter))]] $
    right (pair (var "adapter_") (var "env1"))

err :: TypedTermDefinition (InferenceContext -> String -> Result a)
err = define "err" $
  doc "Construct an error result with a message in context" $
  lambda "cx" $ lambda "msg" $
    left (Error.errorOther $ Error.otherError (var "msg"))

extractAnnotations :: TypedTermDefinition (Type -> (M.Map Name Term, Type))
extractAnnotations = define "extractAnnotations" $
  doc "Extract annotations from a potentially annotated type" $
  lambda "typ" $
    match _Type (var "typ") (Just (pair (Maps.empty :: TypedTerm (M.Map Name Term)) (var "typ"))) [
      _Type_annotated>>: lambda "at" $ lets [
        "inner">: project _AnnotatedType _AnnotatedType_body @@ var "at",
        "anns">: Annotations.getAnnotationMap @@ (project _AnnotatedType _AnnotatedType_annotation @@ var "at"),
        "innerResult">: extractAnnotations @@ var "inner",
        "innerAnns">: Pairs.first (var "innerResult"),
        "bareType">: Pairs.second (var "innerResult")] $
        pair (Maps.union (var "anns") (var "innerAnns") :: TypedTerm (M.Map Name Term)) (var "bareType")]

floatAdapter :: TypedTermDefinition (InferenceContext -> Type -> FloatType -> Result HydraAvroAdapter)
floatAdapter = define "floatAdapter" $
  doc "Create an adapter for float types" $
  lambda "cx" $ lambda "typ" $ lambda "ft" $ lets [
    "simple">: lambda "target" $ lambda "lossy" $ lambda "encode" $ lambda "decode" $
      right (Coders.adapter (var "lossy") (var "typ") (var "target") (Coders.coder (var "encode") (var "decode")))] $
    match _FloatType (var "ft") (Just $
      var "simple"
        @@ inject Avro._Schema Avro._Schema_primitive (injectUnit Avro._Primitive Avro._Primitive_double)
        @@ boolean True
        @@ (lambda "t" $
          match _Term (var "t") Nothing [
            _Term_literal>>: lambda "lit" $
              match _Literal (var "lit") Nothing [
                _Literal_float>>: lambda "fv" $ right (inject JM._Value JM._Value_number (floatValueToDouble @@ var "fv"))]])
        @@ (lambda "j" $
          match JM._Value (var "j") Nothing [
            JM._Value_number>>: lambda "d" $ right (Core.termLiteral (Core.literalFloat (Core.floatValueFloat64 (Literals.decimalToFloat64 (var "d")))))])) [
    _FloatType_float32>>: constant $
      var "simple"
        @@ inject Avro._Schema Avro._Schema_primitive (injectUnit Avro._Primitive Avro._Primitive_float)
        @@ boolean False
        @@ (lambda "t" $
          Eithers.map (lambda "f" $ inject JM._Value JM._Value_number (Literals.float32ToDecimal (var "f")))
            (ExtractCore.float32 @@ Graph.emptyGraph @@ var "t"))
        @@ (lambda "j" $
          match JM._Value (var "j") Nothing [
            JM._Value_number>>: lambda "d" $ right (Core.termLiteral (Core.literalFloat (Core.floatValueFloat32 (Literals.decimalToFloat32 (var "d")))))]),
    _FloatType_float64>>: constant $
      var "simple"
        @@ inject Avro._Schema Avro._Schema_primitive (injectUnit Avro._Primitive Avro._Primitive_double)
        @@ boolean False
        @@ (lambda "t" $
          Eithers.map (lambda "d" $ inject JM._Value JM._Value_number (Literals.float64ToDecimal (var "d")))
            (ExtractCore.float64 @@ Graph.emptyGraph @@ var "t"))
        @@ (lambda "j" $
          match JM._Value (var "j") Nothing [
            JM._Value_number>>: lambda "d" $ right (Core.termLiteral (Core.literalFloat (Core.floatValueFloat64 (Literals.decimalToFloat64 (var "d")))))])]

floatValueToDouble :: TypedTermDefinition (FloatValue -> Sci.Scientific)
floatValueToDouble = define "floatValueToDouble" $
  doc "Convert any float value to a JSON decimal number" $
  lambda "fv" $
    match _FloatValue (var "fv") Nothing [
      _FloatValue_float32>>: lambda "f" $ Literals.float32ToDecimal (var "f"),
      _FloatValue_float64>>: lambda "d" $ Literals.float64ToDecimal (var "d")]

foldFieldAdapters :: TypedTermDefinition (InferenceContext -> [FieldType] -> AvroEnv.EncodeEnvironment -> Result ([(Name, HydraAvroAdapter)], AvroEnv.EncodeEnvironment))
foldFieldAdapters = define "foldFieldAdapters" $
  doc "Fold over field types, building adapters and threading the environment" $
  lambda "cx" $ lambda "fieldTypes" $ lambda "env0" $
    Lists.foldl
      (lambda "acc" $ lambda "ft" $
        Eithers.bind (var "acc") (lambda "accPair" $ lets [
          "soFar">: Pairs.first (var "accPair"),
          "env1">: Pairs.second (var "accPair"),
          "fname">: project _FieldType _FieldType_name @@ var "ft",
          "ftype">: project _FieldType _FieldType_type @@ var "ft"] $
          Eithers.bind (encodeTypeInner @@ var "cx" @@ (nothing :: TypedTerm (Maybe Name)) @@ var "ftype" @@ var "env1") (lambda "adEnv" $ lets [
            "ad">: Pairs.first (var "adEnv"),
            "env2">: Pairs.second (var "adEnv")] $
            right (pair (Lists.concat2 (var "soFar") (list [pair (var "fname") (var "ad")])) (var "env2")))))
      (right (pair (Phantoms.list emptyFieldAdapters) (var "env0")))
      (var "fieldTypes")
  where
    emptyFieldAdapters :: [TypedTerm (Name, HydraAvroAdapter)]
    emptyFieldAdapters = []

hydraAnnotationsToAvro :: TypedTermDefinition (M.Map Name Term -> M.Map String JM.Value)
hydraAnnotationsToAvro = define "hydraAnnotationsToAvro" $
  doc "Convert Hydra annotations to Avro annotation map" $
  lambda "anns" $
    (Maps.fromList (Lists.map
      (lambda "entry" $ lets [
        "k">: Pairs.first (var "entry"),
        "v">: Pairs.second (var "entry")] $
        pair (unwrap _Name @@ var "k") (termToJsonValue @@ var "v"))
      (Maps.toList (var "anns" :: TypedTerm (M.Map Name Term)))) :: TypedTerm (M.Map String JM.Value))

hydraAvroAdapter :: TypedTermDefinition (InferenceContext -> M.Map Name Type -> Type -> Result HydraAvroAdapter)
hydraAvroAdapter = define "hydraAvroAdapter" $
  doc "Encode a single type without a type map (for simple/anonymous types)" $
  lambda "cx" $ lambda "typeMap" $ lambda "typ" $
    Eithers.map (lambda "adEnv" $ Pairs.first (var "adEnv"))
      (encodeTypeInner @@ var "cx" @@ (nothing :: TypedTerm (Maybe Name)) @@ var "typ" @@ (emptyEncodeEnvironment @@ var "typeMap"))

hydraNameToAvroName :: TypedTermDefinition (Name -> (String, Maybe String))
hydraNameToAvroName = define "hydraNameToAvroName" $
  doc "Convert a Hydra Name to an Avro qualified name (local name, optional namespace)" $
  lambda "name_" $
    pair (localName @@ var "name_") (nameNamespace @@ var "name_")

integerAdapter :: TypedTermDefinition (InferenceContext -> Type -> IntegerType -> Result HydraAvroAdapter)
integerAdapter = define "integerAdapter" $
  doc "Create an adapter for integer types" $
  lambda "cx" $ lambda "typ" $ lambda "it" $ lets [
    "simple">: lambda "target" $ lambda "lossy" $ lambda "encode" $ lambda "decode" $
      right (Coders.adapter (var "lossy") (var "typ") (var "target") (Coders.coder (var "encode") (var "decode")))] $
    match _IntegerType (var "it") (Just $
      var "simple"
        @@ inject Avro._Schema Avro._Schema_primitive (injectUnit Avro._Primitive Avro._Primitive_long)
        @@ boolean True
        @@ (lambda "t" $
          match _Term (var "t") Nothing [
            _Term_literal>>: lambda "lit" $
              match _Literal (var "lit") Nothing [
                _Literal_integer>>: lambda "iv" $ right (inject JM._Value JM._Value_number (integerValueToDouble @@ var "iv"))]])
        @@ (lambda "j" $
          match JM._Value (var "j") Nothing [
            JM._Value_number>>: lambda "d" $ right (Core.termLiteral (Core.literalInteger (Core.integerValueInt64 (Literals.bigintToInt64 (Literals.decimalToBigint (var "d"))))))])) [
    _IntegerType_int32>>: constant $
      var "simple"
        @@ inject Avro._Schema Avro._Schema_primitive (injectUnit Avro._Primitive Avro._Primitive_int)
        @@ boolean False
        @@ (lambda "t" $
          Eithers.map (lambda "i" $ inject JM._Value JM._Value_number (Literals.bigintToDecimal (Literals.int32ToBigint (var "i"))))
            (ExtractCore.int32 @@ Graph.emptyGraph @@ var "t"))
        @@ (lambda "j" $
          match JM._Value (var "j") Nothing [
            JM._Value_number>>: lambda "d" $ right (Core.termLiteral (Core.literalInteger (Core.integerValueInt32 (Literals.bigintToInt32 (Literals.decimalToBigint (var "d"))))))]),
    _IntegerType_int64>>: constant $
      var "simple"
        @@ inject Avro._Schema Avro._Schema_primitive (injectUnit Avro._Primitive Avro._Primitive_long)
        @@ boolean False
        @@ (lambda "t" $
          Eithers.map (lambda "i" $ inject JM._Value JM._Value_number (Literals.bigintToDecimal (Literals.int64ToBigint (var "i"))))
            (ExtractCore.int64 @@ Graph.emptyGraph @@ var "t"))
        @@ (lambda "j" $
          match JM._Value (var "j") Nothing [
            JM._Value_number>>: lambda "d" $ right (Core.termLiteral (Core.literalInteger (Core.integerValueInt64 (Literals.bigintToInt64 (Literals.decimalToBigint (var "d"))))))])]

integerValueToDouble :: TypedTermDefinition (IntegerValue -> Sci.Scientific)
integerValueToDouble = define "integerValueToDouble" $
  doc "Convert any integer value to a JSON decimal number" $
  lambda "iv" $
    match _IntegerValue (var "iv") Nothing [
      _IntegerValue_bigint>>: lambda "i" $ Literals.bigintToDecimal (var "i"),
      _IntegerValue_int8>>: lambda "i" $ Literals.bigintToDecimal (Literals.int8ToBigint (var "i")),
      _IntegerValue_int16>>: lambda "i" $ Literals.bigintToDecimal (Literals.int16ToBigint (var "i")),
      _IntegerValue_int32>>: lambda "i" $ Literals.bigintToDecimal (Literals.int32ToBigint (var "i")),
      _IntegerValue_int64>>: lambda "i" $ Literals.bigintToDecimal (Literals.int64ToBigint (var "i")),
      _IntegerValue_uint8>>: lambda "i" $ Literals.bigintToDecimal (Literals.uint8ToBigint (var "i")),
      _IntegerValue_uint16>>: lambda "i" $ Literals.bigintToDecimal (Literals.uint16ToBigint (var "i")),
      _IntegerValue_uint32>>: lambda "i" $ Literals.bigintToDecimal (Literals.uint32ToBigint (var "i")),
      _IntegerValue_uint64>>: lambda "i" $ Literals.bigintToDecimal (Literals.uint64ToBigint (var "i"))]

jsonModelNs :: ModuleName
jsonModelNs = ModuleName "hydra.core.json.model"

literalAdapter :: TypedTermDefinition (InferenceContext -> Type -> LiteralType -> Result HydraAvroAdapter)
literalAdapter = define "literalAdapter" $
  doc "Create an adapter for literal types" $
  lambda "cx" $ lambda "typ" $ lambda "lt" $ lets [
    "simple">: lambda "target" $ lambda "lossy" $ lambda "encode" $ lambda "decode" $
      right (Coders.adapter (var "lossy") (var "typ") (var "target") (Coders.coder (var "encode") (var "decode")))] $
    match _LiteralType (var "lt") Nothing [
      _LiteralType_boolean>>: constant $
        var "simple"
          @@ inject Avro._Schema Avro._Schema_primitive (injectUnit Avro._Primitive Avro._Primitive_boolean)
          @@ boolean False
          @@ (lambda "t" $
            match _Term (var "t") Nothing [
              _Term_literal>>: lambda "lit" $
                match _Literal (var "lit") Nothing [
                  _Literal_boolean>>: lambda "b" $ right (inject JM._Value JM._Value_boolean (var "b"))]])
          @@ (lambda "j" $
            match JM._Value (var "j") Nothing [
              JM._Value_boolean>>: lambda "b" $ right (Core.termLiteral (Core.literalBoolean (var "b")))]),
      _LiteralType_string>>: constant $
        var "simple"
          @@ inject Avro._Schema Avro._Schema_primitive (injectUnit Avro._Primitive Avro._Primitive_string)
          @@ boolean False
          @@ (lambda "t" $
            match _Term (var "t") Nothing [
              _Term_literal>>: lambda "lit" $
                match _Literal (var "lit") Nothing [
                  _Literal_string>>: lambda "s" $ right (inject JM._Value JM._Value_string (var "s"))]])
          @@ (lambda "j" $
            match JM._Value (var "j") Nothing [
              JM._Value_string>>: lambda "s" $ right (Core.termLiteral (Core.literalString (var "s")))]),
      _LiteralType_binary>>: constant $
        var "simple"
          @@ inject Avro._Schema Avro._Schema_primitive (injectUnit Avro._Primitive Avro._Primitive_bytes)
          @@ boolean False
          @@ (lambda "t" $
            match _Term (var "t") Nothing [
              _Term_literal>>: lambda "lit" $
                match _Literal (var "lit") Nothing [
                  _Literal_binary>>: lambda "b" $ right (inject JM._Value JM._Value_string (Literals.binaryToBase64 (var "b")))]])
          @@ (lambda "j" $
            match JM._Value (var "j") Nothing [
              JM._Value_string>>: lambda "s" $ right (Core.termLiteral (Core.literalBinary (Literals.base64ToBinary (var "s"))))]),
      _LiteralType_integer>>: lambda "it" $ integerAdapter @@ var "cx" @@ var "typ" @@ var "it",
      _LiteralType_float>>: lambda "ft" $ floatAdapter @@ var "cx" @@ var "typ" @@ var "ft"]

localName :: TypedTermDefinition (Name -> String)
localName = define "localName" $
  doc "Extract the local part of a qualified name" $
  lambda "name_" $ lets [
    "s">: unwrap _Name @@ var "name_",
    "parts">: Strings.splitOn (string ".") (var "s")] $
    Optionals.withDefault (var "s") (Lists.last (var "parts"))

nameNamespace :: TypedTermDefinition (Name -> Maybe String)
nameNamespace = define "nameNamespace" $
  doc "Extract the namespace from a qualified name, if any" $
  lambda "name_" $ lets [
    "s">: unwrap _Name @@ var "name_",
    "parts">: Strings.splitOn (string ".") (var "s")] $
    Logic.ifElse (Equality.equal (Lists.length (var "parts")) (int32 1))
      nothing
      (Optionals.map (lambda "ps" $ Strings.join (string ".") (var "ps")) (Lists.init (var "parts")))

namedTypeAdapter :: TypedTermDefinition (InferenceContext -> Type -> Maybe Name -> M.Map Name Term -> [FieldType] -> AvroEnv.EncodeEnvironment
  -> ([Avro.Field] -> Avro.NamedType)
  -> (InferenceContext -> Name -> [(Name, HydraAvroAdapter)]
      -> (Term -> Result JM.Value, JM.Value -> Result Term))
  -> Result (HydraAvroAdapter, AvroEnv.EncodeEnvironment))
namedTypeAdapter = define "namedTypeAdapter" $
  doc "Build a named type adapter (shared between record and union-as-record)" $
  lambda "cx" $ lambda "typ" $ lambda "mName" $ lambda "annotations" $ lambda "fieldTypes" $ lambda "env0"
    $ lambda "mkNamedType" $ lambda "mkCoder" $ lets [
    "typeName">: Optionals.withDefault (typeToName @@ var "typ") (var "mName")] $
    Optionals.match (Maps.lookup (var "typeName") (project AvroEnv._EncodeEnvironment AvroEnv._EncodeEnvironment_emitted @@ var "env0" :: TypedTerm (M.Map Name HydraAvroAdapter))) (Eithers.bind (foldFieldAdapters @@ var "cx" @@ var "fieldTypes" @@ var "env0") (lambda "faResult" $ lets [
        "fieldAdapters">: Pairs.first (var "faResult"),
        "env1">: Pairs.second (var "faResult"),
        "avroFields">: Lists.map (asTerm buildAvroField) (var "fieldAdapters"),
        "avroAnnotations">: hydraAnnotationsToAvro @@ var "annotations",
        "avroSchema">: inject Avro._Schema Avro._Schema_named (record Avro._Named [
          Avro._Named_name>>: localName @@ var "typeName",
          Avro._Named_namespace>>: nameNamespace @@ var "typeName",
          Avro._Named_aliases>>: nothing,
          Avro._Named_doc>>: nothing,
          Avro._Named_type>>: var "mkNamedType" @@ var "avroFields",
          Avro._Named_annotations>>: var "avroAnnotations"]),
        "lossy">: Lists.foldl (lambda "b" $ lambda "fa" $ Logic.or (var "b") (Coders.adapterIsLossy (Pairs.second (var "fa"))))
          (boolean False) (var "fieldAdapters"),
        "coderPair">: var "mkCoder" @@ var "cx" @@ var "typeName" @@ var "fieldAdapters",
        "encodeFn">: Pairs.first (var "coderPair"),
        "decodeFn">: Pairs.second (var "coderPair"),
        "adapter_">: Coders.adapter (var "lossy") (var "typ") (var "avroSchema") (Coders.coder (var "encodeFn") (var "decodeFn")),
        "env2">: record AvroEnv._EncodeEnvironment [
          AvroEnv._EncodeEnvironment_typeMap>>: project AvroEnv._EncodeEnvironment AvroEnv._EncodeEnvironment_typeMap @@ var "env1",
          AvroEnv._EncodeEnvironment_emitted>>: Maps.insert (var "typeName") (var "adapter_")
            (project AvroEnv._EncodeEnvironment AvroEnv._EncodeEnvironment_emitted @@ var "env1" :: TypedTerm (M.Map Name HydraAvroAdapter))]] $
        right (pair (var "adapter_") (var "env2")))) (lambda "existingAd" $ right (pair (var "existingAd") (var "env0")))

recordTermCoder :: TypedTermDefinition (InferenceContext -> Name -> [(Name, HydraAvroAdapter)]
  -> (Term -> Result JM.Value, JM.Value -> Result Term))
recordTermCoder = define "recordTermCoder" $
  doc "Build a record term coder from field adapters" $
  lambda "cx" $ lambda "typeName" $ lambda "fieldAdapters" $ lets [
    "encode">: lambda "term" $
      match _Term (var "term") (Just (err @@ var "cx" @@ string "expected record term")) [
        _Term_record>>: lambda "rec" $ lets [
          "fields">: project _Record _Record_fields @@ var "rec",
          "fieldMap">: (Maps.fromList (Lists.map (lambda "f" $ pair (project _Field _Field_name @@ var "f") (project _Field _Field_term @@ var "f")) (var "fields")) :: TypedTerm (M.Map Name Term)),
          "encodeField">: lambda "nameAd" $ lets [
            "fname">: Pairs.first (var "nameAd"),
            "ad">: Pairs.second (var "nameAd"),
            "fTerm">: Optionals.withDefault Core.termUnit (Maps.lookup (var "fname") (var "fieldMap" :: TypedTerm (M.Map Name Term)))] $
            Eithers.map (lambda "jv" $ pair (localName @@ var "fname") (var "jv"))
              (Coders.coderEncode (Coders.adapterCoder (var "ad")) @@ var "fTerm")] $
          Eithers.map (lambda "pairs" $ inject JM._Value JM._Value_object (var "pairs"))
            (Eithers.mapList (var "encodeField") (var "fieldAdapters"))],
    "decode">: lambda "json" $
      match JM._Value (var "json") (Just (err @@ var "cx" @@ string "expected JSON object")) [
        JM._Value_object>>: lambda "m" $ lets [
          "mm">: (Maps.fromList (var "m") :: TypedTerm (M.Map String JM.Value)),
          "decodeField">: lambda "nameAd" $ lets [
            "fname">: Pairs.first (var "nameAd"),
            "ad">: Pairs.second (var "nameAd"),
            "jv">: Optionals.withDefault (injectUnit JM._Value JM._Value_null) (Maps.lookup (localName @@ var "fname") (var "mm" :: TypedTerm (M.Map String JM.Value)))] $
            Eithers.map (lambda "t" $ Core.field (var "fname") (var "t"))
              (Coders.coderDecode (Coders.adapterCoder (var "ad")) @@ var "jv")] $
          Eithers.map (lambda "fields" $ Core.termRecord (Core.record (var "typeName") (var "fields")))
            (Eithers.mapList (var "decodeField") (var "fieldAdapters"))]] $
    pair (var "encode") (var "decode")

termToJsonValue :: TypedTermDefinition (Term -> JM.Value)
termToJsonValue = define "termToJsonValue" $
  doc "Convert a Hydra term to a JSON value (for annotation values)" $
  lambda "term" $
    match _Term (var "term") (Just (inject JM._Value JM._Value_string (string "<term>"))) [
      _Term_literal>>: lambda "lit" $
        match _Literal (var "lit") Nothing [
          _Literal_string>>: lambda "s" $ inject JM._Value JM._Value_string (var "s"),
          _Literal_boolean>>: lambda "b" $ inject JM._Value JM._Value_boolean (var "b"),
          _Literal_integer>>: lambda "iv" $ inject JM._Value JM._Value_number (integerValueToDouble @@ var "iv"),
          _Literal_float>>: lambda "fv" $ inject JM._Value JM._Value_number (floatValueToDouble @@ var "fv"),
          _Literal_binary>>: lambda "b" $ inject JM._Value JM._Value_string (Literals.binaryToBase64 (var "b"))],
      _Term_list>>: lambda "ts" $
        inject JM._Value JM._Value_array (Lists.map (asTerm termToJsonValue) (var "ts")),
      _Term_map>>: lambda "m" $
        inject JM._Value JM._Value_object ((Lists.map
          (lambda "entry" $ lets [
            "k">: Pairs.first (var "entry"),
            "v">: Pairs.second (var "entry")] $
            pair
              (match _Term (var "k") (Just (string "<key>")) [
                _Term_literal>>: lambda "kl" $
                  match _Literal (var "kl") (Just (string "<key>")) [
                    _Literal_string>>: lambda "s" $ var "s"]])
              (termToJsonValue @@ var "v"))
          (Maps.toList (var "m" :: TypedTerm (M.Map Term Term))))),
      _Term_record>>: lambda "rec" $
        Logic.ifElse (Lists.isEmpty (project _Record _Record_fields @@ var "rec"))
          (injectUnit JM._Value JM._Value_null)
          (inject JM._Value JM._Value_string (string "<record>"))]

typeToName :: TypedTermDefinition (Type -> Name)
typeToName = define "typeToName" $
  doc "Generate a default name for an anonymous type" $
  lambda "t" $
    match _Type (Strip.deannotateType @@ var "t") (Just (Core.name (string "Unknown"))) [
      _Type_record>>: constant $ Core.name (string "Record"),
      _Type_union>>: constant $ Core.name (string "Union")]

unionAsRecordAdapter :: TypedTermDefinition (InferenceContext -> Type -> Maybe Name -> M.Map Name Term -> [FieldType] -> AvroEnv.EncodeEnvironment -> Result (HydraAvroAdapter, AvroEnv.EncodeEnvironment))
unionAsRecordAdapter = define "unionAsRecordAdapter" $
  doc "Adapter for general unions (encoded as records with optional fields)" $
  lambda "cx" $ lambda "typ" $ lambda "mName" $ lambda "annotations" $ lambda "fieldTypes" $ lambda "env0" $
    Eithers.bind (foldFieldAdapters @@ var "cx" @@ var "fieldTypes" @@ var "env0") (lambda "faResult" $ lets [
      "fieldAdapters">: Pairs.first (var "faResult"),
      "env1">: Pairs.second (var "faResult"),
      "avroFields">: Lists.map
        (lambda "nameAd" $ lets [
          "fname">: Pairs.first (var "nameAd"),
          "ad">: Pairs.second (var "nameAd")] $
          record Avro._Field [
            Avro._Field_name>>: localName @@ var "fname",
            Avro._Field_doc>>: nothing,
            Avro._Field_type>>: inject Avro._Schema Avro._Schema_union (wrap Avro._Union (list [
              inject Avro._Schema Avro._Schema_primitive (injectUnit Avro._Primitive Avro._Primitive_null),
              Coders.adapterTarget (var "ad")])),
            Avro._Field_default>>: just (injectUnit JM._Value JM._Value_null),
            Avro._Field_order>>: nothing,
            Avro._Field_aliases>>: nothing,
            Avro._Field_annotations>>: (Maps.empty :: TypedTerm (M.Map String JM.Value))])
        (var "fieldAdapters"),
      "typeName">: Optionals.withDefault (typeToName @@ var "typ") (var "mName"),
      "avroAnnotations">: hydraAnnotationsToAvro @@ var "annotations",
      "avroSchema">: inject Avro._Schema Avro._Schema_named (record Avro._Named [
        Avro._Named_name>>: localName @@ var "typeName",
        Avro._Named_namespace>>: nameNamespace @@ var "typeName",
        Avro._Named_aliases>>: nothing,
        Avro._Named_doc>>: nothing,
        Avro._Named_type>>: inject Avro._NamedType Avro._NamedType_record (record Avro._Record [
          Avro._Record_fields>>: var "avroFields"]),
        Avro._Named_annotations>>: var "avroAnnotations"]),
      "adapter_">: Coders.adapter (boolean True) (var "typ") (var "avroSchema")
        (Coders.coder
          (lambda "t" $
            match _Term (var "t") (Just (left (Error.errorOther (Error.otherError (string "expected union term"))))) [
              _Term_inject>>: lambda "inj" $ lets [
                "activeName">: project _Field _Field_name @@ (project _Injection _Injection_field @@ var "inj"),
                "activeValue">: project _Field _Field_term @@ (project _Injection _Injection_field @@ var "inj"),
                "encodePair">: lambda "nameAd" $ lets [
                  "fname">: Pairs.first (var "nameAd"),
                  "ad">: Pairs.second (var "nameAd")] $
                  Logic.ifElse (Core.equalName_ (var "fname") (var "activeName"))
                    (Eithers.map (lambda "jv" $ pair (localName @@ var "fname") (var "jv"))
                      (Coders.coderEncode (Coders.adapterCoder (var "ad")) @@ var "activeValue"))
                    (right (pair (localName @@ var "fname") (injectUnit JM._Value JM._Value_null)))] $
                Eithers.map (lambda "pairs" $ inject JM._Value JM._Value_object (var "pairs"))
                  (Eithers.mapList (var "encodePair") (var "fieldAdapters"))])
          (lambda "j" $
            match JM._Value (var "j") (Just (left (Error.errorOther (Error.otherError (string "expected JSON object for union-as-record"))))) [
              JM._Value_object>>: lambda "m" $ lets [
                "mm">: (Maps.fromList (var "m") :: TypedTerm (M.Map String JM.Value)),
                "findActive">: lambda "remaining" $
                  Optionals.match (Lists.uncons (var "remaining")) (left (Error.errorOther (Error.otherError (string "no non-null field in union record")))) (lambda "p" $ lets [
                      "head_">: Pairs.first (var "p"),
                      "rest_">: Pairs.second (var "p"),
                      "fname">: Pairs.first (var "head_"),
                      "ad">: Pairs.second (var "head_"),
                      "mjv">: Maps.lookup (localName @@ var "fname") (var "mm" :: TypedTerm (M.Map String JM.Value))] $
                      Optionals.match (var "mjv") (var "findActive" @@ var "rest_") (lambda "jv" $
                          match JM._Value (var "jv") (Just (
                            Eithers.map (lambda "t" $ Core.termInject (Core.injection (var "typeName") (Core.field (var "fname") (var "t"))))
                              (Coders.coderDecode (Coders.adapterCoder (var "ad")) @@ var "jv"))) [
                            JM._Value_null>>: constant (var "findActive" @@ var "rest_")]))] $
                var "findActive" @@ var "fieldAdapters"])),
      "env2">: record AvroEnv._EncodeEnvironment [
        AvroEnv._EncodeEnvironment_typeMap>>: project AvroEnv._EncodeEnvironment AvroEnv._EncodeEnvironment_typeMap @@ var "env1",
        AvroEnv._EncodeEnvironment_emitted>>: Maps.insert (var "typeName") (var "adapter_")
          (project AvroEnv._EncodeEnvironment AvroEnv._EncodeEnvironment_emitted @@ var "env1" :: TypedTerm (M.Map Name HydraAvroAdapter))]] $
      right (pair (var "adapter_") (var "env2")))
