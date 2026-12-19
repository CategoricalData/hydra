module Hydra.Sources.Other.Atlas where

-- Standard imports for type-level sources outside of the kernel
import           Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Dsl.Annotations
import           Hydra.Core.Overlay.Haskell.Bootstrap
import           Hydra.Core.Overlay.Haskell.Dsl.Types                 ((>:))
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types                 as T
import qualified Hydra.Sources.Kernel.Types.Core as Core
import qualified Data.List                       as L
import qualified Data.Map                        as M
import qualified Data.Set                        as S
import qualified Data.Maybe                      as Y

-- Additional imports
import qualified Hydra.Sources.Xml.Schema    as XmlSchema


ns :: ModuleName
ns = ModuleName "hydra.ext.atlas"

define :: String -> Type -> TypeDefinition
define = defineType ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = (DefinitionType <$> definitions),
            moduleDependencies = unqualifiedDep <$> [
              ModuleName "hydra.rdf.xml.schema"],
            moduleMetadata = descriptionMetadata (Just ("The Apache Atlas meta-model\n" ++
      "Based on the the org.apache.atlas.model package in the master branch as of 2022-06-01\n" ++
      "  https://github.com/apache/atlas/tree/master/intg/src/main/java/org/apache/atlas/model"))}
  where
    definitions = [
      atlasAttribute,
      atlasAttributeDefCardinality,
      atlasAttributeDefIndexType,
      atlasBaseType,
      atlasConstraint,
      atlasEntity,
      atlasRelationshipAttribute,
      atlasStruct,
      typeCategory]

atlas :: String -> Type
atlas = typeref ns

atlasAttribute :: TypeDefinition
atlasAttribute = define "AtlasAttributeDef" $
  doc "class that captures details of a struct-attribute." $
  T.record [
    "name">: T.optional T.string,
    "typeName">: T.optional T.string,
    "isOptional">: T.boolean,
    "cardinality">: T.optional $ atlas "AtlasAttributeDefCardinality",
    "valuesMinCount">: T.int32,
    "valuesMaxCount">: T.int32,
    "isUnique">: T.boolean,
    "isIndexable">: T.boolean,
    "includeInNotification">: T.boolean,
    "defaultValue">: T.optional T.string,
    "description">: T.optional T.string,
    "searchWeight">: T.int32,
    "indexType">: T.optional $ atlas "AtlasAttributeDefIndexType",
    "constraints">: T.list $ atlas "AtlasConstraintDef",
    "options">: T.map T.string T.string,
    "displayName">: T.optional T.string]

atlasAttributeDefCardinality :: TypeDefinition
atlasAttributeDefCardinality = define "AtlasAttributeDefCardinality" $
  doc "The cardinality of an Atlas attribute: single-valued, a list, or a set" $
  T.enum ["single", "list", "set"]

atlasAttributeDefIndexType :: TypeDefinition
atlasAttributeDefIndexType = define "AtlasAttributeDefIndexType" $
  doc "The index type of an Atlas attribute" $
  T.enum ["default", "string"]

atlasBaseType :: TypeDefinition
atlasBaseType = define "AtlasBaseTypeDef" $
  doc "Base class that captures common-attributes for all Atlas types." $
  T.record [
    "category">: T.optional $ atlas "TypeCategory",
    "guid">: T.optional T.string,
    "createdBy">: T.optional T.string,
    "updatedBy">: T.optional T.string,
    "createTime">: T.optional $ xsd "DateTime",
    "updateTime">: T.optional $ xsd "DateTime",
    "version">: T.optional T.int64,
    "name">: T.optional T.string,
    "description">: T.optional T.string,
    "typeVersion">: T.optional T.string,
    "serviceType">: T.optional T.string,
    "options">: T.map T.string T.string]

atlasConstraint :: TypeDefinition
atlasConstraint = define "AtlasConstraintDef" $
  doc "class that captures details of a constraint." $
  T.record [
    "type">: T.optional T.string,
    "params">: T.map T.string T.string] -- Map<String, Object>

atlasEntity :: TypeDefinition
atlasEntity = define "AtlasEntityDef" $
  doc "class that captures details of a entity-type." $
  T.record [
    "asAtlasStruct">: atlas "AtlasStructDef",

    "superTypes">:
      T.set T.string,

    "subTypes">:
      doc "the value of this field is derived from 'superTypes' specified in all AtlasEntityDef" $
      T.set T.string,

    "relationshipAttributeDefs">:
      doc "the value of this field is derived from all the relationshipDefs this entityType is referenced in" $
      T.list $ atlas "AtlasRelationshipAttributeDef",

    "businessAttributeDefs">:
      doc "the value of this field is derived from all the businessMetadataDefs this entityType is referenced in" $
      T.map T.string (T.list $ atlas "AtlasAttributeDef")]

atlasRelationshipAttribute :: TypeDefinition
atlasRelationshipAttribute = define "AtlasRelationshipAttributeDef" $
  doc "class that captures details of a struct-attribute." $
  T.record [
    "asAtlasAttribute">: atlas "AtlasAttributeDef",
    "relationshipTypeName">: T.optional T.string,
    "isLegacyAttribute">: T.boolean]

atlasStruct :: TypeDefinition
atlasStruct = define "AtlasStructDef" $
  doc "class that captures details of a struct-type." $
  T.record [
    "asAtlasBaseType">: atlas "AtlasBaseTypeDef",

    "attributeDefs">: T.list $ atlas "AtlasAttributeDef"]

typeCategory :: TypeDefinition
typeCategory = define "TypeCategory" $
  doc "The category of an Atlas type definition" $
  T.enum [
  "primitive", "objectIdType", "enum", "struct", "classification", "entity", "array", "map", "relationship", "businessMetadata"]

xsd :: String -> Type
xsd = typeref (XmlSchema.ns)
