{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Kernel.Terms.Resolution where

-- Standard imports for kernel terms modules
import Hydra.Kernel hiding (
  dereferenceType,
  fTypeIsPolymorphic,
  fieldMap,
  fieldTypeMap,
  fieldTypes,
  findFieldType,
  fullyStripAndNormalizeType,
  fullyStripType,
  instantiateType,
  instantiateTypeScheme,
  mapKeyResolvesToString,
  nominalApplication,
  requireRecordType,
  requireRowType,
  requireSchemaType,
  requireType,
  requireUnionField_,
  requireUnionType,
  resolveBaseType,
  resolveType,
  typeToTypeScheme)
import qualified Hydra.Core.Dsl.Paths    as Paths
import qualified Hydra.Core.Overlay.Haskell.Dsl.Annotations       as Annotations
import qualified Hydra.Core.Dsl.Ast          as Ast
import qualified Hydra.Core.Overlay.Haskell.Bootstrap         as Bootstrap
import qualified Hydra.Core.Dsl.Coders       as Coders
import qualified Hydra.Core.Dsl.Util      as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core         as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Graph        as Graph
import qualified Hydra.Core.Dsl.Json.Model         as Json
import qualified Hydra.Core.Dsl.Lib.Chars    as Chars
import qualified Hydra.Core.Dsl.Lib.Eithers  as Eithers
import qualified Hydra.Core.Dsl.Lib.Equality as Equality
import qualified Hydra.Core.Dsl.Lib.Lists    as Lists
import qualified Hydra.Core.Dsl.Lib.Literals as Literals
import qualified Hydra.Core.Dsl.Lib.Logic    as Logic
import qualified Hydra.Core.Dsl.Lib.Maps     as Maps
import qualified Hydra.Core.Dsl.Lib.Math     as Math
import qualified Hydra.Core.Dsl.Lib.Optionals   as Optionals
import qualified Hydra.Core.Dsl.Lib.Pairs    as Pairs
import qualified Hydra.Core.Dsl.Lib.Sets     as Sets
import qualified Hydra.Core.Dsl.Lib.Strings  as Strings
import qualified Hydra.Core.Overlay.Haskell.Dsl.Literals          as Literals
import qualified Hydra.Core.Overlay.Haskell.Dsl.LiteralTypes      as LiteralTypes
import qualified Hydra.Core.Overlay.Haskell.Dsl.Base         as MetaBase
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms        as MetaTerms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types        as MetaTypes
import qualified Hydra.Core.Dsl.Packaging       as Packaging
import qualified Hydra.Core.Dsl.Parsing      as Parsing
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms     as Phantoms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Prims             as Prims
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Tabular           as Tabular
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing      as Testing
import qualified Hydra.Core.Overlay.Haskell.Dsl.Terms             as Terms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Tests             as Tests
import qualified Hydra.Core.Dsl.Topology     as Topology
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types             as Types
import qualified Hydra.Core.Dsl.Typing       as Typing
import qualified Hydra.Core.Dsl.Errors       as Error
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants     as Variants
import           Hydra.Sources.Kernel.Types.All
import           Prelude hiding ((++))
import qualified Data.Int                    as I
import qualified Data.List                   as L
import qualified Data.Map                    as M
import qualified Data.Set                    as S
import qualified Data.Maybe                  as Y

import qualified Hydra.Sources.Kernel.Terms.Lexical      as Lexical
import qualified Hydra.Sources.Kernel.Terms.Scoping      as Scoping
import qualified Hydra.Sources.Kernel.Terms.Strip        as Strip
import qualified Hydra.Sources.Kernel.Terms.Substitution as Substitution
import qualified Hydra.Sources.Kernel.Terms.Variables    as Variables
import qualified Hydra.Sources.Kernel.Terms.Names        as Names
import qualified Hydra.Sources.Kernel.Terms.Print.Core    as PrintCore


ns :: ModuleName
ns = ModuleName "hydra.core.resolution"

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModuleName ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([Lexical.ns, Names.ns, Scoping.ns, PrintCore.ns, Strip.ns, Substitution.ns, Variables.ns] L.++ kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just ("Type dereference, lookup, requirements, and instantiation"))}
  where
    definitions = [
      toDefinition dereferenceType,
      toDefinition fTypeIsPolymorphic,
      toDefinition fieldMap,
      toDefinition fieldTypeMap,
      toDefinition fieldTypes,
      toDefinition findFieldType,
      toDefinition fullyStripAndNormalizeType,
      toDefinition fullyStripType,
      toDefinition instantiateType,
      toDefinition instantiateTypeScheme,
      toDefinition mapKeyResolvesToString,
      toDefinition nominalApplication,
      toDefinition requireRecordType,
      toDefinition requireRowType,
      toDefinition requireSchemaType,
      toDefinition requireType,
      toDefinition requireUnionField_,
      toDefinition requireUnionType,
      toDefinition resolveBaseType,
      toDefinition resolveType,
      toDefinition typeToTypeScheme]

dereferenceType :: TypedTermDefinition (InferenceContext -> Graph -> Name -> Either Error (Maybe Type))
dereferenceType = define "dereferenceType" $
  doc "Dereference a type name to get the actual type (Either version)" $
  "cx" ~> "graph" ~> "name" ~>
  "mel" <~ Lexical.lookupBinding @@ var "graph" @@ var "name" $
  optCases (var "mel")
    (right nothing)
    ("el" ~> Eithers.map (reify just)
      (Eithers.bimap ("_e" ~> Error.errorResolution $ Error.resolutionErrorUnexpectedShape $ Error.unexpectedShapeError (string "type") (unwrap _DecodingError @@ var "_e")) ("_a" ~> var "_a")
          (decoderFor _Type @@ var "graph" @@ Core.bindingTerm (var "el"))))

fTypeIsPolymorphic :: TypedTermDefinition (Type -> Bool)
fTypeIsPolymorphic = define "fTypeIsPolymorphic" $
  doc "Test whether a given System F type is polymorphic (i.e., a forall type)" $
  "typ" ~> match _Type (var "typ")
    (Just false) [
    _Type_annotated>>: "at" ~> fTypeIsPolymorphic @@ Core.annotatedTypeBody (var "at"),
    _Type_forall>>: "ft" ~> true]

fieldMap :: TypedTermDefinition ([Field] -> M.Map Name Term)
fieldMap = define "fieldMap" $
  doc "Build a map from field name to field term, given a list of fields" $
  "fields" ~>
  "toPair" <~ ("f" ~> pair (Core.fieldName $ var "f") (Core.fieldTerm $ var "f")) $
  (Maps.fromList $ Lists.map (var "toPair") (var "fields") :: TypedTerm (M.Map Name Term))

fieldTypeMap :: TypedTermDefinition ([FieldType] -> M.Map Name Type)
fieldTypeMap = define "fieldTypeMap" $
  doc "Build a map from field name to field type, given a list of field types" $
  "fields" ~>
  "toPair" <~ ("f" ~> pair (Core.fieldTypeName $ var "f") (Core.fieldTypeType $ var "f")) $
  (Maps.fromList $ Lists.map (var "toPair") (var "fields") :: TypedTerm (M.Map Name Type))

fieldTypes :: TypedTermDefinition (InferenceContext -> Graph -> Type -> Either Error (M.Map Name Type))
fieldTypes = define "fieldTypes" $
  doc "Get field types from a record or union type (Either version); a cycle of type-variable references is an error" $
  "cx" ~> "graph" ~> "t0" ~>
  "toMap" <~ ("fields" ~> (Maps.fromList (Lists.map
    ("ft" ~> pair (Core.fieldTypeName (var "ft")) (Core.fieldTypeType (var "ft")))
    (var "fields")) :: TypedTerm (M.Map Name Type))) $
  "go" <~ ("visited" ~> "t" ~>
    cases _Type (Just (left (Error.errorResolution $ Error.resolutionErrorUnexpectedShape $
      Error.unexpectedShapeError (string "record or union type") (PrintCore.type_ @@ var "t")))) [
      _Type_forall>>: "ft" ~> var "go" @@ var "visited" @@ Core.forallTypeBody (var "ft"),
      _Type_record>>: "rt" ~> right (var "toMap" @@ var "rt"),
      _Type_union>>: "rt" ~> right (var "toMap" @@ var "rt"),
      _Type_variable>>: "name" ~>
        Logic.ifElse (Sets.member (var "name" :: TypedTerm Name) (var "visited"))
          (left (Error.errorResolution $ Error.resolutionErrorOther $ Error.otherResolutionError (Strings.concat2 (string "cyclic reference through ") (Core.unName (var "name")))))
          ("visited'" <~ Sets.insert (var "name" :: TypedTerm Name) (var "visited") $
           -- Try graphSchemaTypes first (type definitions), then fall back to graphBoundTerms (legacy)
           Optionals.match (Maps.lookup (var "name") (Graph.graphSchemaTypes $ var "graph")) (Eithers.bind (Lexical.requireBinding @@ var "graph" @@ var "name") (
              "el" ~>
              Eithers.bind (Eithers.bimap ("_e" ~> Error.errorResolution $ Error.resolutionErrorUnexpectedShape $ Error.unexpectedShapeError (string "type") (unwrap _DecodingError @@ var "_e")) ("_a" ~> var "_a")
                  (decoderFor _Type @@ var "graph" @@ Core.bindingTerm (var "el"))) (
                "decodedType" ~> var "go" @@ var "visited'" @@ var "decodedType"))) ("ts" ~> var "go" @@ var "visited'" @@ Core.typeSchemeBody (var "ts")))]
    @@ (Strip.deannotateType @@ var "t")) $
  var "go" @@ (Sets.empty :: TypedTerm (S.Set Name)) @@ var "t0"

findFieldType :: TypedTermDefinition (InferenceContext -> Name -> [FieldType] -> Either Error Type)
findFieldType = define "findFieldType" $
  doc "Find a field type by name in a list of field types" $
  "cx" ~> "fname" ~> "fields" ~>
  "matchingFields" <~ Lists.filter
    ("ft" ~> Equality.equal (Core.unName (Core.fieldTypeName (var "ft"))) (Core.unName (var "fname")))
    (var "fields") $
  "noMatch" <~ (left (Error.errorResolution $ Error.resolutionErrorNoMatchingField $ Error.noMatchingFieldError (var "fname"))) $
  Logic.ifElse (Lists.isEmpty (var "matchingFields"))
    (var "noMatch")
    (Logic.ifElse (Equality.equal (Lists.length (var "matchingFields")) (int32 1))
      (Optionals.match (Lists.head $ var "matchingFields") (var "noMatch") ("ft" ~> right (Core.fieldTypeType $ var "ft")))
      (left (Error.errorExtraction $ Error.extractionErrorMultipleFields $ Error.multipleFieldsError (var "fname"))))

fullyStripAndNormalizeType :: TypedTermDefinition (Type -> Type)
fullyStripAndNormalizeType = define "fullyStripAndNormalizeType" $
  doc "Fully strip a type of forall quantifiers, normalizing bound variable names for alpha-equivalence comparison" $
  "typ" ~>
  -- Collect forall-bound variables and the body in one pass
  "go" <~ ("depth" ~> "subst" ~> "t" ~> match _Type (Strip.deannotateType @@ var "t")
      (Just $ pair (var "subst") (var "t")) [
      _Type_forall>>: "ft" ~>
        "oldVar" <~ Core.forallTypeParameter (var "ft") $
        "newVar" <~ Core.name (Strings.concat2 (string "_") (Literals.printInt32 $ var "depth")) $
        var "go"
          @@ (Math.add (var "depth") (int32 1))
          @@ (Maps.insert (var "oldVar" :: TypedTerm Name) (var "newVar") (var "subst"))
          @@ (Core.forallTypeBody (var "ft"))]) $
  "result" <~ var "go" @@ int32 0 @@ (Maps.empty :: TypedTerm (M.Map Name Name)) @@ var "typ" $
  "subst" <~ Pairs.first (var "result") $
  "body" <~ Pairs.second (var "result") $
  -- Apply the renaming substitution
  Variables.substituteTypeVariables @@ var "subst" @@ var "body"

fullyStripType :: TypedTermDefinition (Type -> Type)
fullyStripType = define "fullyStripType" $
  doc "Fully strip a type of forall quantifiers" $
  "typ" ~>
  cases _Type (Just (var "typ")) [
    _Type_forall>>: "ft" ~> fullyStripType @@ Core.forallTypeBody (var "ft")]
  @@ (Strip.deannotateType @@ var "typ")

instantiateType :: TypedTermDefinition (InferenceContext -> Type -> (Type, InferenceContext))
instantiateType = define "instantiateType" $
  doc "Instantiate a type by replacing all forall-bound type variables with fresh variables, threading InferenceContext" $
  "cx" ~> "typ" ~>
  "result" <~ instantiateTypeScheme @@ var "cx" @@ (typeToTypeScheme @@ var "typ") $
  pair (Scoping.typeSchemeToFType @@ Pairs.first (var "result")) (Pairs.second (var "result"))

instantiateTypeScheme :: TypedTermDefinition (InferenceContext -> TypeScheme -> (TypeScheme, InferenceContext))
instantiateTypeScheme = define "instantiateTypeScheme" $
  doc "Instantiate a type scheme with fresh variables, threading InferenceContext" $
  "cx" ~> "scheme" ~>
  "oldVars" <~ Core.typeSchemeVariables (var "scheme") $
  "result" <~ Names.freshNames @@ Lists.length (var "oldVars") @@ var "cx" $
  "newVars" <~ Pairs.first (var "result") $
  "cx2" <~ Pairs.second (var "result") $
  "subst" <~ Typing.typeSubst (Maps.fromList $ Lists.zip (var "oldVars") (Lists.map (reify Core.typeVariable) $ var "newVars")) $
  -- Build a name-to-name substitution for renaming constraint keys
  "nameSubst" <~ (Maps.fromList (Lists.zip (var "oldVars") (var "newVars")) :: TypedTerm (M.Map Name Name)) $
  -- Rename the keys in the constraints map using the name substitution
  "renamedConstraints" <~ (Maps.fromList (Lists.map
    ("kv" ~> pair
      (Optionals.withDefault (Pairs.first $ var "kv") (Maps.lookup (Pairs.first $ var "kv" :: TypedTerm Name) (var "nameSubst")))
      (Pairs.second $ var "kv"))
    (Maps.toList (Core.typeSchemeConstraints (var "scheme") :: TypedTerm (M.Map Name TypeVariableConstraints)))) :: TypedTerm (M.Map Name TypeVariableConstraints)) $
  pair
    (Core.typeScheme (var "newVars")
      (Substitution.substInType @@ var "subst" @@ Core.typeSchemeBody (var "scheme"))
      (var "renamedConstraints"))
    (var "cx2")

mapKeyResolvesToString :: TypedTermDefinition (M.Map Name Type -> Type -> Bool)
mapKeyResolvesToString = define "mapKeyResolvesToString" $
  doc ("Test whether a map's key type resolves to string, following aliases and wrappers."
    <> " Used to decide whether a map may use the compact JSON object encoding.") $
  "types" ~> "keyType" ~>
  match _Type (resolveBaseType @@ var "types" @@ var "keyType") (Just false) [
    _Type_literal>>: "lt" ~> match _LiteralType (var "lt") (Just false) [
      _LiteralType_string>>: constant true]]

nominalApplication :: TypedTermDefinition (Name -> [Type] -> Type)
nominalApplication = define "nominalApplication" $
  doc "Apply type arguments to a nominal type" $
  "tname" ~> "args" ~>
  Lists.foldl
    ("t" ~> "a" ~> Core.typeApplication $ Core.applicationType (var "t") (var "a"))
    (Core.typeVariable $ var "tname")
    (var "args")

requireRecordType :: TypedTermDefinition (InferenceContext -> Graph -> Name -> Either Error [FieldType])
requireRecordType = define "requireRecordType" $
  doc "Require a name to resolve to a record type" $
  "cx" ~> "graph" ~> "name" ~>
  "toRecord" <~ ("t" ~> match _Type (var "t") (Just nothing) [
    _Type_record>>: "rt" ~> just (var "rt")]) $
  requireRowType @@ var "cx" @@ string "record type" @@ var "toRecord" @@ var "graph" @@ var "name"

requireRowType :: TypedTermDefinition (InferenceContext -> String -> (Type -> Maybe [FieldType]) -> Graph -> Name -> Either Error [FieldType])
requireRowType = define "requireRowType" $
  doc "Require a name to resolve to a row type" $
  "cx" ~> "label" ~> "getter" ~> "graph" ~> "name" ~>
  "rawType" <~ ("t" ~> match _Type (var "t") (Just (var "t")) [
    _Type_annotated>>: "at" ~> var "rawType" @@ Core.annotatedTypeBody (var "at"),
    _Type_forall>>: "ft" ~> var "rawType" @@ Core.forallTypeBody (var "ft")]) $
  Eithers.bind (requireType @@ var "cx" @@ var "graph" @@ var "name") (
    "t" ~>
    Optionals.match (var "getter" @@ (var "rawType" @@ var "t")) (left (Error.errorResolution $ Error.resolutionErrorUnexpectedShape $ Error.unexpectedShapeError
        (Strings.concat2 (var "label") (string " type"))
        (Strings.concat2 (Core.unName (var "name")) (Strings.concat2 (string ": ") (PrintCore.type_ @@ var "t"))))) (reify right))

requireSchemaType :: TypedTermDefinition (InferenceContext -> M.Map Name TypeScheme -> Name -> Either Error (TypeScheme, InferenceContext))
requireSchemaType = define "requireSchemaType" $
  doc "Look up a schema type and instantiate it, threading InferenceContext" $
  "cx" ~> "types" ~> "tname" ~>
  Optionals.match (Maps.lookup (var "tname" :: TypedTerm Name) (var "types")) (left $
      Error.errorResolution $ Error.resolutionErrorNoSuchBinding $ Error.noSuchBindingError (var "tname")) ("ts" ~> right $ instantiateTypeScheme @@ var "cx" @@ (Strip.deannotateTypeSchemeRecursive @@ var "ts"))

requireType :: TypedTermDefinition (InferenceContext -> Graph -> Name -> Either Error Type)
requireType = define "requireType" $
  doc "Require a type by name" $
  "cx" ~> "graph" ~> "name" ~>
  -- Look up in schema types first, then fall back to bound types
  Optionals.match (Maps.lookup (var "name") (Graph.graphSchemaTypes (var "graph"))) (Optionals.match (Maps.lookup (var "name") (Graph.graphBoundTypes (var "graph"))) (left (Error.errorResolution $ Error.resolutionErrorNoSuchBinding $ Error.noSuchBindingError (var "name"))) ("ts" ~> right (Scoping.typeSchemeToFType @@ var "ts"))) ("ts" ~> right (Scoping.typeSchemeToFType @@ var "ts"))

requireUnionField_ :: TypedTermDefinition (InferenceContext -> Graph -> Name -> Name -> Either Error Type)
requireUnionField_ = define "requireUnionField" $
  doc "Require a field type from a union type" $
  "cx" ~> "graph" ~> "tname" ~> "fname" ~>
  "withRowType" <~ ("rt" ~>
    "noMatchErr" <~ (left (Error.errorResolution $ Error.resolutionErrorNoMatchingField $ Error.noMatchingFieldError (var "fname"))) $
    Optionals.match (Lists.find
        ("ft" ~> Equality.equal (Core.fieldTypeName $ var "ft") (var "fname"))
        (var "rt")) (var "noMatchErr") ("ft" ~> right $ Core.fieldTypeType $ var "ft")) $
  Eithers.bind (requireUnionType @@ var "cx" @@ var "graph" @@ var "tname") (var "withRowType")

requireUnionType :: TypedTermDefinition (InferenceContext -> Graph -> Name -> Either Error [FieldType])
requireUnionType = define "requireUnionType" $
  doc "Require a name to resolve to a union type" $
  "cx" ~> "graph" ~> "name" ~>
  "toUnion" <~ ("t" ~> match _Type (var "t")
    (Just nothing) [
    _Type_union>>: "rt" ~> just (var "rt")]) $
  requireRowType @@ var "cx" @@ string "union" @@ var "toUnion" @@ var "graph" @@ var "name"

resolveBaseType :: TypedTermDefinition (M.Map Name Type -> Type -> Type)
resolveBaseType = define "resolveBaseType" $
  doc ("Resolve a type to its base, following annotations, type aliases (Type.variable"
    <> " dereferenced against the given type map), and Type.wrap bodies, transitively. An"
    <> " unresolvable variable name (not found in the map) is returned as-is, since the caller"
    <> " is in the best position to decide whether that is an error. As with"
    <> " hydra.sources.kernel.terms.lexical.dereferenceSchemaType, this assumes type aliases"
    <> " form an acyclic reference graph, as guaranteed by schema construction; a genuinely"
    <> " self-referential alias is not a supported input and would not terminate.") $
  "types" ~> "typ" ~>
  "stripped" <~ (Strip.deannotateType @@ var "typ") $
  match _Type (var "stripped") (Just (var "stripped")) [
    _Type_variable>>: "name" ~>
      Optionals.match (Maps.lookup (var "name" :: TypedTerm Name) (var "types"))
        (var "stripped")
        ("resolved" ~> resolveBaseType @@ var "types" @@ var "resolved"),
    _Type_wrap>>: "inner" ~> resolveBaseType @@ var "types" @@ var "inner"]

resolveType :: TypedTermDefinition (Graph -> Type -> Maybe Type)
resolveType = define "resolveType" $
  doc "Resolve a type, dereferencing type variables" $
  "graph" ~> "typ" ~>
  cases _Type (Just (just (var "typ"))) [
    _Type_variable>>: "name" ~>
      -- Look up in schema types first, then fall back to bound types
      Optionals.match (Maps.lookup (var "name") (Graph.graphSchemaTypes (var "graph"))) (Optionals.map ("ts" ~> Scoping.typeSchemeToFType @@ var "ts") (Maps.lookup (var "name") (Graph.graphBoundTypes (var "graph")))) ("ts" ~> just (Scoping.typeSchemeToFType @@ var "ts"))]
  @@ (Strip.deannotateType @@ var "typ")

typeToTypeScheme :: TypedTermDefinition (Type -> TypeScheme)
typeToTypeScheme = define "typeToTypeScheme" $
  doc "Convert a (System F -style) type to a type scheme" $
  "t0" ~>
  "helper" <~ ("vars" ~> "t" ~> match _Type (Strip.deannotateType @@ var "t")
    (Just $ Core.typeScheme (Lists.reverse $ var "vars") (var "t") Maps.empty) [
    _Type_forall>>: "ft" ~> var "helper"
      @@ (Lists.cons (Core.forallTypeParameter $ var "ft") $ var "vars")
      @@ (Core.forallTypeBody $ var "ft")]) $
  var "helper" @@ list ([] :: [TypedTerm Name]) @@ var "t0"
