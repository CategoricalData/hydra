{-# LANGUAGE ScopedTypeVariables #-}
module Hydra.Sources.Shacl.Coder where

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
import qualified Hydra.Sources.Kernel.Terms.Rewriting      as Rewriting
import qualified Hydra.Sources.Kernel.Terms.Variables      as Variables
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
import qualified Data.Set                                  as S
import qualified Data.Maybe                                as Y

-- Additional imports
import qualified Hydra.Rdf.Syntax as Rdf
import qualified Hydra.Rdf.Shacl.Model as Shacl
import qualified Hydra.Sources.Shacl.Model as ShaclModel
import qualified Hydra.Sources.Rdf.Syntax as RdfSyntax
import qualified Hydra.Sources.Rdf.Utils as RdfUtils


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.rdf.shacl.coder"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.annotations", ModuleName "hydra.core.constants", ModuleName "hydra.core.decode.model", ModuleName "hydra.core.encode.model", ModuleName "hydra.core.errors", ModuleName "hydra.core.extract.model", ModuleName "hydra.core.lib.eithers", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.math", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.model", ModuleName "hydra.core.packaging", ModuleName "hydra.core.rewriting", ModuleName "hydra.core.strip", ModuleName "hydra.core.variables", ModuleName "hydra.rdf.shacl.model", ModuleName "hydra.rdf.syntax", ModuleName "hydra.rdf.utils"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "SHACL coder: converts Hydra types and terms to SHACL shapes and RDF descriptions")}
  where
    definitions = [
      toDefinition common,
      toDefinition defaultCommonProperties,
      toDefinition elementIri,
      toDefinition encodeField,
      toDefinition encodeFieldType,
      toDefinition encodeList,
      toDefinition encodeLiteralType,
      toDefinition encodeTerm,
      toDefinition encodeType,
      toDefinition err,
      toDefinition foldAccumResult,
      toDefinition node,
      toDefinition property,
      toDefinition shaclCoder,
      toDefinition unexpectedE,
      toDefinition withType]


-- | Construct CommonProperties with the given constraints and defaults for everything else
common :: TypedTermDefinition ([Shacl.CommonConstraint] -> Shacl.CommonProperties)
common = define "common" $
  doc "Construct CommonProperties from a list of constraints, using defaults for other fields" $
  lambda "constraints" $
    record Shacl._CommonProperties [
      Shacl._CommonProperties_constraints>>: (Sets.fromList (var "constraints") :: TypedTerm (S.Set Shacl.CommonConstraint)),
      Shacl._CommonProperties_deactivated>>: nothing,
      Shacl._CommonProperties_message>>: wrap Rdf._LangStrings (Maps.empty :: TypedTerm (M.Map (Maybe Rdf.LanguageTag) String)),
      Shacl._CommonProperties_severity>>: inject Shacl._Severity Shacl._Severity_info unit,
      Shacl._CommonProperties_targetClass>>: (Sets.empty :: TypedTerm (S.Set Rdf.RdfsClass)),
      Shacl._CommonProperties_targetNode>>: (Sets.empty :: TypedTerm (S.Set Rdf.IriOrLiteral)),
      Shacl._CommonProperties_targetObjectsOf>>: (Sets.empty :: TypedTerm (S.Set Rdf.Property)),
      Shacl._CommonProperties_targetSubjectsOf>>: (Sets.empty :: TypedTerm (S.Set Rdf.Property))]

-- | Default (empty) CommonProperties
defaultCommonProperties :: TypedTermDefinition Shacl.CommonProperties
defaultCommonProperties = define "defaultCommonProperties" $
  doc "Default CommonProperties with empty constraints and default severity" $
  common @@ (list ([] :: [TypedTerm Shacl.CommonConstraint]))

-- | Convert a Binding's name to an RDF IRI
elementIri :: TypedTermDefinition (Binding -> Rdf.Iri)
elementIri = define "elementIri" $
  doc "Convert a binding's name to an RDF IRI" $
  lambda "el" $
    nameToIri @@ (Core.bindingName (var "el"))

-- | Encode a record field as RDF triples
encodeField :: TypedTermDefinition (Name -> Rdf.Resource -> Field -> I.Int32 -> Graph -> Either Error ([Rdf.Triple], I.Int32))
encodeField = define "encodeField" $
  doc "Encode a record field as RDF triples with a given subject" $
  lambda "rname" $ lambda "subject" $ lambda "field" $ lambda "cx" $ lambda "g" $ lets [
    "pair1">: nextBlankNode @@ var "cx",
    "node">: Pairs.first (var "pair1"),
    "cx1">: Pairs.second (var "pair1")] $
    Eithers.bind
      (encodeTerm @@ var "node" @@ (Core.fieldTerm (var "field")) @@ var "cx1" @@ var "g")
      ("__r1" ~> lets [
        "descs">: Pairs.first (var "__r1"),
        "cx2">: Pairs.second (var "__r1")] $
        right (pair
          (Lists.concat2
            (triplesOf @@ var "descs")
            (forObjects @@ var "subject"
              @@ (propertyIri @@ var "rname" @@ (Core.fieldName (var "field")))
              @@ (subjectsOf @@ var "descs")))
          (var "cx2")))

-- | Encode a FieldType as a SHACL property shape definition
encodeFieldType :: TypedTermDefinition (Name -> Maybe Integer -> FieldType -> I.Int32 -> Either Error (Shacl.Definition Shacl.PropertyShape))
encodeFieldType = define "encodeFieldType" $
  doc "Encode a FieldType as a SHACL property shape Definition" $
  lambda "rname" $ lambda "order" $ lambda "ft" $ lambda "cx" $ lets [
    "fname">: Core.fieldTypeName (var "ft"),
    "ftype">: Core.fieldTypeType (var "ft"),
    "iri">: propertyIri @@ var "rname" @@ var "fname",
    -- #879: a union variant (encoded with no order) is detected by the presence of its property, so
    -- its branch requires the property (minCount 1) even for an optional or set payload, whose
    -- cardinality would otherwise allow zero values and make every sh:xone branch match
    "isVariant">: Optionals.isNone (var "order"),
    "forType">: lambda "mn" $ lambda "mx" $ lambda "t" $
      match _Type (Strip.deannotateType @@ var "t") (Just (var "forTypeDefault" @@ var "mn" @@ var "mx" @@ var "t")) [
        _Type_optional>>: lambda "ot" $
          Logic.ifElse (var "isVariant")
            (var "forTypeDefault" @@ (just (bigint 1)) @@ var "mx" @@ (inject _Type _Type_unit unit))
            (var "forType" @@ (just (bigint 0)) @@ var "mx" @@ var "ot"),
        -- #751: a bare set<X> allows the empty set, so its minCount is 0 — not the field's
        -- inherited minCount (1 for a non-optional field). Force minCount 0 here, exactly as the
        -- optional arm above does; maxCount stays unbounded (nothing). optional<set<X>> remains
        -- correct either way (the outer optional already sets minCount 0, and this passes 0 again).
        _Type_set>>: lambda "st" $
          Logic.ifElse (var "isVariant")
            (var "forTypeDefault" @@ (just (bigint 1)) @@ nothing @@ (inject _Type _Type_unit unit))
            (var "forType" @@ (just (bigint 0)) @@ nothing @@ var "st")],
    -- Default case: build property shape
    "forTypeDefault">: lambda "mn" $ lambda "mx" $ lambda "t" $
      Eithers.map
        ("__cp" ~> lets [
          "baseProp">: property @@ var "iri",
          "minC">: Optionals.map
            ("__n" ~> inject Shacl._PropertyShapeConstraint Shacl._PropertyShapeConstraint_minCount (var "__n"))
            (var "mn"),
          "maxC">: Optionals.map
            ("__n" ~> inject Shacl._PropertyShapeConstraint Shacl._PropertyShapeConstraint_maxCount (var "__n"))
            (var "mx")] $
          record Shacl._Definition [
            Shacl._Definition_iri>>: var "iri",
            Shacl._Definition_target>>:
              record Shacl._PropertyShape [
                Shacl._PropertyShape_common>>: var "__cp",
                Shacl._PropertyShape_constraints>>: (Sets.fromList (Optionals.givens $ list [var "minC", var "maxC"]) :: TypedTerm (S.Set Shacl.PropertyShapeConstraint)),
                Shacl._PropertyShape_defaultValue>>: nothing,
                Shacl._PropertyShape_description>>: wrap Rdf._LangStrings (Maps.empty :: TypedTerm (M.Map (Maybe Rdf.LanguageTag) String)),
                Shacl._PropertyShape_name>>: wrap Rdf._LangStrings (Maps.empty :: TypedTerm (M.Map (Maybe Rdf.LanguageTag) String)),
                Shacl._PropertyShape_order>>: var "order",
                Shacl._PropertyShape_path>>: var "iri"]])
        (encodeType @@ var "rname" @@ var "t" @@ var "cx")] $
    -- Dispatch on the type: peel optional/set wrappers, then build shape
    var "forType" @@ (just (bigint 1)) @@ (just (bigint 1)) @@ var "ftype"

-- | Helper for encoding lists as RDF (recursive)
encodeList :: TypedTermDefinition (Rdf.Resource -> [Term] -> I.Int32 -> Graph -> Either Error ([Rdf.Description], I.Int32))
encodeList = define "encodeList" $
  doc "Encode a list of terms as RDF list structure" $
  lambda "subj" $ lambda "terms" $ lambda "cx0" $ lambda "g" $
    Logic.ifElse (Lists.isEmpty (var "terms"))
      (right $ pair
        (list [record Rdf._Description [
          Rdf._Description_subject>>: inject Rdf._Node Rdf._Node_iri (wrap Rdf._Iri (string "http://www.w3.org/1999/02/22-rdf-syntax-ns#nil")),
          Rdf._Description_graph>>: wrap Rdf._Graph (Sets.empty :: TypedTerm (S.Set Rdf.Triple))]])
        (var "cx0"))
      (Optionals.match (Lists.uncons (var "terms")) (right $ pair (list ([] :: [TypedTerm Rdf.Description])) (var "cx0")) (lambda "p" $ lets [
          "pair1">: nextBlankNode @@ var "cx0",
          "node1">: Pairs.first (var "pair1"),
          "cx1">: Pairs.second (var "pair1")] $
          Eithers.bind
            (encodeTerm @@ var "node1" @@ Pairs.first (var "p") @@ var "cx1" @@ var "g")
            ("__r1" ~> lets [
              "fdescs">: Pairs.first (var "__r1"),
              "cx2">: Pairs.second (var "__r1"),
              "firstTriples">: Lists.concat2
                (triplesOf @@ var "fdescs")
                (forObjects @@ var "subj" @@ (rdfIri @@ string "first") @@ (subjectsOf @@ var "fdescs")),
              "pair2">: nextBlankNode @@ var "cx2",
              "next">: Pairs.first (var "pair2"),
              "cx3">: Pairs.second (var "pair2")] $
              Eithers.map
                ("__r2" ~> lets [
                  "rdescs">: Pairs.first (var "__r2"),
                  "cx4">: Pairs.second (var "__r2"),
                  "restTriples">: Lists.concat2
                    (triplesOf @@ var "rdescs")
                    (forObjects @@ var "subj" @@ (rdfIri @@ string "rest") @@ (subjectsOf @@ var "rdescs"))] $
                  pair
                    (list [record Rdf._Description [
                      Rdf._Description_subject>>: resourceToNode @@ var "subj",
                      Rdf._Description_graph>>: wrap Rdf._Graph (Sets.fromList (Lists.concat2 (var "firstTriples") (var "restTriples")) :: TypedTerm (S.Set Rdf.Triple))]])
                    (var "cx4"))
                (encodeList @@ var "next" @@ Pairs.second (var "p") @@ var "cx3" @@ var "g"))))

-- | Encode a Hydra Literal as an RDF Literal
encodeLiteral :: TypedTerm (Literal -> Rdf.Literal)
encodeLiteral = TypedTerm $ TermVariable $ Name "hydra.rdf.utils.encodeLiteral"

-- | Encode a Hydra LiteralType as SHACL CommonProperties with a datatype constraint
encodeLiteralType :: TypedTermDefinition (LiteralType -> Shacl.CommonProperties)
encodeLiteralType = define "encodeLiteralType" $
  doc "Encode a LiteralType as SHACL CommonProperties with an XSD datatype constraint" $
  lambda "lt" $ lets [
    "xsd">: lambda "local" $ common @@ list [
      inject Shacl._CommonConstraint Shacl._CommonConstraint_datatype
        (xmlSchemaDatatypeIri @@ var "local")]] $
    match _LiteralType (var "lt") Nothing [
      _LiteralType_binary>>: constant $ var "xsd" @@ string "base64Binary",
      _LiteralType_boolean>>: constant $ var "xsd" @@ string "boolean",
      _LiteralType_decimal>>: constant $ var "xsd" @@ string "decimal",
      _LiteralType_float>>: lambda "ft" $
        match _FloatType (var "ft") Nothing [
          _FloatType_float32>>: constant $ var "xsd" @@ string "float",
          _FloatType_float64>>: constant $ var "xsd" @@ string "double"],
      _LiteralType_integer>>: lambda "it" $
        match _IntegerType (var "it") Nothing [
          _IntegerType_bigint>>: constant $ var "xsd" @@ string "integer",
          _IntegerType_int8>>: constant $ var "xsd" @@ string "byte",
          _IntegerType_int16>>: constant $ var "xsd" @@ string "short",
          _IntegerType_int32>>: constant $ var "xsd" @@ string "int",
          _IntegerType_int64>>: constant $ var "xsd" @@ string "long",
          _IntegerType_uint8>>: constant $ var "xsd" @@ string "unsignedByte",
          _IntegerType_uint16>>: constant $ var "xsd" @@ string "unsignedShort",
          _IntegerType_uint32>>: constant $ var "xsd" @@ string "unsignedInt",
          _IntegerType_uint64>>: constant $ var "xsd" @@ string "unsignedLong"],
      _LiteralType_string>>: constant $ var "xsd" @@ string "string"]

-- | Encode a Hydra Term as a list of RDF Descriptions
encodeTerm :: TypedTermDefinition (Rdf.Resource -> Term -> I.Int32 -> Graph -> Either Error ([Rdf.Description], I.Int32))
encodeTerm = define "encodeTerm" $
  doc "Encode a Hydra term as a list of RDF Descriptions" $
  lambda "subject" $ lambda "term" $ lambda "cx" $ lambda "g" $
    match _Term (var "term") (Just (unexpectedE @@ string "RDF-compatible term" @@ string "unsupported term variant")) [
      _Term_annotated>>: lambda "at" $
        encodeTerm @@ var "subject" @@ (Core.annotatedTermBody (var "at")) @@ var "cx" @@ var "g",
      _Term_list>>: lambda "terms" $
        encodeList @@ var "subject" @@ var "terms" @@ var "cx" @@ var "g",
      _Term_literal>>: lambda "lit" $ right $ pair
        (list [record Rdf._Description [
          Rdf._Description_subject>>: inject Rdf._Node Rdf._Node_literal (encodeLiteral @@ var "lit"),
          Rdf._Description_graph>>: wrap Rdf._Graph (Sets.empty :: TypedTerm (S.Set Rdf.Triple))]])
        (var "cx"),
      _Term_map>>: lambda "m" $
        Eithers.map
          ("__r" ~> pair
            (list [record Rdf._Description [
              Rdf._Description_subject>>: resourceToNode @@ var "subject",
              Rdf._Description_graph>>: wrap Rdf._Graph (Sets.fromList (Lists.concat (Pairs.first (var "__r"))) :: TypedTerm (S.Set Rdf.Triple))]])
            (Pairs.second (var "__r")))
          (foldAccumResult
            @@ ("__cx0" ~> lambda "kv" $
              Eithers.bind
                (ExtractCore.string @@ var "g" @@ (Strip.deannotateTerm @@ (Pairs.first (var "kv"))))
                ("__ks" ~> lets [
                  "pair2">: nextBlankNode @@ var "__cx0",
                  "node2">: Pairs.first (var "pair2"),
                  "cx2">: Pairs.second (var "pair2")] $
                  Eithers.map
                    ("__dr" ~> pair
                      (Lists.concat2
                        (forObjects @@ var "subject" @@ (keyIri @@ var "__ks") @@ (subjectsOf @@ Pairs.first (var "__dr")))
                        (triplesOf @@ Pairs.first (var "__dr")))
                      (Pairs.second (var "__dr")))
                    (encodeTerm @@ var "node2" @@ (Pairs.second (var "kv")) @@ var "cx2" @@ var "g")))
            @@ var "cx"
            @@ (Maps.toList (var "m" :: TypedTerm (M.Map Term Term)))),
      _Term_wrap>>: lambda "wt" $
        encodeTerm @@ var "subject" @@
          (Rewriting.wrapTermToRecord @@ (Core.wrappedTermTypeName (var "wt")) @@ (Core.wrappedTermBody (var "wt"))) @@
          var "cx" @@ var "g",
      _Term_optional>>: lambda "mterm" $
        Optionals.match (var "mterm") (right (pair (list ([] :: [TypedTerm Rdf.Description])) (var "cx"))) ("__inner" ~> encodeTerm @@ var "subject" @@ var "__inner" @@ var "cx" @@ var "g"),
      -- #879: a unit value is a typed node, so that the property carrying it is still present
      -- (a union variant's shape requires its property; unit-typed fields have minCount 1)
      _Term_unit>>: constant $ Eithers.map
        ("__d" ~> pair (list [var "__d"]) (var "cx"))
        (withType @@ Core.name (string "hydra.core.model.Unit") @@ record Rdf._Description [
          Rdf._Description_subject>>: resourceToNode @@ var "subject",
          Rdf._Description_graph>>: wrap Rdf._Graph (Sets.empty :: TypedTerm (S.Set Rdf.Triple))]),
      _Term_record>>: lambda "rec" $ lets [
        "rname">: Core.recordTypeName (var "rec"),
        "fields">: Core.recordFields (var "rec")] $
        Eithers.bind
          (foldAccumResult
            @@ ("__cx0" ~> lambda "field" $
              encodeField @@ var "rname" @@ var "subject" @@ var "field" @@ var "__cx0" @@ var "g")
            @@ var "cx"
            @@ var "fields")
          ("__r" ~> Eithers.map
            ("__d" ~> pair (list [var "__d"]) (Pairs.second (var "__r")))
            (withType @@ var "rname" @@ record Rdf._Description [
              Rdf._Description_subject>>: resourceToNode @@ var "subject",
              Rdf._Description_graph>>: wrap Rdf._Graph (Sets.fromList (Lists.concat (Pairs.first (var "__r"))) :: TypedTerm (S.Set Rdf.Triple))])),
      _Term_set>>: lambda "terms" $
        Eithers.map
          ("__r" ~> pair
            (Lists.concat (Pairs.first (var "__r")))
            (Pairs.second (var "__r")))
          (foldAccumResult
            @@ ("__cx0" ~> lambda "t" $ lets [
              "pair3">: nextBlankNode @@ var "__cx0",
              "node3">: Pairs.first (var "pair3"),
              "cx3">: Pairs.second (var "pair3")] $
              encodeTerm @@ var "node3" @@ var "t" @@ var "cx3" @@ var "g")
            @@ var "cx"
            @@ (Sets.toList (var "terms" :: TypedTerm (S.Set Term)))),
      -- #879: the variant's property must always be present, so a none or empty-set payload is
      -- encoded as a unit marker node (like a unit variant) instead of emitting no triple
      _Term_inject>>: lambda "inj" $ lets [
        "rname">: Core.injectionTypeName (var "inj"),
        "field0">: Core.injectionField (var "inj"),
        "absent">: match _Term (Strip.deannotateTerm @@ (Core.fieldTerm (var "field0"))) (Just false) [
          _Term_optional>>: lambda "m" $ Optionals.isNone (var "m" :: TypedTerm (Maybe Term)),
          _Term_set>>: lambda "st" $ Sets.isEmpty (var "st" :: TypedTerm (S.Set Term))],
        "field">: Logic.ifElse (var "absent")
          (Core.field (Core.fieldName (var "field0")) Core.termUnit)
          (var "field0")] $
        Eithers.bind
          (encodeField @@ var "rname" @@ var "subject" @@ var "field" @@ var "cx" @@ var "g")
          ("__r" ~> Eithers.map
            ("__d" ~> pair (list [var "__d"]) (Pairs.second (var "__r")))
            (withType @@ var "rname" @@ record Rdf._Description [
              Rdf._Description_subject>>: resourceToNode @@ var "subject",
              Rdf._Description_graph>>: wrap Rdf._Graph (Sets.fromList (Pairs.first (var "__r")) :: TypedTerm (S.Set Rdf.Triple))]))]

-- | Encode a Hydra Type as SHACL CommonProperties
encodeType :: TypedTermDefinition (Name -> Type -> I.Int32 -> Either Error Shacl.CommonProperties)
encodeType = define "encodeType" $
  doc "Encode a Hydra type as SHACL CommonProperties" $
  lambda "tname" $ lambda "typ" $ lambda "cx" $ lets [
    "any">: right (common @@ (list ([] :: [TypedTerm Shacl.CommonConstraint])))] $
    match _Type (Strip.deannotateType @@ var "typ") (Just (unexpectedE @@ string "type" @@ string "unsupported type variant")) [
      -- #881: SHACL is not polymorphic; erase type parameters. A forall's bound variable becomes
      -- "any value" (unit encodes as no constraint), and an application F x is encoded as F.
      _Type_application>>: lambda "at" $
        encodeType @@ var "tname" @@ (Core.applicationTypeFunction (var "at")) @@ var "cx",
      _Type_either>>: lambda "_" $ var "any",
      _Type_forall>>: lambda "ft" $
        encodeType @@ var "tname" @@
          (Variables.replaceFreeTypeVariable @@ (Core.forallTypeParameter (var "ft")) @@ (inject _Type _Type_unit unit) @@ (Core.forallTypeBody (var "ft"))) @@
          var "cx",
      _Type_list>>: lambda "_" $ var "any",
      _Type_literal>>: lambda "lt" $ right (encodeLiteralType @@ var "lt"),
      _Type_map>>: lambda "_" $ var "any",
      _Type_pair>>: lambda "_" $ var "any",
      _Type_wrap>>: lambda "wt" $
        encodeType @@ var "tname" @@ (Rewriting.wrapTypeToRecord @@ var "wt") @@ var "cx",
      _Type_record>>: "fts" ~>
        Eithers.map
          ("__props" ~> common @@ list [
            inject Shacl._CommonConstraint Shacl._CommonConstraint_property
              (Sets.fromList (Lists.map
                ("__p" ~> inject Shacl._Reference Shacl._Reference_definition (var "__p"))
                (var "__props")) :: TypedTerm (S.Set (Shacl.Reference Shacl.PropertyShape)))])
          (Eithers.mapList
            ("__pair" ~> encodeFieldType @@ var "tname" @@ (just (Pairs.first (var "__pair"))) @@ (Pairs.second (var "__pair")) @@ var "cx")
            (Lists.zip (Lists.map ("__i" ~> Literals.int32ToBigint (var "__i")) (Math.range (int32 0) (Lists.length (var "fts")))) (var "fts"))),
      _Type_set>>: lambda "_" $ var "any",
      _Type_union>>: "fts" ~>
        Eithers.map
          ("__props" ~> common @@ list [
            inject Shacl._CommonConstraint Shacl._CommonConstraint_xone
              (Sets.fromList (Lists.map
                ("__p" ~> inject Shacl._Reference Shacl._Reference_anonymous (node @@ list [
                  inject Shacl._CommonConstraint Shacl._CommonConstraint_property
                    -- A presence-only guard beside the full property shape: a validator that skips a recursive
                    -- shape (pyshacl treats it as conforming) would otherwise let the branch match every node
                    (Sets.fromList (list [
                      inject Shacl._Reference Shacl._Reference_definition (var "__p"),
                      inject Shacl._Reference Shacl._Reference_anonymous (record Shacl._PropertyShape [
                        Shacl._PropertyShape_common>>: common @@ (list ([] :: [TypedTerm Shacl.CommonConstraint])),
                        Shacl._PropertyShape_constraints>>:
                          (Sets.fromList (list [inject Shacl._PropertyShapeConstraint Shacl._PropertyShapeConstraint_minCount (bigint 1)]) :: TypedTerm (S.Set Shacl.PropertyShapeConstraint)),
                        Shacl._PropertyShape_defaultValue>>: nothing,
                        Shacl._PropertyShape_description>>: wrap Rdf._LangStrings (Maps.empty :: TypedTerm (M.Map (Maybe Rdf.LanguageTag) String)),
                        Shacl._PropertyShape_name>>: wrap Rdf._LangStrings (Maps.empty :: TypedTerm (M.Map (Maybe Rdf.LanguageTag) String)),
                        Shacl._PropertyShape_order>>: nothing,
                        Shacl._PropertyShape_path>>: project Shacl._PropertyShape Shacl._PropertyShape_path @@
                          (project Shacl._Definition Shacl._Definition_target @@ var "__p")])]) :: TypedTerm (S.Set (Shacl.Reference Shacl.PropertyShape)))]))
                (var "__props")) :: TypedTerm (S.Set (Shacl.Reference Shacl.Shape)))])
          (Eithers.mapList
            ("__ft" ~> encodeFieldType @@ var "tname" @@ nothing @@ var "__ft" @@ var "cx")
            (var "fts")),
      _Type_unit>>: constant $ var "any",
      _Type_variable>>: lambda "vname" $
        right (common @@ list [
          inject Shacl._CommonConstraint Shacl._CommonConstraint_node
            (Sets.fromList (list [
              inject Shacl._Reference Shacl._Reference_named (nameToIri @@ var "vname")]) :: TypedTerm (S.Set (Shacl.Reference Shacl.NodeShape)))])]

-- | Construct a Left Error
err :: TypedTermDefinition (String -> Either Error a)
err = define "err" $
  doc "Construct an error result with the given message" $
  lambda "msg" $
    left (Error.errorOther $ Error.otherError (var "msg"))

-- | Fold over a list, accumulating results and threading context
foldAccumResult :: TypedTermDefinition ((I.Int32 -> a -> Either Error (b, I.Int32)) -> I.Int32 -> [a] -> Either Error ([b], I.Int32))
foldAccumResult = define "foldAccumResult" $
  doc "Fold over a list, accumulating results and threading context through each step" $
  lambda "f" $ lambda "cx" $ lambda "xs" $
    Optionals.match (Lists.uncons (var "xs")) (right (pair (list ([] :: [TypedTerm b])) (var "cx"))) (lambda "p" $
        Eithers.bind
          (var "f" @@ var "cx" @@ Pairs.first (var "p"))
          ("__r" ~> Eithers.map
            ("__rest" ~> pair
              (Lists.cons (Pairs.first (var "__r")) (Pairs.first (var "__rest")))
              (Pairs.second (var "__rest")))
            (foldAccumResult @@ var "f" @@ (Pairs.second (var "__r")) @@ Pairs.second (var "p"))))

-- | Construct triples from a subject, predicate IRI, and list of object nodes
forObjects :: TypedTerm (Rdf.Resource -> Rdf.Iri -> [Rdf.Node] -> [Rdf.Triple])
forObjects = TypedTerm $ TermVariable $ Name "hydra.rdf.utils.forObjects"

-- | Construct a key IRI from a string
keyIri :: TypedTerm (String -> Rdf.Iri)
keyIri = TypedTerm $ TermVariable $ Name "hydra.rdf.utils.keyIri"

-- | Convert a Name to an RDF IRI
nameToIri :: TypedTerm (Name -> Rdf.Iri)
nameToIri = TypedTerm $ TermVariable $ Name "hydra.rdf.utils.nameToIri"

-- | Get the next blank node, updating the context
nextBlankNode :: TypedTerm (I.Int32 -> (Rdf.Resource, I.Int32))
nextBlankNode = TypedTerm $ TermVariable $ Name "hydra.rdf.utils.nextBlankNode"

-- | Construct a SHACL node shape from a list of common constraints
node :: TypedTermDefinition ([Shacl.CommonConstraint] -> Shacl.Shape)
node = define "node" $
  doc "Construct a SHACL node shape from a list of common constraints" $
  lambda "constraints" $
    inject Shacl._Shape Shacl._Shape_node
      (record Shacl._NodeShape [Shacl._NodeShape_common>>: common @@ var "constraints"])

-- | Construct a default SHACL property shape with a given IRI path
property :: TypedTermDefinition (Rdf.Iri -> Shacl.PropertyShape)
property = define "property" $
  doc "Construct a default property shape with the given IRI as its path" $
  lambda "iri" $
    record Shacl._PropertyShape [
      Shacl._PropertyShape_common>>: defaultCommonProperties,
      Shacl._PropertyShape_constraints>>: (Sets.empty :: TypedTerm (S.Set Shacl.PropertyShapeConstraint)),
      Shacl._PropertyShape_defaultValue>>: nothing,
      Shacl._PropertyShape_description>>: wrap Rdf._LangStrings (Maps.empty :: TypedTerm (M.Map (Maybe Rdf.LanguageTag) String)),
      Shacl._PropertyShape_name>>: wrap Rdf._LangStrings (Maps.empty :: TypedTerm (M.Map (Maybe Rdf.LanguageTag) String)),
      Shacl._PropertyShape_order>>: nothing,
      Shacl._PropertyShape_path>>: var "iri"]

-- | Construct an IRI for a record field property
propertyIri :: TypedTerm (Name -> Name -> Rdf.Iri)
propertyIri = TypedTerm $ TermVariable $ Name "hydra.rdf.utils.propertyIri"

-- | Construct an RDF namespace IRI
rdfIri :: TypedTerm (String -> Rdf.Iri)
rdfIri = TypedTerm $ TermVariable $ Name "hydra.rdf.utils.rdfIri"

-- | Convert an RDF Resource to a Node
resourceToNode :: TypedTerm (Rdf.Resource -> Rdf.Node)
resourceToNode = TypedTerm $ TermVariable $ Name "hydra.rdf.utils.resourceToNode"

-- | Main SHACL coder: encode a module's type elements into a ShapesGraph
shaclCoder :: TypedTermDefinition (Module -> I.Int32 -> Graph -> Either Error (Shacl.ShapesGraph, I.Int32))
shaclCoder = define "shaclCoder" $
  doc "Encode a module's type elements as a SHACL ShapesGraph" $
  lambda "mod" $ lambda "cx" $ lambda "g" $ lets [
    "typeEls">: Optionals.givens (Lists.map
      ("d" ~> match _Definition (var "d") (Just nothing) [
        _Definition_type>>: "td" ~>
          just (Annotations.typeBinding @@ (Packaging.typeDefinitionName $ var "td") @@ (Core.typeSchemeBody $ Packaging.typeDefinitionBody $ var "td"))])
      (Packaging.moduleDefinitions (var "mod"))),
    "toShape">: lambda "el" $
      Eithers.bind
        (Eithers.bimap
          ("__de" ~> Error.errorOther (Error.otherError ((unwrap _DecodingError) @@ var "__de")))
          ("__t" ~> var "__t")
          (Phantoms.decoderFor _Type @@ var "g" @@ (Core.bindingTerm (var "el"))))
        ("__typ" ~> Eithers.map
          ("__cp" ~> record Shacl._Definition [
            Shacl._Definition_iri>>: elementIri @@ var "el",
            Shacl._Definition_target>>: inject Shacl._Shape Shacl._Shape_node
              (record Shacl._NodeShape [Shacl._NodeShape_common>>: var "__cp"])])
          (encodeType @@ (Core.bindingName (var "el")) @@ var "__typ" @@ var "cx"))] $
    Eithers.map
      ("__shapes" ~> pair
        (wrap Shacl._ShapesGraph (Sets.fromList (var "__shapes") :: TypedTerm (S.Set (Shacl.Definition Shacl.Shape))))
        (var "cx"))
      (Eithers.mapList (var "toShape") (var "typeEls"))

-- | Extract subject nodes from a list of Descriptions
subjectsOf :: TypedTerm ([Rdf.Description] -> [Rdf.Node])
subjectsOf = TypedTerm $ TermVariable $ Name "hydra.rdf.utils.subjectsOf"

-- | Extract triples from a list of Descriptions
triplesOf :: TypedTerm ([Rdf.Description] -> [Rdf.Triple])
triplesOf = TypedTerm $ TermVariable $ Name "hydra.rdf.utils.triplesOf"

-- | Construct an 'expected X, found Y' error
unexpectedE :: TypedTermDefinition (String -> String -> Either Error a)
unexpectedE = define "unexpectedE" $
  doc "Construct an error for unexpected input, given expected and found descriptions" $
  lambda "expected" $ lambda "found" $
    err @@ (Strings.concat $ list [
      string "Expected ",
      var "expected",
      string ", found: ",
      var "found"])

-- | Add an rdf:type triple to an RDF Description
withType :: TypedTermDefinition (Name -> Rdf.Description -> Either Error Rdf.Description)
withType = define "withType" $
  doc "Add an rdf:type triple to an RDF Description; fails if the subject is a literal, which cannot carry a type" $
  lambda "name" $ lambda "desc" $ lets [
    "subj">: project Rdf._Description Rdf._Description_subject @@ var "desc",
    "triples">: unwrap Rdf._Graph @@ (project Rdf._Description Rdf._Description_graph @@ var "desc"),
    "build">: lambda "subjRes" $ lets [
      "triple">: record Rdf._Triple [
        Rdf._Triple_subject>>: var "subjRes",
        Rdf._Triple_predicate>>: rdfIri @@ string "type",
        Rdf._Triple_object>>: inject Rdf._Node Rdf._Node_iri (nameToIri @@ var "name")]] $
      right (record Rdf._Description [
        Rdf._Description_subject>>: var "subj",
        Rdf._Description_graph>>: wrap Rdf._Graph (Sets.insert (var "triple") (var "triples") :: TypedTerm (S.Set Rdf.Triple))])] $
    match Rdf._Node (var "subj") Nothing [
      Rdf._Node_iri>>: lambda "iri" $ var "build" @@ inject Rdf._Resource Rdf._Resource_iri (var "iri"),
      Rdf._Node_bnode>>: lambda "bnode" $ var "build" @@ inject Rdf._Resource Rdf._Resource_bnode (var "bnode"),
      Rdf._Node_literal>>: constant $ unexpectedE @@ string "IRI or blank node subject" @@ string "literal subject"]


-- Utility functions referenced by the coder but defined in Rdf.Utils.
-- These are provided as DSL term references to the staging implementations.

-- | Construct an XSD datatype IRI from a local name
xmlSchemaDatatypeIri :: TypedTerm (String -> Rdf.Iri)
xmlSchemaDatatypeIri = TypedTerm $ TermVariable $ Name "hydra.rdf.utils.xmlSchemaDatatypeIri"
