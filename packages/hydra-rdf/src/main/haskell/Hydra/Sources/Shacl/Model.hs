module Hydra.Sources.Shacl.Model where

-- Standard imports for type-level sources outside of the kernel
import           Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Dsl.Annotations
import           Hydra.Core.Overlay.Haskell.Bootstrap
import           Hydra.Core.Overlay.Haskell.Dsl.Types                 ((>:), (@@))
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types                 as T
import qualified Hydra.Sources.Kernel.Types.Core as Core
import qualified Data.List                       as L
import qualified Data.Map                        as M
import qualified Data.Set                        as S
import qualified Data.Maybe                      as Y

-- Additional imports
import qualified Hydra.Sources.Rdf.Syntax    as RdfSyntax


ns :: ModuleName
ns = ModuleName "hydra.rdf.shacl.model"

define :: String -> Type -> TypeDefinition
define = defineType ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = (DefinitionType <$> definitions),
            moduleDependencies = unqualifiedDep <$> [ModuleName "hydra.rdf.syntax"],
            moduleMetadata = descriptionMetadata (Just "A SHACL syntax model. See https://www.w3.org/TR/shacl")}
  where
    definitions = [
      closed,
      commonConstraint,
      commonProperties,
      definition,
      nodeKind,
      nodeShape,
      pattern_,
      propertyShape,
      propertyShapeConstraint,
      qualifiedValueShape,
      reference,
      severity,
      shape,
      shapesGraph]

closed :: TypeDefinition
closed = define "Closed" $
  doc "A SHACL closed-shape constraint, restricting a node's properties to those explicitly listed or ignored" $
  see "https://www.w3.org/TR/shacl/#ClosedPatterConstraintComponent" $
  T.record [
    "isClosed">: T.boolean,
    "ignoredProperties">: T.optional $ T.set $ rdf "Property"]

commonConstraint :: TypeDefinition
commonConstraint = define "CommonConstraint" $
  doc "Any of a number of constraint parameters which can be applied either to node or property shapes" $
  T.union [
    "and">:
      see "https://www.w3.org/TR/shacl/#AndConstraintComponent" $
      T.set $ shacl "Reference" @@ shacl "Shape",

    "closed">:
      see "https://www.w3.org/TR/shacl/#ClosedConstraintComponent" $
      shacl "Closed",

    "class">:
      see "https://www.w3.org/TR/shacl/#ClassConstraintComponent" $
      T.set $ rdf "RdfsClass",

    "datatype">:
      see "https://www.w3.org/TR/shacl/#DatatypeConstraintComponent" $
      rdf "Iri",

    "disjoint">:
      see "https://www.w3.org/TR/shacl/#DisjointConstraintComponent" $
      T.set $ rdf "Property",

    "equals">:
      see "https://www.w3.org/TR/shacl/#EqualsConstraintComponent" $
      T.set $ rdf "Property",

    "hasValue">:
      doc ("Specifies the condition that at least one value node is equal to the given RDF term. " ++
           "See https://www.w3.org/TR/shacl/#HasValueConstraintComponent") $
      T.set $ rdf "Node",

    "in">:
      doc ("Specifies the condition that each value node is a member of a provided SHACL list. " ++
           "See https://www.w3.org/TR/shacl/#InConstraintComponent") $
      T.list $ rdf "Node",

    "languageIn">:
      see "https://www.w3.org/TR/shacl/#LanguageInConstraintComponent" $
      T.set $ rdf "LanguageTag",

    "nodeKind">:
      see "https://www.w3.org/TR/shacl/#NodeKindConstraintComponent" $
      shacl "NodeKind",

    "node">:
      see "https://www.w3.org/TR/shacl/#NodeConstraintComponent" $
      T.set $ shacl "Reference" @@ shacl "NodeShape",

    "not">:
      see "https://www.w3.org/TR/shacl/#NotConstraintComponent" $
      T.set $ shacl "Reference" @@ shacl "Shape",

    "maxExclusive">:
      see "https://www.w3.org/TR/shacl/#MaxExclusiveConstraintComponent" $
      rdf "Literal",

    "maxInclusive">:
      see "https://www.w3.org/TR/shacl/#MaxInclusiveConstraintComponent" $
      rdf "Literal",

    "maxLength">:
      see "https://www.w3.org/TR/shacl/#MaxLengthConstraintComponent" $
      T.bigint,

    "minExclusive">:
      see "https://www.w3.org/TR/shacl/#MinExclusiveConstraintComponent" $
      rdf "Literal",

    "minInclusive">:
      see "https://www.w3.org/TR/shacl/#MinInclusiveConstraintComponent" $
      rdf "Literal",

    "minLength">:
      see "https://www.w3.org/TR/shacl/#MinLengthConstraintComponent" $
      T.bigint,

    "pattern">:
      see "https://www.w3.org/TR/shacl/#PatternConstraintComponent" $
      shacl "Pattern",

    "property">:
      see "https://www.w3.org/TR/shacl/#PropertyConstraintComponent" $
      T.set $ shacl "Reference" @@ shacl "PropertyShape",

    "or">:
      see "https://www.w3.org/TR/shacl/#OrConstraintComponent" $
      T.set $ shacl "Reference" @@ shacl "Shape",

    "xone">:
      see "https://www.w3.org/TR/shacl/#XoneConstraintComponent" $
      T.set $ shacl "Reference" @@ shacl "Shape"]

commonProperties :: TypeDefinition
commonProperties = define "CommonProperties" $
  doc "Common constraint parameters and other properties for SHACL shapes" $
  T.record [
    "constraints">:
      doc "Common constraint parameters attached to this shape"
      $ T.set $ shacl "CommonConstraint",

    "deactivated">:
      see "https://www.w3.org/TR/shacl/#deactivated" $
      T.optional T.boolean,

    "message">:
      see "https://www.w3.org/TR/shacl/#message" $
      rdf "LangStrings",

    "severity">:
      see "https://www.w3.org/TR/shacl/#severity" $
      shacl "Severity",

    "targetClass">:
      see "https://www.w3.org/TR/shacl/#targetClass" $
      T.set $ rdf "RdfsClass",

    "targetNode">:
      see "https://www.w3.org/TR/shacl/#targetNode" $
      T.set $ rdf "IriOrLiteral",

    "targetObjectsOf">:
      see "https://www.w3.org/TR/shacl/#targetObjectsOf" $
      T.set $ rdf "Property",

    "targetSubjectsOf">:
      see "https://www.w3.org/TR/shacl/#targetSubjectsOf" $
      T.set $ rdf "Property"]

definition :: TypeDefinition
definition = define "Definition" $
  doc "An instance of a type like sh:Shape or sh:NodeShape, together with a unique IRI for that instance" $
  T.forAll "a" $ T.record [
    "iri">: rdf "Iri",
    "target">: "a"]

nodeKind :: TypeDefinition
nodeKind = define "NodeKind" $
  doc "The SHACL node kind of an RDF term" $
  T.union [
  "blankNode">: doc "A blank node" T.unit,
  "iri">: doc "An IRI" T.unit,
  "literal">: doc "A literal" T.unit,
  "blankNodeOrIri">: doc "A blank node or an IRI" T.unit,
  "blankNodeOrLiteral">: doc "A blank node or a literal" T.unit,
  "iriOrLiteral">: doc "An IRI or a literal" T.unit]

nodeShape :: TypeDefinition
nodeShape = define "NodeShape" $
  doc "A SHACL node shape. See https://www.w3.org/TR/shacl/#node-shapes" $
  T.record [
    "common">: shacl "CommonProperties"]

pattern_ :: TypeDefinition
pattern_ = define "Pattern" $
  doc "A SHACL pattern. See https://www.w3.org/TR/shacl/#PatternConstraintComponent" $
  T.record [
    "regex">: T.string,
    "flags">: T.optional T.string]

propertyShape :: TypeDefinition
propertyShape = define "PropertyShape" $
  doc "A SHACL property shape. See https://www.w3.org/TR/shacl/#property-shapes" $
  T.record [
    "common">: shacl "CommonProperties",

    "constraints">:
      doc "Any property shape -specific constraint parameters" $
      T.set $ shacl "PropertyShapeConstraint",

    "defaultValue">:
      see "https://www.w3.org/TR/shacl/#defaultValue" $
      T.optional $ rdf "Node",

    "description">:
      see "https://www.w3.org/TR/shacl/#name" $
      rdf "LangStrings",

    "name">:
      see "https://www.w3.org/TR/shacl/#name" $
      rdf "LangStrings",

    "order">:
      see "https://www.w3.org/TR/shacl/#order" $
      T.optional T.bigint,

    "path">: rdf "Iri"]
    -- Note: sh:group is omitted for now, for lack of a clear definition of PropertyGroup

propertyShapeConstraint :: TypeDefinition
propertyShapeConstraint = define "PropertyShapeConstraint" $
  doc "A number of constraint parameters which are specific to property shapes, and cannot be applied to node shapes" $
  T.union [

    "lessThan">:
      see "https://www.w3.org/TR/shacl/#LessThanConstraintComponent" $
      T.set $ rdf "Property",

    "lessThanOrEquals">:
      see "https://www.w3.org/TR/shacl/#LessThanOrEqualsConstraintComponent" $
      T.set $ rdf "Property",

    "maxCount">:
      doc ("The maximum cardinality. Node shapes cannot have any value for sh:maxCount. " ++
           "See https://www.w3.org/TR/shacl/#MaxCountConstraintComponent") $
      T.bigint,

    "minCount">:
      doc ("The minimum cardinality. Node shapes cannot have any value for sh:minCount. " ++
           "See https://www.w3.org/TR/shacl/#MinCountConstraintComponent") $
      T.bigint,

    "uniqueLang">:
      see "https://www.w3.org/TR/shacl/#UniqueLangConstraintComponent" $
      T.boolean,

    "qualifiedValueShape">:
      see "https://www.w3.org/TR/shacl/#QualifiedValueShapeConstraintComponent" $
      shacl "QualifiedValueShape"]

qualifiedValueShape :: TypeDefinition
qualifiedValueShape = define "QualifiedValueShape" $
  doc "A SHACL qualified value shape constraint, requiring a count of values conforming to a given shape" $
  see "https://www.w3.org/TR/shacl/#QualifiedValueShapeConstraintComponent" $
  T.record [
    "qualifiedValueShape">: shacl "Reference" @@ shacl "Shape",
    "qualifiedMaxCount">: T.bigint,
    "qualifiedMinCount">: T.bigint,
    "qualifiedValueShapesDisjoint">: T.optional T.boolean]

rdf :: String -> Type
rdf = typeref $ RdfSyntax.ns

reference :: TypeDefinition
reference = define "Reference" $
  doc "Either an instance of a type like sh:Shape or sh:NodeShape, or an IRI which refers to an instance of that type" $
  T.forAll "a" $ T.union [
    "named">: rdf "Iri",
    "anonymous">:
      doc "An anonymous instance"
      "a",
    "definition">:
      doc "An inline definition" $
      shacl "Definition" @@ "a"]

severity :: TypeDefinition
severity = define "Severity" $
  doc "The severity of a SHACL constraint violation" $
  T.union [
  "info">: doc "A non-critical constraint violation indicating an informative message" T.unit,
  "warning">: doc "A non-critical constraint violation indicating a warning" T.unit,
  "violation">: doc "A constraint violation" T.unit]

shacl :: String -> Type
shacl = typeref ns

shape :: TypeDefinition
shape = define "Shape" $
  doc "A SHACL node or property shape. See https://www.w3.org/TR/shacl/#shapes" $
  T.union [
    "node">: shacl "NodeShape",
    "property">: shacl "PropertyShape"]

shapesGraph :: TypeDefinition
shapesGraph = define "ShapesGraph" $
  doc ("An RDF graph containing zero or more shapes that is passed into a SHACL validation process " ++
       "so that a data graph can be validated against the shapes") $
  T.wrap $ T.set $ shacl "Definition" @@ shacl "Shape"
