{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Rdf.Utils where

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
import qualified Hydra.Core.Dsl.Lib.Ordering                  as Ordering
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
import qualified Hydra.Rdf.Syntax as Rdf
import qualified Hydra.Sources.Rdf.Syntax as RdfSyntax


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.rdf.utils"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.formatting", ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.math", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.ordering", ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.model", ModuleName "hydra.core.names", ModuleName "hydra.core.packaging", ModuleName "hydra.core.util", ModuleName "hydra.rdf.syntax"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Utility functions for working with RDF graphs and descriptions")}
  where
    definitions = [
      toDefinition descriptionsToGraph,
      toDefinition emptyDescription,
      toDefinition emptyLangStrings,
      toDefinition emptyRdfGraph,
      toDefinition encodeLiteral,
      toDefinition forObjects,
      toDefinition iri,
      toDefinition keyIri,
      toDefinition mergeGraphs,
      toDefinition nameToIri,
      toDefinition nextBlankNode,
      toDefinition propertyIri,
      toDefinition rdfIri,
      toDefinition resourceToNode,
      toDefinition subjectsOf,
      toDefinition triplesOf,
      toDefinition xmlSchemaDatatypeIri,
      toDefinition xsdDecimalString,
      toDefinition xsdFloatString]


-- | Convert a list of descriptions to an RDF graph
descriptionsToGraph :: TypedTermDefinition ([Rdf.Description] -> Rdf.Graph)
descriptionsToGraph = define "descriptionsToGraph" $
  doc "Convert a list of descriptions to an RDF graph" $
  lambda "ds" $
    wrap Rdf._Graph (Sets.fromList (triplesOf @@ var "ds"))

-- | Create an empty description with the given node
emptyDescription :: TypedTermDefinition (Rdf.Node -> Rdf.Description)
emptyDescription = define "emptyDescription" $
  doc "Create an empty description with a given node" $
  lambda "node" $
    record Rdf._Description [
      Rdf._Description_subject>>: var "node",
      Rdf._Description_graph>>: emptyRdfGraph]

-- | An empty LangStrings value
emptyLangStrings :: TypedTermDefinition Rdf.LangStrings
emptyLangStrings = define "emptyLangStrings" $
  doc "An empty LangStrings value" $
  wrap Rdf._LangStrings (Maps.empty :: TypedTerm (M.Map (Maybe Rdf.LanguageTag) String))

-- | An empty RDF graph
emptyRdfGraph :: TypedTermDefinition Rdf.Graph
emptyRdfGraph = define "emptyRdfGraph" $
  doc "An empty RDF graph" $
  wrap Rdf._Graph (Sets.empty :: TypedTerm (S.Set Rdf.Triple))

-- | Encode a Hydra literal as an RDF literal
encodeLiteral :: TypedTermDefinition (Literal -> Rdf.Literal)
encodeLiteral = define "encodeLiteral" $
  doc "Encode a Hydra literal as an RDF literal" $
  lambda "lit" $
    match _Literal (var "lit") Nothing [
      _Literal_binary>>: lambda "s" $
        record Rdf._Literal [
          Rdf._Literal_lexicalForm>>: Literals.binaryToBase64 (var "s"),
          Rdf._Literal_datatypeIri>>: xmlSchemaDatatypeIri @@ string "base64Binary",
          Rdf._Literal_languageTag>>: nothing],
      _Literal_boolean>>: lambda "b" $
        record Rdf._Literal [
          Rdf._Literal_lexicalForm>>: Logic.ifElse (var "b") (string "true") (string "false"),
          Rdf._Literal_datatypeIri>>: xmlSchemaDatatypeIri @@ string "boolean",
          Rdf._Literal_languageTag>>: nothing],
      _Literal_decimal>>: lambda "d" $
        record Rdf._Literal [
          Rdf._Literal_lexicalForm>>: xsdDecimalString @@ (Literals.printDecimal (var "d")),
          Rdf._Literal_datatypeIri>>: xmlSchemaDatatypeIri @@ string "decimal",
          Rdf._Literal_languageTag>>: nothing],
      _Literal_float>>: lambda "f" $
        match _FloatValue (var "f") Nothing [
          _FloatValue_float32>>: lambda "v" $
            record Rdf._Literal [
              Rdf._Literal_lexicalForm>>: xsdFloatString @@ (Literals.printFloat32 (var "v")),
              Rdf._Literal_datatypeIri>>: xmlSchemaDatatypeIri @@ string "float",
              Rdf._Literal_languageTag>>: nothing],
          _FloatValue_float64>>: lambda "v" $
            record Rdf._Literal [
              Rdf._Literal_lexicalForm>>: xsdFloatString @@ (Literals.printFloat64 (var "v")),
              Rdf._Literal_datatypeIri>>: xmlSchemaDatatypeIri @@ string "double",
              Rdf._Literal_languageTag>>: nothing]],
      _Literal_integer>>: lambda "i" $
        match _IntegerValue (var "i") Nothing [
          _IntegerValue_bigint>>: lambda "v" $
            record Rdf._Literal [
              Rdf._Literal_lexicalForm>>: Literals.printBigint (var "v"),
              Rdf._Literal_datatypeIri>>: xmlSchemaDatatypeIri @@ string "integer",
              Rdf._Literal_languageTag>>: nothing],
          _IntegerValue_int8>>: lambda "v" $
            record Rdf._Literal [
              Rdf._Literal_lexicalForm>>: Literals.printInt8 (var "v"),
              Rdf._Literal_datatypeIri>>: xmlSchemaDatatypeIri @@ string "byte",
              Rdf._Literal_languageTag>>: nothing],
          _IntegerValue_int16>>: lambda "v" $
            record Rdf._Literal [
              Rdf._Literal_lexicalForm>>: Literals.printInt16 (var "v"),
              Rdf._Literal_datatypeIri>>: xmlSchemaDatatypeIri @@ string "short",
              Rdf._Literal_languageTag>>: nothing],
          _IntegerValue_int32>>: lambda "v" $
            record Rdf._Literal [
              Rdf._Literal_lexicalForm>>: Literals.printInt32 (var "v"),
              Rdf._Literal_datatypeIri>>: xmlSchemaDatatypeIri @@ string "int",
              Rdf._Literal_languageTag>>: nothing],
          _IntegerValue_int64>>: lambda "v" $
            record Rdf._Literal [
              Rdf._Literal_lexicalForm>>: Literals.printInt64 (var "v"),
              Rdf._Literal_datatypeIri>>: xmlSchemaDatatypeIri @@ string "long",
              Rdf._Literal_languageTag>>: nothing],
          _IntegerValue_uint8>>: lambda "v" $
            record Rdf._Literal [
              Rdf._Literal_lexicalForm>>: Literals.printUint8 (var "v"),
              Rdf._Literal_datatypeIri>>: xmlSchemaDatatypeIri @@ string "unsignedByte",
              Rdf._Literal_languageTag>>: nothing],
          _IntegerValue_uint16>>: lambda "v" $
            record Rdf._Literal [
              Rdf._Literal_lexicalForm>>: Literals.printUint16 (var "v"),
              Rdf._Literal_datatypeIri>>: xmlSchemaDatatypeIri @@ string "unsignedShort",
              Rdf._Literal_languageTag>>: nothing],
          _IntegerValue_uint32>>: lambda "v" $
            record Rdf._Literal [
              Rdf._Literal_lexicalForm>>: Literals.printUint32 (var "v"),
              Rdf._Literal_datatypeIri>>: xmlSchemaDatatypeIri @@ string "unsignedInt",
              Rdf._Literal_languageTag>>: nothing],
          _IntegerValue_uint64>>: lambda "v" $
            record Rdf._Literal [
              Rdf._Literal_lexicalForm>>: Literals.printUint64 (var "v"),
              Rdf._Literal_datatypeIri>>: xmlSchemaDatatypeIri @@ string "unsignedLong",
              Rdf._Literal_languageTag>>: nothing]],
      _Literal_string>>: lambda "s" $
        record Rdf._Literal [
          Rdf._Literal_lexicalForm>>: var "s",
          Rdf._Literal_datatypeIri>>: xmlSchemaDatatypeIri @@ string "string",
          Rdf._Literal_languageTag>>: nothing]]

-- | Create triples from a subject, predicate, and list of object nodes
forObjects :: TypedTermDefinition (Rdf.Resource -> Rdf.Iri -> [Rdf.Node] -> [Rdf.Triple])
forObjects = define "forObjects" $
  doc "Create triples from a subject, predicate, and list of object nodes" $
  lambda "subj" $ lambda "pred" $ lambda "objs" $
    Lists.map
      (lambda "obj" $ record Rdf._Triple [
        Rdf._Triple_subject>>: var "subj",
        Rdf._Triple_predicate>>: var "pred",
        Rdf._Triple_object>>: var "obj"])
      (var "objs")

-- | Construct an IRI from a namespace and local name
iri :: TypedTermDefinition (String -> String -> Rdf.Iri)
iri = define "iri" $
  doc "Construct an IRI from a namespace and local name" $
  lambda "ns" $ lambda "local" $
    wrap Rdf._Iri (Strings.concat2 (var "ns") (var "local"))

-- | Construct a key IRI from a local name
keyIri :: TypedTermDefinition (String -> Rdf.Iri)
keyIri = define "keyIri" $
  doc "Construct a key IRI from a local name" $
  lambda "local" $
    iri @@ string "urn:key:" @@ var "local"

-- | Merge a list of RDF graphs into a single graph
mergeGraphs :: TypedTermDefinition ([Rdf.Graph] -> Rdf.Graph)
mergeGraphs = define "mergeGraphs" $
  doc "Merge a list of RDF graphs into a single graph" $
  lambda "graphs" $
    wrap Rdf._Graph
      ((Sets.unions (Lists.map (unwrap Rdf._Graph) (var "graphs"))) :: TypedTerm (S.Set Rdf.Triple))

-- | Convert a Hydra name to an RDF IRI
nameToIri :: TypedTermDefinition (Name -> Rdf.Iri)
nameToIri = define "nameToIri" $
  doc "Convert a Hydra name to an RDF IRI" $
  lambda "name" $
    wrap Rdf._Iri (Strings.concat2 (string "urn:") (Core.unName $ var "name"))

-- | Generate the next blank node and an updated counter
nextBlankNode :: TypedTermDefinition (I.Int32 -> (Rdf.Resource, I.Int32))
nextBlankNode = define "nextBlankNode" $
  doc "Generate the next blank node and an incremented counter" $
  lambda "counter" $
    pair
      (inject Rdf._Resource Rdf._Resource_bnode
        (wrap Rdf._BlankNode (Strings.concat2 (string "b") (Literals.printInt32 (var "counter")))))
      (Math.add (var "counter") (int32 1))

-- | Construct a property IRI from a record name and field name
propertyIri :: TypedTermDefinition (Name -> Name -> Rdf.Iri)
propertyIri = define "propertyIri" $
  doc "Construct a property IRI from a record name and field name" $
  lambda "rname" $ lambda "fname" $ lets [
    "qualName">: Names.qualifyName @@ var "rname",
    "gname">: Util.qualifiedNameModuleName (var "qualName"),
    "local_">: Util.qualifiedNameLocal (var "qualName")] $
    wrap Rdf._Iri
      (Strings.concat $ list [
        string "urn:",
        Optionals.match (var "gname") (string "") (unwrap _ModuleName),
        string "#",
        Formatting.decapitalize @@ var "local_",
        Formatting.capitalize @@ (Core.unName $ var "fname")])

-- | Construct an RDF namespace IRI
rdfIri :: TypedTermDefinition (String -> Rdf.Iri)
rdfIri = define "rdfIri" $
  doc "Construct an RDF namespace IRI" $
  lambda "local" $
    iri @@ string "http://www.w3.org/1999/02/22-rdf-syntax-ns#" @@ var "local"

-- | Convert a resource to a node
resourceToNode :: TypedTermDefinition (Rdf.Resource -> Rdf.Node)
resourceToNode = define "resourceToNode" $
  doc "Convert a resource to a node" $
  lambda "r" $
    match Rdf._Resource (var "r") Nothing [
      Rdf._Resource_iri>>: lambda "i" $ inject Rdf._Node Rdf._Node_iri (var "i"),
      Rdf._Resource_bnode>>: lambda "b" $ inject Rdf._Node Rdf._Node_bnode (var "b")]

-- | Extract subjects from a list of descriptions
subjectsOf :: TypedTermDefinition ([Rdf.Description] -> [Rdf.Node])
subjectsOf = define "subjectsOf" $
  doc "Extract subjects from a list of descriptions" $
  lambda "descs" $
    Lists.map (project Rdf._Description Rdf._Description_subject) (var "descs")

-- | Extract all triples from a list of descriptions
triplesOf :: TypedTermDefinition ([Rdf.Description] -> [Rdf.Triple])
triplesOf = define "triplesOf" $
  doc "Extract all triples from a list of descriptions" $
  lambda "descs" $
    Lists.concat (Lists.map
      (lambda "d" $ Sets.toList ((unwrap Rdf._Graph @@ (project Rdf._Description Rdf._Description_graph @@ var "d")) :: TypedTerm (S.Set Rdf.Triple)))
      (var "descs"))

-- | Construct an XML Schema datatype IRI
xmlSchemaDatatypeIri :: TypedTermDefinition (String -> Rdf.Iri)
xmlSchemaDatatypeIri = define "xmlSchemaDatatypeIri" $
  doc "Construct an XML Schema datatype IRI" $
  lambda "local" $
    iri @@ string "http://www.w3.org/2001/XMLSchema#" @@ var "local"

-- | Rewrite a printed decimal as an xsd:decimal lexical form
xsdDecimalString :: TypedTermDefinition (String -> String)
xsdDecimalString = define "xsdDecimalString" $
  doc "Rewrite a printed decimal as an xsd:decimal lexical form, which allows no exponent: a mantissa with an exponent is written positionally" $
  lambda "s" $
    "parts" <~ Strings.splitOn (string "e") (Strings.toLower (var "s")) $
    Logic.ifElse (Lists.isEmpty (Lists.drop (int32 1) (var "parts")))
      (var "s")
      ("mantissa" <~ Optionals.withDefault (string "") (Lists.head (var "parts")) $
       "exponent" <~ Optionals.withDefault (int32 0) (Literals.parseInt32 (Optionals.withDefault (string "0") (Lists.head (Lists.reverse (Strings.splitOn (string "+") (Optionals.withDefault (string "0") (Lists.head (Lists.drop (int32 1) (var "parts"))))))))) $
       "unsigned" <~ Optionals.withDefault (string "") (Lists.head (Lists.reverse (Strings.splitOn (string "-") (var "mantissa")))) $
       "sign" <~ Logic.ifElse (Equality.equal (Lists.length (Strings.splitOn (string "-") (var "mantissa"))) (int32 2)) (string "-") (string "") $
       "wholePart" <~ Optionals.withDefault (string "") (Lists.head (Strings.splitOn (string ".") (var "unsigned"))) $
       "fracPart0" <~ Optionals.withDefault (string "") (Lists.head (Lists.drop (int32 1) (Strings.splitOn (string ".") (var "unsigned")))) $
       "fracPart" <~ Logic.ifElse (Equality.equal (var "fracPart0") (string "0")) (string "") (var "fracPart0") $
       "digits" <~ Strings.concat2 (var "wholePart") (var "fracPart") $
       "count" <~ Strings.length (var "digits") $
       "position" <~ Math.add (Strings.length (var "wholePart")) (var "exponent") $
       "zeros" <~ (lambda "n" $ Strings.fromList (Lists.replicate (var "n") (int32 48))) $
       Strings.concat2 (var "sign") (Logic.ifElse
         (Ordering.lte (var "position") (int32 0))
         (Strings.concat (list [string "0.", var "zeros" @@ (Math.negate (var "position")), var "digits"]))
         (Logic.ifElse
           (Ordering.gte (var "position") (var "count"))
           (Strings.concat2 (var "digits") (var "zeros" @@ (Math.sub (var "position") (var "count"))))
           (Strings.concat (list [
             Strings.fromList (Lists.take (var "position") (Strings.toList (var "digits"))),
             string ".",
             Strings.fromList (Lists.drop (var "position") (Strings.toList (var "digits")))])))))

-- | Rewrite a printed float as an xsd:float or xsd:double lexical form
xsdFloatString :: TypedTermDefinition (String -> String)
xsdFloatString = define "xsdFloatString" $
  doc "Rewrite a printed float as an xsd:float or xsd:double lexical form, which spells the special values INF, -INF and NaN" $
  lambda "s" $
    "lower" <~ Strings.toLower (var "s") $
    Logic.ifElse (Logic.or (Equality.equal (var "lower") (string "infinity")) (Equality.equal (var "lower") (string "inf")))
      (string "INF")
      (Logic.ifElse (Logic.or (Equality.equal (var "lower") (string "-infinity")) (Equality.equal (var "lower") (string "-inf")))
        (string "-INF")
        (Logic.ifElse (Equality.equal (var "lower") (string "nan"))
          (string "NaN")
          (var "s")))
