{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Rdf.Serde where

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
import qualified Hydra.Rdf.Syntax as Rdf
import qualified Hydra.Sources.Rdf.Syntax as RdfSyntax


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.rdf.serde"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.math", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.ordering", ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.serialization", ModuleName "hydra.rdf.syntax"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Serialization functions for converting RDF graphs to N-Triples format expressions")}
  where
    definitions = [
      toDefinition blankNodeToExpr,
      toDefinition escapeIriChar,
      toDefinition escapeIriStr,
      toDefinition escapeLiteralChar,
      toDefinition escapeLiteralString,
      toDefinition graphToExpr,
      toDefinition hexDigit,
      toDefinition iriToExpr,
      toDefinition languageTagToExpr,
      toDefinition literalToExpr,
      toDefinition nodeToExpr,
      toDefinition rdfGraphToNtriples,
      toDefinition resourceToExpr,
      toDefinition tripleToExpr,
      toDefinition uchar4]


blankNodeToExpr :: TypedTermDefinition (Rdf.BlankNode -> Expr)
blankNodeToExpr = define "blankNodeToExpr" $
  doc "Convert a blank node to an expression" $
  lambda "bnode" $
    Serialization.noSep @@ list [
      Serialization.cst @@ string "_:",
      Serialization.cst @@ (unwrap Rdf._BlankNode @@ var "bnode")]

-- | Escape a single IRI character (as code point). The N-Triples IRIREF
--   production excludes #x00-#x20 and <>"{}|^`\\; those characters are emitted
--   as UCHAR (\\u00XX). All other code points (including all of Unicode >= 0x80)
--   pass through verbatim.
escapeIriChar :: TypedTermDefinition (Int -> String)
escapeIriChar = define "escapeIriChar" $
  doc "Escape a single IRI character code to a string" $
  lambda "c" $
    Logic.ifElse
      (Logic.or (Ordering.lte (var "c") (int32 32)) $
          Logic.or (Equality.equal (var "c") (int32 60))   -- '<'
          $ Logic.or (Equality.equal (var "c") (int32 62))   -- '>'
          $ Logic.or (Equality.equal (var "c") (int32 34))   -- '"'
          $ Logic.or (Equality.equal (var "c") (int32 123))  -- '{'
          $ Logic.or (Equality.equal (var "c") (int32 125))  -- '}'
          $ Logic.or (Equality.equal (var "c") (int32 124))  -- '|'
          $ Logic.or (Equality.equal (var "c") (int32 94))   -- '^'
          $ Logic.or (Equality.equal (var "c") (int32 96))   -- '`'
          $ Equality.equal (var "c") (int32 92))             -- '\\'
      (uchar4 @@ var "c")
      (Strings.fromList $ list [var "c"])

escapeIriStr :: TypedTermDefinition (String -> String)
escapeIriStr = define "escapeIriStr" $
  doc "Escape a string for use in an N-Triples IRI. Disallowed characters are emitted as 4-digit UCHAR escapes." $
  lambda "s" $
    Strings.concat (Lists.map (asTerm escapeIriChar) (Strings.toList (var "s")))

-- | Escape a single literal character. Handles \", \\, \n, \r;
--   non-ASCII code points pass through (N-Triples allows any Unicode code point in literals).
escapeLiteralChar :: TypedTermDefinition (Int -> String)
escapeLiteralChar = define "escapeLiteralChar" $
  doc "Escape a single literal character code to a string" $
  lambda "c" $
    Logic.ifElse (Equality.equal (var "c") (int32 34))   -- '"'
      (string "\\\"")
      (Logic.ifElse (Equality.equal (var "c") (int32 92))  -- '\\'
        (string "\\\\")
        (Logic.ifElse (Equality.equal (var "c") (int32 10))  -- '\n'
          (string "\\n")
          (Logic.ifElse (Equality.equal (var "c") (int32 13))  -- '\r'
            (string "\\r")
            (Strings.fromList $ list [var "c"]))))

escapeLiteralString :: TypedTermDefinition (String -> String)
escapeLiteralString = define "escapeLiteralString" $
  doc "Escape a string for use in an N-Triples literal" $
  lambda "s" $
    Strings.concat (Lists.map (asTerm escapeLiteralChar) (Strings.toList (var "s")))

graphToExpr :: TypedTermDefinition (Rdf.Graph -> Expr)
graphToExpr = define "graphToExpr" $
  doc "Convert an RDF graph to an expression" $
  lambda "g" $
    Serialization.newlineSep @@ (Lists.map (asTerm tripleToExpr) (Sets.toList (unwrap Rdf._Graph @@ var "g")))

-- | Convert a value 0-15 to an uppercase hex digit code point ('0'-'9' or 'A'-'F').
hexDigit :: TypedTermDefinition (Int -> Int)
hexDigit = define "hexDigit" $
  doc "Convert a value 0-15 to an uppercase hex digit code point" $
  lambda "n" $
    Logic.ifElse (Ordering.lt (var "n") (int32 10))
      (Math.add (var "n") (int32 48))                        -- '0'
      (Math.add (Math.sub (var "n") (int32 10)) (int32 65))  -- 'A'

iriToExpr :: TypedTermDefinition (Rdf.Iri -> Expr)
iriToExpr = define "iriToExpr" $
  doc "Convert an IRI to an expression" $
  lambda "iri" $
    Serialization.noSep @@ list [
      Serialization.cst @@ string "<",
      Serialization.cst @@ (escapeIriStr @@ (unwrap Rdf._Iri @@ var "iri")),
      Serialization.cst @@ string ">"]

languageTagToExpr :: TypedTermDefinition (Rdf.LanguageTag -> Expr)
languageTagToExpr = define "languageTagToExpr" $
  doc "Convert a language tag to an expression" $
  lambda "lang" $
    Serialization.noSep @@ list [
      Serialization.cst @@ string "@",
      Serialization.cst @@ (unwrap Rdf._LanguageTag @@ var "lang")]

literalToExpr :: TypedTermDefinition (Rdf.Literal -> Expr)
literalToExpr = define "literalToExpr" $
  doc "Convert a literal to an expression" $
  lambda "lit" $ lets [
    "lex">: project Rdf._Literal Rdf._Literal_lexicalForm @@ var "lit",
    "dt">: project Rdf._Literal Rdf._Literal_datatypeIri @@ var "lit",
    "lang">: project Rdf._Literal Rdf._Literal_languageTag @@ var "lit",
    "lexExpr">: Serialization.cst @@
      (Strings.concat $ list [string "\"", escapeLiteralString @@ var "lex", string "\""]),
    "suffix">: Optionals.match (var "lang") (Serialization.noSep @@ list [Serialization.cst @@ string "^^", iriToExpr @@ var "dt"]) (asTerm languageTagToExpr)] $
    Serialization.noSep @@ list [var "lexExpr", var "suffix"]

nodeToExpr :: TypedTermDefinition (Rdf.Node -> Expr)
nodeToExpr = define "nodeToExpr" $
  doc "Convert a node to an expression" $
  lambda "n" $
    match Rdf._Node (var "n") Nothing [
      Rdf._Node_iri>>: lambda "iri" $ iriToExpr @@ var "iri",
      Rdf._Node_bnode>>: lambda "bnode" $ blankNodeToExpr @@ var "bnode",
      Rdf._Node_literal>>: lambda "lit" $ literalToExpr @@ var "lit"]

-- | Convert an RDF graph to an N-Triples string
rdfGraphToNtriples :: TypedTermDefinition (Rdf.Graph -> String)
rdfGraphToNtriples = define "rdfGraphToNtriples" $
  doc "Convert an RDF graph to an N-Triples string" $
  lambda "g" $
    Serialization.printExpr @@ (graphToExpr @@ var "g")

resourceToExpr :: TypedTermDefinition (Rdf.Resource -> Expr)
resourceToExpr = define "resourceToExpr" $
  doc "Convert a resource to an expression" $
  lambda "r" $
    match Rdf._Resource (var "r") Nothing [
      Rdf._Resource_iri>>: lambda "iri" $ iriToExpr @@ var "iri",
      Rdf._Resource_bnode>>: lambda "bnode" $ blankNodeToExpr @@ var "bnode"]

tripleToExpr :: TypedTermDefinition (Rdf.Triple -> Expr)
tripleToExpr = define "tripleToExpr" $
  doc "Convert a triple to an expression" $
  lambda "t" $ lets [
    "subj">: project Rdf._Triple Rdf._Triple_subject @@ var "t",
    "pred">: project Rdf._Triple Rdf._Triple_predicate @@ var "t",
    "obj">: project Rdf._Triple Rdf._Triple_object @@ var "t"] $
    Serialization.spaceSep @@ list [
      resourceToExpr @@ var "subj",
      iriToExpr @@ var "pred",
      nodeToExpr @@ var "obj",
      Serialization.cst @@ string "."]

-- | Encode a code point in the range 0..0xFFFF as a 4-digit UCHAR (\\uXXXX).
--   Inputs above 0xFFFF would need the 8-digit \\U form; this helper is used only
--   for the IRIREF disallowed set, which is entirely <= 0x7F.
uchar4 :: TypedTermDefinition (Int -> String)
uchar4 = define "uchar4" $
  doc "Format a code point as a 4-digit UCHAR escape sequence" $
  lambda "c" $
    "d3" <~ Optionals.withDefault (int32 0) (Math.div (var "c") (int32 4096)) $    -- c / 16^3
    "r3" <~ Optionals.withDefault (int32 0) (Math.mod (var "c") (int32 4096)) $
    "d2" <~ Optionals.withDefault (int32 0) (Math.div (var "r3") (int32 256)) $    -- r3 / 16^2
    "r2" <~ Optionals.withDefault (int32 0) (Math.mod (var "r3") (int32 256)) $
    "d1" <~ Optionals.withDefault (int32 0) (Math.div (var "r2") (int32 16)) $     -- r2 / 16
    "d0" <~ Optionals.withDefault (int32 0) (Math.mod (var "r2") (int32 16)) $
    Strings.concat2 (string "\\u")
      (Strings.fromList $ list [hexDigit @@ var "d3", hexDigit @@ var "d2",
                                hexDigit @@ var "d1", hexDigit @@ var "d0"])
