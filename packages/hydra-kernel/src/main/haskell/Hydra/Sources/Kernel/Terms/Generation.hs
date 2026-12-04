{-# LANGUAGE ScopedTypeVariables #-}

-- | DSL source module for the pure code generation pipeline.
-- Promotes the pure core of Hydra.Generation into a kernel module
-- that gets generated to all target languages (Haskell, Java, Python).
-- Issue #225: Minimize Generation.hs

module Hydra.Sources.Kernel.Terms.Generation where

-- Standard imports for kernel terms modules
import Hydra.Kernel hiding (
  buildSchemaMap, decodeModuleFromJson,
  escapeControlCharsInJson, formatPrimitive, formatTermBinding, formatTypeBinding,
  generateCoderModules, generateLexicon, generateSourceFiles,
  inferAndGenerateLexicon, inferModules,
  moduleToJson, moduleToSourceModule, modulesToGraph,
  moduleDepsTransitive, moduleNameToPath,
  transitiveDeps)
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
import qualified Hydra.Core.Dsl.Lib.Ordering as Ordering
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
import qualified Hydra.Core.Json.Model                as JsonModel
import           Prelude hiding ((++))
import qualified Data.Int                    as I
import qualified Data.List                   as L
import qualified Data.Map                    as M
import qualified Data.Set                    as S
import qualified Data.Maybe                  as Y

-- Dependencies on other term modules
import qualified Hydra.Sources.Json.Decode                  as JsonDecode
import qualified Hydra.Sources.Kernel.Terms.Adapt           as Adapt
import qualified Hydra.Sources.Kernel.Terms.Annotations     as Annotations
import qualified Hydra.Sources.Kernel.Terms.Constants       as Constants
import qualified Hydra.Sources.Kernel.Terms.Formatting      as Formatting
import qualified Hydra.Sources.Kernel.Terms.Inference       as Inference
import qualified Hydra.Sources.Kernel.Terms.Lexical         as Lexical
import qualified Hydra.Sources.Kernel.Terms.Names           as Names
import qualified Hydra.Sources.Kernel.Terms.Scoping         as Scoping

import qualified Hydra.Sources.Kernel.Terms.Environment     as Environment
import qualified Hydra.Sources.Kernel.Terms.Strip           as Strip
import qualified Hydra.Sources.Kernel.Terms.Print.Core       as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Print.Errors     as PrintError
import qualified Hydra.Sources.Kernel.Terms.Print.Markdown   as PrintMarkdown

-- Dependencies on secondary generated modules (decode/encode)


ns :: ModuleName
ns = ModuleName "hydra.core.codegen"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([Adapt.ns, Annotations.ns, Constants.ns, Formatting.ns, Inference.ns, JsonDecode.ns, Lexical.ns, Names.ns, Scoping.ns,
     Environment.ns, PrintCore.ns, PrintError.ns, PrintMarkdown.ns, Strip.ns,
     ModuleName "hydra.core.decoding", ModuleName "hydra.core.encoding",
     ModuleName "hydra.core.json.decode", ModuleName "hydra.core.json.encode", ModuleName "hydra.core.json.writer",
     ModuleName "hydra.core.decode.model", ModuleName "hydra.core.decode.packaging", ModuleName "hydra.core.encode.packaging"] L.++ kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Pure code generation pipeline for bootstrapping Hydra across languages.")}
  where
    definitions = [
      toDefinition buildSchemaMap,
      toDefinition decodeModuleFromJson,
      toDefinition escapeControlCharsInJson,
      toDefinition formatPrimitive,
      toDefinition formatTermBinding,
      toDefinition formatTypeBinding,
      toDefinition generateCoderModules,
      toDefinition generateLexicon,
      toDefinition generateModuleDoc,
      toDefinition generateSourceFiles,
      toDefinition inferAndGenerateLexicon,
      toDefinition inferModules,
      toDefinition inferModulesGiven,
      toDefinition lowerPrimitiveDefinitions,
      toDefinition moduleDepsTransitive,
      toDefinition moduleNameToPath,
      toDefinition moduleToJson,
      toDefinition moduleToSourceModule,
      toDefinition modulesToGraph,
      toDefinition refreshModule,
      toDefinition transitiveDeps]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

-- | Build a schema map (Name -> Type) from a graph's schema types.
-- Used by the JSON decoder to resolve type variables.
buildSchemaMap :: TypedTermDefinition (Graph -> M.Map Name Type)
buildSchemaMap = define "buildSchemaMap" $
  doc "Build a schema map (Name -> Type) from a graph's schema types" $
  "g" ~>
  Maps.map ("ts" ~> Strip.deannotateType @@ (Core.typeSchemeBody $ var "ts"))
    (Graph.graphSchemaTypes $ var "g")

-- | Convert a generated Module into a Source module.
-- The Source module contains a single binding `module_` which holds the Module encoded as a Term.
-- The namespace transforms e.g. "hydra.core.encode.util" to "hydra.sources.encode.util"
-- | Decode a single module from a JSON value.
-- Given a bootstrap graph, universe modules, and a JSON value, decodes it to a Packaging.
-- This is the pure core of the JSON module loading pipeline.
decodeModuleFromJson :: TypedTermDefinition (Graph -> [Module] -> JsonModel.Value -> Either Error Module)
decodeModuleFromJson = define "decodeModuleFromJson" $
  doc "Decode a single module from a JSON value" $
  "bsGraph" ~> "universeModules" ~> "jsonVal" ~>
  "graph" <~ modulesToGraph @@ var "bsGraph" @@ var "universeModules" @@ var "universeModules" $
  "schemaMap" <~ buildSchemaMap @@ var "graph" $
  "modType" <~ Core.typeVariable (Core.nameLift _Module) $
  -- Step 1: JSON -> Term
  Eithers.either
    ("err" ~> left (Error.errorOther $ Error.otherError $ var "err"))
    ("term" ~>
      -- Step 2: Term -> Module (via decoderFor _Module)
      Eithers.either
        ("decErr" ~> left (Error.errorDecoding $ var "decErr"))
        ("mod" ~> right (var "mod"))
        (decoderFor _Module @@ var "graph" @@ var "term"))
    -- compactMaps = False: dist/json module files are read by the published-host cold-seeder,
    -- which must be able to decode them without #624's compact-map support (see toJson's doc).
    (JsonDecode.fromJson @@ var "schemaMap" @@ false @@ Core.nameLift _Module @@ var "modType" @@ var "jsonVal")
-- | Escape unescaped control characters (< 0x20) inside JSON string literals.
-- Operates on a list of int32 character codes (bytes).
-- Walks through the list tracking whether we're inside a string and
-- replaces raw control chars with \\uXXXX escape sequences.
escapeControlCharsInJson :: TypedTermDefinition ([Int] -> [Int])
escapeControlCharsInJson = define "escapeControlCharsInJson" $
  doc "Escape unescaped control characters inside JSON string literals" $
  "input" ~>
  "hexDigit" <~ ("n" ~>
    Logic.ifElse (Ordering.lt (var "n") (int32 10))
      (Math.add (int32 0x30) (var "n"))       -- '0' + n
      (Math.add (int32 0x61) (Math.sub (var "n") (int32 10)))) $ -- 'a' + (n - 10)
  -- Divisor is a literal 16 (non-zero), so maybeDiv/maybeMod always succeed;
  -- the 0 fallback is unreachable.
  "escapeToUnicode" <~ ("b" ~>
    list [int32 0x5C, int32 0x75, int32 0x30, int32 0x30,
          var "hexDigit" @@ (Optionals.withDefault (int32 0) (Math.div (var "b") (int32 16))),
          var "hexDigit" @@ (Optionals.withDefault (int32 0) (Math.mod (var "b") (int32 16)))]) $
  -- go :: Bool -> Bool -> [Int32] -> [Int32]
  "go" <~ ("inStr" ~> "esc" ~> "bytes" ~>
    Optionals.match (Lists.uncons $ var "bytes") (TypedTerm (Terms.list []) :: TypedTerm [Int]) ("uc" ~>
       "b" <~ Pairs.first (var "uc") $
       "bs" <~ Pairs.second (var "uc") $
       Logic.ifElse (var "esc")
         -- after backslash, pass through next byte
         (Lists.cons (var "b") (var "go" @@ var "inStr" @@ boolean False @@ var "bs"))
         (Logic.ifElse (Logic.and (Equality.equal (var "b") (int32 0x5C)) (var "inStr"))
           -- backslash inside string
           (Lists.cons (var "b") (var "go" @@ var "inStr" @@ boolean True @@ var "bs"))
           (Logic.ifElse (Equality.equal (var "b") (int32 0x22))
             -- quote toggles string mode
             (Lists.cons (var "b") (var "go" @@ (Logic.not $ var "inStr") @@ boolean False @@ var "bs"))
             (Logic.ifElse (Logic.and (var "inStr") (Ordering.lt (var "b") (int32 0x20)))
               -- control char: replace with \uXXXX
               (Lists.concat2 (var "escapeToUnicode" @@ var "b") (var "go" @@ var "inStr" @@ boolean False @@ var "bs"))
               -- normal byte
               (Lists.cons (var "b") (var "go" @@ var "inStr" @@ boolean False @@ var "bs"))))))) $
  var "go" @@ boolean False @@ boolean False @@ var "input"

-- | Decode a single module from a JSON value.
-- Given a bootstrap graph, universe modules, and a JSON value, decodes it to a Packaging.
-- This is the pure core of the JSON module loading pipeline.
-- | Format a primitive for the lexicon: "  name(param: type, ...) → result" (named signature, as on the spec pages)
formatPrimitive :: TypedTermDefinition (Primitive -> String)
formatPrimitive = define "formatPrimitive" $
  doc "Format a primitive for the lexicon" $
  "prim" ~>
  "name" <~ Core.unName (Packaging.primitiveDefinitionName $ Graph.primitiveDefinition $ var "prim") $
  (string "  ") ++ namedSignature (var "name") (Packaging.primitiveDefinitionSignature $ Graph.primitiveDefinition $ var "prim")

-- | Format a type binding for the lexicon: "  name = type"
-- | Format a term binding for the lexicon: "  name : typeScheme"
formatTermBinding :: TypedTermDefinition (Binding -> String)
formatTermBinding = define "formatTermBinding" $
  doc "Format a term binding for the lexicon" $
  "binding" ~>
  "name" <~ Core.unName (Core.bindingName $ var "binding") $
  "typeStr" <~ optCases (Core.bindingTypeScheme $ var "binding")
    (string "?")
    ("scheme" ~> PrintCore.typeScheme @@ var "scheme") $
  (string "  ") ++ var "name" ++ (string " : ") ++ var "typeStr"

-- | Format a primitive for the lexicon: "  name(param: type, ...) → result" (named signature, as on the spec pages)
generateSourceFiles
  :: TypedTermDefinition ((Module -> [Definition] -> InferenceContext -> Graph -> Prelude.Either Error (M.Map String String))
    -> Language
    -> Bool -> Bool -> Bool -> Bool
    -> Graph -> [Module] -> [Module]
    -> InferenceContext -> Prelude.Either Error [(String, String)])
-- | Format a type binding for the lexicon: "  name = type"
formatTypeBinding :: TypedTermDefinition (Graph -> Binding -> Prelude.Either Error String)
formatTypeBinding = define "formatTypeBinding" $
  doc "Format a type binding for the lexicon" $
  "graph" ~> "binding" ~>
  "typ" <<~ Eithers.bimap ("_e" ~> Error.errorDecoding $ var "_e") ("_a" ~> var "_a") (decoderFor _Type @@ var "graph" @@ (Core.bindingTerm $ var "binding")) $
  right $
    (string "  ") ++ Core.unName (Core.bindingName $ var "binding") ++ (string " = ") ++ (PrintCore.type_ @@ var "typ")

-- | Build a schema map (Name -> Type) from a graph's schema types.
-- Used by the JSON decoder to resolve type variables.
generateCoderModules = define "generateCoderModules" $
  doc "Generate encoder or decoder modules for a list of type modules" $
  "codec" ~> "bsGraph" ~> "universeModules" ~> "typeModules" ~> "cx" ~>
  -- Build a graph that includes both schema and data elements, since codecs need to dereference type elements
  "universe" <~ (Maps.fromList (Lists.map
    ("m" ~> pair (Packaging.moduleName $ var "m") (var "m"))
    (Lists.concat2 (var "universeModules") (var "universeModules"))) :: TypedTerm (M.Map Name Module)) $
  "closureModules" <~ moduleDepsTransitive @@ var "universe" @@ var "universeModules" $
  "schemaElements" <~ Lists.concat (Lists.map ("m" ~> moduleTypeBindings (var "m"))
      (var "closureModules")) $
  "dataElements" <~ Lists.concat (Lists.map ("m" ~> moduleTermBindings (var "m")) (var "closureModules")) $
  "schemaGraph" <~ Lexical.elementsToGraph @@ var "bsGraph" @@ Maps.empty @@ var "schemaElements" $
  "schemaTypes" <~ Eithers.either
    (constant (Maps.empty :: TypedTerm (M.Map Name TypeScheme)))
    ("_r" ~> var "_r")
    (Environment.schemaGraphToTypingEnvironment @@ var "schemaGraph") $
  "allElements" <~ Lists.concat2 (var "schemaElements") (var "dataElements") $
  "graph" <~ Lexical.elementsToGraph @@ var "bsGraph" @@ var "schemaTypes" @@ var "allElements" $
  Eithers.map ("results" ~> Optionals.givens (var "results")) $
    Eithers.mapList ("m" ~> var "codec" @@ var "cx" @@ var "graph" @@ var "m") (var "typeModules")

-- | Perform type inference on a graph and generate its lexicon.
-- Composes inferGraphTypes and generateLexicon into a single computation.
-- | Generate the lexicon content from a graph.
-- Lists all primitives, types, and terms with their types.
generateLexicon :: TypedTermDefinition (Graph -> Prelude.Either Error String)
generateLexicon = define "generateLexicon" $
  doc "Generate the lexicon content from a graph" $
  "graph" ~>
  "bindings" <~ Lexical.graphToBindings @@ var "graph" $
  "primitives" <~ Maps.elems (Graph.graphPrimitives $ var "graph") $
  "partitioned" <~ Lists.partition ("b" ~> Annotations.isNativeType @@ var "b") (var "bindings") $ -- TODO: refactor lexicon to use Definition directly
  "typeBindings" <~ Pairs.first (var "partitioned") $
  "termBindings" <~ Pairs.second (var "partitioned") $
  "sortedPrimitives" <~ Lists.sortBy ("p" ~> Packaging.primitiveDefinitionName $ Graph.primitiveDefinition (var "p")) (var "primitives") $
  "sortedTypes" <~ Lists.sortBy ("b" ~> Core.bindingName (var "b")) (var "typeBindings") $
  "sortedTerms" <~ Lists.sortBy ("b" ~> Core.bindingName (var "b")) (var "termBindings") $
  "typeLines" <<~ Eithers.mapList ("b" ~> formatTypeBinding @@ var "graph" @@ var "b") (var "sortedTypes") $
  "termLines" <~ Lists.map ("b" ~> formatTermBinding @@ var "b") (var "sortedTerms") $
  "primitiveLines" <~ Lists.map ("p" ~> formatPrimitive @@ var "p") (var "sortedPrimitives") $
  right $
    (string "Primitives:\n") ++ (Formatting.unlines @@ var "primitiveLines")
    ++ (string "\nTypes:\n") ++ (Formatting.unlines @@ var "typeLines")
    ++ (string "\nTerms:\n") ++ (Formatting.unlines @@ var "termLines")

-- | The description annotation of a type, if any. Type definitions in the kernel carry their
-- description both in EntityMetadata and (for types authored with a doc comment) as an annotation
-- on the body, as do record/union fields; the generator hoists the latter into prose (G4).
typeDescriptionOf :: TypedTerm Type -> TypedTerm (Maybe String)
typeDescriptionOf t =
  Optionals.bind (Maps.lookup (asTerm Constants.keyDescription) (Annotations.typeAnnotationInternal @@ t))
    ("dt" ~> match _Term (var "dt") (Just nothing) [
      _Term_literal>>: "lit" ~> match _Literal (var "lit") (Just nothing) [
        _Literal_string>>: "ds" ~> just (var "ds")]])

-- | Inline/Block shorthands for the generator's own markdown terms.
mdText, mdCode, mdStrong :: TypedTerm String -> TypedTerm Term
mdText s = inject PrintMarkdown._Inline PrintMarkdown._Inline_text s
mdCode s = inject PrintMarkdown._Inline PrintMarkdown._Inline_code s
mdStrong s = inject PrintMarkdown._Inline PrintMarkdown._Inline_strong (list [mdText s])

mdParagraph :: TypedTerm [Term] -> TypedTerm Term
mdParagraph content = inject PrintMarkdown._Block PrintMarkdown._Block_paragraph (docParagraph content)

-- | A bulleted list block whose items are single paragraphs.
mdBullets :: TypedTerm [[Term]] -> TypedTerm Term
mdBullets items = inject PrintMarkdown._Block PrintMarkdown._Block_list (record PrintMarkdown._List [
  PrintMarkdown._List_ordered>>: boolean False,
  PrintMarkdown._List_items>>: Lists.map ("c" ~> wrap PrintMarkdown._ListItem (list [mdParagraph (var "c")])) items])

-- | One list item's inline content: `name` (`type`)[: description].
mdNamedItem :: TypedTerm String -> TypedTerm String -> TypedTerm (Maybe String) -> TypedTerm [Term]
mdNamedItem name typ mdesc =
  Lists.concat2
    (list [mdCode name, mdText (string " ("), mdCode typ, mdText (string ")")])
    (Optionals.toList (Optionals.map ("d" ~> mdText (string ": " ++ var "d")) mdesc))

-- | Render a term signature with parameter names, e.g. `∀a, b.map(f: a → b, xs: list<a>) → list<b>`:
-- the quantifier/constraint header is printed exactly as 'PrintCore.termSignature' prints it, the
-- parameters as `name: type` (with a 'lazy ' marker, #800), and a monomorphic signature has no
-- '∀.' header at all (G1).
namedSignature :: TypedTerm String -> TypedTerm TermSignature -> TypedTerm String
namedSignature lname sig =
  "typeParams" <~ Typing.termSignatureTypeParameters sig $
  "params" <~ Typing.termSignatureParameters sig $
  "varNames" <~ Lists.map ("tp" ~> PrintCore.printBinderName @@ (Typing.typeParameterName $ var "tp")) (var "typeParams") $
  "constraintClassName" <~ ("c" ~>
    cases _TypeClassConstraint Nothing [
      _TypeClassConstraint_simple>>: "n" ~> Core.unName (var "n")] @@ (var "c")) $
  "constraintsOf" <~ ("tp" ~> "v" <~ Typing.typeParameterName (var "tp") $
    Lists.map ("c" ~> Strings.concat $ list [
      var "constraintClassName" @@ var "c", string " ", Core.unName (var "v")]) $
    Lists.sortBy (var "constraintClassName") (Typing.typeParameterConstraints $ var "tp")) $
  "tc" <~ Lists.concat (Lists.map (var "constraintsOf") (var "typeParams")) $
  "header" <~ Logic.ifElse (Lists.isEmpty $ var "varNames")
    (string "")
    (Strings.concat $ list [
      string "∀",
      Strings.join (string ", ") (var "varNames"),
      string ".",
      Logic.ifElse (Lists.isEmpty $ var "tc")
        (string "")
        (Strings.concat $ list [string "(", Strings.join (string ", ") (var "tc"), string ") ⇒ "])]) $
  -- An unnamed parameter is shown by its position, as arg0, arg1, ...
  "paramStr" <~ ("i" ~> "p" ~>
    Strings.concat $ list [
      Optionals.withDefault (Strings.concat2 (string "arg") (Literals.printInt32 $ var "i")) (Optionals.map ("n" ~> Core.unName $ var "n") (Typing.parameterName $ var "p")),
      string ": ",
      Logic.ifElse (Typing.parameterIsLazy $ var "p") (string "lazy ") (string ""),
      PrintCore.type_ @@ (Typing.parameterType $ var "p")]) $
  "resultStr" <~ (PrintCore.type_ @@ (Typing.resultType $ Typing.termSignatureResult sig)) $
  Logic.ifElse (Lists.isEmpty $ var "params")
    (Strings.concat $ list [var "header", lname, string " : ", var "resultStr"])
    (Strings.concat $ list [
      var "header", lname, string "(",
      Strings.join (string ", ") (Lists.zipWith (var "paramStr") (Math.range (int32 0) (Lists.length $ var "params")) (var "params")),
      string ") → ", var "resultStr"])

-- | The "Parameters" list and "Returns" line for a term signature (G1): one bullet per parameter
-- (`name` (`type`): description) and a Returns paragraph carrying the result type and description.
-- The Parameters block is omitted when there are no parameters.
parameterBlocks :: TypedTerm TermSignature -> TypedTerm [Term]
parameterBlocks sig =
  "params" <~ Typing.termSignatureParameters sig $
  "result" <~ Typing.termSignatureResult sig $
  "returns" <~ mdParagraph (Lists.concat2
    (list [mdStrong (string "Returns"), mdText (string " "), mdCode (PrintCore.type_ @@ (Typing.resultType $ var "result"))])
    (Optionals.toList (Optionals.map ("d" ~> mdText (string ": " ++ var "d")) (Typing.resultDescription $ var "result")))) $
  Logic.ifElse (Lists.isEmpty $ var "params")
    (Logic.ifElse (Optionals.isGiven $ Typing.resultDescription $ var "result")
      (list [var "returns"])
      (list ([] :: [TypedTerm Term])))
    (list [
      mdParagraph (list [mdStrong (string "Parameters")]),
      mdBullets (Lists.zipWith ("i" ~> "p" ~> mdNamedItem
        (Optionals.withDefault (Strings.concat2 (string "arg") (Literals.printInt32 $ var "i")) (Optionals.map ("n" ~> Core.unName $ var "n") (Typing.parameterName $ var "p")))
        (PrintCore.type_ @@ (Typing.parameterType $ var "p"))
        (Typing.parameterDescription $ var "p")) (Math.range (int32 0) (Lists.length $ var "params")) (var "params")),
      var "returns"])

-- | The "Fields" (record) or "Variants" (union) list for a type body, one bullet per field with its
-- type and hoisted description (G4). Empty for any other kind of type.
fieldBlocks :: TypedTerm Type -> TypedTerm [Term]
fieldBlocks body =
  "fieldList" <~ ("label" ~> "fields" ~> list [
    mdParagraph (list [mdStrong (var "label")]),
    mdBullets (Lists.map ("ft" ~> mdNamedItem
      (Core.unName (Core.fieldTypeName $ var "ft"))
      (PrintCore.type_ @@ (Strip.deannotateTypeRecursive @@ (Core.fieldTypeType $ var "ft")))
      (typeDescriptionOf (Core.fieldTypeType $ var "ft"))) (var "fields"))]) $
  match _Type (Strip.deannotateType @@ body) (Just $ list ([] :: [TypedTerm Term])) [
    _Type_record>>: "fts" ~> var "fieldList" @@ string "Fields" @@ var "fts",
    _Type_union>>: "fts" ~> var "fieldList" @@ string "Variants" @@ var "fts"]

-- | Render a single Definition (primitive, term, or type) as a hydra.core.markdown Section: an H2
-- heading (the definition's local name), a doc-string paragraph (or an undocumented-marker
-- placeholder), a signature paragraph (inline code span), and one paragraph per provision (#725,
-- now landed in this branch's lineage). Walks the Definition directly (not via graphToBindings,
-- which discards the primitive/term/type distinction and doc strings -- see the TODO on
-- generateLexicon above) so every definition kind's own EntityMetadata is available.
definitionToSection :: TypedTerm Definition -> TypedTerm Term
definitionToSection d = match _Definition d Nothing [
  _Definition_primitive>>: "pd" ~>
    "mdoc" <~ Optionals.bind (Packaging.primitiveDefinitionMetadata $ var "pd")
      ("em" ~> Packaging.entityMetadataDescription (var "em")) $
    "psig" <~ Packaging.primitiveDefinitionSignature (var "pd") $
    "sig" <~ namedSignature (Names.localNameOf @@ Packaging.primitiveDefinitionName (var "pd")) (var "psig") $
    "provisions" <~ Optionals.withDefault (list ([] :: [TypedTerm Provision]))
      (Optionals.map ("em" ~> Packaging.entityMetadataProvisions (var "em")) (Packaging.primitiveDefinitionMetadata $ var "pd")) $
    "comments" <~ Optionals.withDefault (list ([] :: [TypedTerm String]))
      (Optionals.map ("em" ~> Packaging.entityMetadataComments (var "em")) (Packaging.primitiveDefinitionMetadata $ var "pd")) $
    "mlifecycle" <~ Optionals.bind (Packaging.primitiveDefinitionMetadata $ var "pd")
      ("em" ~> Packaging.entityMetadataLifecycle (var "em")) $
    definitionSection (Names.localNameOf @@ Packaging.primitiveDefinitionName (var "pd")) (var "mdoc") (var "sig")
      (parameterBlocks (var "psig")) (var "provisions") (var "comments") (var "mlifecycle"),
  _Definition_term>>: "td" ~>
    "mdoc" <~ Optionals.bind (Packaging.termDefinitionMetadata $ var "td")
      ("em" ~> Packaging.entityMetadataDescription (var "em")) $
    "msig" <~ Packaging.termDefinitionSignature (var "td") $
    "sig" <~ optCases (var "msig")
      (string "?")
      ("ts" ~> namedSignature (Names.localNameOf @@ Packaging.termDefinitionName (var "td")) (var "ts")) $
    "extra" <~ optCases (var "msig") (list ([] :: [TypedTerm Term])) ("ts" ~> parameterBlocks (var "ts")) $
    "provisions" <~ Optionals.withDefault (list ([] :: [TypedTerm Provision]))
      (Optionals.map ("em" ~> Packaging.entityMetadataProvisions (var "em")) (Packaging.termDefinitionMetadata $ var "td")) $
    "comments" <~ Optionals.withDefault (list ([] :: [TypedTerm String]))
      (Optionals.map ("em" ~> Packaging.entityMetadataComments (var "em")) (Packaging.termDefinitionMetadata $ var "td")) $
    "mlifecycle" <~ Optionals.bind (Packaging.termDefinitionMetadata $ var "td")
      ("em" ~> Packaging.entityMetadataLifecycle (var "em")) $
    definitionSection (Names.localNameOf @@ Packaging.termDefinitionName (var "td")) (var "mdoc") (var "sig")
      (var "extra") (var "provisions") (var "comments") (var "mlifecycle"),
  _Definition_type>>: "tyd" ~>
    "tbody" <~ Packaging.typeDefinitionBody (var "tyd") $
    "mdoc" <~ Optionals.match (Optionals.bind (Packaging.typeDefinitionMetadata $ var "tyd")
        ("em" ~> Packaging.entityMetadataDescription (var "em")))
      (typeDescriptionOf (Core.typeSchemeBody $ var "tbody"))
      ("d" ~> just (var "d")) $
    "sig" <~ PrintCore.typeScheme @@ (Strip.deannotateTypeSchemeRecursive @@ var "tbody") $
    "provisions" <~ Optionals.withDefault (list ([] :: [TypedTerm Provision]))
      (Optionals.map ("em" ~> Packaging.entityMetadataProvisions (var "em")) (Packaging.typeDefinitionMetadata $ var "tyd")) $
    "comments" <~ Optionals.withDefault (list ([] :: [TypedTerm String]))
      (Optionals.map ("em" ~> Packaging.entityMetadataComments (var "em")) (Packaging.typeDefinitionMetadata $ var "tyd")) $
    "mlifecycle" <~ Optionals.bind (Packaging.typeDefinitionMetadata $ var "tyd")
      ("em" ~> Packaging.entityMetadataLifecycle (var "em")) $
    definitionSection (Names.localNameOf @@ Packaging.typeDefinitionName (var "tyd")) (var "mdoc") (var "sig")
      (fieldBlocks (Core.typeSchemeBody $ var "tbody")) (var "provisions") (var "comments") (var "mlifecycle")]

-- | Build a hydra.core.markdown Paragraph term from a list of Inline content, with no explicit anchor
-- (anchors are for elements needing direct linkability -- see provisionParagraph below, which
-- sets one).
docParagraph :: TypedTerm [Term] -> TypedTerm Term
docParagraph content =
  record PrintMarkdown._Paragraph [
    PrintMarkdown._Paragraph_content>>: content,
    PrintMarkdown._Paragraph_anchor>>: nothing]

-- | Render a single Provision as its own Paragraph: a bold `[UPPER-DASHED-NAME] (kind)` lead-in
-- (matching the hand-authored spec convention's "bold bracketed name at the head of the
-- statement" -- see docs/specification/index.md SS2 "Provisions" -- with an explicit kind word
-- added since generated pages have no hand-authored connecting prose to carry it), followed by
-- the statement text, and an explicit anchor (the UPPER-DASHED name) so spec prose can link
-- directly to this provision (#579's anchor field). The provision's Name is ALREADY fully
-- composed by authoring time (composeProvisionName is called upstream of this generator, per
-- Provision's own doc comment) -- this function only renders it, never composes it.
--
-- _Provision_name/_kind/_statement and _ProvisionKind_requirement/_recommendation are used
-- unqualified per this file's existing convention for kernel-generated Name constants (e.g.
-- _Definition_primitive above) -- not individually grepped for a prior call site the way the
-- hydra.core.markdown constants were (those needed hand-authoring since hydra.core.markdown itself is new;
-- Provision/ProvisionKind are ordinary kernel types with the same generated-constant mechanism as
-- every other kernel union/record already used in this file).
provisionParagraph :: TypedTerm Provision -> TypedTerm Term
provisionParagraph p =
  "pname" <~ (project _Provision _Provision_name @@ p) $
  "pkind" <~ (project _Provision _Provision_kind @@ p) $
  "pstatement" <~ (project _Provision _Provision_statement @@ p) $
  "kindStr" <~ match _ProvisionKind (var "pkind") Nothing [
    _ProvisionKind_requirement>>: constant $ string "requirement",
    _ProvisionKind_recommendation>>: constant $ string "recommendation"] $
  "upperDashed" <~ (Names.nameToUpperDashed @@ var "pname") $
  record PrintMarkdown._Paragraph [
    PrintMarkdown._Paragraph_content>>: list [
      inject PrintMarkdown._Inline PrintMarkdown._Inline_strong (list [
        inject PrintMarkdown._Inline PrintMarkdown._Inline_text
          (string "[" ++ var "upperDashed" ++ string "] (" ++ var "kindStr" ++ string ")")]),
      inject PrintMarkdown._Inline PrintMarkdown._Inline_text (string " " ++ var "pstatement")],
    PrintMarkdown._Paragraph_anchor>>: just (var "upperDashed")]

-- | Render a LifecycleInfo as a single italicized paragraph, e.g. "*Since: 0.18.*" or
-- "*Since: 0.15. Deprecated since: 0.18.*" when both fields are present. Mirrors the hand-authored
-- spec convention's "Since: <version>" / "Deprecated since: <version>. Use: <replacement>." lines
-- (docs/specification/index.md); the "Use:" clause itself is already carried as a plain comment by
-- 'deprecatedSince' (Hydra.Core.Overlay.Haskell.Dsl.Phantoms), so this renders only the two version
-- facts, not the replacement pointer.
lifecycleParagraph :: TypedTerm LifecycleInfo -> TypedTerm Term
lifecycleParagraph lc =
  "mavail" <~ (project _LifecycleInfo _LifecycleInfo_availableSince @@ lc) $
  "mdepr" <~ (project _LifecycleInfo _LifecycleInfo_deprecatedSince @@ lc) $
  "availText" <~ Optionals.map ("v" ~> string "Since: " ++ Packaging.unVersion (var "v") ++ string ".") (var "mavail") $
  "deprText" <~ Optionals.map ("v" ~> string "Deprecated since: " ++ Packaging.unVersion (var "v") ++ string ".") (var "mdepr") $
  "parts" <~ Lists.concat2 (Optionals.toList (var "availText")) (Optionals.toList (var "deprText")) $
  docParagraph (list [
    inject PrintMarkdown._Inline PrintMarkdown._Inline_emphasis (list [
      inject PrintMarkdown._Inline PrintMarkdown._Inline_text (Strings.join (string " ") (var "parts"))])])

-- | Build a hydra.core.markdown Section term for one definition, given its local name, optional doc
-- string, pre-rendered signature, its provisions, its free-form comments (#725's prose-migration
-- phase: rename history and elaboration ported from hand-authored spec pages that don't rise to
-- the level of a normative Provision), and its optional lifecycle info. Shared by all three
-- definitionToSection branches, mirroring how formatPrimitive/formatTermBinding/formatTypeBinding
-- share the lexicon's "  name : sig" shape. Comments render as their own paragraphs, each exactly
-- as authored (one logical observation per paragraph, matching EntityMetadata.comments' own
-- doc-comment convention); lifecycle renders as a single italicized paragraph via
-- lifecycleParagraph. Ordering: doc string, signature, lifecycle (if any), comments (if any),
-- provisions (if any) -- lifecycle before comments so a "Since/Deprecated" fact reads immediately
-- after the signature, the same position hand-authored pages use.
definitionSection :: TypedTerm String -> TypedTerm (Maybe String) -> TypedTerm String -> TypedTerm [Term] -> TypedTerm [Provision] -> TypedTerm [String] -> TypedTerm (Maybe LifecycleInfo) -> TypedTerm Term
definitionSection name mdoc sig extra provisions comments mlifecycle =
  record PrintMarkdown._Section [
    PrintMarkdown._Section_heading>>: record PrintMarkdown._Heading [
      PrintMarkdown._Heading_level>>: int32 2,
      PrintMarkdown._Heading_content>>: list [inject PrintMarkdown._Inline PrintMarkdown._Inline_text name],
      PrintMarkdown._Heading_anchor>>: nothing],
    PrintMarkdown._Section_content>>:
      Lists.concat (list [
        list [
          inject PrintMarkdown._Block PrintMarkdown._Block_paragraph (docParagraph (list [
            inject PrintMarkdown._Inline PrintMarkdown._Inline_text (Optionals.withDefault (string "*(undocumented)*") mdoc)])),
          inject PrintMarkdown._Block PrintMarkdown._Block_paragraph (docParagraph (list [
            inject PrintMarkdown._Inline PrintMarkdown._Inline_code sig]))],
        extra,
        Lists.map ("lc" ~> inject PrintMarkdown._Block PrintMarkdown._Block_paragraph (lifecycleParagraph (var "lc"))) (Optionals.toList mlifecycle),
        Lists.map ("c" ~> inject PrintMarkdown._Block PrintMarkdown._Block_paragraph (docParagraph (list [
          inject PrintMarkdown._Inline PrintMarkdown._Inline_text (var "c")]))) comments,
        Lists.map ("p" ~> inject PrintMarkdown._Block PrintMarkdown._Block_paragraph (provisionParagraph (var "p"))) provisions]),
    PrintMarkdown._Section_anchor>>: nothing]

-- | Render a module's own EntityMetadata.comments (module-level introductory prose ported from a
-- hand-authored specification page, #725) as one paragraph per comment, in order -- the same
-- one-paragraph-per-logical-observation convention 'definitionSection' uses for a definition's own
-- comments. Placed before the per-definition sections.
moduleIntroBlocks :: TypedTerm (Maybe EntityMetadata) -> TypedTerm [Term]
moduleIntroBlocks mmeta =
  "comments" <~ Optionals.withDefault (list ([] :: [TypedTerm String]))
    (Optionals.map ("em" ~> Packaging.entityMetadataComments (var "em")) mmeta) $
  Lists.map ("c" ~> inject PrintMarkdown._Block PrintMarkdown._Block_paragraph (docParagraph (list [
    inject PrintMarkdown._Inline PrintMarkdown._Inline_text (var "c")]))) (var "comments")

-- | Generate a hydra.core.markdown Document describing a module's definitions: an optional
-- module-level introduction (the module's own EntityMetadata.comments, #725 -- see
-- moduleIntroBlocks), then one Section per definition (name, doc string, signature, lifecycle,
-- comments, provisions -- see definitionToSection). The generated-file notice is NOT part of the
-- Document: the printer emits the H1 title first, but hand-authored pages put the notice before it,
-- so the driver (hydra.RegenerateSpec) prepends it once per page, outside the Markdown AST (G2).
generateModuleDoc :: TypedTermDefinition (Module -> Term)
generateModuleDoc = define "generateModuleDoc" $
  doc "Generate a hydra.core.markdown Document describing a module's definitions" $
  "mod" ~>
  "sections" <~ Lists.map ("d" ~> definitionToSection (var "d")) (Packaging.moduleDefinitions $ var "mod") $
  "introBlocks" <~ moduleIntroBlocks (Packaging.moduleMetadata $ var "mod") $
  record PrintMarkdown._Document [
    PrintMarkdown._Document_title>>: Packaging.unModuleName (Packaging.moduleName $ var "mod"),
    PrintMarkdown._Document_content>>: Lists.concat2 (var "introBlocks")
      (Lists.map ("s" ~> inject PrintMarkdown._Block PrintMarkdown._Block_section (var "s")) (var "sections"))]

-- | Convert a Module to a JSON string.
-- Encodes the Module as a Term, converts to JSON, then serializes to a string.
-- The schema map is used to resolve type variables during type-directed encoding.
generateSourceFiles = define "generateSourceFiles" $
  doc ("Pure core of code generation: given a coder, language, infer flag, bootstrap graph, universe,"
    <> " and modules to generate, produce a list of (filePath, content) pairs."
    <> " Emission flags doExpand/doHoistCaseStatements/doHoistPolymorphicLetBindings are derived"
    <> " from the absence of the matching LanguageFeature in lang.supportedFeatures: a target that"
    <> " lacks partialApplication needs eta expansion (doExpand=true), and so on.") $
  "printDefinitions" ~> "lang" ~>
  "doInfer" ~>
  "bsGraph" ~> "universeModules" ~> "modsToGenerate" ~> "cx" ~>

  "namespaceMap" <~ (Maps.fromList (Lists.map
    ("m" ~> pair (Packaging.moduleName $ var "m") (var "m"))
    (Lists.concat2 (var "universeModules") (var "modsToGenerate"))) :: TypedTerm (M.Map Name Module)) $

  "constraints" <~ Coders.languageConstraints (var "lang") $
  -- Derive emission flags from the language's supportedFeatures set. Absence
  -- of a feature means the emitter must work around it (e.g. eta-expand for
  -- targets that lack partialApplication; hoist cases for targets that lack
  -- nestedCaseStatements).
  "features" <~ Coders.languageSupportedFeatures (var "lang") $
  "doExpand" <~ Logic.not (Sets.member Coders.languageFeaturePartialApplication (var "features")) $
  "doHoistCaseStatements" <~ Logic.not (Sets.member Coders.languageFeatureNestedCaseStatements (var "features")) $
  "doHoistPolymorphicLetBindings" <~ Logic.not (Sets.member Coders.languageFeatureNestedPolymorphicLetBindings (var "features")) $

  -- Filter modules into type and term categories (a module can appear in both).
  -- A mixed module (type and term definitions both) is adapted by both passes, but is printed
  -- exactly once, by the term pass, with its adapted type definitions followed by its term
  -- definitions. Pure type and pure term modules are printed exactly as before. (#380)
  "typeModulesToGenerate" <~ Lists.filter ("mod" ~> hasTypeDefinitions (var "mod")) (var "modsToGenerate") $
  "termModulesToGenerate" <~ Lists.filter ("mod" ~> hasTermDefinitions (var "mod")) (var "modsToGenerate") $
  "mixedModuleNames" <~ (Sets.fromList (Lists.map ("m" ~> Packaging.moduleName (var "m"))
      (Lists.filter ("m" ~> Logic.and (hasTypeDefinitions (var "m")) (hasTermDefinitions (var "m"))) (var "modsToGenerate")))
    :: TypedTerm (S.Set ModuleName)) $

  -- Compute transitive deps and build graphs.
  -- Seed the closure from BOTH universeModules and modsToGenerate, not modsToGenerate alone.
  -- A schema type referenced only by a primitive's signature (e.g. hydra.core.error.file.FileError
  -- for hydra.core.lib.files.readFile) has no reason to be a declared dependency of the module being
  -- generated; the caller's only way to make it resolvable is via universeModules. Seeding the
  -- closure from modsToGenerate alone silently drops such types from graphSchemaTypes, causing
  -- them to be treated as free type variables during unification and wrongly generalized. #637
  "closureMods" <~ moduleDepsTransitive @@ var "namespaceMap" @@ (Lists.concat2 (var "universeModules") (var "modsToGenerate")) $
  "schemaElements" <~ Lists.concat (Lists.map ("m" ~> moduleTypeBindings (var "m"))
      (var "closureMods")) $
  "dataElements" <~ Lists.concat (Lists.map ("m" ~> moduleTermBindings (var "m")) (var "closureMods")) $
  "schemaGraph" <~ Lexical.elementsToGraph @@ var "bsGraph" @@ Maps.empty @@ var "schemaElements" $
  "schemaTypes2" <~ Eithers.either
    (constant (Maps.empty :: TypedTerm (M.Map Name TypeScheme)))
    ("_r" ~> var "_r")
    (Environment.schemaGraphToTypingEnvironment @@ var "schemaGraph") $
  "dataGraph" <~ Lexical.elementsToGraph @@ var "bsGraph" @@ var "schemaTypes2" @@ var "dataElements" $

  -- Adapt type definitions, for pure type modules and mixed modules alike
  "schemaDefLists" <<~ Logic.ifElse (Lists.isEmpty $ var "typeModulesToGenerate")
    (right (TypedTerm (Terms.list []) :: TypedTerm [[TypeDefinition]]))
    ("nameLists" <~ Lists.map ("m" ~> moduleTypeNames (var "m"))
        (var "typeModulesToGenerate") $
      "schemaResult" <<~ Adapt.schemaGraphToDefinitions @@ var "constraints" @@ var "schemaGraph" @@ var "nameLists" @@ var "cx" $
      right (Pairs.second (var "schemaResult"))) $
  "typeModulesWithDefs" <~ Lists.zip (var "typeModulesToGenerate") (var "schemaDefLists") $
  -- Keyed by module name, not position: the term pass visits a different list of modules
  "typeDefsByModule" <~ (Maps.fromList (Lists.map
      ("p" ~> pair (Packaging.moduleName $ Pairs.first (var "p")) (Pairs.second (var "p")))
      (var "typeModulesWithDefs")) :: TypedTerm (M.Map ModuleName [TypeDefinition])) $
  "schemaGraphWithTypes" <~ Graph.graphWithSchemaTypes (var "schemaGraph") (var "schemaTypes2") $

  -- Generate pure type modules (mixed modules are printed by the term pass)
  "schemaFiles" <<~ Eithers.map ("xs" ~> Lists.concat (var "xs")) (
    Eithers.mapList ("p" ~>
      "mod" <~ Pairs.first (var "p") $
      "defs" <~ Pairs.second (var "p") $
      Eithers.map ("m" ~> Maps.toList (var "m" :: TypedTerm (M.Map String String))) $
        var "printDefinitions" @@ var "mod" @@ Lists.map ("d" ~> Packaging.definitionType (var "d")) (var "defs") @@ var "cx" @@ var "schemaGraphWithTypes")
    (Lists.filter ("p" ~> Logic.not (Sets.member (Packaging.moduleName $ Pairs.first (var "p")) (var "mixedModuleNames")))
      (var "typeModulesWithDefs"))) $

  -- Generate term modules
  "termFiles" <<~ Logic.ifElse (Lists.isEmpty $ var "termModulesToGenerate")
    (right (TypedTerm (Terms.list []) :: TypedTerm [(String, String)]))
    ("namespaces" <~ Lists.map ("m" ~> Packaging.moduleName (var "m")) (var "termModulesToGenerate") $
      "dataResult" <<~ Adapt.dataGraphToDefinitions
          @@ var "constraints"
          @@ var "doInfer" @@ var "doExpand" @@ var "doHoistCaseStatements" @@ var "doHoistPolymorphicLetBindings"
          @@ var "dataElements" @@ var "dataGraph" @@ var "namespaces" @@ var "cx" $
      "g1" <~ Pairs.first (var "dataResult") $
      "defLists" <~ Pairs.second (var "dataResult") $
      -- g1 binds only term elements, and some coders (e.g. Haskell) resolve a module's own type
      -- definitions against the graph. A mixed module is therefore printed against g1 extended with
      -- the schema type bindings, as in inferAndGenerateLexicon. Pure term modules keep g1. (#380)
      "g1WithTypes" <~ Logic.ifElse (Sets.isEmpty $ var "mixedModuleNames")
        (var "g1")
        ("typeBoundTerms" <~ (Maps.fromList (Lists.map ("b" ~> pair (Core.bindingName (var "b")) (Core.bindingTerm (var "b"))) (var "schemaElements")) :: TypedTerm (M.Map Name Term)) $
          "typeBoundTypes" <~ (Maps.fromList (Optionals.givens (Lists.map ("b" ~> Optionals.map ("ts" ~> pair (Core.bindingName (var "b")) (var "ts")) (Core.bindingTypeScheme (var "b"))) (var "schemaElements"))) :: TypedTerm (M.Map Name TypeScheme)) $
          "g1a" <~ Graph.graphWithBoundTerms (var "g1") (Maps.union (Graph.graphBoundTerms (var "g1")) (var "typeBoundTerms")) $
          Graph.graphWithBoundTypes (var "g1a") (Maps.union (Graph.graphBoundTypes (var "g1a")) (var "typeBoundTypes"))) $
      -- Refresh modules with elements from the inferred graph
      "defName" <~ ("d" ~> match _Definition (var "d") Nothing [
        _Definition_term>>: "td" ~> Packaging.termDefinitionName (var "td"),
        _Definition_type>>: "td" ~> Packaging.typeDefinitionName (var "td"),
        _Definition_primitive>>: "pd" ~> Packaging.primitiveDefinitionName (var "pd")]) $
      "refreshModule" <~ ("els" ~> "m" ~>
        Packaging.module_
          (Packaging.moduleName $ var "m")
          (Packaging.moduleMetadata $ var "m")
          (Packaging.moduleDependencies $ var "m")
          (Optionals.givens $ Lists.map
            ("d" ~> match _Definition (var "d") Nothing [
              _Definition_type>>: "td" ~> just (Packaging.definitionType (var "td")),
              _Definition_term>>: "td" ~> Optionals.map
                ("b" ~> Packaging.definitionTerm (Packaging.termDefinition
                  (Core.bindingName $ var "b")
                  nothing
                  (Optionals.map (asTerm Scoping.typeSchemeToTermSignature) $ Core.bindingTypeScheme $ var "b")
                  (Core.bindingTerm $ var "b")))
                (Lists.find ("b" ~> Equality.equal (Core.bindingName $ var "b") (Packaging.termDefinitionName $ var "td")) (var "els")),
              _Definition_primitive>>: "pd" ~> just (Packaging.definitionPrimitive (var "pd"))])
            (Packaging.moduleDefinitions $ var "m"))) $
      "allBindings" <~ Lexical.graphToBindings @@ var "g1" $
      "refreshedMods" <~ Lists.map ("m" ~> var "refreshModule" @@ var "allBindings" @@ var "m") (var "termModulesToGenerate") $
      -- #764: refreshModule (above) silently drops a Definition.term whose name has no
      -- matching binding in allBindings (Optionals.map over a failed Lists.find, filtered
      -- by Optionals.givens). A silent drop here means findImports-style nominal-name
      -- collection sees an incomplete module while the separately-threaded 'defs' below
      -- still prints the dropped definition's full body -- the generated file compiles but
      -- is missing imports or other module-level metadata, with no error anywhere in the
      -- pipeline. This was the root cause of #764 (two generator drivers loading slightly
      -- different universes produced silently different Scala output for the same input).
      -- Fail loud instead: any module whose refreshed term-definition count is smaller than
      -- its original is an unresolved binding, named explicitly so the failure points at the
      -- namespace to investigate (a universe that's missing a dependency, not a #764-style
      -- byte-level mystery).
      "termDefNames" <~ ("m" ~> Optionals.givens (Lists.map
        ("d" ~> match _Definition (var "d") (Just nothing) [_Definition_term>>: "td" ~> just (Packaging.termDefinitionName $ var "td")])
        (Packaging.moduleDefinitions $ var "m"))) $
      "g1Primitives" <~ Graph.graphPrimitives (var "g1") $
      "refreshedModsChecked" <<~ Eithers.mapList ("p" ~>
          "original" <~ Pairs.first (var "p") $
          "refreshed" <~ Pairs.second (var "p") $
          "origNames" <~ (var "termDefNames" @@ var "original" :: TypedTerm [Name]) $
          "refreshedNames" <~ (Sets.fromList (var "termDefNames" @@ var "refreshed") :: TypedTerm (S.Set Name)) $
          -- #435: lowerPrimitiveDefinitions (above) gives a lowered term binding the SAME name
          -- as its source primitive, and Lexical.buildGraph's primitive-precedence rule then
          -- strips any bound term whose name collides with a registered primitive -- by design,
          -- not a missing dependency. Every hydra.core.lib.* module is 100% primitives, so
          -- without this exemption the check below fires on every one of them. A name shadowed
          -- by a same-named primitive in g1 is accounted for (the primitive IS its resolution);
          -- only a name with neither a term binding NOR a primitive is a genuine #764-class gap.
          "missing" <~ Lists.filter ("n" ~> Logic.and
              (Logic.not (Sets.member (var "n" :: TypedTerm Name) (var "refreshedNames")))
              (Logic.not (Maps.member (var "n" :: TypedTerm Name) (var "g1Primitives"))))
            (var "origNames") $
          Logic.ifElse (Lists.isEmpty $ var "missing")
            (right (var "refreshed"))
            (left $ Error.errorOther $ Error.otherError $ Strings.concat (list [
              string "refreshModule could not resolve ", Literals.printInt32 (Lists.length $ var "missing"),
              string " term binding(s) in ", Packaging.unModuleName (Packaging.moduleName $ var "original"),
              string " against the post-adaptation graph; the loaded universe is missing a dependency these ",
              string "bindings need. Offending name(s): ",
              Strings.join (string ", ") (Lists.map (reify Core.unName) (var "missing"))])))
        (Lists.zip (var "termModulesToGenerate") (var "refreshedMods")) $
      -- Deduplicate definitions by name to avoid duplicate functions in generated code,
      -- then sort alphabetically by name. The sort is load-bearing: Maps.elems iteration
      -- order is host-implementation-dependent (Haskell's Data.Map is key-sorted; Clojure
      -- and Scala HashMaps are not), so without an explicit sort the same DSL produces
      -- per-host orderings for the generated declarations. CLAUDE.md mandates alphabetical
      -- definition order; sorting here enforces it uniformly for every coder × host. (#489)
      "dedupDefs" <~ ("defs" ~>
        Lists.sortBy ("d" ~> Packaging.termDefinitionName (var "d"))
          (Maps.elems (Maps.fromList (Lists.map ("d" ~> pair (Packaging.termDefinitionName (var "d")) (var "d")) (var "defs")) :: TypedTerm (M.Map Name TermDefinition)))) $
      "dedupedDefLists" <~ Lists.map (var "dedupDefs") (var "defLists") $
      Eithers.map ("xs" ~> Lists.concat (var "xs")) $
        Eithers.mapList ("p" ~>
          "mod" <~ Pairs.first (var "p") $
          "termDefs" <~ Pairs.second (var "p") $
          -- Empty except for a mixed module, whose adapted types precede its terms (#380)
          "typeDefs" <~ Maps.findWithDefault (TypedTerm (Terms.list []) :: TypedTerm [TypeDefinition])
            (Packaging.moduleName $ var "mod") (var "typeDefsByModule") $
          Eithers.map ("m" ~> Maps.toList (var "m" :: TypedTerm (M.Map String String))) $
            var "printDefinitions" @@ var "mod"
              @@ Lists.concat2
                (Lists.map ("d" ~> Packaging.definitionType (var "d")) (var "typeDefs"))
                (Lists.map ("d" ~> Packaging.definitionTerm (var "d")) (var "termDefs"))
              @@ var "cx" @@ Logic.ifElse (Lists.isEmpty $ var "typeDefs") (var "g1") (var "g1WithTypes"))
        (Lists.zip (var "refreshedModsChecked") (var "dedupedDefLists"))) $

  -- Combine results. Each module is printed exactly once, so two entries for the same path
  -- with different contents mean two modules claimed one output file; fail rather than let
  -- one silently replace the other (#649 lost a module's types that way, #380). Identical
  -- duplicates collapse.
  "allFiles" <~ Lists.concat2 (var "schemaFiles") (var "termFiles") $
  "fileMap" <~ (Maps.fromList (var "allFiles") :: TypedTerm (M.Map String String)) $
  "conflicting" <~ Lists.filter
    ("p" ~> Logic.not (Equality.equal (Maps.lookup (Pairs.first (var "p")) (var "fileMap")) (just (Pairs.second (var "p")))))
    (var "allFiles") $
  Logic.ifElse (Lists.isEmpty $ var "conflicting")
    (right $ Maps.toList (var "fileMap"))
    (left $ Error.errorOther $ Error.otherError $ Strings.concat2
      (string "generateSourceFiles: more than one module produced different contents for the output path(s) ")
      (Strings.join (string ", ") (Sets.toList (Sets.fromList (Lists.map ("p" ~> Pairs.first (var "p")) (var "conflicting")) :: TypedTerm (S.Set String)))))

-- | Check whether a module has any term definitions.
hasTermDefinitions :: TypedTerm Module -> TypedTerm Bool
hasTermDefinitions m = Logic.not $ Lists.isEmpty $ moduleTermBindings m

-- | Check whether a module has any type definitions.
hasTypeDefinitions :: TypedTerm Module -> TypedTerm Bool
hasTypeDefinitions m = Logic.not $ Lists.isEmpty $ moduleTypeBindings m

-- | Format a term binding for the lexicon: "  name : typeScheme"
-- | Perform type inference on a graph and generate its lexicon.
-- Composes inferGraphTypes and generateLexicon into a single computation.
inferAndGenerateLexicon :: TypedTermDefinition (InferenceContext -> Graph -> [Module] -> Prelude.Either Error String)
inferAndGenerateLexicon = define "inferAndGenerateLexicon" $
  doc "Perform type inference and generate the lexicon for a set of modules" $
  "cx" ~> "bsGraph" ~> "kernelModules" ~>
  "g0" <~ modulesToGraph @@ var "bsGraph" @@ var "kernelModules" @@ var "kernelModules" $
  "dataElements" <~ Lists.concat (Lists.map ("m" ~> moduleTermBindings (var "m")) (var "kernelModules")) $
  "inferResultWithCx" <<~ Inference.inferGraphTypes @@ var "cx" @@ var "dataElements" @@ var "g0" $
  "g1" <~ Pairs.first (Pairs.first $ var "inferResultWithCx") $
  -- Type definitions never go through inference (only dataElements does), so g1's
  -- boundTerms/boundTypes only have term bindings. Add the type bindings too, so
  -- generateLexicon's isNativeType partition (over graphToBindings, which reconstructs
  -- Bindings from boundTerms + boundTypes) has a non-empty Types side. Mirrors the
  -- schemaElements ++ dataElements merge that generateCoderModules already does for
  -- the same underlying problem.
  "schemaElements" <~ Lists.concat (Lists.map ("m" ~> moduleTypeBindings (var "m")) (var "kernelModules")) $
  "typeBoundTerms" <~ (Maps.fromList (Lists.map ("b" ~> pair (Core.bindingName (var "b")) (Core.bindingTerm (var "b"))) (var "schemaElements")) :: TypedTerm (M.Map Name Term)) $
  "typeBoundTypes" <~ (Maps.fromList (Optionals.givens (Lists.map ("b" ~> Optionals.map ("ts" ~> pair (Core.bindingName (var "b")) (var "ts")) (Core.bindingTypeScheme (var "b"))) (var "schemaElements"))) :: TypedTerm (M.Map Name TypeScheme)) $
  "g2" <~ Graph.graphWithBoundTerms (var "g1") (Maps.union (var "typeBoundTerms") (Graph.graphBoundTerms (var "g1"))) $
  "g3" <~ Graph.graphWithBoundTypes (var "g2") (Maps.union (var "typeBoundTypes") (Graph.graphBoundTypes (var "g2"))) $
  generateLexicon @@ var "g3"

-- | Escape unescaped control characters (< 0x20) inside JSON string literals.
-- Operates on a list of int32 character codes (bytes).
-- Walks through the list tracking whether we're inside a string and
-- replaces raw control chars with \\uXXXX escape sequences.
-- | Perform type inference on a set of modules and reconstruct the target modules
-- with inferred types. Type-only modules (containing only native type definitions)
-- are passed through unchanged.
inferModules :: TypedTermDefinition (InferenceContext -> Graph -> [Module] -> [Module] -> Prelude.Either Error [Module])
inferModules = define "inferModules" $
  doc "Perform type inference on modules and reconstruct with inferred types" $
  "cx" ~> "bsGraph" ~> "universeMods" ~> "targetMods" ~>
  -- Seed both the graph and the data elements from universeMods ++ targetMods, not
  -- universeMods alone: a target module not also present in universeMods must still be
  -- inferred (and its term definitions preserved by refreshModule below). See #781.
  "g0" <~ modulesToGraph @@ var "bsGraph" @@ var "universeMods" @@ var "targetMods" $
  "dataElements" <~ Lists.concat (Lists.map ("m" ~> moduleTermBindings (var "m"))
    (Lists.concat2 (var "universeMods") (var "targetMods"))) $
  "inferResultWithCx" <<~ Inference.inferGraphTypes @@ var "cx" @@ var "dataElements" @@ var "g0" $
  "inferResult" <~ Pairs.first (var "inferResultWithCx") $
  "inferredElements" <~ Pairs.second (var "inferResult") $
  right $ Lists.map (refreshModule @@ var "inferredElements") (var "targetMods")

-- | Incrementally infer types for target modules, using the universe as a seeded inference context.
--
-- Computes the transitive term-dependency closure of 'targetMods' (self-inclusive). Any binding in
-- that closure is a candidate for inference; any binding OUTSIDE the closure is kept as-is. The
-- candidate set is further partitioned:
--
-- 1. Bindings in the closure whose owning module is in 'targetMods', OR bindings without a
--    pre-attached scheme, are fed to 'inferGraphTypes'. The first case is the caller's explicit
--    request; the second covers transitive dependencies that haven't been inferred yet and would
--    otherwise appear untyped to the inference pass.
-- 2. Bindings in the closure that are already typed (have a 'TypeScheme' from a prior inference
--    run) and whose module is NOT a target are kept verbatim. Their schemes flow into
--    'graphBoundTypes' via 'modulesToGraph', so references from group (1) resolve through
--    'inferTypeOfVariable's boundTypes branch — which already emits correctly-sized
--    'TypeApplication' wrappers matching each cached scheme's quantifier count.
-- 3. Bindings outside the closure are irrelevant to target inference and are returned unchanged.
--
-- The target modules are refreshed from the union of newly-inferred bindings (group 1) and
-- the untouched typed closure bindings (group 2).
--
-- When 'targetMods' equals 'universeMods' and no non-target bindings are typed, this reduces to
-- identical behavior to 'inferModules'. When a caching layer pre-populates schemes on clean
-- modules, only the target set plus any transitively-reachable untyped binding is actually
-- re-solved — the point of issue #247.
-- | Incrementally infer types for target modules, using the universe as a seeded inference context.
--
-- Computes the transitive term-dependency closure of 'targetMods' (self-inclusive). Any binding in
-- that closure is a candidate for inference; any binding OUTSIDE the closure is kept as-is. The
-- candidate set is further partitioned:
--
-- 1. Bindings in the closure whose owning module is in 'targetMods', OR bindings without a
--    pre-attached scheme, are fed to 'inferGraphTypes'. The first case is the caller's explicit
--    request; the second covers transitive dependencies that haven't been inferred yet and would
--    otherwise appear untyped to the inference pass.
-- 2. Bindings in the closure that are already typed (have a 'TypeScheme' from a prior inference
--    run) and whose module is NOT a target are kept verbatim. Their schemes flow into
--    'graphBoundTypes' via 'modulesToGraph', so references from group (1) resolve through
--    'inferTypeOfVariable's boundTypes branch — which already emits correctly-sized
--    'TypeApplication' wrappers matching each cached scheme's quantifier count.
-- 3. Bindings outside the closure are irrelevant to target inference and are returned unchanged.
--
-- The target modules are refreshed from the union of newly-inferred bindings (group 1) and
-- the untouched typed closure bindings (group 2).
--
-- When 'targetMods' equals 'universeMods' and no non-target bindings are typed, this reduces to
-- identical behavior to 'inferModules'. When a caching layer pre-populates schemes on clean
-- modules, only the target set plus any transitively-reachable untyped binding is actually
-- re-solved — the point of issue #247.
-- | Supported downstream entry point: a project generating code from its own Hydra
-- modules can call this directly, passing its own modules as both universeMods and
-- targetMods, to type-check them together with no routing and no dependency on a
-- pre-existing manifest tree. This is the same call inferAndWriteByPackage makes once
-- per package internally. See docs/recipes/downstream-codegen.md. (#650)
inferModulesGiven :: TypedTermDefinition (InferenceContext -> Graph -> [Module] -> [Module] -> Prelude.Either Error [Module])
inferModulesGiven = define "inferModulesGiven" $
  doc "Infer types for target modules in the context of a typed universe" $
  "cx" ~> "bsGraph" ~> "universeMods" ~> "targetMods" ~>
  -- Seed both the graph and the namespace index from universeMods ++ targetMods, not
  -- universeMods alone: a target module not also present in universeMods must still
  -- resolve through nsMap (else moduleDepsTransitive silently drops it from closureMods,
  -- and its term definitions are discarded below with no error). See #781.
  "g0" <~ modulesToGraph @@ var "bsGraph" @@ var "universeMods" @@ var "targetMods" $
  -- ModuleName index over the full universe plus targets, used to resolve module dep edges.
  "nsMap" <~ (Maps.fromList (Lists.map
    ("m" ~> pair (Packaging.moduleName $ var "m") (var "m"))
    (Lists.concat2 (var "universeMods") (var "targetMods"))) :: TypedTerm (M.Map Name Module)) $
  -- Transitive closure of term-deps for the target set (self-inclusive).
  "closureMods" <~ moduleDepsTransitive @@ var "nsMap" @@ var "targetMods" $
  "targetNamespaces" <~ Sets.fromList (Lists.map (reify Packaging.moduleName) (var "targetMods")) $
  -- Walk each closure module, deciding per-module whether to re-infer all its bindings
  -- (if it's a target) or only its untyped bindings (if it's a transitive dep). Bindings of
  -- non-target closure modules that already carry a scheme are kept verbatim; their schemes
  -- are in graphBoundTypes via modulesToGraph so references from re-inferred bindings resolve
  -- through inferTypeOfVariable with correctly-sized TypeApplication wrappers.
  -- Term-definition bindings (target-aware filter).
  "termBindings" <~ Lists.concat (Lists.map
    ("m" ~>
      "isTarget" <~ Sets.member (Packaging.moduleName (var "m")) (var "targetNamespaces") $
      "bs" <~ moduleTermBindings (var "m") $
      Logic.ifElse (var "isTarget")
        (var "bs")
        (Lists.filter ("b" ~> Optionals.isNone (Core.bindingTypeScheme (var "b"))) (var "bs")))
    (var "closureMods")) $
  -- Primitive defaultImplementation bindings: included only for target modules
  -- so we run a signature-consistency check whenever a primitive module is
  -- (re)inferred. inferGraphTypes unifies the inferred type against the
  -- declared signature; mismatches surface as ErrorUnification. The bindings
  -- are dropped by refreshModule (which only updates DefinitionTerm cases),
  -- so the primitive definitions emitted to JSON are unchanged.
  "primitiveBindings" <~ Lists.concat (Lists.map
    ("m" ~>
      "isTarget" <~ Sets.member (Packaging.moduleName (var "m")) (var "targetNamespaces") $
      "bs" <~ modulePrimitiveDefaultBindings (var "m") $
      Logic.ifElse (var "isTarget")
        (var "bs")
        (TypedTerm (Terms.list []) :: TypedTerm [Binding]))
    (var "closureMods")) $
  "bindingsToInfer" <~ Lists.concat2 (var "termBindings") (var "primitiveBindings") $
  "untouchedTypedBindings" <~ Lists.concat (Lists.map
    ("m" ~>
      "isTarget" <~ Sets.member (Packaging.moduleName (var "m")) (var "targetNamespaces") $
      "bs" <~ moduleTermBindings (var "m") $
      Logic.ifElse (var "isTarget")
        (TypedTerm (Terms.list []) :: TypedTerm [Binding])
        (Lists.filter ("b" ~> Optionals.isGiven (Core.bindingTypeScheme (var "b"))) (var "bs")))
    (var "closureMods")) $
  "inferResultWithCx" <<~ Inference.inferGraphTypes @@ var "cx" @@ var "bindingsToInfer" @@ var "g0" $
  "inferResult" <~ Pairs.first (var "inferResultWithCx") $
  "newlyInferredBindings" <~ Pairs.second (var "inferResult") $
  "allInferredBindings" <~ Lists.concat2 (var "newlyInferredBindings") (var "untouchedTypedBindings") $
  right $ Lists.map (refreshModule @@ var "allInferredBindings") (var "targetMods")

-- | Generate encoder or decoder modules for a list of type modules.
-- Takes a codec function, bootstrap graph, universe modules, and type modules.
-- Returns the generated coder modules (Nothing results are filtered out).
-- | Lower each Definition.primitive arm of a module into a Definition.term arm.
-- The replacement TermDefinition has:
--   * name      = primitiveDefinitionName pd
--   * term      = encoderFor _PrimitiveDefinition pd  (the entire pd reified as a term)
--   * signature = Just (nullary TermSignature with result type Type.variable _PrimitiveDefinition)
-- Definition.term and Definition.type arms pass through unchanged. The result is a
-- terms module that every host coder can emit verbatim — no per-host special-casing
-- of the Definition.primitive arm is needed. The lowering must run after inference
-- so that every inner term in defaultImplementation carries its inferred type.
-- A hydra.core.packaging dependency is added if the module contains any primitive
-- definitions (so that the host coder's lookup of `hydra.core.packaging.PrimitiveDefinition`
-- resolves). Modules without primitives pass through unchanged.
lowerPrimitiveDefinitions :: TypedTermDefinition (Module -> Module)
lowerPrimitiveDefinitions = define "lowerPrimitiveDefinitions" $
  doc "Lower Definition.primitive arms to Definition.term arms with term-encoded PrimitiveDefinition" $
  "m" ~>
  "pkgNs" <~ (wrap _ModuleName (string "hydra.core.packaging") :: TypedTerm ModuleName) $
  "coreNs" <~ (wrap _ModuleName (string "hydra.core.model") :: TypedTerm ModuleName) $
  "primDefSig" <~ Scoping.typeSchemeToTermSignature @@ Core.typeScheme
    (list ([] :: [TypedTerm Name]))
    (Core.typeVariable (wrap _Name (string "hydra.core.packaging.PrimitiveDefinition")))
    Maps.empty $
  "origDefs" <~ Packaging.moduleDefinitions (var "m") $
  "hasPrim" <~ Lists.foldl
    ("acc" ~> "d" ~> Logic.or (var "acc")
      (match _Definition (var "d") (Just false) [_Definition_primitive>>: "_" ~> true]))
    false (var "origDefs") $
  Logic.ifElse (Logic.not (var "hasPrim"))
    (var "m")
    ("newDefs" <~ Lists.map
      ("d" ~> match _Definition (var "d") (Just (var "d")) [
        _Definition_primitive>>: "pd" ~>
          Packaging.definitionTerm (Packaging.termDefinition
            (Packaging.primitiveDefinitionName $ var "pd")
            nothing
            (just (var "primDefSig"))
            (encoderFor _PrimitiveDefinition @@ var "pd"))])
      (var "origDefs") $
    -- Ensure hydra.core.packaging and hydra.core.model are among the module's
    -- dependencies. The encoded PrimitiveDefinition term references the
    -- PrimitiveDefinition record type (hydra.core.packaging) and a slew of
    -- Core types inside the embedded signature (Name, TermSignature,
    -- Parameter, Result, LiteralType*, TypeLiteral, ...). We prune any
    -- existing references first to dedupe.
    "currentDeps" <~ Packaging.moduleDependencies (var "m") $
    "filteredDeps" <~ Lists.filter
      ("dep" ~> Logic.and
        (Logic.not (Equality.equal (Packaging.moduleDependencyModule (var "dep")) (var "pkgNs")))
        (Logic.not (Equality.equal (Packaging.moduleDependencyModule (var "dep")) (var "coreNs"))))
      (var "currentDeps") $
    "newDeps" <~ Lists.concat2 (var "filteredDeps")
      (list [
        Packaging.moduleDependency (var "pkgNs") nothing,
        Packaging.moduleDependency (var "coreNs") nothing]) $
    Packaging.module_
      (Packaging.moduleName $ var "m")
      (Packaging.moduleMetadata $ var "m")
      (var "newDeps")
      (var "newDefs"))

-- | Extract all definitions from a module as Bindings.
moduleAllBindings :: TypedTerm Module -> TypedTerm [Binding]
moduleAllBindings m = Lists.concat2 (moduleTypeBindings m) (moduleTermBindings m)

-- | Compute the transitive closure of dependencies for a set of modules.
-- Returns the modules that are transitively depended upon (including the input modules).
moduleDepsTransitive :: TypedTermDefinition (M.Map ModuleName Module -> [Module] -> [Module])
moduleDepsTransitive = define "moduleDepsTransitive" $
  doc "Compute transitive closure of dependencies for a set of modules" $
  "nsMap" ~> "modules" ~>
  "closure" <~ Sets.union
    (transitiveDeps @@ ("m" ~> Lists.map ("dep" ~> Packaging.moduleDependencyModule (var "dep")) (Packaging.moduleDependencies (var "m"))) @@ var "nsMap" @@ var "modules")
    (Sets.fromList $ Lists.map ("m" ~> Packaging.moduleName (var "m")) (var "modules")) $
  Optionals.givens $ Lists.map
    ("n" ~> Maps.lookup (var "n" :: TypedTerm Name) (var "nsMap" :: TypedTerm (M.Map Name Module)))
    (Sets.toList (var "closure" :: TypedTerm (S.Set Name)))

-- | Extract primitive defaultImplementation bindings from a module, for the
-- inference-time consistency check between primitiveDefinitionSignature and the
-- type of primitiveDefinitionDefaultImplementation. Each Binding carries the
-- declared signature in bindingTypeScheme, so inferGraphTypes unifies the
-- inferred type of the default term against it; mismatches surface as
-- unification errors. These bindings are intentionally not emitted by
-- moduleTermBindings so they don't enter source-file generation paths
-- (where they'd be treated as ordinary term definitions); they only feed
-- the inference pass.
modulePrimitiveDefaultBindings :: TypedTerm Module -> TypedTerm [Binding]
modulePrimitiveDefaultBindings m = Optionals.givens $ Lists.map
  ("d" ~> match _Definition (var "d") (Just nothing) [
    _Definition_primitive>>: "pd" ~>
      Optionals.map
        ("impl" ~> Core.binding
          (Packaging.primitiveDefinitionName $ var "pd")
          (var "impl")
          (just (Scoping.termSignatureToTypeScheme @@ (Packaging.primitiveDefinitionSignature $ var "pd"))))
        (Packaging.primitiveDefinitionDefaultImplementation $ var "pd")])
  (Packaging.moduleDefinitions m)

-- | Extract term definitions from a module as Bindings (for elementsToGraph compatibility).
moduleTermBindings :: TypedTerm Module -> TypedTerm [Binding]
moduleTermBindings m = Optionals.givens $ Lists.map
  ("d" ~> match _Definition (var "d") (Just nothing) [
    _Definition_term>>: "td" ~>
      just (Core.binding
        (Packaging.termDefinitionName $ var "td")
        (Packaging.termDefinitionBody $ var "td")
        (Optionals.map (asTerm Scoping.termSignatureToTypeScheme) $ Packaging.termDefinitionSignature $ var "td"))])
  (Packaging.moduleDefinitions m)

-- | Compute the transitive closure of type dependencies for a set of modules.
-- First computes transitive term deps, then type deps from those.
-- | Convert a Module to a JSON string.
-- Encodes the Module as a Term, converts to JSON, then serializes to a string.
-- The schema map is used to resolve type variables during type-directed encoding.
moduleToJson :: TypedTermDefinition (M.Map Name Type -> Module -> Either Error String)
moduleToJson = define "moduleToJson" $
  doc "Convert a Module to a JSON string" $
  "schemaMap" ~> "m" ~>
  "term" <~ encoderFor _Module @@ var "m" $
  "modType" <~ Core.typeVariable (wrap _Name (string "hydra.core.packaging.Module")) $
  Eithers.map ("json" ~> var "hydra.core.json.writer.printJson" @@ var "json")
    (Eithers.bimap ("_e" ~> Error.errorOther $ Error.otherError $ var "_e") ("_a" ~> var "_a")
      -- compactMaps = False: dist/json module files are read by the published-host
      -- cold-seeder, which must be able to decode them without #624's compact-map support.
      (var "hydra.core.json.encode.toJson" @@ var "schemaMap" @@ false @@ Core.nameLift _Module @@ var "modType" @@ var "term"))

-- | Rebuild a module's term definitions using freshly inferred bindings.
-- Type-only modules (containing only native type definitions) are returned unchanged.
-- Term definitions that are not present in the inferred-bindings list are dropped.
-- | Convert a generated Module into a Source module.
-- The Source module contains a single binding `module_` which holds the Module encoded as a Term.
-- The namespace transforms e.g. "hydra.core.encode.util" to "hydra.sources.encode.util"
moduleToSourceModule :: TypedTermDefinition (Module -> Module)
moduleToSourceModule = define "moduleToSourceModule" $
  doc "Convert a generated Module into a Source module" $
  "m" ~>
  -- Transform namespace: hydra.core.encode.util -> hydra.sources.encode.util
  "sourceNs" <~ wrap _ModuleName (
    (string "hydra.sources.") ++ Strings.join (string ".")
      (Lists.drop (int32 1) (Strings.splitOn (string ".") (Packaging.unModuleName $ Packaging.moduleName $ var "m")))) $
  -- The module type namespace
  "modTypeNs" <~ (wrap _ModuleName (string "hydra.core.packaging") :: TypedTerm ModuleName) $
  -- Create binding: module_ = <encoded Module term>
  -- The binding is statically typed as hydra.core.packaging.Module so inference can
  -- skip re-deriving the (large) term's type from scratch.
  "moduleDef" <~ Packaging.definitionTerm (Packaging.termDefinition
    (wrap _Name (Packaging.unModuleName (var "sourceNs") ++ (string ".module_")))
    nothing
    (just (Scoping.typeSchemeToTermSignature @@ Core.typeScheme
      (list ([] :: [TypedTerm Name]))
      (Core.typeVariable (wrap _Name (string "hydra.core.packaging.Module")))
      Maps.empty))
    (encoderFor _Module @@ var "m")) $
  Packaging.module_
    (var "sourceNs")
    (just (Packaging.entityMetadata
      (just $ (string "Source module for ") ++ Packaging.unModuleName (Packaging.moduleName $ var "m"))
      (list ([] :: [TypedTerm String])) (list ([] :: [TypedTerm EntityReference])) nothing
      (list ([] :: [TypedTerm Provision]))))
    (list [Packaging.moduleDependency (var "modTypeNs") nothing])
    (list [var "moduleDef"])

-- | Build a graph from a list of modules, using an explicit bootstrap graph.
-- Type definitions become schema elements and term definitions become data elements.
-- Any type schemes already present on universe term bindings (e.g. from a prior
-- inference run) are installed as the graph's boundTypes so incremental inference
-- can use them as a read-only lookup.
generateCoderModules
  :: TypedTermDefinition ((InferenceContext -> Graph -> Module -> Prelude.Either Error (Maybe Module)) -> Graph -> [Module] -> [Module]
    -> InferenceContext -> Prelude.Either Error [Module])
-- | Extract type definitions from a module as Bindings (for elementsToGraph compatibility).
-- Each TypeDefinition is converted to a Binding by encoding the type as a term.
moduleTypeBindings :: TypedTerm Module -> TypedTerm [Binding]
moduleTypeBindings m = Optionals.givens $ Lists.map
  ("d" ~> match _Definition (var "d") (Just nothing) [
    _Definition_type>>: "td" ~>
      just (Annotations.typeBinding @@ (Packaging.typeDefinitionName $ var "td") @@ (Core.typeSchemeBody $ Packaging.typeDefinitionBody $ var "td"))])
  (Packaging.moduleDefinitions m)

-- | Extract type definition names from a module.
moduleTypeNames :: TypedTerm Module -> TypedTerm [Name]
moduleTypeNames m = Optionals.givens $ Lists.map
  ("d" ~> match _Definition (var "d") (Just nothing) [
    _Definition_type>>: "td" ~> just (Packaging.typeDefinitionName $ var "td")])
  (Packaging.moduleDefinitions m)

-- | Build a graph from a list of modules, using an explicit bootstrap graph.
-- Type definitions become schema elements and term definitions become data elements.
-- Any type schemes already present on universe term bindings (e.g. from a prior
-- inference run) are installed as the graph's boundTypes so incremental inference
-- can use them as a read-only lookup.
modulesToGraph :: TypedTermDefinition (Graph -> [Module] -> [Module] -> Graph)
modulesToGraph = define "modulesToGraph" $
  doc "Build a graph from universe modules and working modules, using an explicit bootstrap graph" $
  "bsGraph" ~> "universeModules" ~> "modules" ~>
  "universe" <~ (Maps.fromList (Lists.map
    ("m" ~> pair (Packaging.moduleName $ var "m") (var "m"))
    (Lists.concat2 (var "universeModules") (var "modules"))) :: TypedTerm (M.Map Name Module)) $
  -- Seed the closure from BOTH universeModules and modules, not modules alone.
  -- A schema type referenced only by a primitive's signature (e.g. hydra.core.error.file.FileError
  -- for hydra.core.lib.files.readFile) has no reason to be a declared dependency of a caller's own
  -- target module; the caller's only way to make it resolvable is via universeModules. Seeding
  -- the closure from modules alone silently drops such types from graphSchemaTypes, causing
  -- them to be treated as free type variables during unification and wrongly generalized. #637
  "closureModules" <~ moduleDepsTransitive @@ var "universe" @@ (Lists.concat2 (var "universeModules") (var "modules")) $
  "schemaElements" <~ Lists.concat (Lists.map ("m" ~> moduleTypeBindings (var "m"))
      (var "closureModules")) $
  "dataElements" <~ Lists.concat (Lists.map ("m" ~> moduleTermBindings (var "m")) (var "closureModules")) $
  "schemaGraph" <~ Lexical.elementsToGraph @@ var "bsGraph" @@ Maps.empty @@ var "schemaElements" $
  -- Decode the schema graph to a Map Name TypeScheme (interim solution until schema graphs are eliminated)
  "schemaTypes" <~ Eithers.either
    (constant (Maps.empty :: TypedTerm (M.Map Name TypeScheme)))
    ("_r" ~> var "_r")
    (Environment.schemaGraphToTypingEnvironment @@ var "schemaGraph") $
  "baseGraph" <~ Lexical.elementsToGraph @@ var "bsGraph" @@ var "schemaTypes" @@ var "dataElements" $
  -- Collect pre-existing type schemes from universe term bindings and install them as boundTypes.
  -- Inference coins fresh type variables for any binding it is actively solving, so stale schemes
  -- for target bindings are transparently overridden; schemes for non-target bindings act as a
  -- read-only lookup that lets incremental inference skip re-solving known definitions.
  "universeDataElements" <~ Lists.concat (Lists.map
      ("m" ~> moduleTermBindings (var "m")) (var "universeModules")) $
  "universeBoundTypes" <~ (Maps.fromList (Optionals.givens (Lists.map ("b" ~>
    Optionals.map ("ts" ~> pair (Core.bindingName (var "b")) (var "ts"))
      (Core.bindingTypeScheme (var "b"))) (var "universeDataElements"))) :: TypedTerm (M.Map Name TypeScheme)) $
  Graph.graphWithBoundTypes (var "baseGraph") (var "universeBoundTypes")

-- | Pure core of code generation: given a coder, language, flags, bootstrap graph, universe,
-- and modules to generate, produce a list of (filePath, content) pairs.
-- This function contains no I/O and can be generated to other languages.
-- | Convert a module name to a file path (e.g., "hydra.core.model" -> "hydra/core").
moduleNameToPath :: TypedTermDefinition (ModuleName -> String)
moduleNameToPath = define "moduleNameToPath" $
  doc "Convert a module name to a file path (e.g., hydra.core.model -> hydra/core)" $
  "ns" ~>
  Strings.join (string "/") (Strings.splitOn (string ".") (Packaging.unModuleName $ var "ns"))

-- | Compute transitive closure of dependencies.
-- Given a function that extracts dependency namespaces from a module,
-- a namespace-to-module map, and starting modules, returns the transitive closure
-- of all reachable namespaces (excluding self-references from start modules).
-- | Rebuild a module's term definitions using freshly inferred bindings.
-- Type-only modules (containing only native type definitions) are returned unchanged.
-- Term definitions that are not present in the inferred-bindings list are dropped.
refreshModule :: TypedTermDefinition ([Binding] -> Module -> Module)
refreshModule = define "refreshModule" $
  doc "Rebuild a module's term definitions using freshly inferred bindings" $
  "inferredElements" ~> "m" ~>
  Logic.ifElse (Logic.not $ hasTermDefinitions (var "m"))
    (var "m")
    (Packaging.module_
      (Packaging.moduleName $ var "m")
      (Packaging.moduleMetadata $ var "m")
      (Packaging.moduleDependencies $ var "m")
      (Optionals.givens $ Lists.map
        ("d" ~> match _Definition (var "d") Nothing [
          _Definition_type>>: "td" ~> just (Packaging.definitionType (var "td")),
          _Definition_term>>: "td" ~> Optionals.map
            ("b" ~> Packaging.definitionTerm (Packaging.termDefinition
              (Core.bindingName $ var "b")
              nothing
              (Optionals.map (asTerm Scoping.typeSchemeToTermSignature) $ Core.bindingTypeScheme $ var "b")
              (Core.bindingTerm $ var "b")))
            (Lists.find ("b" ~> Equality.equal (Core.bindingName $ var "b") (Packaging.termDefinitionName $ var "td"))
              (var "inferredElements")),
          _Definition_primitive>>: "pd" ~> just (Packaging.definitionPrimitive (var "pd"))])
        (Packaging.moduleDefinitions $ var "m")))

-- | Perform type inference on a set of modules and reconstruct the target modules
-- with inferred types. Type-only modules (containing only native type definitions)
-- are passed through unchanged.
-- | Compute transitive closure of dependencies.
-- Given a function that extracts dependency namespaces from a module,
-- a namespace-to-module map, and starting modules, returns the transitive closure
-- of all reachable namespaces (excluding self-references from start modules).
transitiveDeps :: TypedTermDefinition ((Module -> [ModuleName]) -> M.Map ModuleName Module -> [Module] -> S.Set ModuleName)
transitiveDeps = define "transitiveDeps" $
  doc "Compute transitive closure of module dependencies" $
  "getDeps" ~> "nsMap" ~> "startMods" ~>
  -- Start with dependencies of start modules, excluding self-references
  "initialDeps" <~ (Sets.fromList (Lists.concat (Lists.map
    ("m" ~> Lists.filter
      ("dep" ~> Logic.not $ Equality.equal (var "dep") (Packaging.moduleName $ var "m"))
      (var "getDeps" @@ var "m"))
    (var "startMods"))) :: TypedTerm (S.Set ModuleName)) $
  -- Iterative closure: go pending visited
  "go" <~ ("pending" ~> "visited" ~>
    Logic.ifElse (Sets.isEmpty (var "pending" :: TypedTerm (S.Set ModuleName)))
      (var "visited")
      ("newVisited" <~ (Sets.union (var "visited") (var "pending") :: TypedTerm (S.Set ModuleName)) $
       "nextDeps" <~ (Sets.fromList (Lists.concat (Lists.map
         ("nsv" ~> optCases (Maps.lookup (var "nsv" :: TypedTerm ModuleName) (var "nsMap" :: TypedTerm (M.Map ModuleName Module)))
           (TypedTerm (Terms.list []) :: TypedTerm [ModuleName])
           ("depMod" ~> var "getDeps" @@ var "depMod"))
         (Sets.toList (var "pending" :: TypedTerm (S.Set ModuleName))))) :: TypedTerm (S.Set ModuleName)) $
       "newPending" <~ (Sets.difference (var "nextDeps") (var "newVisited") :: TypedTerm (S.Set ModuleName)) $
       var "go" @@ var "newPending" @@ var "newVisited")) $
  var "go" @@ var "initialDeps" @@ (Sets.empty :: TypedTerm (S.Set ModuleName))

-- | Compute the transitive closure of term dependencies for a set of modules.
-- Returns the modules that are transitively depended upon (including the input modules).
