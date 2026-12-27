module Hydra.Sources.Kernel.Terms.Positions where

-- Standard imports for kernel terms modules
import Hydra.Kernel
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
import qualified Hydra.Core.Dsl.Lib.Ordering as Ordering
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
import qualified Hydra.Core.Dsl.Util         as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants     as Variants
import           Hydra.Sources.Kernel.Types.All
import qualified Hydra.Sources.Kernel.Terms.Annotations as AnnotationsTerms
import qualified Hydra.Sources.Kernel.Terms.Rewriting as RewritingTerms
import           Prelude hiding ((++))
import qualified Data.Char                   as Char
import qualified Data.Int                    as I
import qualified Data.List                   as L
import qualified Data.Map                    as M
import qualified Data.Set                    as S
import qualified Data.Maybe                  as Y


ns :: ModuleName
ns = ModuleName "hydra.core.positions"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$>
              ([AnnotationsTerms.ns, RewritingTerms.ns] L.++ kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just
              ("Source positions: reserved span annotations on parsed terms, resolution of a SubtermPath to a span,"
                L.++ " and conversion of codepoint offsets to (line, column) positions."))}
  where
   definitions = [
     toDefinition annotateApplicationSpan,
     toDefinition annotateComment,
     toDefinition annotateSpan,
     toDefinition annotateTypeApplicationSpan,
     toDefinition annotateTypeSpan,
     toDefinition formatParseFailure,
     toDefinition keyComment,
     toDefinition keySourceSpan,
     toDefinition offsetToPosition,
     toDefinition peelSpans,
     toDefinition peelTypeSpans,
     toDefinition spanAtPath,
     toDefinition spanAtSteps,
     toDefinition spanAtTypePath,
     toDefinition spanAtTypeSteps,
     toDefinition spanFromTerm,
     toDefinition spanLayer,
     toDefinition spanToTerm,
     toDefinition stripComments,
     toDefinition stripSpans,
     toDefinition stripTermTypeSpans,
     toDefinition stripTypeSpans,
     toDefinition subtermAtStep,
     toDefinition subtypeAtStep,
     toDefinition termSpan,
     toDefinition typeSpan,
     toDefinition typeSpanLayer]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

-- | Annotate an application with the span from the start of its function to the end of its argument
annotateApplicationSpan :: TypedTermDefinition (Term -> Term -> Term -> Term)
annotateApplicationSpan = define "annotateApplicationSpan" $
  doc ("Annotate an application term with the span running from the start of its function to the end of its"
    <> " argument, when both have spans; otherwise leave it unannotated") $
  "function" ~> "argument" ~> "application" ~>
  Optionals.match (termSpan @@ var "function") (var "application") ("fs" ~>
    Optionals.match (termSpan @@ var "argument") (var "application") ("as" ~>
      annotateSpan @@ (Parsing.sourceSpan (Parsing.sourceSpanStart $ var "fs") (Parsing.sourceSpanEnd $ var "as")) @@ var "application"))

-- | Wrap a term in a span-only annotation layer
annotateSpan :: TypedTermDefinition (SourceSpan -> Term -> Term)
annotateSpan = define "annotateSpan" $
  doc ("Wrap a term in a layer whose only annotation is the reserved span key. This is surface trivia, like"
    <> " comments: it is exempt from the round-trip contract and is removed by stripSpans.") $
  "span" ~> "term" ~>
  Core.termAnnotated (Core.annotatedTerm (var "term")
    (AnnotationsTerms.wrapAnnotationMap @@ (Maps.singleton (asTerm keySourceSpan) (spanToTerm @@ var "span"))))

-- | Attach a single-'#'-comment line's text to a term via the reserved 'comment' key, merged
-- into the term's existing annotation map (via 'AnnotationsTerms.setTermAnnotation') -- NOT a
-- solo layer like 'annotateSpan''s span key, since a 'comment' key can legitimately coexist with
-- another annotation key already on the same node (e.g. a term with both a '##' description and
-- a preceding '#' comment -- #711's established single-flat-map convention). Comments are
-- surface trivia exempt from the round-trip contract, same as spans: removed by default via
-- 'stripComments'; the parser discards ordinary '#' comments (#888).
annotateComment :: TypedTermDefinition (String -> Term -> Term)
annotateComment = define "annotateComment" $
  doc "Attach a '#' comment's text to a term via the reserved 'comment' key, merged into its existing annotation map" $
  "text" ~> "term" ~>
  AnnotationsTerms.setTermAnnotation @@ keyComment @@ (just $ Core.termLiteral $ Core.literalString $ var "text") @@ var "term"

-- | Annotate a composite type with the span from the start of its first part to the end of its last part
annotateTypeApplicationSpan :: TypedTermDefinition (Type -> Type -> Type -> Type)
annotateTypeApplicationSpan = define "annotateTypeApplicationSpan" $
  doc ("Annotate a composite type (an application or function type) with the span running from the start of its"
    <> " first part to the end of its last part, when both have spans; otherwise leave it unannotated") $
  "first" ~> "last" ~> "composite" ~>
  Optionals.match (typeSpan @@ var "first") (var "composite") ("fs" ~>
    Optionals.match (typeSpan @@ var "last") (var "composite") ("ls" ~>
      annotateTypeSpan @@ (Parsing.sourceSpan (Parsing.sourceSpanStart $ var "fs") (Parsing.sourceSpanEnd $ var "ls")) @@ var "composite"))

-- | Wrap a type in a span-only annotation layer
annotateTypeSpan :: TypedTermDefinition (SourceSpan -> Type -> Type)
annotateTypeSpan = define "annotateTypeSpan" $
  doc ("Wrap a type in a layer whose only annotation is the reserved span key. Like term spans, this is surface"
    <> " trivia, exempt from the round-trip contract, and is removed by stripTypeSpans.") $
  "span" ~> "type" ~>
  Core.typeAnnotated (Core.annotatedType (var "type")
    (AnnotationsTerms.wrapAnnotationMap @@ (Maps.singleton (asTerm keySourceSpan) (spanToTerm @@ var "span"))))

-- | The reserved annotation key under which a preceding '#' comment's text is recorded (plain
-- surface trivia, distinct from '##''s 'description' key, which becomes EntityMetadata on a
-- definition rather than staying a body annotation after a round trip).
keyComment :: TypedTermDefinition Name
keyComment = define "keyComment" $
  doc "Reserved annotation key for a preceding '#' comment's text, recorded by a comment-aware parse" $
  wrap _Name $ string "comment"

-- | The reserved annotation key under which a parsed node's source span is recorded
keySourceSpan :: TypedTermDefinition Name
keySourceSpan = define "keySourceSpan" $
  doc "Reserved annotation key for source spans recorded by the textual parser" $
  wrap _Name $ string "sourceSpan"

-- | Convert a codepoint offset into a (line, column) position
offsetToPosition :: TypedTermDefinition (String -> Int -> SourcePosition)
offsetToPosition = define "offsetToPosition" $
  doc ("Convert a codepoint offset within a text into a zero-based line and a zero-based column counted in UTF-16"
    <> " code units (the Language Server Protocol's convention). Lines end at LF, CR, or CR LF; an offset"
    <> " beyond the end of the text is clamped to the end.") $
  "text" ~> "offset" ~>
  "all" <~ Strings.toList (var "text") $
  "cps" <~ Lists.take (var "offset") (var "all") $
  "nexts" <~ Lists.concat2 (Lists.drop (int32 1) (var "all")) (list [int32 0]) $
  "step" <~ ("acc" ~> "cn" ~>
    "c" <~ Pairs.first (var "cn") $
    "next" <~ Pairs.second (var "cn") $
    "line" <~ Pairs.first (var "acc") $
    "col" <~ Pairs.second (var "acc") $
    "newline" <~ Logic.or
      (Equality.equal (var "c") (int32 10))
      (Logic.and (Equality.equal (var "c") (int32 13)) (Logic.not $ Equality.equal (var "next") (int32 10))) $
    "width" <~ Logic.ifElse (Ordering.gte (var "c") (int32 65536)) (int32 2) (int32 1) $
    Logic.ifElse (var "newline")
      (pair (Math.add (var "line") (int32 1)) (int32 0))
      (pair (var "line") (Math.add (var "col") (var "width")))) $
  "end" <~ Lists.foldl (var "step") (pair (int32 0) (int32 0)) (Lists.zip (var "cps") (var "nexts")) $
  Parsing.sourcePosition (Pairs.first $ var "end") (Pairs.second $ var "end")

-- | Format a parse failure as '<line>:<col>: <message>', for human-facing error reporting (hand-
-- edited '.hydra' files; #711). Takes the full original input and the codepoint offset at which
-- the failure occurred (the error's remaining input's own offset, or the trailing-input check's
-- current offset), converts the offset to a position via 'offsetToPosition', and renders the
-- line/column as 1-based (the universal convention for compiler/editor error messages), unlike
-- 'SourcePosition' itself, which stays 0-based (the LSP convention, used by its other consumers).
formatParseFailure :: TypedTermDefinition (String -> Int -> String -> String)
formatParseFailure = define "formatParseFailure" $
  doc ("Format a parse failure as 'line:col: message' (1-based line/column), given the full input"
    <> " text, the codepoint offset of the failure, and the raw error message") $
  "text" ~> "offset" ~> "message" ~>
  "pos" <~ offsetToPosition @@ var "text" @@ var "offset" $
  "line1" <~ Math.add (Parsing.sourcePositionLine $ var "pos") (int32 1) $
  "col1" <~ Math.add (Parsing.sourcePositionColumn $ var "pos") (int32 1) $
  Strings.concat $ list [
    Literals.printInt32 (var "line1"),
    string ":",
    Literals.printInt32 (var "col1"),
    string ": ",
    var "message"]

-- | Remove all span-only annotation layers from the top of a term
peelSpans :: TypedTermDefinition (Term -> Term)
peelSpans = define "peelSpans" $
  doc "Remove span-only annotation layers from the top of a term, leaving the term itself" $
  "term" ~>
  Optionals.match (spanLayer @@ var "term") (var "term") ("layer" ~> peelSpans @@ (Pairs.second $ var "layer"))

-- | Remove span-only annotation layers from the top of a type
peelTypeSpans :: TypedTermDefinition (Type -> Type)
peelTypeSpans = define "peelTypeSpans" $
  doc "Remove span-only annotation layers from the top of a type, leaving the type itself" $
  "type" ~>
  Optionals.match (typeSpanLayer @@ var "type") (var "type") ("layer" ~> peelTypeSpans @@ (Pairs.second $ var "layer"))

-- | The span of the node at the end of a subterm path, or of its nearest enclosing node that has one
spanAtPath :: TypedTermDefinition (SubtermPath -> Term -> Maybe SourceSpan)
spanAtPath = define "spanAtPath" $
  doc ("Resolve a subterm path (as carried by type-checking errors, computed on the span-free term) against a"
    <> " span-annotated term, returning the span of the node it reaches. If the node itself has no span, the span of"
    <> " its nearest enclosing node that has one is returned; if the path cannot be followed, the span of the last"
    <> " node reached.") $
  "path" ~> "term" ~>
  spanAtSteps @@ (unwrap _SubtermPath @@ var "path") @@ var "term"

spanAtSteps :: TypedTermDefinition ([SubtermStep] -> Term -> Maybe SourceSpan)
spanAtSteps = define "spanAtSteps" $
  doc "Resolve a list of subterm steps against a span-annotated term; see spanAtPath" $
  "steps" ~> "term" ~>
  "outer" <~ (termSpan @@ var "term") $
  Optionals.match (Lists.uncons $ var "steps") (var "outer") ("uc" ~>
    Optionals.match (subtermAtStep @@ (Pairs.first $ var "uc") @@ (peelSpans @@ var "term")) (var "outer") ("child" ~>
      Optionals.match (spanAtSteps @@ (Pairs.second $ var "uc") @@ var "child") (var "outer") ("found" ~> just $ var "found")))

-- | The span of the type at the end of a subtype path, or of its nearest enclosing type that has one
spanAtTypePath :: TypedTermDefinition (SubtypePath -> Type -> Maybe SourceSpan)
spanAtTypePath = define "spanAtTypePath" $
  doc ("Resolve a subtype path (computed on the span-free type) against a span-annotated type, returning the span"
    <> " of the type it reaches. If that type has no span, the span of its nearest enclosing type that has one is"
    <> " returned; if the path cannot be followed, the span of the last type reached.") $
  "path" ~> "type" ~>
  spanAtTypeSteps @@ (unwrap _SubtypePath @@ var "path") @@ var "type"

spanAtTypeSteps :: TypedTermDefinition ([SubtypeStep] -> Type -> Maybe SourceSpan)
spanAtTypeSteps = define "spanAtTypeSteps" $
  doc "Resolve a list of subtype steps against a span-annotated type; see spanAtTypePath" $
  "steps" ~> "type" ~>
  "outer" <~ (typeSpan @@ var "type") $
  Optionals.match (Lists.uncons $ var "steps") (var "outer") ("uc" ~>
    Optionals.match (subtypeAtStep @@ (Pairs.first $ var "uc") @@ (peelTypeSpans @@ var "type")) (var "outer") ("child" ~>
      Optionals.match (spanAtTypeSteps @@ (Pairs.second $ var "uc") @@ var "child") (var "outer") ("found" ~> just $ var "found")))

-- | Decode a span from its annotation value
spanFromTerm :: TypedTermDefinition (Term -> Maybe SourceSpan)
spanFromTerm = define "spanFromTerm" $
  doc "Decode a span from its annotation value, a pair of int32 literals (start, end)" $
  "term" ~>
  "int32Of" <~ ("t" ~> match _Term (var "t") (Just nothing) [
    _Term_literal>>: "l" ~> match _Literal (var "l") (Just nothing) [
      _Literal_integer>>: "i" ~> match _IntegerValue (var "i") (Just nothing) [
        _IntegerValue_int32>>: "n" ~> just $ var "n"]]]) $
  match _Term (var "term") (Just nothing) [
    _Term_pair>>: "p" ~>
      Optionals.bind (var "int32Of" @@ (Pairs.first $ var "p")) ("s" ~>
        Optionals.map ("e" ~> Parsing.sourceSpan (var "s") (var "e")) (var "int32Of" @@ (Pairs.second $ var "p")))]

-- | If the term is a span-only annotation layer, its span and the term it wraps
spanLayer :: TypedTermDefinition (Term -> Maybe (SourceSpan, Term))
spanLayer = define "spanLayer" $
  doc "If a term is a span-only annotation layer (see annotateSpan), return its span and the term it wraps" $
  "term" ~>
  match _Term (var "term") (Just nothing) [
    _Term_annotated>>: "at" ~>
      "anns" <~ (AnnotationsTerms.getAnnotationMap @@ (Core.annotatedTermAnnotation $ var "at")) $
      Logic.ifElse (Equality.equal (Maps.size (var "anns" :: TypedTerm (M.Map Name Term))) (int32 1))
        (Optionals.bind (Maps.lookup (asTerm keySourceSpan) (var "anns" :: TypedTerm (M.Map Name Term))) ("v" ~>
          Optionals.map ("sp" ~> pair (var "sp") (Core.annotatedTermBody $ var "at")) (spanFromTerm @@ var "v")))
        nothing]

-- | Encode a span as an annotation value
spanToTerm :: TypedTermDefinition (SourceSpan -> Term)
spanToTerm = define "spanToTerm" $
  doc "Encode a span as an annotation value: a pair of int32 literals (start, end)" $
  "span" ~>
  "int32Term" <~ ("n" ~> Core.termLiteral $ Core.literalInteger $ Core.integerValueInt32 $ var "n") $
  Core.termPair $ pair
    (var "int32Term" @@ (Parsing.sourceSpanStart $ var "span"))
    (var "int32Term" @@ (Parsing.sourceSpanEnd $ var "span"))

-- | Remove the 'comment' key from a term's annotation map, if present, recursively -- the
-- default-strip counterpart of 'annotateComment', mirroring 'stripSpans''s shape but removing a
-- single MAP ENTRY rather than peeling a solo layer (since 'comment' can coexist with other
-- annotation keys on the same node, unlike the span key, which is always alone -- see
-- 'annotateComment'). Applied wherever 'stripSpans' already runs (the plain, non-comment-aware
-- parse/print path), so a 'comment' annotation never reaches 'dist/json' -- #711/#842's flip
-- byte-identity requirement: no comment-aware path remains (#888).
stripComments :: TypedTermDefinition (Term -> Term)
stripComments = define "stripComments" $
  doc ("Remove the 'comment' annotation key from a term and its subterms, wherever present (#842)."
    <> " A layer is dropped only when the removal emptied it; a layer whose map was already empty is kept (#990).") $
  "term" ~>
  RewritingTerms.rewriteTerm
    @@ ("recurse" ~> "t" ~>
      match _Term (var "t") (Just (var "recurse" @@ var "t")) [
        -- Only a map payload can hold a 'comment' key; any other payload (an annotated annotation, #857) is kept,
        -- and searched like any other subterm.
        _Term_annotated>>: "at" ~>
          match _Term (Core.annotatedTermAnnotation $ var "at") (Just (var "recurse" @@ var "t")) [
            _Term_map>>: constant $
              "anns" <~ (AnnotationsTerms.getAnnotationMap @@ (Core.annotatedTermAnnotation $ var "at")) $
              "stripped" <~ Maps.delete (asTerm keyComment) (var "anns" :: TypedTerm (M.Map Name Term)) $
              Logic.ifElse (Logic.and
                  (Logic.not $ Maps.isEmpty (var "anns" :: TypedTerm (M.Map Name Term)))
                  (Maps.isEmpty (var "stripped" :: TypedTerm (M.Map Name Term))))
                (var "recurse" @@ (Core.annotatedTermBody $ var "at"))
                (Core.termAnnotated $ Core.annotatedTerm
                  (var "recurse" @@ (Core.annotatedTermBody $ var "at"))
                  (AnnotationsTerms.wrapAnnotationMap @@ var "stripped"))]])
    @@ var "term"

-- | Remove every span annotation from a term
stripSpans :: TypedTermDefinition (Term -> Term)
stripSpans = define "stripSpans" $
  doc ("Remove every span-only annotation layer from a term, including those inside user annotation payloads and"
    <> " inside the types the term embeds (lambda domains, type applications, binding type schemes)."
    <> " Applied to a freshly parsed term, this yields exactly the term that parsing without spans produces.") $
  "term" ~>
  RewritingTerms.rewriteTerm
    @@ ("recurse" ~> "t" ~>
      Optionals.match (spanLayer @@ var "t")
        (match _Term (var "t") (Just (stripTermTypeSpans @@ (var "recurse" @@ var "t"))) [
          _Term_annotated>>: "at" ~> Core.termAnnotated $ Core.annotatedTerm
            (stripSpans @@ (Core.annotatedTermBody $ var "at"))
            (stripSpans @@ (Core.annotatedTermAnnotation $ var "at"))])
        ("layer" ~> stripSpans @@ (Pairs.second $ var "layer")))
    @@ var "term"

-- | Remove span annotations from the types held directly by a term node (not its subterms)
stripTermTypeSpans :: TypedTermDefinition (Term -> Term)
stripTermTypeSpans = define "stripTermTypeSpans" $
  doc ("Remove span annotations from the types held directly by a term node: a lambda domain, a type application"
    <> " payload, or the type schemes of let bindings. Subterms are not visited.") $
  "term" ~>
  "stripScheme" <~ ("ts" ~> Core.typeScheme
    (Core.typeSchemeVariables $ var "ts")
    (stripTypeSpans @@ (Core.typeSchemeBody $ var "ts"))
    (Core.typeSchemeConstraints $ var "ts")) $
  match _Term (var "term") (Just $ var "term") [
    _Term_lambda>>: "l" ~> Core.termLambda $ Core.lambda
      (Core.lambdaParameter $ var "l")
      (Optionals.map (asTerm stripTypeSpans) (Core.lambdaDomain $ var "l"))
      (Core.lambdaBody $ var "l"),
    _Term_let>>: "lt" ~> Core.termLet $ Core.let_
      (Lists.map ("b" ~> Core.binding
        (Core.bindingName $ var "b")
        (Core.bindingTerm $ var "b")
        (Optionals.map (var "stripScheme") (Core.bindingTypeScheme $ var "b")))
        (Core.letBindings $ var "lt"))
      (Core.letBody $ var "lt"),
    _Term_typeApplication>>: "ta" ~> Core.termTypeApplication $ Core.typeApplicationTerm
      (Core.typeApplicationTermBody $ var "ta")
      (stripTypeSpans @@ (Core.typeApplicationTermType $ var "ta"))]

-- | Remove every span annotation from a type
stripTypeSpans :: TypedTermDefinition (Type -> Type)
stripTypeSpans = define "stripTypeSpans" $
  doc ("Remove every span-only annotation layer from a type, including those inside user annotation payloads."
    <> " Applied to a freshly parsed type, this yields exactly the type that parsing without spans produces.") $
  "type" ~>
  RewritingTerms.rewriteType
    @@ ("recurse" ~> "t" ~>
      Optionals.match (typeSpanLayer @@ var "t")
        (match _Type (var "t") (Just (var "recurse" @@ var "t")) [
          _Type_annotated>>: "at" ~> Core.typeAnnotated $ Core.annotatedType
            (stripTypeSpans @@ (Core.annotatedTypeBody $ var "at"))
            (stripSpans @@ (Core.annotatedTypeAnnotation $ var "at"))])
        ("layer" ~> stripTypeSpans @@ (Pairs.second $ var "layer")))
    @@ var "type"

-- | Follow one subterm step from a term
subtermAtStep :: TypedTermDefinition (SubtermStep -> Term -> Maybe Term)
subtermAtStep = define "subtermAtStep" $
  doc ("Follow a single subterm step from a (span-free) term to the immediate subterm it names, if the term has"
    <> " that shape. Map-entry and set-element steps depend on a term ordering and are not resolved.") $
  "step" ~> "term" ~>
  "fieldTerm" <~ ("fname" ~> "fields" ~>
    Optionals.map ("f" ~> Core.fieldTerm $ var "f")
      (Lists.find ("f" ~> Equality.equal (Core.fieldName $ var "f") (var "fname")) (var "fields"))) $
  match _SubtermStep (var "step") (Just nothing) [
    _SubtermStep_annotatedAnnotation>>: constant $ match _Term (var "term") (Just nothing) [
      _Term_annotated>>: "a" ~> just $ Core.annotatedTermAnnotation $ var "a"],
    _SubtermStep_annotatedBody>>: constant $ match _Term (var "term") (Just nothing) [
      _Term_annotated>>: "a" ~> just $ Core.annotatedTermBody $ var "a"],
    _SubtermStep_applicationArgument>>: constant $ match _Term (var "term") (Just nothing) [
      _Term_application>>: "a" ~> just $ Core.applicationArgument $ var "a"],
    _SubtermStep_applicationFunction>>: constant $ match _Term (var "term") (Just nothing) [
      _Term_application>>: "a" ~> just $ Core.applicationFunction $ var "a"],
    _SubtermStep_casesCase>>: "cname" ~> match _Term (var "term") (Just nothing) [
      _Term_cases>>: "cs" ~>
        Optionals.map ("a" ~> Core.caseAlternativeHandler $ var "a")
          (Lists.find ("a" ~> Equality.equal (Core.caseAlternativeName $ var "a") (var "cname"))
            (Core.caseStatementCases $ var "cs"))],
    _SubtermStep_casesDefault>>: constant $ match _Term (var "term") (Just nothing) [
      _Term_cases>>: "cs" ~> Core.caseStatementDefault $ var "cs"],
    _SubtermStep_eitherLeft>>: constant $ match _Term (var "term") (Just nothing) [
      _Term_either>>: "e" ~> Eithers.either ("l" ~> just $ var "l") ("r" ~> nothing) (var "e")],
    _SubtermStep_eitherRight>>: constant $ match _Term (var "term") (Just nothing) [
      _Term_either>>: "e" ~> Eithers.either ("l" ~> nothing) ("r" ~> just $ var "r") (var "e")],
    _SubtermStep_injectField>>: "fname" ~> match _Term (var "term") (Just nothing) [
      _Term_inject>>: "i" ~> var "fieldTerm" @@ var "fname" @@ list [Core.injectionField $ var "i"]],
    _SubtermStep_lambdaBody>>: constant $ match _Term (var "term") (Just nothing) [
      _Term_lambda>>: "l" ~> just $ Core.lambdaBody $ var "l"],
    _SubtermStep_letBinding>>: "bname" ~> match _Term (var "term") (Just nothing) [
      _Term_let>>: "lt" ~>
        Optionals.map ("b" ~> Core.bindingTerm $ var "b")
          (Lists.find ("b" ~> Equality.equal (Core.bindingName $ var "b") (var "bname"))
            (Core.letBindings $ var "lt"))],
    _SubtermStep_letBody>>: constant $ match _Term (var "term") (Just nothing) [
      _Term_let>>: "lt" ~> just $ Core.letBody $ var "lt"],
    _SubtermStep_listElement>>: "i" ~> match _Term (var "term") (Just nothing) [
      _Term_list>>: "els" ~> Lists.at (var "i") (var "els")],
    _SubtermStep_optionalGiven>>: constant $ match _Term (var "term") (Just nothing) [
      _Term_optional>>: "m" ~> var "m"],
    _SubtermStep_pairFirst>>: constant $ match _Term (var "term") (Just nothing) [
      _Term_pair>>: "p" ~> just $ Pairs.first $ var "p"],
    _SubtermStep_pairSecond>>: constant $ match _Term (var "term") (Just nothing) [
      _Term_pair>>: "p" ~> just $ Pairs.second $ var "p"],
    _SubtermStep_recordField>>: "fname" ~> match _Term (var "term") (Just nothing) [
      _Term_record>>: "r" ~> var "fieldTerm" @@ var "fname" @@ (Core.recordFields $ var "r")],
    _SubtermStep_typeApplicationBody>>: constant $ match _Term (var "term") (Just nothing) [
      _Term_typeApplication>>: "ta" ~> just $ Core.typeApplicationTermBody $ var "ta"],
    _SubtermStep_typeLambdaBody>>: constant $ match _Term (var "term") (Just nothing) [
      _Term_typeLambda>>: "tl" ~> just $ Core.typeLambdaBody $ var "tl"],
    _SubtermStep_wrapBody>>: constant $ match _Term (var "term") (Just nothing) [
      _Term_wrap>>: "w" ~> just $ Core.wrappedTermBody $ var "w"]]

-- | Follow one subtype step from a type
subtypeAtStep :: TypedTermDefinition (SubtypeStep -> Type -> Maybe Type)
subtypeAtStep = define "subtypeAtStep" $
  doc ("Follow a single subtype step from a (span-free) type to the immediate subtype it names, if the type has"
    <> " that shape.") $
  "step" ~> "type" ~>
  "fieldType" <~ ("fname" ~> "fields" ~>
    Optionals.map ("f" ~> Core.fieldTypeType $ var "f")
      (Lists.find ("f" ~> Equality.equal (Core.fieldTypeName $ var "f") (var "fname")) (var "fields"))) $
  match _SubtypeStep (var "step") (Just nothing) [
    _SubtypeStep_annotatedBody>>: constant $ match _Type (var "type") (Just nothing) [
      _Type_annotated>>: "a" ~> just $ Core.annotatedTypeBody $ var "a"],
    _SubtypeStep_applicationArgument>>: constant $ match _Type (var "type") (Just nothing) [
      _Type_application>>: "a" ~> just $ Core.applicationTypeArgument $ var "a"],
    _SubtypeStep_applicationFunction>>: constant $ match _Type (var "type") (Just nothing) [
      _Type_application>>: "a" ~> just $ Core.applicationTypeFunction $ var "a"],
    _SubtypeStep_effectValue>>: constant $ match _Type (var "type") (Just nothing) [
      _Type_effect>>: "t" ~> just $ var "t"],
    _SubtypeStep_eitherLeft>>: constant $ match _Type (var "type") (Just nothing) [
      _Type_either>>: "e" ~> just $ Core.eitherTypeLeft $ var "e"],
    _SubtypeStep_eitherRight>>: constant $ match _Type (var "type") (Just nothing) [
      _Type_either>>: "e" ~> just $ Core.eitherTypeRight $ var "e"],
    _SubtypeStep_forallBody>>: constant $ match _Type (var "type") (Just nothing) [
      _Type_forall>>: "f" ~> just $ Core.forallTypeBody $ var "f"],
    _SubtypeStep_functionCodomain>>: constant $ match _Type (var "type") (Just nothing) [
      _Type_function>>: "f" ~> just $ Core.functionTypeCodomain $ var "f"],
    _SubtypeStep_functionDomain>>: constant $ match _Type (var "type") (Just nothing) [
      _Type_function>>: "f" ~> just $ Core.functionTypeDomain $ var "f"],
    _SubtypeStep_listElement>>: constant $ match _Type (var "type") (Just nothing) [
      _Type_list>>: "t" ~> just $ var "t"],
    _SubtypeStep_mapKeys>>: constant $ match _Type (var "type") (Just nothing) [
      _Type_map>>: "m" ~> just $ Core.mapTypeKeys $ var "m"],
    _SubtypeStep_mapValues>>: constant $ match _Type (var "type") (Just nothing) [
      _Type_map>>: "m" ~> just $ Core.mapTypeValues $ var "m"],
    _SubtypeStep_optionalElement>>: constant $ match _Type (var "type") (Just nothing) [
      _Type_optional>>: "t" ~> just $ var "t"],
    _SubtypeStep_pairFirst>>: constant $ match _Type (var "type") (Just nothing) [
      _Type_pair>>: "p" ~> just $ Core.pairTypeFirst $ var "p"],
    _SubtypeStep_pairSecond>>: constant $ match _Type (var "type") (Just nothing) [
      _Type_pair>>: "p" ~> just $ Core.pairTypeSecond $ var "p"],
    _SubtypeStep_recordField>>: "fname" ~> match _Type (var "type") (Just nothing) [
      _Type_record>>: "fs" ~> var "fieldType" @@ var "fname" @@ var "fs"],
    _SubtypeStep_setElement>>: constant $ match _Type (var "type") (Just nothing) [
      _Type_set>>: "t" ~> just $ var "t"],
    _SubtypeStep_unionField>>: "fname" ~> match _Type (var "type") (Just nothing) [
      _Type_union>>: "fs" ~> var "fieldType" @@ var "fname" @@ var "fs"],
    _SubtypeStep_wrapBody>>: constant $ match _Type (var "type") (Just nothing) [
      _Type_wrap>>: "t" ~> just $ var "t"]]

-- | The span recorded on a term's outermost annotation layer
termSpan :: TypedTermDefinition (Term -> Maybe SourceSpan)
termSpan = define "termSpan" $
  doc "The source span recorded on a term by the parser, if the term's outermost layer is a span annotation" $
  "term" ~>
  Optionals.map ("layer" ~> Pairs.first $ var "layer") (spanLayer @@ var "term")

-- | The span recorded on a type's outermost annotation layer
typeSpan :: TypedTermDefinition (Type -> Maybe SourceSpan)
typeSpan = define "typeSpan" $
  doc "The source span recorded on a type by the parser, if the type's outermost layer is a span annotation" $
  "type" ~>
  Optionals.map ("layer" ~> Pairs.first $ var "layer") (typeSpanLayer @@ var "type")

-- | If the type is a span-only annotation layer, its span and the type it wraps
typeSpanLayer :: TypedTermDefinition (Type -> Maybe (SourceSpan, Type))
typeSpanLayer = define "typeSpanLayer" $
  doc "If a type is a span-only annotation layer (see annotateTypeSpan), return its span and the type it wraps" $
  "type" ~>
  match _Type (var "type") (Just nothing) [
    _Type_annotated>>: "at" ~>
      "anns" <~ (AnnotationsTerms.getAnnotationMap @@ (Core.annotatedTypeAnnotation $ var "at")) $
      Logic.ifElse (Equality.equal (Maps.size (var "anns" :: TypedTerm (M.Map Name Term))) (int32 1))
        (Optionals.bind (Maps.lookup (asTerm keySourceSpan) (var "anns" :: TypedTerm (M.Map Name Term))) ("v" ~>
          Optionals.map ("sp" ~> pair (var "sp") (Core.annotatedTypeBody $ var "at")) (spanFromTerm @@ var "v")))
        nothing]
