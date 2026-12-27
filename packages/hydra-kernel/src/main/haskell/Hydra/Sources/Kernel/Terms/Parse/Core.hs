{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Kernel.Terms.Parse.Core where

-- Standard imports for kernel terms modules (slightly modified for conflict avoidance)
import Hydra.Kernel hiding (fieldName, literalType, map)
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
import qualified Hydra.Core.Dsl.Lib.Ordering as Ordering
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
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms     as Phantoms hiding (
  apply, bind, binding, char, field, fieldType, floatType, floatValue, injection, integerType,
  integerValue, lambda, literal, literalType, map, project, term, type_, typeScheme)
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
import           Prelude hiding ((++))
import qualified Data.Int                    as I
import qualified Data.List                   as L
import qualified Data.Map                    as M
import qualified Data.Set                    as S
import qualified Data.Maybe                  as Y

import qualified Hydra.Sources.Kernel.Terms.Parsers as P
import qualified Hydra.Sources.Kernel.Terms.Positions as Positions
import qualified Hydra.Sources.Kernel.Terms.Print.Core as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Rewriting as Rewriting


-- | #497 W2: a combinator parser for docs/specification/syntax.md's textual notation for terms,
-- types, literals, and type schemes -- the counterpart to PrintCore's term/type_/typeScheme (W4,
-- landed). See feature_497_print_parse_syntax's plan doc (section "W2 -- hydra.core.parse.core
-- parser design") for the full design this mirrors: precedence-climbing shape, combinator-fit
-- analysis (no 'try'/backtracking needed -- every term-starting keyword is followed by a
-- delimiter a bare name segment can't contain, so this is LL(1)-by-construction), and the
-- set-vs-map one-token-lookahead disambiguation. Output contract: produces plain hydra.core
-- Terms/Types with annotations attached exactly as parsed (round-trip contract, syntax.md #1) --
-- no inference, no name resolution.
--
-- NOT implemented here: the kinded binder form (reserved for #226, not yet emitted by any
-- printer, so not accepted here either -- accepting it now would make this parser accept
-- strictly more than the printer ever emits, risking silent drift once #226 lands and defines
-- real semantics for it).

ns :: ModuleName
ns = ModuleName "hydra.core.parse.core"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([ModuleName "hydra.core.encode.model", P.ns, Positions.ns, PrintCore.ns, Rewriting.ns] L.++ kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just
              "Parsers for hydra.core.model types, per docs/specification/syntax.md. The counterpart to hydra.core.print.model.")}
  where
   definitions = [
     toDefinition additiveLevel,
     toDefinition andLevel,
     toDefinition annotSuffix,
     toDefinition atomicTerm,
     toDefinition backtickEscapedChar,
     toDefinition backtickedName,
     toDefinition bareNameSegmentChar,
     toDefinition binderName,
     toDefinition binding,
     toDefinition boundedPostfixType,
     toDefinition boundedTypeFunction,
     toDefinition braceConstruct,
     toDefinition braceContent,
     toDefinition bracketEliminate,
     toDefinition caseSugarField,
     toDefinition caseSugarTerm,
     toDefinition caseTerm,
     toDefinition caseTermField,
     toDefinition checkNoQuotedChains,
     toDefinition checkNoStrayUnquotes,
     toDefinition checkNoUnappliedChains,
     toDefinition comparisonLevel,
     toDefinition composeLevel,
     toDefinition constraint,
     toDefinition decimalDigits,
     toDefinition doClause,
     toDefinition doTerm,
     toDefinition eitherTerm,
     toDefinition escapeHex4,
     toDefinition escapeHexDigit,
     toDefinition escapeHexDigitValue,
     toDefinition escapedChar,
     toDefinition expandUnquotes,
     toDefinition finalizeNameLiterals,
     toDefinition floatSuffix,
     toDefinition followedBy,
     toDefinition injectTerm,
     toDefinition integerSuffix,
     toDefinition lambdaTerm,
     toDefinition letTerm,
     toDefinition lexeme,
     toDefinition listTerm,
     toDefinition literalLit,
     toDefinition literalTypeLit,
     toDefinition multiplicativeLevel,
     toDefinition name,
     toDefinition nameLiteral,
     toDefinition nameLiteralMarker,
     toDefinition nameLiteralTerm,
     toDefinition numericLit,
     toDefinition optionalTerm,
     toDefinition orLevel,
     toDefinition pairPattern,
     toDefinition parameterPosition,
     toDefinition parseTerm,
     toDefinition parseTermSignature,
     toDefinition parseTermWithSpans,
     toDefinition parseType,
     toDefinition parseTypeScheme,
     toDefinition parseTypeWithSpans,
     toDefinition pipelineLevel,
     toDefinition postfixTerm,
     toDefinition postfixType,
     toDefinition primitiveSignature,
     toDefinition projectTerm,
     toDefinition quoteTerm,
     toDefinition rawName,
     toDefinition recordPattern,
     toDefinition recordTerm,
     toDefinition reparseUnquote,
     toDefinition sepEndBy,
     toDefinition sepEndBy1,
     toDefinition signedDigits,
     toDefinition stringLit,
     toDefinition sugarField,
     toDefinition term,
     toDefinition termField,
     toDefinition termFields,
     toDefinition termKeyword,
     toDefinition termSignature,
     toDefinition termSignatureArrowChain,
     toDefinition topTerm,
     toDefinition topType,
     toDefinition trailingAnnotations,
     toDefinition type_,
     toDefinition typeApplicationSuffix,
     toDefinition typeAtom,
     toDefinition typeAtomWith,
     toDefinition typeFunctionLevel,
     toDefinition typeKeyword,
     toDefinition typeScheme,
     toDefinition unaryNotLevel,
     toDefinition unquote,
     toDefinition unquoteMarkerOf,
     toDefinition unsignedDigits,
     toDefinition unwrapTerm,
     toDefinition whitespace,
     toDefinition wrapTerm]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

-- | Skip zero or more whitespace characters, including ordinary (non-'##') '#' line comments
-- (syntax.md #2.2). Must NOT consume a '##' doc-comment line -- that belongs to
-- 'Parse/Packaging.hs's 'docCommentBlock', parsed separately at the point a module/definition's
-- leading doc comment belongs. A lexeme's own trailing whitespace is exactly where a FOLLOWING
-- definition's '##' line first becomes reachable (e.g. after 'type T1 = unit' consumes its
-- trailing whitespace before the next definition starts), so this function needs the SAME '##'
-- vs. ordinary-'#' distinction 'Parse/Packaging.hs's 'whitespace' makes -- mirrored here (rather
-- than shared) because the two modules' 'whitespace' are independent top-level definitions, not
-- textually identical by coincidence.
whitespace :: TypedTermDefinition (Parser ())
whitespace = define "whitespace" $
  doc "Skip zero or more whitespace characters and ordinary (non-'##') '#' line comments" $
  P.map @@ ("_" ~> unit) @@ (P.many @@ (P.alt @@ wsChar @@ lineComment))
  where
    wsChar = P.map @@ (constant unit) @@ (P.satisfy @@ ("c" ~> Chars.isSpace (var "c")))
    -- The whole attempt -- consume '#', then require it's NOT followed by a second '#' -- is
    -- wrapped in 'try' here (not just the inner not-a-second-'#' check), so that on a genuine
    -- '##' line, the failure rewinds all the way back to BEFORE the leading '#' was consumed.
    -- Without this outer 'try', the bare leading 'P.char' below succeeds and consumes the first
    -- '#' unconditionally; when the inner check then fails (it IS a second '#'), 'lineComment'
    -- as a whole has still consumed one character, so the surrounding 'P.alt @@ wsChar @@
    -- lineComment' (which only backtracks on a NO-input-consumed failure) cannot recover -- the
    -- leading '#' of the next '##' line is silently swallowed here, never reaching
    -- 'docCommentBlock'. Same root cause and fix as 'Parse/Packaging.hs's 'whitespace' (#711);
    -- this copy was missed by that fix since it's a separate top-level definition, and this
    -- module's own type-level lexemes ('typeKeyword'/'termKeyword') route through it, not through
    -- 'Parse/Packaging.hs's version -- only surfaced when a definition with a plain (non-'##'
    -- -needing-backtrack) trailing lexeme is immediately followed by another definition's '##'
    -- doc comment.
    lineComment = P.try @@ (
      P.bind @@ (P.char @@ int32 35) @@ (constant $    -- '#'
        P.bind @@ (P.alt @@ P.eof @@ (P.map @@ (constant unit) @@ (P.satisfy @@ ("c" ~> Logic.not (Equality.equal (var "c") (int32 35)))))) @@ (constant $
          P.map @@ (constant unit) @@
            (P.many @@ (P.satisfy @@ ("c" ~> Logic.not (Equality.equal (var "c") (int32 10))))))))  -- not '\n'

-- | Parse a token followed by trailing whitespace/comments (the 'lexeme' convention: whitespace
-- is consumed AFTER a token, never before one, so that 'alt'/'optional' can still backtrack when
-- the failed alternative consumed no real input -- see Parse/Packaging.hs's 'token' for the
-- original statement of this rule, which this mirrors under a different name since 'token' here
-- would collide with this module's own atomic-term-vs-keyword terminology).
lexeme :: TypedTermDefinition (Parser a -> Parser a)
lexeme = define "lexeme" $
  doc ("Parse a token followed by optional trailing whitespace/comments, recording where the token itself ended"
    <> " so that source spans exclude the trailing trivia") $
  "p" ~> P.bind @@ var "p" @@ ("x" ~>
    P.bind @@ P.markTokenEnd @@ (constant $
      P.bind @@ whitespace @@ (constant $ P.pure @@ var "x")))

-- | Parse a specific keyword as a lexeme, requiring a word boundary for WORD-shaped keywords
-- (ones whose own last character is itself a bare-name-segment character, e.g. "unit", "wrap",
-- "left" -- as opposed to PUNCTUATION keywords like "(", "{", "," used as delimiters, which carry
-- no such ambiguity and must NOT be boundary-checked, since the character immediately following a
-- delimiter is routinely alphanumeric, e.g. the 'e' of "example" right after "wrap("'s own "("
-- keyword). Without the word-boundary check on WORD keywords, matching the literal string "unit"
-- against input "unitVariant" succeeds (consuming just "unit"), leaving "Variant" as leftover
-- input that the surrounding grammar then tries to parse as a SEPARATE term/argument -- a real
-- bug caught by #5/#837's cross-module injection work (a term calling 'unitVariant' silently
-- mis-tokenized into 'unit' applied to a bare 'Variant' reference, which then failed to resolve).
-- 'P.optional (P.satisfy bareNameSegmentChar)' peeks at the next character; if present (and 'kw'
-- is word-shaped), the whole keyword parser fails (even though the keyword string itself matched)
-- so the caller's surrounding 'P.try' backtracks to the 'name' fallback, which correctly reads
-- "unitVariant" as one greedy token (mirrors 'isReservedWord's own EXACT-match philosophy: a
-- keyword only counts as a keyword in isolation, never as a prefix of a longer identifier).
termKeyword :: TypedTermDefinition (String -> Parser String)
termKeyword = define "termKeyword" $
  doc "Parse a specific keyword, followed by optional trailing whitespace/comments, requiring a word boundary for word-shaped keywords (#5/#837)" $
  "kw" ~> lexeme @@ (
    P.bind @@ (P.string_ @@ var "kw") @@ ("s" ~>
      "kwIsWordShaped" <~ Optionals.match (Lists.last (Strings.toList $ var "kw")) false (asTerm bareNameSegmentChar) $
      Logic.ifElse (Logic.not $ var "kwIsWordShaped")
        (P.pure @@ var "s")
        (P.bind @@ (P.optional @@ (asTerm (P.satisfy @@ (asTerm bareNameSegmentChar)))) @@ ("mc" ~>
          Optionals.match (var "mc")
            (P.pure @@ var "s")
            (constant $ P.fail @@ (Strings.concat2 (string "keyword not at a word boundary: ") (var "kw")))))))

-- | Alias of 'termKeyword' for use in type-grammar productions; same parser, named for
-- readability at type-parser call sites.
typeKeyword :: TypedTermDefinition (String -> Parser String)
typeKeyword = define "typeKeyword" $
  doc "Parse a specific keyword, followed by optional trailing whitespace/comments (type-grammar alias of termKeyword)" $
  "kw" ~> termKeyword @@ var "kw"

-- | True iff a codepoint is a bare-name-segment character: alphanumeric, per syntax.md #2.4.
bareNameSegmentChar :: TypedTermDefinition (Int -> Bool)
bareNameSegmentChar = define "bareNameSegmentChar" $
  doc "True iff the codepoint may appear in a bare name segment (alphanumeric, per syntax.md #2.4)" $
  "c" ~> Chars.isAlphaNum (var "c")

-- | Compute the numeric value (0-15) of a hex digit character code, or Nothing if not one.
-- Mirrors hydra.core.json.parser.jsonHexDigitValue (not imported directly: hydra.core.json.parser
-- itself depends on Hydra.Sources.Kernel.Terms.All, so depending on it here would create a
-- module-graph cycle once this module is registered in All.hs's own module list). Per syntax.md
-- #2.5's "the same kernel code SHOULD serve JSON and textual printing and parsing of strings":
-- this follows the same RULES as the JSON reader, independently implemented to avoid the cycle.
escapeHexDigitValue :: TypedTermDefinition (Int -> Maybe Int)
escapeHexDigitValue = define "escapeHexDigitValue" $
  doc "Compute the numeric value of a hex digit character code (0-15), or none if not a hex digit" $
  "c" ~>
    Logic.ifElse
      (Logic.and (Ordering.gte (var "c") (int32 48)) (Ordering.lte (var "c") (int32 57)))    -- '0'-'9'
      (just $ Math.sub (var "c") (int32 48))
      (Logic.ifElse
        (Logic.and (Ordering.gte (var "c") (int32 97)) (Ordering.lte (var "c") (int32 102)))    -- 'a'-'f'
        (just $ Math.add (int32 10) (Math.sub (var "c") (int32 97)))
        (Logic.ifElse
          (Logic.and (Ordering.gte (var "c") (int32 65)) (Ordering.lte (var "c") (int32 70)))    -- 'A'-'F'
          (just $ Math.add (int32 10) (Math.sub (var "c") (int32 65)))
          nothing))

-- | Parse a single hex digit, yielding its numeric value (0-15).
escapeHexDigit :: TypedTermDefinition (Parser Int)
escapeHexDigit = define "escapeHexDigit" $
  doc "Parse a single hex digit character, yielding its numeric value (0-15)" $
  P.bind @@ P.anyChar @@ ("c" ~>
    Optionals.match (escapeHexDigitValue @@ var "c")
      (P.fail @@ string "expected a hex digit")
      ("v" ~> P.pure @@ var "v"))

-- | Parse exactly four hex digits, yielding the 16-bit code unit they encode.
escapeHex4 :: TypedTermDefinition (Parser Int)
escapeHex4 = define "escapeHex4" $
  doc "Parse exactly four hex digits as a 16-bit code unit" $
  P.bind @@ escapeHexDigit @@ ("d1" ~>
    P.bind @@ escapeHexDigit @@ ("d2" ~>
      P.bind @@ escapeHexDigit @@ ("d3" ~>
        P.bind @@ escapeHexDigit @@ ("d4" ~>
          P.pure @@
            (Math.add (Math.mul (var "d1") (int32 4096))
              (Math.add (Math.mul (var "d2") (int32 256))
                (Math.add (Math.mul (var "d3") (int32 16)) (var "d4"))))))))

-- | Parse a string-escape sequence after the backslash (syntax.md #2.5: the JSON string-escape
-- rules), combining UTF-16 surrogate pairs into one supplementary-plane code point. Shared by
-- 'stringLit' (double-quote-delimited) and 'backtickedName' (backtick-delimited) -- both use the
-- same escape set, differing only in which character terminates the literal.
escapedChar :: TypedTermDefinition (Parser Int)
escapedChar = define "escapedChar" $
  doc "Parse a string-escape sequence after the backslash, combining surrogate pairs" $
  P.bind @@ (P.char @@ int32 92) @@ (constant $    -- '\\'
    P.bind @@ escapeChar1 @@ ("u1" ~>
      Logic.ifElse (isHighSurrogate @@ var "u1")
        (P.bind @@ (P.char @@ int32 92) @@ (constant $    -- '\\'
          P.bind @@ (P.char @@ int32 117) @@ (constant $    -- 'u'
            P.bind @@ escapeHex4 @@ ("u2" ~>
              Logic.ifElse (isLowSurrogate @@ var "u2")
                (P.pure @@
                  (Math.add (int32 0x10000)
                    (Math.add (Math.mul (Math.sub (var "u1") (int32 0xD800)) (int32 0x400))
                      (Math.sub (var "u2") (int32 0xDC00)))))
                (P.fail @@ string "invalid low surrogate in escaped surrogate pair")))))
        (Logic.ifElse (isLowSurrogate @@ var "u1")
          (P.fail @@ string "lone low surrogate in escape sequence")
          (P.pure @@ var "u1"))))
  where
    isHighSurrogate = "c" ~> Logic.and (Ordering.gte (var "c") (int32 0xD800)) (Ordering.lte (var "c") (int32 0xDBFF))
    isLowSurrogate  = "c" ~> Logic.and (Ordering.gte (var "c") (int32 0xDC00)) (Ordering.lte (var "c") (int32 0xDFFF))
    escapeChar1 = P.choice @@ list [
      P.map @@ (constant $ int32 34) @@ (P.char @@ int32 34),    -- '"'
      P.map @@ (constant $ int32 92) @@ (P.char @@ int32 92),    -- '\\'
      P.map @@ (constant $ int32 47) @@ (P.char @@ int32 47),    -- '/'
      P.map @@ (constant $ int32 8)  @@ (P.char @@ int32 98),    -- 'b' -> backspace
      P.map @@ (constant $ int32 12) @@ (P.char @@ int32 102),   -- 'f' -> form feed
      P.map @@ (constant $ int32 10) @@ (P.char @@ int32 110),   -- 'n' -> line feed
      P.map @@ (constant $ int32 13) @@ (P.char @@ int32 114),   -- 'r' -> carriage return
      P.map @@ (constant $ int32 9)  @@ (P.char @@ int32 116),   -- 't' -> tab
      P.bind @@ (P.char @@ int32 117) @@ (constant escapeHex4)]  -- 'u' -> \\uXXXX

-- | Parse a backtick-name escape sequence after the backslash: the string escapes, plus the backtick
-- itself (which the printer emits as a backslash-backtick). String literals do not accept it.
backtickEscapedChar :: TypedTermDefinition (Parser Int)
backtickEscapedChar = define "backtickEscapedChar" $
  doc "Parse a backtick-name escape sequence: the string escapes plus an escaped backtick" $
  P.alt
    @@ (P.try @@ (P.bind @@ (P.char @@ int32 92) @@ (constant $    -- '\\'
          P.map @@ (constant $ int32 96) @@ (P.char @@ int32 96))))    -- '`'
    @@ asTerm escapedChar

-- | Parse the content of a backtick-escaped name (between the backticks), per syntax.md #2.5's
-- string-escape rules (shared with 'stringLit' via 'escapedChar') applied to the backtick
-- delimiter in place of the double-quote delimiter.
backtickedName :: TypedTermDefinition (Parser String)
backtickedName = define "backtickedName" $
  doc "Parse a backtick-escaped name, applying the string-escape rules to its content" $
  lexeme @@ (
    P.bind @@ (P.char @@ int32 96) @@ (constant $    -- '`'
      P.bind @@ (P.many @@ backtickChar) @@ ("cs" ~>
        P.bind @@ (P.char @@ int32 96) @@ (constant $
          P.pure @@ (Strings.fromList $ var "cs")))))
  where
    backtickChar = P.alt
      @@ (P.try @@ (asTerm backtickEscapedChar))
      @@ (P.satisfy @@ ("c" ~> Logic.and
            (Logic.not (Equality.equal (var "c") (int32 96)))     -- not '`'
            (Logic.not (Equality.equal (var "c") (int32 92)))))   -- not '\\'

-- | Parse a name in an ordinary (non-binder-head) position: a bare dotted name, read greedily
-- (syntax.md #2.4: "outside binder heads, bare dotted names are read greedily as qualified
-- names"), or a backtick-escaped name. Reserved words are rejected in bare form (case 2 of
-- #2.4's interference rule) -- a reserved word can only be read here via its backtick form.
name :: TypedTermDefinition (Parser Name)
name = define "name" $
  doc "Parse a name: a greedily-read bare dotted name, or a backtick-escaped name" $
  P.map @@ ("s" ~> Core.name (var "s")) @@ (P.alt @@ bareDottedName @@ backtickedName)
  where
    bareDottedName = lexeme @@ (
      P.bind @@ (P.sepBy1 @@ segment @@ (P.char @@ int32 46)) @@ ("segs" ~>    -- '.'
        "s" <~ Strings.join (string ".") (var "segs") $
        Logic.ifElse (PrintCore.isReservedWord @@ var "s")
          (P.fail @@ (Strings.concat2 (string "reserved word used bare: ") (var "s")))
          (P.pure @@ var "s")))
    segment = P.map @@ ("cs" ~> Strings.fromList (var "cs")) @@
      (P.some @@ (P.satisfy @@ (asTerm bareNameSegmentChar)))

-- | Parse a name literal (#847): '&' immediately followed by either a string literal, denoting that
-- string verbatim as a Name ('&"cx"'), or a name ('&Term', '&model.Term', '&hydra.core.model.Term'),
-- which is resolved against the module's scope like a bare reference. Since resolution happens in a
-- later module-level pass ('hydra.core.parse.packaging'), the resolved form is parsed to a transient
-- marker -- a wrap whose type name is 'nameLiteralMarker' around the name as a variable -- which that
-- pass (or 'finalizeNameLiterals', outside a module) replaces with the final 'Name' value.
nameLiteral :: TypedTermDefinition (Parser Term)
nameLiteral = define "nameLiteral" $
  doc "Parse a name literal: '&' followed by a string literal (verbatim) or a name (resolved against the module's scope) (#847)" $
  P.bind @@ (P.char @@ int32 38) @@ (constant $    -- '&'
    P.alt
      @@ (P.map @@ ("s" ~> nameLiteralTerm @@ var "s") @@ (asTerm stringLit))
      @@ (P.map @@ ("n" ~> Core.termWrap (Core.wrappedTerm (asTerm nameLiteralMarker) (Core.termVariable (var "n"))))
            @@ (asTerm name)))

nameLiteralMarker :: TypedTermDefinition Name
nameLiteralMarker = define "nameLiteralMarker" $
  doc "The reserved type name marking an unresolved name literal between parsing and name resolution (#847)" $
  Core.name (string "&")

nameLiteralTerm :: TypedTermDefinition (String -> Term)
nameLiteralTerm = define "nameLiteralTerm" $
  doc "The term denoting a name literal: the given string wrapped as a hydra.core.model.Name (#847)" $
  "s" ~> Core.termWrap (Core.wrappedTerm (Core.nameLift _Name) (Core.termLiteral (Core.literalString (var "s"))))

-- | Parse a name WITHOUT consuming trailing whitespace (unlike 'name', which is a 'lexeme' and so
-- eats the gap after the name). The nominal-sugar atoms ('braceConstruct'/'bracketEliminate', #809)
-- rely on this: the sugar is a type name IMMEDIATELY abutting '{' or '[', so the opening delimiter
-- must be visible with no intervening whitespace consumed. A raw name followed by a non-abutting
-- delimiter ('Name {...}' with a gap) therefore does NOT match a sugar atom and falls through to
-- ordinary application ('Name' applied to a list/set/map), which is the intended reading. Backtick
-- names are included (a backtick-escaped type name may prefix sugar, e.g. '`in`{x = unit}'); the
-- backtick form self-delimits, so no lexeme is needed around it either.
rawName :: TypedTermDefinition (Parser Name)
rawName = define "rawName" $
  doc "Parse a name without consuming trailing whitespace, for nominal-sugar delimiter adjacency (#809)" $
  P.map @@ ("s" ~> Core.name (var "s")) @@ (P.alt @@ bareDottedNameRaw @@ (asTerm backtickedNameRaw))
  where
    bareDottedNameRaw =
      P.bind @@ (P.sepBy1 @@ segment @@ (P.char @@ int32 46)) @@ ("segs" ~>    -- '.'
        "s" <~ Strings.join (string ".") (var "segs") $
        Logic.ifElse (PrintCore.isReservedWord @@ var "s")
          (P.fail @@ (Strings.concat2 (string "reserved word used bare: ") (var "s")))
          (P.pure @@ var "s"))
    segment = P.map @@ ("cs" ~> Strings.fromList (var "cs")) @@
      (P.some @@ (P.satisfy @@ (asTerm bareNameSegmentChar)))
    -- A backtick literal without the trailing 'lexeme' (cf. 'backtickedName').
    backtickedNameRaw =
      P.bind @@ (P.char @@ int32 96) @@ (constant $    -- '`'
        P.bind @@ (P.many @@ backtickChar) @@ ("cs" ~>
          P.bind @@ (P.char @@ int32 96) @@ (constant $
            P.pure @@ (Strings.fromList $ var "cs"))))
    backtickChar = P.alt
      @@ (P.try @@ (asTerm backtickEscapedChar))
      @@ (P.satisfy @@ ("c" ~> Logic.and
            (Logic.not (Equality.equal (var "c") (int32 96)))
            (Logic.not (Equality.equal (var "c") (int32 92)))))

-- | Parse a name in a binder head (syntax.md #2.4 case 3): here a dot is structural (it
-- terminates the binder head), so a bare binder name must be a single dot-free segment --
-- UNLIKE 'name' above, which reads dotted names greedily. A reserved word is rejected in bare
-- form here too, for the same reason as 'name'. Inside a quote, a binder name may be an unquote
-- ('λ$n.' / 'λ$(e).'), supplying the Name from the meta level (#847).
binderName :: TypedTermDefinition (Parser Name)
binderName = define "binderName" $
  doc "Parse a binder-head name: a single dot-free bare segment, a backtick-escaped name, or the bare wildcard '_' (#857)" $
  "plain" <~ P.map @@ ("s" ~> Core.name (var "s")) @@ (P.alt @@ bareSegment @@ (P.alt @@ backtickedName @@ wildcard)) $
  P.alt @@ (unquote @@ var "plain") @@ var "plain"
  where
    -- #857 R1: a bare '_' binder is the wildcard; it reads as the name '_', as `_` always did.
    wildcard = P.map @@ (constant $ string "_") @@ (termKeyword @@ string "_")
    bareSegment = lexeme @@ (
      P.bind @@ (P.map @@ ("cs" ~> Strings.fromList (var "cs")) @@
        (P.some @@ (P.satisfy @@ (asTerm bareNameSegmentChar)))) @@ ("s" ~>
        Logic.ifElse (PrintCore.isReservedWord @@ var "s")
          (P.fail @@ (Strings.concat2 (string "reserved word used bare: ") (var "s")))
          (P.pure @@ var "s")))

-- Codepoint helpers for digit runs (shared by integer/float/decimal literal parsing).
unsignedDigits :: TypedTermDefinition (Parser String)
unsignedDigits = define "unsignedDigits" $
  doc "Parse one or more decimal digits" $
  P.map @@ ("cs" ~> Strings.fromList (var "cs")) @@
    (P.some @@ (P.satisfy @@ ("c" ~> Logic.and (Ordering.gte (var "c") (int32 48)) (Ordering.lte (var "c") (int32 57)))))

-- | Parse a signed-or-unsigned run of decimal digits (an optional leading '-' per syntax.md #2.6:
-- "the character '-' occurs only inside numeric literals").
signedDigits :: TypedTermDefinition (Parser String)
signedDigits = define "signedDigits" $
  doc "Parse an optional leading '-' followed by one or more decimal digits" $
  P.bind @@ (P.optional @@ (P.char @@ int32 45)) @@ ("msign" ~>    -- '-'
    P.map @@ ("ds" ~> Optionals.match (var "msign")
        (var "ds")
        (constant $ Strings.concat2 (string "-") (var "ds"))) @@
      unsignedDigits)

-- | Parse the digit string of a JSON-grammar number (syntax.md #2.6): optional sign, integer
-- digits, optional fraction part, optional exponent part. The exponent part binds by maximal
-- munch -- there is no whitespace between the mantissa and 'e'/'E', so a single 'some' of
-- digit/'.'/exponent characters, assembled left-to-right without any intervening 'lexeme', gives
-- exactly that: '1.2e9' is one token, '1.2 e9' is '1.2' followed (after whitespace) by a separate
-- name 'e9'.
decimalDigits :: TypedTermDefinition (Parser String)
decimalDigits = define "decimalDigits" $
  doc "Parse the digit string of a JSON-grammar number: sign, integer, optional fraction, optional exponent" $
  P.bind @@ signedDigits @@ ("intPart" ~>
    P.bind @@ (P.optional @@ fracPart) @@ ("mfrac" ~>
      P.bind @@ (P.optional @@ expPart) @@ ("mexp" ~>
        P.pure @@ (Strings.concat $ list [
          var "intPart",
          Optionals.withDefault (string "") (var "mfrac"),
          Optionals.withDefault (string "") (var "mexp")]))))
  where
    fracPart = P.bind @@ (P.char @@ int32 46) @@ (constant $    -- '.'
      P.map @@ ("ds" ~> Strings.concat2 (string ".") (var "ds")) @@ unsignedDigits)
    expPart = P.bind @@ (P.satisfy @@ ("c" ~> Logic.or (Equality.equal (var "c") (int32 101)) (Equality.equal (var "c") (int32 69)))) @@ (constant $    -- 'e'/'E'
      P.bind @@ (P.optional @@ (P.satisfy @@ ("c" ~> Logic.or (Equality.equal (var "c") (int32 43)) (Equality.equal (var "c") (int32 45))))) @@ ("msign" ~>    -- '+'/'-'
        "signStr" <~ Optionals.match (var "msign") (string "") ("c" ~> Strings.fromList (list [var "c"])) $
        P.map @@ ("ds" ~> Strings.concat $ list [
          string "e",
          var "signStr",
          var "ds"]) @@ unsignedDigits))

-- | Parse the ':' width-suffix of an integer literal and build the corresponding IntegerValue by
-- parsing the preceding digit string with the matching parseIntN/parseUintN/parseBigint
-- primitive (syntax.md #2.6: "an unsuffixed numeric literal is always a decimal; integer and
-- float literals always carry a :width suffix" -- so the suffix determines which parse*
-- primitive validates and interprets the digits, not a separate numeric reader per width).
integerSuffix :: TypedTermDefinition (String -> Parser IntegerValue)
integerSuffix = define "integerSuffix" $
  doc "Parse the ':width' suffix of an integer literal and build its IntegerValue from the preceding digits" $
  "digits" ~>
  P.bind @@ (P.char @@ int32 58) @@ (constant $    -- ':'
    P.choice @@ list [
      suffixCase "bigint"  (\s -> Literals.parseBigint s)  Core.integerValueBigint,
      suffixCase "int8"    (\s -> Literals.parseInt8 s)    Core.integerValueInt8,
      suffixCase "int16"   (\s -> Literals.parseInt16 s)   Core.integerValueInt16,
      suffixCase "int32"   (\s -> Literals.parseInt32 s)   Core.integerValueInt32,
      suffixCase "int64"   (\s -> Literals.parseInt64 s)   Core.integerValueInt64,
      suffixCase "uint8"   (\s -> Literals.parseUint8 s)   Core.integerValueUint8,
      suffixCase "uint16"  (\s -> Literals.parseUint16 s)  Core.integerValueUint16,
      suffixCase "uint32"  (\s -> Literals.parseUint32 s)  Core.integerValueUint32,
      suffixCase "uint64"  (\s -> Literals.parseUint64 s)  Core.integerValueUint64])
  where
    suffixCase kw parse_ wrapIv =
      P.bind @@ (lexeme @@ (P.string_ @@ string kw)) @@ (constant $
        Optionals.match (parse_ (var "digits"))
          (P.fail @@ (Strings.concat $ list [string "invalid ", string kw, string " literal: ", var "digits"]))
          ("v" ~> P.pure @@ wrapIv (var "v")))

-- | Replace each unresolved name-literal marker (see 'nameLiteral') with the name taken verbatim.
-- Used by the standalone term parsers, which have no module scope to resolve against.
finalizeNameLiterals :: TypedTermDefinition (Term -> Term)
finalizeNameLiterals = define "finalizeNameLiterals" $
  doc "Replace each unresolved name-literal marker with the name taken verbatim, outside any module scope (#847)" $
  "t0" ~>
  "rewrite" <~ ("recurse" ~> "term" ~>
    match _Term (var "term")
      (Just $ var "recurse" @@ var "term") [
      _Term_wrap>>: "w" ~>
        Logic.ifElse (Equality.equal (Core.unName $ Core.wrappedTermTypeName $ var "w") (Core.unName $ asTerm nameLiteralMarker))
          (match _Term (Core.wrappedTermBody $ var "w")
            (Just $ var "recurse" @@ var "term") [
            _Term_variable>>: "v" ~> nameLiteralTerm @@ (Core.unName $ var "v")])
          (var "recurse" @@ var "term")]) $
  Rewriting.rewriteTerm @@ var "rewrite" @@ var "t0"

----------------------------------------------------------------------------------------------
-- Quotation (#847)
--
-- 'quote term t' denotes the Term encoding of the term t, and 'quote type T' the Type encoding
-- of the type T: exactly the explicit 'hydra.core.model.Term{...}' / 'Type{...}' construction
-- tree, so quotation is pure parse-time sugar with no AST node of its own. Inside a quote,
-- '$x' / '$(e)' unquotes a meta-level value; what it must supply (a Term, a Type, or a Name) is
-- decided by its position. Names inside a quote are taken verbatim (no scope resolution).
--
-- Mechanics: an unquote parses to a marker name '$<offset>:<source>' carrying its own source
-- text. The quoted body is parsed by the ordinary grammar (so the marker sits wherever a term
-- variable, type variable, or binder name can), then encoded, and 'expandUnquotes' replaces each
-- encoded marker with the meta term re-parsed from its source. Quotes may appear again inside an
-- unquote; the re-parse expands them. The quote keywords are confined to 'quoteTerm'.

-- | Reject a projection chain ('T/f1/f2') inside a term quote. The quote is encoded at parse time, before
-- the module pass that desugars chains (#949) runs, so a quoted chain would otherwise survive as a single
-- projection whose field name is the whole path.
checkNoQuotedChains :: TypedTermDefinition (Term -> Either String Term)
checkNoQuotedChains = define "checkNoQuotedChains" $
  doc "Reject a projection chain ('T/f1/f2') inside a term quote, which is encoded before chains are desugared (#847, #949)" $
  "t0" ~>
  "check" <~ ("recurse" ~> "term" ~>
    match _Term (var "term")
      (Just $ var "recurse" @@ var "term") [
      _Term_project>>: "p" ~>
        Logic.ifElse
          (Equality.equal (Lists.length (Strings.splitOn (string "/") (Core.unName $ Core.projectionFieldName $ var "p"))) (int32 1))
          (var "recurse" @@ var "term")
          (left (Strings.concat (list [
            string "a projection chain cannot be quoted (",
            Core.unName $ Core.projectionTypeName $ var "p",
            string "/",
            Core.unName $ Core.projectionFieldName $ var "p",
            string "), so write each step as its own projection"])))]) $
  Rewriting.rewriteTermM @@ var "check" @@ var "t0"

-- | Reject a projection chain ('T/f1/f2') that is not applied to an argument. Only an applied chain is
-- desugared into projections, so a bare one would survive as a single projection whose field name is the
-- whole path (#711).
checkNoUnappliedChains :: TypedTermDefinition (Term -> Either String Term)
checkNoUnappliedChains = define "checkNoUnappliedChains" $
  doc "Reject a projection chain ('T/f1/f2') that is not applied to an argument: only an applied chain desugars into projections (#711)" $
  "t0" ~>
  "check" <~ ("recurse" ~> "term" ~>
    match _Term (var "term")
      (Just $ var "recurse" @@ var "term") [
      _Term_project>>: "p" ~>
        Logic.ifElse
          (Equality.equal (Lists.length (Strings.splitOn (string "/") (Core.unName $ Core.projectionFieldName $ var "p"))) (int32 1))
          (var "recurse" @@ var "term")
          (left (Strings.concat (list [
            string "a projection chain must be applied to an argument (",
            Core.unName $ Core.projectionTypeName $ var "p",
            string "/",
            Core.unName $ Core.projectionFieldName $ var "p",
            string ")"])))]) $
  Rewriting.rewriteTermM @@ var "check" @@ var "t0"

-- | Reject an unquote outside any quote: a term variable or lambda parameter still holding an
-- unquote marker after parsing (inside a quote, 'expandUnquotes' has already replaced every marker).
checkNoStrayUnquotes :: TypedTermDefinition (Term -> Either String Term)
checkNoStrayUnquotes = define "checkNoStrayUnquotes" $
  doc "Reject an unquote ('$x' / '$(e)') appearing outside any quote (#847)" $
  "t0" ~>
  "isMarker" <~ ("n" ~> Equality.equal (Lists.head (Strings.toList $ Core.unName $ var "n")) (just $ int32 36)) $    -- '$'
  "stray" <~ ("n" ~> left (Strings.concat2 (string "unquote outside a quote: $")
    (Strings.join (string ":") (Lists.drop (int32 1) (Strings.splitOn (string ":") (Core.unName $ var "n")))))) $
  "check" <~ ("recurse" ~> "term" ~>
    match _Term (var "term")
      (Just $ var "recurse" @@ var "term") [
      _Term_variable>>: "v" ~>
        Logic.ifElse (var "isMarker" @@ var "v") (var "stray" @@ var "v") (var "recurse" @@ var "term"),
      _Term_lambda>>: "l" ~>
        Logic.ifElse (var "isMarker" @@ (Core.lambdaParameter $ var "l"))
          (var "stray" @@ (Core.lambdaParameter $ var "l"))
          (var "recurse" @@ var "term")]) $
  Rewriting.rewriteTermM @@ var "check" @@ var "t0"

-- | Replace each encoded unquote marker in the encoding of a quoted term or type with the meta term
-- it stands for. A marker in term or type position is an encoded variable ('Term{variable = ...}' /
-- 'Type{variable = ...}'), and is replaced as a whole; any other marker is an encoded Name in a
-- name position (e.g. a binder), and is replaced by itself.
expandUnquotes :: TypedTermDefinition (Term -> Either String Term)
expandUnquotes = define "expandUnquotes" $
  doc "Replace each encoded unquote marker in a quoted term's encoding with the meta term it stands for (#847)" $
  "t0" ~>
  "rewrite" <~ ("recurse" ~> "term" ~>
    match _Term (var "term")
      (Just $ var "recurse" @@ var "term") [
      _Term_inject>>: "inj" ~>
        "tname" <~ Core.injectionTypeName (var "inj") $
        "fld" <~ Core.injectionField (var "inj") $
        Logic.ifElse (Logic.and
            (Logic.or (Equality.equal (var "tname") (Core.nameLift _Term))
                      (Equality.equal (var "tname") (Core.nameLift _Type)))
            (Equality.equal (Core.fieldName $ var "fld") (Core.nameLift _Term_variable)))
          (Optionals.match (unquoteMarkerOf @@ (Core.fieldTerm $ var "fld"))
            (var "recurse" @@ var "term")
            ("m" ~> reparseUnquote @@ var "m"))
          (var "recurse" @@ var "term"),
      _Term_wrap>>: "w" ~>
        Optionals.match (unquoteMarkerOf @@ var "term")
          (var "recurse" @@ var "term")
          ("m" ~> reparseUnquote @@ var "m")]) $
  Rewriting.rewriteTermM @@ var "rewrite" @@ var "t0"

-- | Parse a quote: 'quote' 'term' X (the Term encoding of the term X) or 'quote' 'type' X (the Type
-- encoding of the type X). Like the argument of 'left'/'given' (#857), X is a postfix-level term or type
-- ('quote term x', 'quote term Person{name = $n}', 'quote term λt. f t', 'quote type T'), or a
-- parenthesized one ('quote term (f x)', 'quote type (list $t)'). The quoted body is stripped of source spans (and a term
-- body of '#' comments) before encoding, so that neither leaks into the encoded data. This is the only
-- place the quote keywords appear.
quoteTerm :: TypedTermDefinition (Parser Term)
quoteTerm = define "quoteTerm" $
  doc "Parse a quote: 'quote term X' (a Term encoding) or 'quote type X' (a Type encoding), X at postfix level or parenthesized (#847)" $
  P.bind @@ (P.try @@ (termKeyword @@ string "quote")) @@ (constant $
    P.choice @@ list [
      P.bind @@ (P.try @@ (termKeyword @@ string "type")) @@ (constant $
        P.bind @@ (P.lazy @@ (constant $ asTerm postfixType)) @@ ("typ" ~>
          finish @@ (encoderFor _Type @@ (Positions.stripTypeSpans @@ var "typ")))),
      P.bind @@ (P.try @@ (termKeyword @@ string "term")) @@ (constant $
        P.bind @@ keywordTermArg @@ ("t" ~>
          Eithers.either
            ("e" ~> P.fail @@ var "e")
            ("b" ~> finish @@ (encoderFor _Term @@ var "b"))
            (checkNoQuotedChains @@ (finalizeNameLiterals @@ (Positions.stripComments @@ (Positions.stripSpans @@ var "t")))))),
      P.fail @@ string "expected 'term' or 'type' after 'quote'"])
  where
    finish = "encoded" ~> Eithers.either
      ("e" ~> P.fail @@ var "e")
      ("t" ~> P.pure @@ var "t")
      (expandUnquotes @@ var "encoded")

-- | Re-parse the meta term an unquote marker ('$<offset>:<source>', see 'unquote') stands for, at its
-- original offset so that its source spans are correct.
reparseUnquote :: TypedTermDefinition (String -> Either String Term)
reparseUnquote = define "reparseUnquote" $
  doc "Re-parse the meta term an unquote marker stands for, at its original source offset (#847)" $
  "marker" ~>
  "parts" <~ Strings.splitOn (string ":") (Strings.fromList (Lists.drop (int32 1) (Strings.toList $ var "marker"))) $
  "src" <~ Strings.join (string ":") (Lists.drop (int32 1) (var "parts")) $
  Optionals.match (Optionals.bind (Lists.head $ var "parts") ("o" ~> Literals.parseInt32 (var "o")))
    (left (Strings.concat2 (string "malformed unquote marker: ") (var "marker")))
    ("offset" ~>
      match _ParseResult (unwrap _Parser @@ asTerm term @@
          Parsing.parseInput (var "offset") (var "offset") (Strings.toList $ var "src")) Nothing [
        _ParseResult_success>>: "s" ~>
          Logic.ifElse (Lists.isEmpty (Parsing.parseInputCodepoints $ Parsing.parseSuccessRemainder $ var "s"))
            (right (Parsing.parseSuccessValue $ var "s"))
            (left (Strings.concat2 (string "trailing input in unquote: ") (var "src"))),
        _ParseResult_failure>>: "e" ~>
          left (Strings.concat (list [string "unquote: ", Parsing.parseErrorMessage $ var "e", string ": ", var "src"]))])

-- | Parse an unquote: '$' followed by a parenthesized term or by a name read with the given parser.
-- Yields the marker name '$<offset>:<source>', where offset is the position just after the '$' and
-- source is the text of the meta term (excluding trailing whitespace and comments); see
-- 'expandUnquotes'. Unquotes are only meaningful inside a quote.
unquote :: TypedTermDefinition (Parser Name -> Parser Name)
unquote = define "unquote" $
  doc "Parse an unquote '$x' / '$(e)', yielding a marker name carrying the meta term's offset and source text (#847)" $
  "nameP" ~>
  P.bind @@ (P.char @@ int32 36) @@ (constant $    -- '$'
    Parsing.parser ("input" ~>
      "start" <~ Parsing.parseInputOffset (var "input") $
      match _ParseResult (unwrap _Parser @@ (P.alt @@ parenTerm @@ (P.map @@ (constant unit) @@ var "nameP")) @@ var "input") Nothing [
        _ParseResult_success>>: "s" ~>
          "rest" <~ Parsing.parseSuccessRemainder (var "s") $
          "end" <~ Ordering.max (var "start") (Parsing.parseInputTokenEnd $ var "rest") $
          "src" <~ Strings.fromList (Lists.take (Math.sub (var "end") (var "start")) (Parsing.parseInputCodepoints $ var "input")) $
          Parsing.parseResultSuccess (Parsing.parseSuccess
            (Core.name (Strings.concat (list [string "$", Literals.printInt32 (var "start"), string ":", var "src"])))
            (var "rest")),
        _ParseResult_failure>>: "e" ~> Parsing.parseResultFailure (var "e")]))
  where
    parenTerm =
      P.bind @@ (termKeyword @@ string "(") @@ (constant $
        P.bind @@ (P.lazy @@ (constant $ asTerm term)) @@ (constant $
          P.bind @@ (termKeyword @@ string ")") @@ (constant $
            P.pure @@ unit)))

-- | If the given term is an encoded Name ('Name{"..."}') holding an unquote marker, return the marker.
unquoteMarkerOf :: TypedTermDefinition (Term -> Maybe String)
unquoteMarkerOf = define "unquoteMarkerOf" $
  doc "Return the unquote marker held by an encoded Name, if any (#847)" $
  "t" ~>
  match _Term (var "t")
    (Just nothing) [
    _Term_wrap>>: "w" ~>
      Logic.ifElse (Equality.equal (Core.wrappedTermTypeName $ var "w") (Core.nameLift _Name))
        (match _Term (Core.wrappedTermBody $ var "w")
          (Just nothing) [
          _Term_literal>>: "lit" ~>
            match _Literal (var "lit")
              (Just nothing) [
              _Literal_string>>: "s" ~>
                Logic.ifElse (Equality.equal (Lists.head (Strings.toList $ var "s")) (just $ int32 36))    -- '$'
                  (just $ var "s")
                  nothing]])
        nothing]

-- | Parse the ':' width-suffix of a float literal and build its FloatValue. Mirrors
-- 'integerSuffix' but for the two float widths; the digit string here may also be the bare
-- sentinel spellings 'NaN'/'Infinity'/'-Infinity' (syntax.md #2.6), which the digit-reading call
-- site is responsible for recognizing before calling this.
floatSuffix :: TypedTermDefinition (String -> Parser FloatValue)
floatSuffix = define "floatSuffix" $
  doc "Parse the ':width' suffix of a float literal and build its FloatValue from the preceding digits/sentinel" $
  "digits" ~>
  P.bind @@ (P.char @@ int32 58) @@ (constant $    -- ':'
    P.choice @@ list [
      suffixCase "float32" (\s -> Literals.parseFloat32 s) Core.floatValueFloat32,
      suffixCase "float64" (\s -> Literals.parseFloat64 s) Core.floatValueFloat64])
  where
    suffixCase kw parse_ wrapFv =
      P.bind @@ (lexeme @@ (P.string_ @@ string kw)) @@ (constant $
        Optionals.match (parse_ (var "digits"))
          (P.fail @@ (Strings.concat $ list [string "invalid ", string kw, string " literal: ", var "digits"]))
          ("v" ~> P.pure @@ wrapFv (var "v")))

-- | Parse a numeric literal: an integer, a float, or (with no ':width' suffix) a decimal, per
-- syntax.md #2.6's unambiguous-by-suffix rule. The non-finite float sentinels ('NaN',
-- 'Infinity', '-Infinity') are read as bare tokens ahead of the general digit reader, since they
-- are not digit strings. Negative-zero ('-0.0') falls out of the ordinary digit/decimal path (no
-- special case needed): 'signedDigits' accepts a leading '-', and 'parseFloat64'/'parseDecimal'
-- preserve the sign exactly as JSON numeric parsing does.
numericLit :: TypedTermDefinition (Parser Literal)
numericLit = define "numericLit" $
  doc "Parse a numeric literal: integer, float, or (unsuffixed) decimal" $
  P.alt
    @@ (P.try @@ (P.bind @@ sentinelOrDigits @@ ("digits" ~>
          P.alt
            @@ (P.try @@ (P.map @@ ("iv" ~> Core.literalInteger (var "iv")) @@ (integerSuffix @@ var "digits")))
            @@ (P.map @@ ("fv" ~> Core.literalFloat (var "fv")) @@ (floatSuffix @@ var "digits")))))
    @@ decimalOnly
  where
    sentinelOrDigits = P.choice @@ list [
      lexeme @@ (P.string_ @@ string "-Infinity"),
      lexeme @@ (P.string_ @@ string "Infinity"),
      lexeme @@ (P.string_ @@ string "NaN"),
      asTerm decimalDigits]
    decimalOnly = lexeme @@ (
      P.bind @@ decimalDigits @@ ("ds" ~>
        Optionals.match (Literals.parseDecimal (var "ds"))
          (P.fail @@ (Strings.concat2 (string "invalid decimal literal: ") (var "ds")))
          ("v" ~> P.pure @@ Core.literalDecimal (var "v"))))

-- | Parse a string literal (JSON string syntax per syntax.md #2.5).
stringLit :: TypedTermDefinition (Parser String)
stringLit = define "stringLit" $
  doc "Parse a JSON-syntax string literal" $
  lexeme @@ (
    P.bind @@ (P.char @@ int32 34) @@ (constant $    -- '"'
      P.bind @@ (P.many @@ strChar) @@ ("cs" ~>
        P.bind @@ (P.char @@ int32 34) @@ (constant $
          P.pure @@ (Strings.fromList $ var "cs")))))
  where
    strChar = P.alt
      @@ (P.try @@ (asTerm escapedChar))
      @@ (P.satisfy @@ ("c" ~> Logic.and
            (Logic.not (Equality.equal (var "c") (int32 34)))    -- not '"'
            (Logic.not (Equality.equal (var "c") (int32 92)))))  -- not '\\'

-- | Parse a literal (syntax.md #2.6): boolean, numeric (integer/float/decimal), string, or
-- binary. Binary is a string literal with the ':binary' suffix; it is tried only after the
-- plain-string case fails to find that suffix, so an ordinary string literal is not mistaken for
-- one.
literalLit :: TypedTermDefinition (Parser Literal)
literalLit = define "literalLit" $
  doc "Parse a literal: boolean, numeric, string, or binary" $
  P.choice @@ list [
    P.bind @@ (termKeyword @@ string "true")  @@ (constant $ P.pure @@ Core.literalBoolean true),
    P.bind @@ (termKeyword @@ string "false") @@ (constant $ P.pure @@ Core.literalBoolean false),
    asTerm numericLit,
    P.bind @@ stringLit @@ ("s" ~>
      P.alt
        @@ (P.bind @@ (P.char @@ int32 58) @@ (constant $    -- ':'
             P.bind @@ (lexeme @@ (P.string_ @@ string "binary")) @@ (constant $
               P.pure @@ Core.literalBinary (Literals.base64ToBinary $ var "s"))))
        @@ (P.pure @@ Core.literalString (var "s")))]

-- | Parse a literal type keyword (syntax.md #3's literalType production): a base literal-type
-- keyword, or one of the integer/float width keywords.
literalTypeLit :: TypedTermDefinition (Parser LiteralType)
literalTypeLit = define "literalTypeLit" $
  doc "Parse a literal-type keyword: binary, boolean, decimal, string, an integer width, or a float width" $
  P.choice @@ list [
    kw "binary"  Core.literalTypeBinary,
    kw "boolean" Core.literalTypeBoolean,
    kw "decimal" Core.literalTypeDecimal,
    kw "string"  Core.literalTypeString,
    kw "bigint"  (Core.literalTypeInteger Core.integerTypeBigint),
    kw "int8"    (Core.literalTypeInteger Core.integerTypeInt8),
    kw "int16"   (Core.literalTypeInteger Core.integerTypeInt16),
    kw "int32"   (Core.literalTypeInteger Core.integerTypeInt32),
    kw "int64"   (Core.literalTypeInteger Core.integerTypeInt64),
    kw "uint8"   (Core.literalTypeInteger Core.integerTypeUint8),
    kw "uint16"  (Core.literalTypeInteger Core.integerTypeUint16),
    kw "uint32"  (Core.literalTypeInteger Core.integerTypeUint32),
    kw "uint64"  (Core.literalTypeInteger Core.integerTypeUint64),
    kw "float32" (Core.literalTypeFloat Core.floatTypeFloat32),
    kw "float64" (Core.literalTypeFloat Core.floatTypeFloat64)]
  where
    kw s v = P.bind @@ (typeKeyword @@ string s) @@ (constant $ P.pure @@ v)

-- | Parse a name in a FIELD position (#857 R1): a field label in a record/injection/case block, the
-- field of a projection, or a type field. The position is fixed by its head ('{', '[', ',', or a
-- keyword argument), so no adjacency hazard exists and reserved words are read bare here, unlike
-- 'name'. The bare form is a dotted run of name segments, as in 'name'; the backtick form stays valid.
fieldName :: TypedTerm (Parser Name)
fieldName = P.map @@ ("s" ~> Core.name (var "s")) @@ (P.alt @@ bareDottedName @@ asTerm backtickedName)
  where
    bareDottedName = lexeme @@ (
      P.map @@ ("segs" ~> Strings.join (string ".") (var "segs")) @@
        (P.sepBy1 @@ segment @@ (P.char @@ int32 46)))    -- '.'
    segment = P.map @@ ("cs" ~> Strings.fromList (var "cs")) @@
      (P.some @@ (P.satisfy @@ (asTerm bareNameSegmentChar)))

-- | Parse a field name with no trailing whitespace, for the abutting projection path 'Name/field' (#857 R13).
rawFieldName :: TypedTerm (Parser Name)
rawFieldName = P.map @@ ("s" ~> Core.name (var "s")) @@
  (P.map @@ ("segs" ~> Strings.join (string ".") (var "segs")) @@ (P.sepBy1 @@ segment @@ (P.char @@ int32 46)))
  where
    segment = P.map @@ ("cs" ~> Strings.fromList (var "cs")) @@
      (P.some @@ (P.satisfy @@ (asTerm bareNameSegmentChar)))

-- | Parse a special symbol or its ASCII alternative, as a lexeme (#857 R9: every non-ASCII token has an
-- ASCII spelling, accepted forever). The ASCII strings (backslash, '/' backslash, '->', '=>') cannot begin any other
-- token in the positions where these symbols are parsed.
symbolOrAscii :: Int -> String -> TypedTerm (Parser String)
symbolOrAscii code ascii = lexeme @@ (P.alt
  @@ (P.map @@ (constant $ string ascii) @@ (P.char @@ int32 code))
  @@ (P.string_ @@ string ascii))

-- | Succeed, consuming nothing, iff no whitespace or comment separates the next input from the end of the
-- last token (#857 R9/D2: the ASCII type application 'f.<T>' must abut the term it applies to).
abutting :: TypedTerm (Parser ())
abutting = Parsing.parser ("input" ~>
  Logic.ifElse
    (Equality.equal (Parsing.parseInputOffset $ var "input") (Parsing.parseInputTokenEnd $ var "input"))
    (Parsing.parseResultSuccess (Parsing.parseSuccess unit (var "input")))
    (Parsing.parseResultFailure (Parsing.parseError (string "expected no space before '.<'") (var "input"))))

-- | Parse the universal quantifier: '∀', or its ASCII spelling 'forall' (#857 R9). Both spellings are accepted
-- wherever a quantifier may appear. Position decides the meaning: at the head of a term or primitive signature it
-- opens the scheme header; inside a type, including a type definition's body, it is Type.forall.
forallKeyword :: TypedTerm (Parser String)
forallKeyword = P.alt
  @@ (lexeme @@ (P.map @@ (constant $ string "∀") @@ (P.char @@ int32 8704)))
  @@ (termKeyword @@ string "forall")

-- | Parse zero or more occurrences separated by a separator, allowing one trailing separator (#857 R10).
sepEndBy :: TypedTermDefinition (Parser a -> Parser s -> Parser [a])
sepEndBy = define "sepEndBy" $
  doc "Parse zero or more occurrences separated by a separator, with an optional trailing separator (#857)" $
  "p" ~> "sep" ~> P.alt @@ (sepEndBy1 @@ var "p" @@ var "sep") @@ (P.pure @@ list ([] :: [TypedTerm a]))

-- | Parse one or more occurrences separated by a separator, allowing one trailing separator (#857 R10). After a
-- separator, an element that fails without consuming input ends the list, so a closing bracket may follow a comma.
sepEndBy1 :: TypedTermDefinition (Parser a -> Parser s -> Parser [a])
sepEndBy1 = define "sepEndBy1" $
  doc "Parse one or more occurrences separated by a separator, with an optional trailing separator (#857)" $
  "p" ~> "sep" ~> P.bind @@ var "p" @@ ("x" ~>
    P.map @@ ("xs" ~> Lists.cons (var "x") (var "xs")) @@
      (P.alt
        @@ (P.bind @@ var "sep" @@ (constant $
              P.alt
                @@ (P.lazy @@ (constant $ sepEndBy1 @@ var "p" @@ var "sep"))
                @@ (P.pure @@ list ([] :: [TypedTerm a]))))
        @@ (P.pure @@ list ([] :: [TypedTerm a]))))

-- | Parse the parenthesized static argument of an old-style keyword head: '(' name ')'.
parenNameTail :: TypedTerm (Parser Name)
parenNameTail =
  P.bind @@ (termKeyword @@ string "(") @@ (constant $
    P.bind @@ (asTerm name) @@ ("n" ~>
      P.bind @@ (termKeyword @@ string ")") @@ (constant $
        P.pure @@ var "n")))

-- | Parse a parenthesized term '(' term ')', the old-style argument of 'left'/'right'/'given'.
parenTermTail :: TypedTerm (Parser Term)
parenTermTail =
  P.bind @@ (termKeyword @@ string "(") @@ (constant $
    P.bind @@ (P.lazy @@ (constant $ asTerm term)) @@ ("t" ~>
      P.bind @@ (termKeyword @@ string ")") @@ (constant $
        P.pure @@ var "t")))

-- | Parse the argument of a juxtaposition keyword such as 'left'/'given' (#857): the old parenthesized
-- form '(' term ')' (tried first, so a following '@'/'⟨⟩' suffix still applies to the whole construct),
-- else a postfix-level term.
keywordTermArg :: TypedTerm (Parser Term)
keywordTermArg = P.alt @@ (P.try @@ parenTermTail) @@ (P.lazy @@ (constant $ asTerm postfixTerm))

-- | Parse a '{' name '}' term-fields block of exactly one field, for 'inject'/'unwrap'/'wrap'.
oneFieldBlock :: TypedTerm (Parser Field)
oneFieldBlock =
  P.bind @@ (termKeyword @@ string "{") @@ (constant $
    P.bind @@ fieldName @@ ("fname" ~>
      P.bind @@ (termKeyword @@ string "=") @@ (constant $
        P.bind @@ (P.lazy @@ (constant $ asTerm term)) @@ ("t" ~>
          P.bind @@ (termKeyword @@ string "}") @@ (constant $
            P.pure @@ Core.field (var "fname") (var "t"))))))

-- | Parse a termField ('name' '=' term) inside a termFields block.
termField :: TypedTermDefinition (Parser Field)
termField = define "termField" $
  doc "Parse a single term field: name '=' term, where the name may be a reserved word (#857)" $
  P.bind @@ fieldName @@ ("fname" ~>
    P.bind @@ (termKeyword @@ string "=") @@ (constant $
      P.map @@ ("t" ~> Core.field (var "fname") (var "t")) @@ (P.lazy @@ (constant $ asTerm term))))

-- | Parse a termFields block: '{' [termField (',' termField)*] '}'.
termFields :: TypedTermDefinition (Parser [Field])
termFields = define "termFields" $
  doc "Parse a brace-delimited, comma-separated list of term fields (possibly empty)" $
  P.bind @@ (termKeyword @@ string "{") @@ (constant $
    P.bind @@ (sepEndBy @@ (asTerm termField) @@ (termKeyword @@ string ",")) @@ ("flds" ~>
      P.bind @@ (termKeyword @@ string "}") @@ (constant $
        P.pure @@ var "flds")))

-- | Parse a construct head shared by cases/inject/record/unwrap: a keyword, then its static type name,
-- either parenthesized (the old form) or by juxtaposition (#857: 'cases Color {…}', 'unwrap Length').
parenName :: TypedTerm String -> TypedTerm (Parser Name)
parenName kw =
  P.bind @@ (termKeyword @@ kw) @@ (constant $
    P.alt @@ parenNameTail @@ asTerm name)

-- | Parse a caseTerm: 'case' '(' name ')' termFields, with a trailing '_' field (if present)
-- extracted as the default handler (syntax.md #3: "the default handler, if present, appears
-- LAST as the wildcard field '_'").
caseTerm :: TypedTermDefinition (Parser Term)
caseTerm = define "caseTerm" $
  doc "Parse a case term: 'cases' ('(' name ')' | name) '{' branches '}', splitting off a trailing '_' default field" $
  P.bind @@ (parenName (string "cases")) @@ ("tname" ~>
    P.map @@ ("flds" ~>
      "isDefault" <~ ("f" ~> Equality.equal (Core.unName (Core.fieldName (var "f"))) (string "_")) $
      "defFields" <~ Lists.filter (var "isDefault") (var "flds") $
      "caseFields" <~ Lists.filter ("f" ~> Logic.not (var "isDefault" @@ var "f")) (var "flds") $
      "mdef" <~ Optionals.match (Lists.head (var "defFields")) nothing ("f" ~> just (Core.fieldTerm (var "f"))) $
      "alts" <~ Lists.map ("f" ~> Core.caseAlternative (Core.fieldName (var "f")) (Core.fieldTerm (var "f"))) (var "caseFields") $
      Core.termCases (Core.caseStatement (var "tname") (var "mdef") (var "alts"))) @@
    (P.bind @@ (termKeyword @@ string "{") @@ (constant $
      P.bind @@ (sepEndBy @@ (asTerm caseTermField) @@ (termKeyword @@ string ",")) @@ ("flds" ~>
        P.bind @@ (termKeyword @@ string "}") @@ (constant $
          P.pure @@ var "flds")))))

-- | Parse one field of a raw 'cases' block (#822): the wildcard default '_ = term', or an ordinary
-- 'name [binder] = term' branch, same grammar as the applied 'case' sugar's own fields (#857
-- unified the two -- a raw 'cases(T){...}' field and an applied 'case T x {...}' branch are now
-- the identical production, so this delegates to 'caseSugarField' rather than re-implementing its
-- own comment-capturing/binder-desugaring logic). A '#' comment immediately after the field's '='
-- attaches to the handler body as a 'comment' annotation (#842), handled by 'caseSugarField'.
caseTermField :: TypedTermDefinition (Parser Field)
caseTermField = define "caseTermField" $
  doc "Parse a raw cases field: '_' '=' term (default handler), or 'name [binder] = term' as in applied case (#822, #857)" $
  asTerm caseSugarField

-- | Parse one branch of the applied 'case' sugar (#809 Wave 2): 'name [binder] = body', or the
-- default '_ = body'. A branch with a binder desugars its handler to 'λbinder. body' (binding the
-- variant's payload); a branch without a binder keeps 'body' as-is (a handler is any term in the
-- underlying 'cases' form, so a nullary/unit variant maps to a plain value with no spurious lambda).
-- Yields the field 'name = handler'; the caller splits off a '_' field as the default.
-- A '#' comment immediately after either branch's '=' attaches to the handler body as a
-- 'comment' annotation (#842) -- for the variant branch, attached BEFORE the optional
-- binder-desugaring lambda wrap, so the comment ends up on the innermost (payload) body, not
-- on the synthesized 'λbinder. body' wrapper.
caseSugarField :: TypedTermDefinition (Parser Field)
caseSugarField = define "caseSugarField" $
  doc "Parse an applied-case branch: 'name [binder] = body' (binder ⇒ λ-handler), or '_ = body' (#809)" $
  P.choice @@ list [
    -- default branch: '_ = body'. '_' is a reserved word and not a bare-name segment char, so it is
    -- matched as a literal token here (the ordinary 'name' parser rejects it). The field is named
    -- '_' so caseSugarTerm's isDefault filter routes it to the caseStatement default handler. A
    -- default takes no payload binder.
    P.bind @@ (termKeyword @@ string "_") @@ (constant $
      P.bind @@ (termKeyword @@ string "=") @@ (constant $
        P.map @@ ("body" ~> Core.field (Core.name $ string "_") (var "body")) @@
          (P.lazy @@ (constant $ asTerm term)))),
    -- variant branch: 'name [binder] = body'; the variant name may be a reserved word (#857)
    P.bind @@ fieldName @@ ("vname" ~>
      P.bind @@ (P.optional @@ (asTerm binderName)) @@ ("mbinder" ~>
        P.bind @@ (termKeyword @@ string "=") @@ (constant $
          P.map @@ ("body" ~>
            "handler" <~ Optionals.match (var "mbinder")
              (var "body")
              ("b" ~> Core.termLambda (Core.lambda (var "b") nothing (var "body"))) $
            Core.field (var "vname") (var "handler")) @@
            (P.lazy @@ (constant $ asTerm term))))) ]

-- | Parse the applied 'case' sugar (#809 Wave 2): 'case' name scrutinee '{' caseSugarField (','
-- caseSugarField)* '}'. Desugars to the UNAPPLIED matcher applied to the scrutinee:
-- 'application(cases(TypeName){ branch handlers }) scrutinee'. No new AST node -- this is pure
-- parser sugar producing an ordinary Application of a Term.cases, which the printer writes back in this
-- form (#857 R3). The scrutinee is parsed at postfix level, so a
-- compound scrutinee must be parenthesized: 'case T (f y) {...}'. A trailing '_' field becomes the
-- caseStatement default handler, mirroring 'caseTerm'. 'case' is a reserved word (#810 renamed the
-- raw case-statement keyword to 'cases'); this atom is tried after 'caseTerm' and under 'P.try' so
-- a variable merely beginning with 'case' (e.g. 'caseload') rewinds cleanly.
caseSugarTerm :: TypedTermDefinition (Parser Term)
caseSugarTerm = define "caseSugarTerm" $
  doc "Parse applied case sugar: 'case' TypeName scrutinee '{' branches '}', desugaring to an applied cases (#809)" $
  P.bind @@ (termKeyword @@ string "case") @@ (constant $
    P.bind @@ (asTerm name) @@ ("tname" ~>
      P.bind @@ (asTerm postfixTerm) @@ ("scrutinee" ~>
        P.bind @@ (termKeyword @@ string "{") @@ (constant $
          P.bind @@ (sepEndBy @@ (asTerm caseSugarField) @@ (termKeyword @@ string ",")) @@ ("flds" ~>
            P.bind @@ (termKeyword @@ string "}") @@ (constant $
              "isDefault" <~ ("f" ~> Equality.equal (Core.unName (Core.fieldName (var "f"))) (string "_")) $
              "defFields" <~ Lists.filter (var "isDefault") (var "flds") $
              "caseFields" <~ Lists.filter ("f" ~> Logic.not (var "isDefault" @@ var "f")) (var "flds") $
              "mdef" <~ Optionals.match (Lists.head (var "defFields")) nothing ("f" ~> just (Core.fieldTerm (var "f"))) $
              "alts" <~ Lists.map ("f" ~> Core.caseAlternative (Core.fieldName (var "f")) (Core.fieldTerm (var "f"))) (var "caseFields") $
              "matcher" <~ Core.termCases (Core.caseStatement (var "tname") (var "mdef") (var "alts")) $
              P.pure @@ Core.termApplication (Core.application (var "matcher") (var "scrutinee"))))))))

-- | Parse a single 'do' clause: 'name ':=' term' (a monadic bind) or a bare 'term' (a
-- sequence/result clause). Returned as a (Name, Term) pair where a bare clause uses the wildcard
-- binder '_' -- this lets 'doTerm' fold every clause uniformly as 'bind e (λn. rest)'. The binding
-- form is tried first under 'P.try' because both forms start with a term that may begin with a
-- 'name'; without the ':=' the attempt rewinds and the clause reparses as a bare term.
doClause :: TypedTermDefinition (Parser (Name, Term))
doClause = define "doClause" $
  doc "Parse a 'do' clause: 'name := term' (bind) or a bare term (sequence); bare uses binder '_'" $
  P.alt
    @@ (P.try @@ (P.bind @@ (asTerm name) @@ ("n" ~>
          P.bind @@ (termKeyword @@ string ":=") @@ (constant $
            P.map @@ ("e" ~> pair (var "n") (var "e")) @@ (P.lazy @@ (constant $ asTerm term))))))
    @@ (P.map @@ ("e" ~> pair (Core.name (string "_")) (var "e")) @@ (P.lazy @@ (constant $ asTerm term)))

-- | Parse a 'doTerm' (#811 monadic sugar): 'do' <monadTag> '{' doClause (',' doClause)* '}'.
-- The monad tag (either/list/optional/effect) selects a concrete 'bind' primitive -- the parser is
-- type-blind, so the surface names the monad. Desugars PURELY SYNTACTICALLY: the LAST clause's term
-- is the result R; each earlier clause '(n, e)' wraps the rest K as '<tag>s.bind e (λn. K)' (a bare
-- non-final clause uses the wildcard binder '_'). 'do' is a reserved word (§2.7); the whole form is
-- brace-delimited, so it is an ordinary 'atomicTerm' alternative with no precedence interaction. The
-- clause list is comma-separated (newlines are insignificant, like 'let' bindings); no 'pure' is
-- injected -- the author writes the final result term explicitly.
-- Example: 'do either { x := e1, y := e2, r }'
--   =>  eithers.bind e1 (λx. eithers.bind e2 (λy. r))
doTerm :: TypedTermDefinition (Parser Term)
doTerm = define "doTerm" $
  doc "Parse a monadic do-block: 'do' tag '{' clause (',' clause)* '}', desugaring to <tag>s.bind chains" $
  P.bind @@ (termKeyword @@ string "do") @@ (constant $
    P.bind @@ monadTag @@ ("bindName" ~>
      P.bind @@ (termKeyword @@ string "{") @@ (constant $
        P.bind @@ (sepEndBy1 @@ (asTerm doClause) @@ (termKeyword @@ string ",")) @@ ("clauses" ~>
          P.bind @@ (termKeyword @@ string "}") @@ (constant $
            P.pure @@ (
              -- Fold right over ALL clauses with an optional<Term> accumulator, avoiding
              -- 'Lists.last'/'init' (both optional-returning). 'nothing' means "no later clause yet",
              -- so the rightmost clause becomes the result R (its binder dropped); every earlier
              -- clause '(n, e)' over accumulated rest 'k' becomes 'bind e (λn. k)'. 'P.sepBy1'
              -- guarantees >=1 clause, so the final accumulator is always 'just' -- the withDefault
              -- fallback (unit) is unreachable.
              "bindRef" <~ Core.termVariable (Core.name (var "bindName")) $
              "step" <~ ("clause" ~> "acc" ~>
                Optionals.match (var "acc")
                  (just (Pairs.second (var "clause")))
                  ("k" ~> just (Core.termApplication (Core.application
                    (Core.termApplication (Core.application (var "bindRef") (Pairs.second (var "clause"))))
                    (Core.termLambda (Core.lambda (Pairs.first (var "clause")) nothing (var "k"))))))) $
              Optionals.withDefault Core.termUnit
                (Lists.foldr (var "step") nothing (var "clauses"))))))))
  where
    -- The monad tag maps to its 'bind' primitive's fully-qualified name. Tags are existing reserved
    -- words (either/list/optional/effect); the primitive is 'hydra.core.lib.<tag>s.bind'.
    monadTag = P.choice @@ list [
      tag "either" "hydra.core.lib.eithers.bind",
      tag "list" "hydra.core.lib.lists.bind",
      tag "optional" "hydra.core.lib.optionals.bind",
      tag "effect" "hydra.core.lib.effects.bind"]
    tag kw prim = P.bind @@ (termKeyword @@ string kw) @@ (constant $ P.pure @@ string prim)

-- | Parse an eitherTerm: 'left' '(' term ')' | 'right' '(' term ')'.
eitherTerm :: TypedTermDefinition (Parser Term)
eitherTerm = define "eitherTerm" $
  doc "Parse an either term: 'left' or 'right' followed by '(' term ')' or a postfix-level term (#857)" $
  P.choice @@ list [
    P.map @@ ("t" ~> Core.termEither (asTerm (left (var "t")))) @@ side (string "left"),
    P.map @@ ("t" ~> Core.termEither (asTerm (right (var "t")))) @@ side (string "right")]
  where
    side :: TypedTerm String -> TypedTerm (Parser Term)
    side kw = P.bind @@ (termKeyword @@ kw) @@ (constant keywordTermArg)

-- | Parse an injectTerm: 'inject' '(' name ')' termFields with exactly one field.
injectTerm :: TypedTermDefinition (Parser Term)
injectTerm = define "injectTerm" $
  doc "Parse an inject term: 'inject' ('(' name ')' | name) '{' name '=' term '}'" $
  P.bind @@ (parenName (string "inject")) @@ ("tname" ~>
    P.map @@ ("f" ~> Core.termInject (Core.injection (var "tname") (var "f"))) @@ oneFieldBlock)

-- | Parse a lamBinder: binderName [':' type], one element of a lambda's comma-separated binder
-- list (#711). The domain type (if present) is parsed at the SAME precedence level 'type_'
-- always uses, so a comma inside a domain type's own angle brackets ('λx:map<k, v>, y.') is
-- consumed as part of that type (angle-bracket contents are never top-level with respect to the
-- OUTER binder-list comma), not mistaken for the next binder's separator -- 'sepBy1' only ever
-- sees the comma this parser did NOT itself consume.
lamBinder :: TypedTerm (Parser (Name, Maybe Type))
lamBinder =
  P.bind @@ (asTerm binderName) @@ ("v" ~>
    P.map @@ ("mt" ~> pair (var "v") (var "mt")) @@ (P.optional @@ domainType))
  where
    domainType = P.bind @@ (lexeme @@ (P.char @@ int32 58)) @@ (constant $ asTerm type_)    -- ':'

-- | Build a pair-destructuring let: 'let (x,y) := scrut in body' desugars to
-- 'let <fresh> := scrut, x := pairs.first <fresh>, y := pairs.second <fresh> in body'. The scrutinee
-- is bound once to a fresh variable (so it isn't re-evaluated per component), then each component is
-- bound via pairs.first/second. #811 Wave 3, parse-only. 'fresh' is a generated name unlikely to
-- collide; it is only referenced by the two component bindings.
desugarPairLet :: TypedTerm (Name -> Name -> Term -> Term -> Term)
desugarPairLet = "xn" ~> "yn" ~> "scrut" ~> "body" ~>
  "pvar" <~ Core.name (string "_hydra_destructure_pair") $
  "pref" <~ Core.termVariable (var "pvar") $
  "bScrut" <~ Core.binding (var "pvar") (var "scrut") nothing $
  "bX" <~ Core.binding (var "xn")
            (Core.termApplication (Core.application
              (Core.termVariable (Core.name (string "hydra.core.lib.pairs.first"))) (var "pref"))) nothing $
  "bY" <~ Core.binding (var "yn")
            (Core.termApplication (Core.application
              (Core.termVariable (Core.name (string "hydra.core.lib.pairs.second"))) (var "pref"))) nothing $
  Core.termLet (Core.let_ (list [var "bScrut", var "bX", var "bY"]) (var "body"))

-- | Parse a '(' name ',' name ')' pair pattern, returning the two bound names as a pair. Shared by
-- the destructuring forms of 'let' and 'λ' (#811 Wave 3).
pairPattern :: TypedTermDefinition (Parser (Name, Name))
pairPattern = define "pairPattern" $
  doc "Parse a pair destructuring pattern: '(' name ',' name ')'" $
  -- P.lazy for load-order safety on strict Lisp targets (see unaryNotLevel note) — this value's
  -- construction would otherwise force 'termKeyword'/'lexeme' via the leading '(' token.
  P.lazy @@ (constant $
    P.bind @@ (termKeyword @@ string "(") @@ (constant $
      P.bind @@ (asTerm name) @@ ("xn" ~>
        P.bind @@ (termKeyword @@ string ",") @@ (constant $
          P.bind @@ (asTerm name) @@ ("yn" ~>
            P.bind @@ (termKeyword @@ string ")") @@ (constant $
              P.pure @@ pair (var "xn") (var "yn")))))))

-- | Build a TYPED-record-destructuring let: 'let TypeName{f1, f2, ...} := scrut in body' desugars to
-- 'let <fresh> := scrut, f1 := project(TypeName){f1} <fresh>, f2 := ... in body'. Each field binds a
-- variable of the same name to the projection of that field from the scrutinee. The explicit
-- TypeName makes Core.Projection {typeName, fieldName} buildable at parse time (#811 Wave 3,
-- parse-only) — no inference or schema needed (the untyped '{f1,f2}' form, which lacks TypeName, is a
-- deferred schema-aware follow-up). 'project(TypeName){f}' is a Term.project eliminator (a function
-- record->field); applying it to the scrutinee projects the field.
desugarRecordLet :: TypedTerm (Name -> [Name] -> Term -> Term -> Term)
desugarRecordLet = "tname" ~> "fields" ~> "scrut" ~> "body" ~>
  "rvar" <~ Core.name (string "_hydra_destructure_record") $
  "rref" <~ Core.termVariable (var "rvar") $
  "bScrut" <~ Core.binding (var "rvar") (var "scrut") nothing $
  "fieldBindings" <~ Lists.map ("fn" ~>
    Core.binding (var "fn")
      (Core.termApplication (Core.application
        (Core.termProject (Core.projection (var "tname") (var "fn"))) (var "rref"))) nothing)
    (var "fields") $
  Core.termLet (Core.let_ (Lists.cons (var "bScrut") (var "fieldBindings")) (var "body"))

-- | Parse a typed record destructuring pattern: name '{' name (',' name)* '}'. Returns (typeName,
-- [fieldNames]). The leading name is the record TYPE name (required — see desugarRecordLet); the
-- braces hold the field names, which double as the bound variable names. (#811 Wave 3.)
recordPattern :: TypedTermDefinition (Parser (Name, [Name]))
recordPattern = define "recordPattern" $
  doc "Parse a typed record destructuring pattern: TypeName '{' name (',' name)* '}'" $
  -- P.lazy for load-order safety on strict Lisp targets (see unaryNotLevel note).
  P.lazy @@ (constant $
    P.bind @@ (asTerm name) @@ ("tname" ~>
      P.bind @@ (termKeyword @@ string "{") @@ (constant $
        P.bind @@ (P.sepBy1 @@ (asTerm name) @@ (termKeyword @@ string ",")) @@ ("fields" ~>
          P.bind @@ (termKeyword @@ string "}") @@ (constant $
            P.pure @@ pair (var "tname") (var "fields"))))))

-- | Parse a lambdaTerm: 'λ' (pair|record)Pattern '.' term (#811 Wave 3 destructuring), or
-- 'λ' lamBinder (',' lamBinder)* '.' term (#711 multi-binder). The destructuring forms are tried
-- first under 'P.try' (a pair pattern starts with '(', a record pattern is a name immediately
-- followed by '{'); both rewind cleanly to the multi-binder form, which a '(' or 'name{' that isn't
-- a destructuring pattern must reach. 'λp1,p2.body' desugars to the same nested-lambda chain as
-- 'λp1.λp2.body' (consistent with forall/∀); 'λ(x,y).body' / 'λName{a,b}.body' bind a fresh param
-- and destructure it in the body (parse-only). A '#' comment immediately after the MULTI-BINDER
-- form's final '.' is captured and attached to the innermost lambda's body as a 'comment'
-- annotation (#842) -- the only position a comment can unambiguously belong to, since a
-- comma-desugared binder list has no separate source position per binder. The destructuring
-- forms (#811) are not wired for comment capture: #842's v1 scope is term/type/let/lambda/case
-- bodies in their plain forms, not every lambda-sugar variant.
lambdaTerm :: TypedTermDefinition (Parser Term)
lambdaTerm = define "lambdaTerm" $
  doc "Parse a lambda: 'λ' (or ASCII '\\') (pair|record)Pattern '.' term (#811), or 'λ' lamBinder (',' lamBinder)* '.' term (#711, #842, #857)" $
  P.bind @@ (symbolOrAscii 955 "\\") @@ (constant $    -- 'λ', or ASCII backslash (#857)
    P.choice @@ list [
      P.try @@ pairLambda,       -- 'λ(x,y). b'  — starts with '(', distinct from a name
      P.try @@ recordLambda,     -- 'λName{a,b}. b' — name then '{'; P.try rewinds if no '{'
      multiBinderLambda])        -- 'λv[:t][, v2[:t2]]*. b'
  where
    -- 'λp1, p2. body' = 'λp1. λp2. body': comma-separated binders fold to a nested-lambda chain (#711).
    multiBinderLambda =
      P.bind @@ (sepEndBy1 @@ (asTerm lamBinder) @@ (lexeme @@ (P.char @@ int32 44))) @@ ("binders" ~>    -- ','
        P.bind @@ (lexeme @@ (P.char @@ int32 46)) @@ (constant $    -- '.'
          P.map @@ ("body" ~>
              Lists.foldl
                ("t" ~> "b" ~> Core.termLambda $ Core.lambda (Pairs.first (var "b")) (Pairs.second (var "b")) (var "t"))
                (var "body")
                (Lists.reverse $ var "binders")) @@
            (P.lazy @@ (constant $ asTerm term))))
    -- 'λ(x,y). body' = 'λp. let (x,y) := p in body': bind a fresh param, destructure it in the body.
    pairLambda =
      P.bind @@ (asTerm pairPattern) @@ ("pat" ~>
        P.bind @@ (lexeme @@ (P.char @@ int32 46)) @@ (constant $    -- '.'
          P.map @@ ("body" ~>
            "pv" <~ Core.name (string "_hydra_destructure_arg") $
            Core.termLambda (Core.lambda (var "pv") nothing
              (desugarPairLet @@ (Pairs.first (var "pat")) @@ (Pairs.second (var "pat"))
                @@ (Core.termVariable (var "pv")) @@ var "body"))) @@
            (P.lazy @@ (constant $ asTerm term))))
    -- 'λName{a,b}. body' = 'λp. let Name{a,b} := p in body'.
    recordLambda =
      P.bind @@ (asTerm recordPattern) @@ ("pat" ~>
        P.bind @@ (lexeme @@ (P.char @@ int32 46)) @@ (constant $    -- '.'
          P.map @@ ("body" ~>
            "pv" <~ Core.name (string "_hydra_destructure_arg") $
            Core.termLambda (Core.lambda (var "pv") nothing
              (desugarRecordLet @@ (Pairs.first (var "pat")) @@ (Pairs.second (var "pat"))
                @@ (Core.termVariable (var "pv")) @@ var "body"))) @@
            (P.lazy @@ (constant $ asTerm term))))

-- | Parse a binding: name [':' '(' typeScheme ')'] ':=' term.
binding :: TypedTermDefinition (Parser Binding)
binding = define "binding" $
  doc "Parse a binding: name [':' '(' typeScheme ')'] ':=' term" $
  P.bind @@ (asTerm name) @@ ("n" ~>
    P.bind @@ (P.optional @@ (P.try @@ ascribedScheme)) @@ ("mts" ~>
      P.bind @@ (termKeyword @@ string ":=") @@ (constant $
        P.map @@ ("t" ~> Core.binding (var "n") (asTerm (var "t")) (var "mts")) @@
          (P.lazy @@ (constant $ asTerm term)))))
  where
    ascribedScheme =
      P.bind @@ (lexeme @@ (P.char @@ int32 58)) @@ (constant $    -- ':'
        P.bind @@ (termKeyword @@ string "(") @@ (constant $
          P.bind @@ (asTerm typeScheme) @@ ("ts" ~>
            P.bind @@ (termKeyword @@ string ")") @@ (constant $
              P.pure @@ var "ts"))))

-- | Parse a letTerm: 'let' binding (',' binding)* 'in' term, or a destructuring let (#811 Wave 3):
-- 'let (x,y) := e in body' (pair) or 'let TypeName{a,b} := e in body' (typed record), each desugaring
-- to a plain 'let' that binds the scrutinee once then each component via pairs.first/second or
-- project(TypeName){f}. The destructuring forms are tried first under 'P.try' (a pair pattern starts
-- with '(', a record pattern is a name immediately followed by '{'); both rewind cleanly to the
-- ordinary binding-list let, which a '(' or 'name{' that isn't a destructuring pattern must reach.
letTerm :: TypedTermDefinition (Parser Term)
letTerm = define "letTerm" $
  doc "Parse a let: 'let' binding (',' binding)* 'in' term, or a pair/typed-record destructuring let (#811 Wave 3, #842)" $
  P.bind @@ (termKeyword @@ string "let") @@ (constant $
    P.choice @@ list [
      P.try @@ pairLet,
      P.try @@ recordLet,
      plainLet])
  where
    inBody = P.bind @@ (termKeyword @@ string "in") @@ (constant $ P.lazy @@ (constant $ asTerm term))
    plainLet =
      P.bind @@ (sepEndBy1 @@ (asTerm binding) @@ (termKeyword @@ string ",")) @@ ("bs" ~>
        P.bind @@ (termKeyword @@ string "in") @@ (constant $
          P.map @@ ("body" ~>
              Core.termLet (Core.let_ (var "bs") (var "body"))) @@
            (P.lazy @@ (constant $ asTerm term))))
    pairLet =
      P.bind @@ (asTerm pairPattern) @@ ("pat" ~>
        P.bind @@ (termKeyword @@ string ":=") @@ (constant $
          P.bind @@ (P.lazy @@ (constant $ asTerm term)) @@ ("scrut" ~>
            P.map @@ ("body" ~>
              desugarPairLet @@ (Pairs.first (var "pat")) @@ (Pairs.second (var "pat"))
                @@ var "scrut" @@ var "body") @@
              inBody)))
    recordLet =
      P.bind @@ (asTerm recordPattern) @@ ("pat" ~>
        P.bind @@ (termKeyword @@ string ":=") @@ (constant $
          P.bind @@ (P.lazy @@ (constant $ asTerm term)) @@ ("scrut" ~>
            P.map @@ ("body" ~>
              desugarRecordLet @@ (Pairs.first (var "pat")) @@ (Pairs.second (var "pat"))
                @@ var "scrut" @@ var "body") @@
              inBody)))

-- | Parse a listTerm: '[' [term (',' term)*] ']'.
listTerm :: TypedTermDefinition (Parser Term)
listTerm = define "listTerm" $
  doc "Parse a list term: '[' [term (',' term)*] ']'" $
  P.bind @@ (termKeyword @@ string "[") @@ (constant $
    P.bind @@ (sepEndBy @@ (P.lazy @@ (constant $ asTerm term)) @@ (termKeyword @@ string ",")) @@ ("els" ~>
      P.bind @@ (termKeyword @@ string "]") @@ (constant $
        P.pure @@ Core.termList (var "els"))))

-- | Parse an optionalTerm: 'given' '(' term ')' | 'none'.
optionalTerm :: TypedTermDefinition (Parser Term)
optionalTerm = define "optionalTerm" $
  doc "Parse an optional term: 'given' followed by '(' term ')' or a postfix-level term (#857), or 'none'" $
  P.choice @@ list [
    P.bind @@ (termKeyword @@ string "none") @@ (constant $ P.pure @@ Core.termOptional nothing),
    P.bind @@ (termKeyword @@ string "given") @@ (constant $
      P.map @@ ("t" ~> Core.termOptional (just (var "t"))) @@ keywordTermArg)]

-- | Parse a projectTerm: 'project' '(' name ')' '{' name '}'.
projectTerm :: TypedTermDefinition (Parser Term)
projectTerm = define "projectTerm" $
  doc "Parse a project term: 'project' '(' name ')' '{' name '}', or 'project' name name (#857)" $
  P.bind @@ (termKeyword @@ string "project") @@ (constant $
    P.alt
      @@ (P.bind @@ parenNameTail @@ ("tname" ~>
            P.bind @@ (termKeyword @@ string "{") @@ (constant $
              P.bind @@ fieldName @@ ("fname" ~>
                P.bind @@ (termKeyword @@ string "}") @@ (constant $
                  P.pure @@ Core.termProject (Core.projection (var "tname") (var "fname")))))))
      @@ (P.bind @@ (asTerm name) @@ ("tname" ~>
            P.map @@ ("fname" ~> Core.termProject (Core.projection (var "tname") (var "fname"))) @@ fieldName)))

-- | Parse a recordTerm: 'record' '(' name ')' termFields.
recordTerm :: TypedTermDefinition (Parser Term)
recordTerm = define "recordTerm" $
  doc "Parse a record term: 'record' ('(' name ')' | name) '{' [termField (',' termField)*] '}'" $
  P.bind @@ (parenName (string "record")) @@ ("tname" ~>
    P.map @@ ("flds" ~> Core.termRecord (Core.record (var "tname") (var "flds"))) @@ (asTerm termFields))

-- | Parse an unwrapTerm: 'unwrap' '(' name ')'.
unwrapTerm :: TypedTermDefinition (Parser Term)
unwrapTerm = define "unwrapTerm" $
  doc "Parse an unwrap term: 'unwrap' '(' name ')' or 'unwrap' name (#857)" $
  P.map @@ ("n" ~> Core.termUnwrap (var "n")) @@ (parenName (string "unwrap"))

-- | Parse a wrapTerm: 'wrap' '(' name ')' '{' term '}'.
wrapTerm :: TypedTermDefinition (Parser Term)
wrapTerm = define "wrapTerm" $
  doc "Parse a wrap term: 'wrap' '(' name ')' '{' term '}', or 'wrap' name followed by a postfix-level term (#857)" $
  P.bind @@ (termKeyword @@ string "wrap") @@ (constant $
    P.alt
      @@ (P.bind @@ parenNameTail @@ ("tname" ~>
            P.bind @@ (termKeyword @@ string "{") @@ (constant $
              P.bind @@ (P.lazy @@ (constant $ asTerm term)) @@ ("t" ~>
                P.bind @@ (termKeyword @@ string "}") @@ (constant $
                  P.pure @@ Core.termWrap (Core.wrappedTerm (var "tname") (var "t")))))))
      @@ (P.bind @@ (asTerm name) @@ ("tname" ~>
            P.map @@ ("t" ~> Core.termWrap (Core.wrappedTerm (var "tname") (var "t"))) @@
              (P.lazy @@ (constant $ asTerm postfixTerm)))))

-- | Parse one entry of a nominal-construction-sugar field list (#809): either 'name = term', or a
-- bare 'name' abbreviating 'name = unit' (the bareword unit-field shorthand). Shared by the record
-- and injection sugar (both read as a field list; the record/injection distinction is resolved
-- later, against the schema graph, in the packaging pass).
sugarField :: TypedTermDefinition (Parser Field)
sugarField = define "sugarField" $
  doc "Parse a sugar field: 'name = term' (any field name, #857), or a bare non-reserved 'name' abbreviating 'name = unit' (#809)" $
  P.alt
    @@ (P.bind @@ labelAndEquals @@ ("fname" ~>
          P.map @@ ("t" ~> Core.field (var "fname") (var "t")) @@ (P.lazy @@ (constant $ asTerm term))))
    @@ (P.map @@ ("fname" ~> Core.field (var "fname") Core.termUnit) @@ asTerm name)
  where
    -- A bare unit field keeps the reserved-word guard, so 'Name{none}' still falls through to the wrap
    -- reading in 'braceConstruct'; only a labeled field ('label = term') may use a reserved word bare.
    labelAndEquals = P.try @@ (P.bind @@ fieldName @@ ("fname" ~>
      P.bind @@ (termKeyword @@ string "=") @@ (constant $ P.pure @@ var "fname")))

-- | Parse the nominal CONSTRUCTION sugar (#809): a type name IMMEDIATELY followed by '{' ... '}'
-- (no intervening whitespace -- see 'rawName'), dropping the 'record('/'inject('/'wrap(' keyword
-- wrapper. The braces' content shape decides the term kind SYNTACTICALLY:
--   * a field list (each entry 'name = term' or a bare 'name' ⇒ 'name = unit') ⇒ a RECORD. An
--     injection ('Color{red}') is syntactically indistinguishable from a one-field record here, so
--     it is parsed as a record now and CORRECTED to an injection later (packaging pass), iff the
--     type name resolves to a union and the record has exactly one field (the "record-style
--     construct" rule, #809). The parser itself stays graph-free.
--   * a single term that is NOT field-shaped (a literal, a parenthesized term, a nested construct,
--     a list, ...) ⇒ a WRAP, that term being the wrapped body ('Meters{100:int32}').
-- The field-list alternative is tried first under 'P.try' so that a non-field single term (which
-- may begin by parsing a 'name', then find no '=' and no ',', i.e. a lone bare name -- which IS a
-- valid one-bare-field record) rewinds cleanly to the wrap alternative only when it is genuinely
-- not field-shaped. A lone bare name '{x}' is a one-bare-field record (⇒ possibly injection), NOT a
-- wrap of variable 'x'; wrapping a variable requires the keyword form 'wrap(T){x}'.
braceConstruct :: TypedTermDefinition (Parser Term)
braceConstruct = define "braceConstruct" $
  doc "Parse nominal construction sugar: 'Name{...}' (record/injection fields, or a single wrapped term) (#809)" $
  P.bind @@ (asTerm rawName) @@ ("tname" ~>
    P.bind @@ (P.char @@ int32 123) @@ (constant $    -- '{', raw (must abut the name)
      P.bind @@ whitespace @@ (constant $    -- resume lexeme-style content parsing
        P.choice @@ list [
          -- field list ⇒ record (⇒ possibly injection, corrected later)
          P.try @@ (P.bind @@ (sepEndBy @@ (asTerm sugarField) @@ (termKeyword @@ string ",")) @@ ("flds" ~>
            P.bind @@ (termKeyword @@ string "}") @@ (constant $
              P.pure @@ Core.termRecord (Core.record (var "tname") (var "flds"))))),
          -- single non-field term ⇒ wrap
          P.bind @@ (P.lazy @@ (constant $ asTerm term)) @@ ("t" ~>
            P.bind @@ (termKeyword @@ string "}") @@ (constant $
              P.pure @@ Core.termWrap (Core.wrappedTerm (var "tname") (var "t"))))])))

-- | Parse the nominal ELIMINATION sugar (#809): a type name IMMEDIATELY followed by '[' ... ']'
-- (no intervening whitespace -- see 'rawName'). Unlike construction, elimination needs NO schema:
--   * '[' name ']' ⇒ a PROJECTION ('Person[firstName]'), of that field within the named type.
--   * '[' ']'      ⇒ an UNWRAP ('Meters[]'), the wrapper eliminator for the named type.
-- '[' cannot occur inside a bare name, so there is no collision with qualified variable names (the
-- hazard that ruled out a dot-based projection notation); both forms map to their AST node
-- directly, with no later correction pass.
bracketEliminate :: TypedTermDefinition (Parser Term)
bracketEliminate = define "bracketEliminate" $
  doc "Parse nominal elimination sugar: 'Name[field]' or 'Name/field' (projection), or 'Name[]' (unwrap) (#809, #857)" $
  P.bind @@ (asTerm rawName) @@ ("tname" ~>
    P.alt @@ slashPath @@
    (P.bind @@ (P.char @@ int32 91) @@ (constant $    -- '[', raw (must abut the name)
      P.bind @@ whitespace @@ (constant $
        P.choice @@ list [
          -- '[]' ⇒ unwrap
          P.bind @@ (termKeyword @@ string "]") @@ (constant $
            P.pure @@ Core.termUnwrap (var "tname")),
          -- '[' name ']' ⇒ projection; the field may be a reserved word (#857)
          P.bind @@ fieldName @@ ("fname" ~>
            P.bind @@ (termKeyword @@ string "]") @@ (constant $
              P.pure @@ Core.termProject (Core.projection (var "tname") (var "fname"))))]))))
  where
    -- #857 R13: 'Name/field', every token abutting, or 'Name/' (postfix slash) for unwrap, so 'Length/ x' needs
    -- its space ('Length/x' projects field x). A chained path 'Name/f1/f2' needs each later step's type name from
    -- the schema, so it parses to a provisional projection whose field name is the whole path 'f1/f2'; the
    -- post-resolution pass in parse/packaging desugars it (#949).
    -- The path applies only when the name's local part is capitalized, i.e. names a type (#857 D2): default
    -- validation forbids capitalized variable names, so 'a/b' is left to the division operator.
    slashPath = Logic.ifElse (startsUpper (Optionals.withDefault (string "")
          (Lists.last (Strings.splitOn (string ".") (Core.unName (var "tname"))))))
      (P.bind @@ (P.char @@ int32 47) @@ (constant $    -- '/'
        P.alt @@ slashField @@
          (P.bind @@ P.markTokenEnd @@ (constant $
            P.bind @@ whitespace @@ (constant $
              P.pure @@ Core.termUnwrap (var "tname"))))))
      (P.fail @@ string "a projection path 'Name/field' needs a capitalized type name")
    startsUpper str = Optionals.match (Lists.head (Strings.toList str)) false ("c" ~> Chars.isUpper (var "c"))
    slashField =
      P.bind @@ rawFieldName @@ ("fname" ~>
        P.bind @@ (P.many @@ (P.try @@ (P.bind @@ (P.char @@ int32 47) @@ (constant $ rawFieldName)))) @@ ("more" ~>
          P.bind @@ P.markTokenEnd @@ (constant $
            P.bind @@ whitespace @@ (constant $
              P.pure @@ Core.termProject (Core.projection (var "tname")
                (Core.name (Strings.join (string "/")
                  (Lists.map ("n" ~> Core.unName (var "n")) (Lists.cons (var "fname") (var "more"))))))))))

-- | Parse a braced '{' ... '}' construct that is either a set or a map (syntax.md #3: "nonempty
-- braces are a map exactly when entries contain a top-level '='"), with one token of lookahead
-- inside the braces to decide which. '{}' is the empty set; '{=}' is the empty map.
braceContent :: TypedTermDefinition (Parser Term)
braceContent = define "braceContent" $
  doc "Parse '{' ... '}' as a set or map term, disambiguating by a top-level '=' after the first element" $
  P.bind @@ (termKeyword @@ string "{") @@ (constant $
    P.choice @@ list [
      -- '{=}': the empty map
      P.bind @@ (termKeyword @@ string "=") @@ (constant $
        P.bind @@ (termKeyword @@ string "}") @@ (constant $
          P.pure @@ Core.termMap (Maps.fromList (list ([] :: [TypedTerm (Term, Term)]))))),
      -- '{}': the empty set
      P.bind @@ (termKeyword @@ string "}") @@ (constant $
        P.pure @@ Core.termSet (Sets.fromList (list ([] :: [TypedTerm Term])))),
      -- nonempty: parse one term, then look for '=' (map) vs ',' or '}' (set)
      P.bind @@ (P.lazy @@ (constant $ asTerm term)) @@ ("t1" ~>
        P.alt
          @@ (P.bind @@ (termKeyword @@ string "=") @@ (constant $
                P.bind @@ (P.lazy @@ (constant $ asTerm term)) @@ ("v1" ~>
                  P.bind @@ (P.many @@ mapEntryTail) @@ ("rest" ~>
                    P.bind @@ (termKeyword @@ string "}") @@ (constant $
                      P.pure @@ Core.termMap (Maps.fromList (Lists.cons (pair (var "t1") (var "v1")) (var "rest"))))))))
          @@ (P.bind @@ (P.many @@ setElementTail) @@ ("rest" ~>
                P.bind @@ (termKeyword @@ string "}") @@ (constant $
                  P.pure @@ Core.termSet (Sets.fromList (Lists.cons (var "t1") (var "rest"))))))) ])
  where
    mapEntryTail = P.bind @@ (termKeyword @@ string ",") @@ (constant $
      P.bind @@ (P.lazy @@ (constant $ asTerm term)) @@ ("k" ~>
        P.bind @@ (termKeyword @@ string "=") @@ (constant $
          P.map @@ ("v" ~> pair (var "k") (var "v")) @@ (P.lazy @@ (constant $ asTerm term)))))
    setElementTail = P.bind @@ (termKeyword @@ string ",") @@ (constant $
      P.lazy @@ (constant $ asTerm term))

-- | Parse an atomicTerm: any term construct other than application/annotation/type-application
-- (those are built on top of this by 'postfixTerm'/the application loop), plus parenthesized
-- grouping and pairing.
atomicTerm :: TypedTermDefinition (Parser Term)
atomicTerm = define "atomicTerm" $
  doc "Parse a tightest-level term: any construct other than application, annotation, or type application" $
  -- Every alternative below that begins with a reserved-word keyword is wrapped in 'P.try': the
  -- keyword itself is only a strict PREFIX check (termKeyword has no word-boundary test), so a
  -- longer bare name that happens to start with that keyword's letters (e.g. 'casesensitive',
  -- 'docs.DocSegment', 'leftLen', 'injectable', 'letter', 'recorder', 'projectName', 'unwrapped',
  -- 'wrapper', 'unitTest', 'givenName', 'nonexistent') must rewind cleanly to the bare-variable
  -- fallback once the keyword's own required continuation (a specific punctuation mark or a
  -- fixed sub-keyword) fails to follow. Without 'P.try', 'alt'/'choice's PEG-style backtracking
  -- (which only recovers from a ZERO-consumption failure) can't move on to the next alternative,
  -- since the keyword match itself already consumed input. Punctuation-led alternatives
  -- ('λ', '[', '{', '(') need no such guard, since there is no multi-character keyword to
  -- partially match. The trailing 'braceConstruct'/'bracketEliminate'/bare-'name' alternatives
  -- are exempt for the same reason they always were (#809): 'name' is the final, always-available
  -- catch-all, so there is nothing left to rewind to if it too were wrapped.
  P.choice @@ list [
    P.try @@ (asTerm caseTerm),
    -- #809 Wave 2: applied 'case' sugar. Tried AFTER caseTerm (whose 'cases' keyword fails cleanly,
    -- zero-consumption, on 'case ...'), and under 'P.try' so a variable merely starting with 'case'
    -- (e.g. 'caseload') rewinds to the name fallback below.
    P.try @@ (asTerm caseSugarTerm),
    P.try @@ (asTerm doTerm),
    P.try @@ (asTerm eitherTerm),
    P.try @@ (asTerm injectTerm),
    asTerm lambdaTerm,
    P.try @@ (asTerm letTerm),
    asTerm listTerm,
    -- Under 'P.try': the 'true'/'false' literals are word-shaped keywords, so a variable that merely
    -- starts with one (e.g. 'trueExpr') consumes input before 'termKeyword's word-boundary check fails,
    -- and must rewind to the bare-variable fallback below.
    P.try @@ (P.map @@ ("l" ~> Core.termLiteral (var "l")) @@ (asTerm literalLit)),
    P.try @@ mapLiteral,
    P.try @@ setLiteral,
    P.try @@ (asTerm nameLiteral),
    asTerm quoteTerm,
    P.map @@ ("n" ~> Core.termVariable (var "n")) @@ (unquote @@ asTerm name),
    asTerm braceContent,
    P.try @@ (asTerm optionalTerm),
    P.try @@ (asTerm projectTerm),
    P.try @@ (asTerm recordTerm),
    typeLambdaTermParser,
    P.try @@ (P.bind @@ (termKeyword @@ string "unit") @@ (constant $ P.pure @@ Core.termUnit)),
    P.try @@ (asTerm unwrapTerm),
    P.try @@ (asTerm wrapTerm),
    parenOrPair,
    -- #809 nominal sugar: 'Name{...}' construction / 'Name[...]' elimination. Each begins by
    -- parsing a raw (no-trailing-whitespace) name, then REQUIRES the delimiter to abut; wrapped in
    -- 'P.try' so a bare name NOT followed by '{'/'[' rewinds cleanly to the variable fallback below
    -- (and so a name abutting '{' with non-field content can rewind to the wrap alternative). Placed
    -- after the keyword constructs (those start with reserved words a raw name rejects) and before
    -- the bare-variable fallback (which a lone name without a delimiter must reach).
    P.try @@ (asTerm braceConstruct),
    P.try @@ (asTerm bracketEliminate),
    P.map @@ ("n" ~> Core.termVariable (var "n")) @@ (asTerm name)]
  where
    -- #857 R7: headed collection literals 'map{k = v, ...}' and 'set{x, ...}' (a space before '{' is
    -- optional); 'map{}' and 'set{}' are the empty forms. The headless '{...}' and '{=}' stay accepted.
    mapLiteral =
      P.bind @@ (termKeyword @@ string "map") @@ (constant $
        P.bind @@ (termKeyword @@ string "{") @@ (constant $
          P.bind @@ (sepEndBy @@ mapEntry @@ (termKeyword @@ string ",")) @@ ("entries" ~>
            P.bind @@ (termKeyword @@ string "}") @@ (constant $
              P.pure @@ Core.termMap (Maps.fromList (var "entries"))))))
    mapEntry =
      P.bind @@ (P.lazy @@ (constant $ asTerm term)) @@ ("k" ~>
        P.bind @@ (termKeyword @@ string "=") @@ (constant $
          P.map @@ ("v" ~> pair (var "k") (var "v")) @@ (P.lazy @@ (constant $ asTerm term))))
    setLiteral =
      P.bind @@ (termKeyword @@ string "set") @@ (constant $
        P.bind @@ (termKeyword @@ string "{") @@ (constant $
          P.bind @@ (sepEndBy @@ (P.lazy @@ (constant $ asTerm term)) @@ (termKeyword @@ string ",")) @@ ("els" ~>
            P.bind @@ (termKeyword @@ string "}") @@ (constant $
              P.pure @@ Core.termSet (Sets.fromList (var "els"))))))
    -- 'Λa,b.body' desugars to the same nested-type-lambda chain as 'Λa.Λb.body' (#711, same
    -- multi-binder treatment as λ/forall/∀).
    typeLambdaTermParser =
      P.bind @@ (symbolOrAscii 923 "/\\") @@ (constant $    -- 'Λ', or ASCII '/' backslash
        P.bind @@ (sepEndBy1 @@ (asTerm binderName) @@ (lexeme @@ (P.char @@ int32 44))) @@ ("vs" ~>    -- ','
          P.bind @@ (lexeme @@ (P.char @@ int32 46)) @@ (constant $    -- '.'
            P.map @@ ("body" ~>
                Lists.foldl
                  ("t" ~> "v" ~> Core.termTypeLambda $ Core.typeLambda (var "v") (var "t"))
                  (var "body")
                  (Lists.reverse $ var "vs")) @@
              (P.lazy @@ (constant $ asTerm term)))))
    parenOrPair =
      P.bind @@ (termKeyword @@ string "(") @@ (constant $
        P.bind @@ (P.lazy @@ (constant $ asTerm term)) @@ ("t1" ~>
          P.alt
            @@ (P.bind @@ (termKeyword @@ string ",") @@ (constant $
                  P.bind @@ (P.lazy @@ (constant $ asTerm term)) @@ ("t2" ~>
                    P.bind @@ (termKeyword @@ string ")") @@ (constant $
                      P.pure @@ Core.termPair (pair (var "t1") (var "t2"))))))
            @@ (P.bind @@ (termKeyword @@ string ")") @@ (constant $
                  P.pure @@ var "t1"))))

-- | Parse the postfix level (syntax.md #3 precedence 1): an atomicTerm, then zero or more
-- trailing '@' annotation / '⟨type⟩' type-application suffixes, left-chaining (an annotated or
-- type-applied term is itself atomic-at-this-level for the next suffix, so 'x @m1 @m2' chains
-- left as annotated(annotated(x, m1), m2), matching PrintCore's own chains-left behavior).
-- Each suffix is parsed as 'Either Term Type' (an annotation payload is a Term; a type-
-- application payload is a Type) so both suffix kinds can be collected by one 'P.many' call and
-- then left-folded in parse order.
postfixTerm :: TypedTermDefinition (Parser Term)
postfixTerm = define "postfixTerm" $
  doc "Parse an atomic term followed by zero or more postfix '@annotation'/'⟨type⟩' suffixes, left-chaining" $
  P.map @@ ("spanned" ~> Positions.annotateSpan @@ (Pairs.second $ var "spanned") @@ (Pairs.first $ var "spanned")) @@
    (P.spanned @@
      (P.bind @@ (asTerm atomicTerm) @@ ("t0" ~>
        P.map @@ ("sufs" ~> Lists.foldl (asTerm applySuffix) (var "t0") (var "sufs")) @@
          (P.many @@ (P.alt @@ (P.map @@ (asTerm left_) @@ (asTerm annotSuffix)) @@ (P.map @@ (asTerm right_) @@ (asTerm typeApplicationSuffix)))))))
  where
    applySuffix = "t" ~> "suf" ~> Eithers.either
      ("ann" ~> Core.termAnnotated (Core.annotatedTerm (var "t") (var "ann")))
      ("typ" ~> Core.termTypeApplication (Core.typeApplicationTerm (var "t") (var "typ")))
      (var "suf")

-- | Parse a top-level term: the full postfix term, with no further annotation/application
-- wrapping expected at this exact call site (used as the entry point for nested term positions
-- that are themselves already at the tightest precedence, e.g. inside '(' ... ')').
topTerm :: TypedTermDefinition (Parser Term)
topTerm = define "topTerm" $
  doc "Parse a term at postfix precedence (an atomic term plus its postfix suffixes)" $
  asTerm postfixTerm

-- | Parse the application level (syntax.md #3 precedence 2): one postfix-level term, then
-- greedily more, separated only by whitespace, left-folding into nested Application terms.
-- Termination is purely "the next postfixTerm parse failed" (standard PEG-style adjacency
-- parsing) -- every term-starting keyword is itself a valid atom start, so no special lookahead
-- table is needed (per the design doc's combinator-fit analysis).
applicationLevel :: TypedTerm (Parser Term)
applicationLevel =
  P.bind @@ (asTerm postfixTerm) @@ ("t0" ~>
    P.map @@ ("rest" ~> Lists.foldl (asTerm applyLeft) (var "t0") (var "rest")) @@
      (P.many @@ (asTerm postfixTerm)))
  where
    applyLeft = "f" ~> "a" ~>
      Positions.annotateApplicationSpan @@ var "f" @@ var "a" @@ Core.termApplication (Core.application (var "f") (var "a"))

-- #811 Wave 2: infix-operator + pipeline sugar, as precedence bands layered ABOVE application and
-- BELOW the binder bodies. All PARSE-ONLY: each operator desugars immediately to a plain primitive
-- application (or, for '|>', a reversed application) -- no new AST node, and the printer re-emits the
-- prefix form. Bands, tightest→loosest: application < unary '!' < '*' '/' < '+' '-' < comparison
-- < '&&' < '||' < '|>'. ASCII operators are intentional (spec §2.3/§2.6 amended for term-level
-- arithmetic/logic/pipeline). Left-assoc bands use the applicationLevel 'P.many'+'Lists.foldl'
-- idiom; '&&'/'||' are right-assoc (matching logic.and/or's short-circuit nesting) via the
-- typeFunctionLevel recursion idiom. The desugar builds Core.termApplication and mirrors
-- applicationLevel's span annotation.

-- | Build 'prim a b' as a double application, with span annotation (mirrors applicationLevel).
opApply2 :: TypedTerm (String -> Term -> Term -> Term)
opApply2 = "prim" ~> "a" ~> "b" ~>
  "f1" <~ (Positions.annotateApplicationSpan @@ (Core.termVariable (Core.name (var "prim"))) @@ var "a"
            @@ Core.termApplication (Core.application (Core.termVariable (Core.name (var "prim"))) (var "a"))) $
  Positions.annotateApplicationSpan @@ var "f1" @@ var "b"
    @@ Core.termApplication (Core.application (var "f1") (var "b"))

-- | Succeed, consuming nothing, iff whitespace or a comment lies between the end of the last completed
-- token and the current position. 'lexeme' records a token's end (markTokenEnd) BEFORE skipping its
-- trailing trivia, so the current offset exceeds that recorded end exactly when trivia was skipped.
afterTrivia :: TypedTerm (Parser ())
afterTrivia = Parsing.parser ("input" ~>
  Logic.ifElse (Ordering.gt (Parsing.parseInputOffset $ var "input") (Parsing.parseInputTokenEnd $ var "input"))
    (Parsing.parseResultSuccess (Parsing.parseSuccess unit (var "input")))
    (Parsing.parseResultFailure (Parsing.parseError
      (string "binary operator must be surrounded by whitespace") (var "input"))))

-- | Parse a binary operator token which must be surrounded by whitespace on both sides (#857): abutting
-- '/' is reserved for projection paths ('Person/name'), and the same rule applies to every binary operator
-- for uniformity, so 'a/b' and 'a<b' never parse as operators. Under 'P.try', a token without the required whitespace fails
-- without consuming input, so the band simply ends there.
binaryOp :: String -> TypedTerm (Parser String)
binaryOp tok = P.try @@ (P.bind @@ afterTrivia @@ (constant $
  P.bind @@ (termKeyword @@ string tok) @@ ("s" ~>
    P.bind @@ afterTrivia @@ (constant $ P.pure @@ var "s"))))

-- | Parse the unary-prefix level (#811, tightest operator band): optional leading '!' (logical NOT),
-- then an application-level term. '!x' desugars to 'logic.not x'. A Unicode '¬' is also accepted.
-- Non-prefixed input falls straight through to applicationLevel.
-- NOTE on the 'P.lazy' wrapper (shared by all operator bands): each band is a top-level value whose
-- construction would otherwise eagerly force a 'termKeyword'/'lexeme' call (building the operator-token
-- parsers). In Haskell that is harmless (laziness), but in strict Lisp targets (Clojure/Scheme) the
-- generated module evaluates top-level values in definition order, so forcing 'lexeme' before its own
-- top-level binding exists crashes at load ("unbound fn ... parse.core.lexeme"). Wrapping the body in
-- 'P.lazy @@ (constant $ ...)' defers all evaluation (including the 'termKeyword'/'lexeme' calls) to
-- parse time, making the bands order-independent at load. (The pre-existing typeFunctionLevel avoids
-- this by keeping 'lexeme' inside a continuation lambda; the bands' token-table shape makes an explicit
-- P.lazy the cleaner uniform fix.)
unaryNotLevel :: TypedTermDefinition (Parser Term)
unaryNotLevel = define "unaryNotLevel" $
  doc "Parse a unary-prefix term: optional '!'/'¬' (logic.not) then an application-level term" $
  P.lazy @@ (constant $
    P.alt
      @@ (P.bind @@ notOp @@ (constant $
            P.map @@ ("x" ~> Core.termApplication (Core.application
                        (Core.termVariable (Core.name (string "hydra.core.lib.logic.not"))) (var "x")))
              @@ (P.lazy @@ (constant $ asTerm unaryNotLevel))))
      @@ applicationLevel)
  where
    notOp = P.alt @@ (termKeyword @@ string "!") @@ (termKeyword @@ string "\172")    -- '!' or '¬'

-- | Left-associative binary band builder: parse 'next', then zero or more '(op, next)' pairs,
-- left-folding each into 'prim op a b'. 'ops' is a list of (token, primitiveName); the FIRST
-- matching token wins, so callers list longer tokens before their prefixes (e.g. "<=" before "<").
opLevelLeft :: TypedTerm (Parser Term) -> [(String, String)] -> TypedTerm (Parser Term)
opLevelLeft next ops =
  -- P.lazy defers the termKeyword/lexeme-forcing token table to parse time (see unaryNotLevel note).
  P.lazy @@ (constant $
    P.bind @@ next @@ ("t0" ~>
      P.map @@ ("rest" ~> Lists.foldl (asTerm applyPair) (var "t0") (var "rest")) @@
        (P.many @@ opPair)))
  where
    -- one (prim, rhs) pair: try each operator token; on match, pair its primitive with the rhs
    opPair = P.bind @@ opToken @@ ("prim" ~> P.map @@ ("b" ~> pair (var "prim") (var "b")) @@ next)
    opToken = P.choice @@ list
      [ P.bind @@ binaryOp tok @@ (constant $ P.pure @@ string prim) | (tok, prim) <- ops ]
    applyPair = "acc" ~> "pr" ~> opApply2 @@ (Pairs.first (var "pr")) @@ var "acc" @@ (Pairs.second (var "pr"))

-- | Right-associative binary band builder (for '&&'/'||'): parse 'next' (the next-tighter band),
-- then if 'tok' follows, recurse into 'self' for the right side and build 'prim left right'. Right
-- recursion gives right-associativity, which matches logic.and/or's short-circuit nesting
-- (a && b && c = and a (and b c)). #802 made logic.and/or lazy in their 2nd operand via the
-- primitive's own TermSignature, so the plain application emitted here inherits short-circuit
-- evaluation. 'self' is the band's own registered definition (for the right-side recursion via
-- P.lazy); 'next' is the next-tighter band's parser.
-- NOTE: helper combinator, not a registered parser definition. Its first PARAMETER is a
-- TypedTermDefinition, which the def-completeness checker's signature scan would otherwise misread
-- as this binding itself being a registered definition; the marker on the next line excludes it.
-- unregistered: helper combinator whose signature starts with a TypedTermDefinition parameter
opLevelRight :: TypedTermDefinition (Parser Term) -> TypedTerm (Parser Term) -> String -> String -> TypedTerm (Parser Term)
opLevelRight self next tok prim =
  -- P.lazy defers the termKeyword/lexeme-forcing op token to parse time (see unaryNotLevel note).
  P.lazy @@ (constant $
    P.bind @@ next @@ ("a" ~>
      P.alt
        @@ (P.bind @@ binaryOp tok @@ (constant $
              P.map @@ ("b" ~> opApply2 @@ string prim @@ var "a" @@ var "b")
                @@ (P.lazy @@ (constant $ asTerm self))))
        @@ (P.pure @@ var "a")))

-- | Multiplicative band: '*' '/' (left-assoc) over math.mul / math.divide. Next-tighter: unaryNot.
multiplicativeLevel :: TypedTermDefinition (Parser Term)
multiplicativeLevel = define "multiplicativeLevel" $
  doc "Parse '*' '/' (left-assoc) over math.mul / math.divide" $
  opLevelLeft (asTerm unaryNotLevel)
    [("*", "hydra.core.lib.math.mul"), ("/", "hydra.core.lib.math.divide")]

-- | Additive band: '+' '-' (left-assoc) over math.add / math.sub. Next-tighter: multiplicative.
-- NOTE on binary '-': a leading '-' abutting digits is part of a numeric literal (§2.6), consumed by
-- applicationLevel as an argument BEFORE this band sees an infix '-'; like every binary operator, the
-- '-' here must be surrounded by whitespace (binaryOp). 'f -1:int32' = application; 'a - b' /
-- 'a - 1:int32' = subtraction.
additiveLevel :: TypedTermDefinition (Parser Term)
additiveLevel = define "additiveLevel" $
  doc "Parse '+' '-' (left-assoc) over math.add / math.sub" $
  opLevelLeft (asTerm multiplicativeLevel)
    [("+", "hydra.core.lib.math.add"), ("-", "hydra.core.lib.math.sub")]

-- | Comparison band: '<=' '<' '>=' '>' '==' (non-chaining in practice; parsed left-assoc) over
-- ordering.lte/lt/gte/gt and equality.equal. Longer tokens listed first so '<' doesn't shadow '<='.
-- Next-tighter: additive.
comparisonLevel :: TypedTermDefinition (Parser Term)
comparisonLevel = define "comparisonLevel" $
  doc "Parse '< <= == >= >' over ordering.* / equality.equal" $
  opLevelLeft (asTerm additiveLevel)
    [("<=", "hydra.core.lib.ordering.lte"), (">=", "hydra.core.lib.ordering.gte"),
     ("==", "hydra.core.lib.equality.equal"), ("<", "hydra.core.lib.ordering.lt"),
     (">", "hydra.core.lib.ordering.gt")]

-- | Boolean-AND band: '&&' (right-assoc) over logic.and. Next-tighter: comparison.
andLevel :: TypedTermDefinition (Parser Term)
andLevel = define "andLevel" $
  doc "Parse '&&' (right-assoc) over logic.and (lazy 2nd operand via #802)" $
  opLevelRight andLevel (asTerm comparisonLevel) "&&" "hydra.core.lib.logic.and"

-- | Boolean-OR band: '||' (right-assoc) over logic.or. Next-tighter: and.
orLevel :: TypedTermDefinition (Parser Term)
orLevel = define "orLevel" $
  doc "Parse '||' (right-assoc) over logic.or (lazy 2nd operand via #802)" $
  opLevelRight orLevel (asTerm andLevel) "||" "hydra.core.lib.logic.or"

-- | Pipeline band (loosest operator band): '|>' (left-assoc). 'x |> f' desugars to the application
-- 'f x' (reversed application); 'x |> f |> g' = 'g (f x)'. No primitive -- pure application. Next-
-- tighter: or.
pipelineLevel :: TypedTermDefinition (Parser Term)
pipelineLevel = define "pipelineLevel" $
  doc "Parse '|>' (left-assoc): 'x |> f' = 'f x' (reversed application)" $
  -- P.lazy for load-order safety on strict Lisp targets (see unaryNotLevel note).
  P.lazy @@ (constant $
    P.bind @@ (asTerm composeLevel) @@ ("t0" ~>
      P.map @@ ("rest" ~> Lists.foldl (asTerm applyRev) (var "t0") (var "rest")) @@
        (P.many @@ pipeRhs)))
  where
    pipeRhs = P.bind @@ binaryOp "|>" @@ (constant $ asTerm composeLevel)
    applyRev = "x" ~> "f" ~>
      Positions.annotateApplicationSpan @@ var "f" @@ var "x"
        @@ Core.termApplication (Core.application (var "f") (var "x"))

-- | Composition band: '>>' (left-assoc), forward composition (#949): 'f >> g' ("f, then g") desugars to
-- 'functions.compose g f', and 'f >> g >> h' to 'compose h (compose g f)'. It binds tighter than the
-- pipeline, so 'x |> f >> g' is 'x |> (f >> g)', and looser than '||'. Next-tighter: or.
composeLevel :: TypedTermDefinition (Parser Term)
composeLevel = define "composeLevel" $
  doc "Parse '>>' (left-assoc): 'f >> g' = 'functions.compose g f' (forward composition)" $
  P.lazy @@ (constant $
    P.bind @@ (asTerm orLevel) @@ ("t0" ~>
      P.map @@ ("rest" ~> Lists.foldl (asTerm composeApply) (var "t0") (var "rest")) @@
        (P.many @@ composeRhs)))
  where
    composeRhs = P.bind @@ binaryOp ">>" @@ (constant $ asTerm orLevel)
    composeApply = "f" ~> "g" ~> opApply2 @@ string "hydra.core.lib.functions.compose" @@ var "g" @@ var "f"

-- | Parse a term (the full grammar, top-level entry point): the loosest operator band (pipeline),
-- which chains down through the operator precedence bands to application and the atoms. (Pre-#811
-- this was exactly 'applicationLevel'; Wave 2 inserted the operator bands between.)
term :: TypedTermDefinition (Parser Term)
term = define "term" $
  doc "Parse a full term: operator-precedence bands down to application of postfix-level terms" $
  P.lazy @@ (constant $ asTerm pipelineLevel)

-- | Like 'parseTerm', but keeps the source spans: every parsed node is wrapped in a span-only annotation layer
-- (see hydra.core.positions) recording the codepoint range [start, end) it was parsed from.
parseTermWithSpans :: TypedTermDefinition (String -> Either String Term)
parseTermWithSpans = define "parseTermWithSpans" $
  doc ("Parse a complete term from a string, keeping source spans as reserved annotations. Use"
    <> " hydra.core.positions.spanAtPath to resolve a SubtermPath to a span, and"
    <> " hydra.core.positions.stripSpans to recover the span-free term.") $
  "input" ~>
  match _ParseResult (P.runParser @@ (P.bind @@ whitespace @@ (constant $ asTerm term)) @@ var "input") Nothing [
    _ParseResult_success>>: "s" ~>
      "remainder" <~ Parsing.parseSuccessRemainder (var "s") $
      Logic.ifElse (Lists.isEmpty (Parsing.parseInputCodepoints $ var "remainder"))
        (Eithers.bind (checkNoStrayUnquotes @@ (Parsing.parseSuccessValue (var "s")))
          ("checked" ~> Eithers.map ("_" ~> finalizeNameLiterals @@ var "checked")
            (checkNoUnappliedChains @@ (finalizeNameLiterals @@ (Positions.stripComments @@ (Positions.stripSpans @@ var "checked"))))))
        (left (Positions.formatParseFailure @@ var "input" @@ (Parsing.parseInputOffset $ var "remainder") @@ string "trailing input after term")),
    _ParseResult_failure>>: "e" ~> left (Positions.formatParseFailure @@ var "input" @@ (Parsing.parseInputOffset $ Parsing.parseErrorRemainder $ var "e") @@ (Parsing.parseErrorMessage $ var "e"))]

-- | Run the term parser on a full input string, requiring all input to be consumed (after
-- trailing whitespace/comments). Returns the parse error message on failure or trailing input.
-- Strips both spans (per 'Positions.stripSpans') AND '#'-comment annotations (per
-- 'Positions.stripComments', #842) -- the comment-capture wiring in 'letTerm'/'lambdaTerm'/
-- 'caseTermField'/'caseSugarField' is shared with 'moduleParser's definition-body parsing, so a
-- bare term parsed through this entry point can pick up a 'comment' annotation too, and this is
-- the plain path, which must never let one survive.
parseTerm :: TypedTermDefinition (String -> Either String Term)
parseTerm = define "parseTerm" $
  doc "Parse a complete term from a string, requiring the parse to consume all input" $
  "input" ~>
  match _ParseResult (P.runParser @@ (P.bind @@ whitespace @@ (constant $ asTerm term)) @@ var "input") Nothing [
    _ParseResult_success>>: "s" ~>
      "remainder" <~ Parsing.parseSuccessRemainder (var "s") $
      Logic.ifElse (Lists.isEmpty (Parsing.parseInputCodepoints $ var "remainder"))
        (Eithers.bind (checkNoStrayUnquotes @@ (Positions.stripComments @@ (Positions.stripSpans @@ (Parsing.parseSuccessValue $ var "s"))))
          ("checked" ~> checkNoUnappliedChains @@ (finalizeNameLiterals @@ var "checked")))
        (left (Positions.formatParseFailure @@ var "input" @@ (Parsing.parseInputOffset $ var "remainder") @@ string "trailing input after term")),
    _ParseResult_failure>>: "e" ~> left (Positions.formatParseFailure @@ var "input" @@ (Parsing.parseInputOffset $ Parsing.parseErrorRemainder $ var "e") @@ (Parsing.parseErrorMessage $ var "e"))]

----------------------------------------------------------------------------------------------
-- Types

-- | Parse a typeFields block: '{' [typeField (',' typeField)*] '}', typeField ::=
-- ['##' doc comment line] name ':' type. A field's optional preceding '##' line (#711's
-- field-level readability layout: the printer emits a field's description, if any, as a '##'
-- comment on the line above the field, inside a 'description'-only '@{...}' annotation on the
-- field's TYPE -- see 'PrintCore.fieldTypeExpr'/'peelDescriptionAnnotation') is re-wrapped onto
-- the parsed field's type as that same annotation shape, so the round-trip is lossless.
--
-- This block's own '{'/','/'}' tokens deliberately do NOT use the ordinary 'typeKeyword'/'lexeme'
-- (which eats trailing '#'-comments as part of generic whitespace-skipping, per syntax.md #2.2) --
-- if they did, a field's '##' comment would already be consumed as throwaway whitespace by the
-- PRECEDING token before 'fieldDocComment' ever got a chance to see it. 'typeFieldsPunct' is a
-- local, non-comment-consuming lexeme variant used only here, so every other grammar production's
-- comment-skipping is untouched.
typeFieldsBlock :: TypedTerm (Parser [FieldType])
typeFieldsBlock =
  P.bind @@ (typeFieldsPunct @@ string "{") @@ (constant $
    P.bind @@ (sepEndBy @@ typeFieldParser @@ (typeFieldsPunct @@ string ",")) @@ ("flds" ~>
      P.bind @@ (typeFieldsPunct @@ string "}") @@ (constant $
        P.pure @@ var "flds")))
  where
    -- Non-comment-consuming lexeme: skip the keyword, then plain whitespace only (no '#' lines).
    typeFieldsPunct = "kw" ~>
      P.bind @@ (P.string_ @@ var "kw") @@ (constant $
        P.bind @@ plainWhitespace @@ (constant $ P.pure @@ var "kw"))
    plainWhitespace =
      P.map @@ ("_" ~> unit) @@ (P.many @@ (P.satisfy @@ ("c" ~> Chars.isSpace (var "c"))))
    -- An optional block of '##' lines, each '#' '#' ' '? (not newline)* plus its own trailing plain
    -- whitespace. The description is the lines joined with '\n', so a bare '##' line is a
    -- paragraph break (#878): the exact inverse of 'fieldTypeExpr's one '##' line per description line.
    fieldDocComment =
      P.map @@ ("lns" ~> Logic.ifElse (Lists.isEmpty (var "lns" :: TypedTerm [String]))
          nothing
          (just $ Strings.join (string "\n") (var "lns"))) @@
        (P.many @@ (
          P.bind @@ (P.char @@ int32 35) @@ (constant $    -- '#'
            P.bind @@ (P.char @@ int32 35) @@ (constant $    -- '#'
              P.bind @@ (P.optional @@ (P.char @@ int32 32)) @@ (constant $    -- optional ' '
                P.bind @@ (P.map @@ ("cs" ~> Strings.fromList (var "cs")) @@
                    (P.many @@ (P.satisfy @@ ("c" ~> Logic.not (Equality.equal (var "c") (int32 10)))))) @@ ("s" ~>
                  P.bind @@ plainWhitespace @@ (constant $
                    P.pure @@ var "s")))))))
    withDescription = "mdesc" ~> "t" ~> Optionals.match (var "mdesc") (var "t")
      ("d" ~> Core.typeAnnotated (Core.annotatedType (var "t")
        (Core.termMap (Maps.fromList (list [pair (Core.termVariable (Core.name $ string "description")) (Core.termLiteral $ Core.literalString (var "d"))])))))
    typeFieldParser =
      P.bind @@ fieldDocComment @@ ("mdesc" ~>
        P.bind @@ fieldName @@ ("fname" ~>
          P.bind @@ (typeFieldsPunct @@ string ":") @@ (constant $
            P.map @@ ("t" ~> Core.fieldType (var "fname") (withDescription @@ var "mdesc" @@ var "t")) @@ (P.lazy @@ (constant $ asTerm type_)))))

-- | Parse an 'angleType' suffix: '<' type '>', used by effect/list/optional/set type constructs.
angleType :: TypedTerm (Parser Type)
angleType =
  P.bind @@ (typeKeyword @@ string "<") @@ (constant $
    P.bind @@ (P.lazy @@ (constant $ asTerm type_)) @@ ("t" ~>
      P.bind @@ (typeKeyword @@ string ">") @@ (constant $
        P.pure @@ var "t")))

-- | Parse an atomicType: any type construct other than application/annotation/function (those
-- are built on top of this), plus parenthesized grouping and pairing.
typeAtom :: TypedTermDefinition (Parser Type)
typeAtom = define "typeAtom" $
  doc "Parse a tightest-level type: any construct other than application, annotation, or function" $
  typeAtomWith @@ (P.lazy @@ (constant $ asTerm postfixType))

-- | Parse a tightest-level type, reading the juxtaposed arguments of a type constructor keyword ('list T',
-- 'map K V', 'wrap T') with the given parser. 'typeAtom' passes 'postfixType'; a parameter position passes
-- 'boundedPostfixType', so that an annotation at the very end of a parameter's type is left for the parameter
-- (#857).
typeAtomWith :: TypedTermDefinition (Parser Type -> Parser Type)
typeAtomWith = define "typeAtomWith" $
  doc "Parse a tightest-level type, reading the juxtaposed arguments of a type constructor keyword with the given parser" $
  "arg" ~>
  P.map @@ ("spanned" ~> Positions.annotateTypeSpan @@ (Pairs.second $ var "spanned") @@ (Pairs.first $ var "spanned")) @@
   (P.spanned @@ (P.choice @@ list [
    P.map @@ ("lt" ~> Core.typeLiteral (var "lt")) @@ (asTerm literalTypeLit),
    effectT, eitherT, forallT, listT, mapT, optionalT, recordT, setT, unionT,
    P.bind @@ (typeKeyword @@ string "unit") @@ (constant $ P.pure @@ Core.typeUnit),
    P.bind @@ (typeKeyword @@ string "void") @@ (constant $ P.pure @@ Core.typeVoid),
    wrapT,
    parenOrPairType,
    P.map @@ ("n" ~> Core.typeVariable (var "n")) @@ (unquote @@ asTerm name),
    P.map @@ ("n" ~> Core.typeVariable (var "n")) @@ (asTerm name)]))
  where
    -- #857: each type constructor keyword takes its arguments either in angle brackets (the old form,
    -- 'list<T>', 'map<K, V>') or by juxtaposition at postfix level ('list T', 'map K V').
    typeArg = var "arg"
    unaryT kw build = P.bind @@ (typeKeyword @@ string kw) @@ (constant $
      P.map @@ ("t" ~> build (var "t")) @@ (P.alt @@ angleType @@ typeArg))
    effectT = unaryT "effect" Core.typeEffect
    listT = unaryT "list" Core.typeList
    optionalT = unaryT "optional" Core.typeOptional
    setT = unaryT "set" Core.typeSet
    binaryT kw build = P.bind @@ (typeKeyword @@ string kw) @@ (constant $
      P.alt
        @@ (P.bind @@ (typeKeyword @@ string "<") @@ (constant $
              P.bind @@ (P.lazy @@ (constant $ asTerm type_)) @@ ("a" ~>
                P.bind @@ (typeKeyword @@ string ",") @@ (constant $
                  P.bind @@ (P.lazy @@ (constant $ asTerm type_)) @@ ("b" ~>
                    P.bind @@ (typeKeyword @@ string ">") @@ (constant $
                      P.pure @@ build (var "a") (var "b")))))))
        @@ (P.bind @@ typeArg @@ ("a" ~>
              P.map @@ ("b" ~> build (var "a") (var "b")) @@ typeArg)))
    eitherT = binaryT "either" (\l r -> Core.typeEither (Core.eitherType l r))
    mapT = binaryT "map" (\k v -> Core.typeMap (Core.mapType k v))
    -- 'forall a, b, c. T' (or '∀a, b, c. T') desugars to the same nested Type.forall chain as 'forall a. forall b.
    -- forall c. T' (#711, consistent with typeScheme's '∀x,y,z.' multi-binder form); the AST is
    -- unchanged, only the surface syntax gains a comma-separated binder list. The left-fold over
    -- REVERSED binders mirrors 'typeSchemeToFType's identical nested-forall construction
    -- (Scoping.hs), so the leftmost binder ends up outermost.
    forallT = P.bind @@ forallKeyword @@ (constant $    -- '∀' or 'forall' (#857)
      P.bind @@ (sepEndBy1 @@ (asTerm binderName) @@ (typeKeyword @@ string ",")) @@ ("vs" ~>
        P.bind @@ (typeKeyword @@ string ".") @@ (constant $
          P.map @@ ("body" ~>
              Lists.foldl
                ("t" ~> "v" ~> Core.typeForall $ Core.forallType (var "v") (var "t"))
                (var "body")
                (Lists.reverse $ var "vs")) @@
            (P.lazy @@ (constant $ asTerm type_)))))
    recordT = P.bind @@ (typeKeyword @@ string "record") @@ (constant $ P.map @@ ("flds" ~> Core.typeRecord (var "flds")) @@ typeFieldsBlock)
    unionT = P.bind @@ (typeKeyword @@ string "union") @@ (constant $ P.map @@ ("flds" ~> Core.typeUnion (var "flds")) @@ typeFieldsBlock)
    -- #857: 'wrap T', like 'list T'. The old 'wrap(T)' is the same form, its argument a parenthesized type, so a
    -- following '@' annotates the argument: 'wrap (list X)@{a}' is wrap((list X)@{a}), as for 'list X@{a}'.
    wrapT = P.bind @@ (typeKeyword @@ string "wrap") @@ (constant $
      P.map @@ ("t" ~> Core.typeWrap (var "t")) @@ typeArg)
    parenOrPairType = P.bind @@ (typeKeyword @@ string "(") @@ (constant $
      P.bind @@ (P.lazy @@ (constant $ asTerm type_)) @@ ("t1" ~>
        P.alt
          @@ (P.bind @@ (typeKeyword @@ string ",") @@ (constant $
                P.bind @@ (P.lazy @@ (constant $ asTerm type_)) @@ ("t2" ~>
                  P.bind @@ (typeKeyword @@ string ")") @@ (constant $
                    P.pure @@ Core.typePair (Core.pairType (var "t1") (var "t2"))))))
          @@ (P.bind @@ (typeKeyword @@ string ")") @@ (constant $
                P.pure @@ var "t1"))))

-- | Parse the postfix level for types: a typeAtom, then zero or more trailing '@' annotation
-- suffixes (types have no '⟨⟩' type-application postfix of their own -- that notation belongs
-- to terms), left-chaining exactly like 'postfixTerm' (an annotated type is itself atomic-at-
-- this-level for the next suffix).
postfixType :: TypedTermDefinition (Parser Type)
postfixType = define "postfixType" $
  doc "Parse an atomic type followed by zero or more trailing '@annotation' suffixes" $
  P.bind @@ (asTerm typeAtom) @@ ("t0" ~>
    P.map @@ ("anns" ~> Lists.foldl applyTypeAnnotation (var "t0") (var "anns")) @@
      (P.many @@ (P.spanned @@ (asTerm annotSuffix))))

-- | Annotate a parsed type with a spanned '@' suffix. An annotated type spans from the start of the annotated
-- type to the end of the annotation.
applyTypeAnnotation :: TypedTerm (Type -> (Term, SourceSpan) -> Type)
applyTypeAnnotation = "t" ~> "ps" ~>
  "annotated" <~ Core.typeAnnotated (Core.annotatedType (var "t") (Pairs.first $ var "ps")) $
  Optionals.match (Positions.typeSpan @@ var "t") (var "annotated") ("ts" ~>
    Positions.annotateTypeSpan
      @@ (Parsing.sourceSpan (Parsing.sourceSpanStart $ var "ts") (Parsing.sourceSpanEnd $ Pairs.second $ var "ps"))
      @@ var "annotated")

-- | Like 'postfixType', for a parameter or result position in a signature (#857): an '@' suffix belongs to the
-- type only when the type continues after it, as decided by the given lookahead. Otherwise the suffix is left
-- unconsumed, so that a trailing '@{...}' annotates the parameter (or result) rather than its type. Juxtaposed
-- arguments of a type constructor keyword are read the same way, so that 'list int32 @{...}' at the end of a
-- parameter annotates the parameter, as it would if the annotation followed 'list<int32>'.
boundedPostfixType :: TypedTermDefinition (Parser () -> Parser Type)
boundedPostfixType = define "boundedPostfixType" $
  doc "Parse an atomic type followed by '@annotation' suffixes, each taken only when the given lookahead succeeds after it" $
  "cont" ~>
  P.bind @@ (typeAtomWith @@ (P.lazy @@ (constant $ boundedPostfixType @@ var "cont"))) @@ ("t0" ~>
    P.map @@ ("anns" ~> Lists.foldl applyTypeAnnotation (var "t0") (var "anns")) @@
      (P.many @@ (P.spanned @@ (P.try @@ (P.bind @@ (asTerm annotSuffix) @@ ("ann" ~>
        P.map @@ (constant $ var "ann") @@ var "cont"))))))

-- | Succeed, consuming nothing, iff the given parser succeeds at the current input (a positive lookahead).
followedBy :: TypedTermDefinition (Parser a -> Parser ())
followedBy = define "followedBy" $
  doc "Succeed, consuming nothing, iff the given parser succeeds at the current input" $
  "p" ~>
  Parsing.parser ("input" ~> match _ParseResult (unwrap _Parser @@ var "p" @@ var "input") Nothing [
    _ParseResult_success>>: constant $ Parsing.parseResultSuccess (Parsing.parseSuccess unit (var "input")),
    _ParseResult_failure>>: "e" ~>
      Parsing.parseResultFailure (Parsing.parseError (Parsing.parseErrorMessage $ var "e") (var "input"))])

-- | The lookahead after an '@' suffix in an application-level parameter position: the type continues when
-- another annotation or a further type argument follows.
applicationContinuation :: TypedTerm (Parser ())
applicationContinuation = P.alt
  @@ (followedBy @@ (P.char @@ int32 64))    -- '@'
  @@ (followedBy @@ asTerm typeAtom)

-- | The lookahead after an '@' suffix in a function-level parameter or result position: as for an
-- application-level position, or a function arrow follows.
functionContinuation :: TypedTerm (Parser ())
functionContinuation = P.alt
  @@ applicationContinuation
  @@ (followedBy @@ (symbolOrAscii 8594 "->"))    -- '→' or '->'

-- | Parse the application level for types (syntax.md #3 precedence 2): one postfix-level type,
-- then greedily more, left-folding into nested ApplicationType.
typeApplicationLevel :: TypedTerm (Parser Type)
typeApplicationLevel =
  P.bind @@ (asTerm postfixType) @@ ("t0" ~>
    P.map @@ ("rest" ~> Lists.foldl applyTypeApplication (var "t0") (var "rest")) @@
      (P.many @@ (asTerm postfixType)))

-- | 'typeApplicationLevel' for a parameter or result position, with 'boundedPostfixType' and the given lookahead.
boundedTypeApplicationLevel :: TypedTerm (Parser ()) -> TypedTerm (Parser Type)
boundedTypeApplicationLevel cont =
  P.bind @@ (boundedPostfixType @@ cont) @@ ("t0" ~>
    P.map @@ ("rest" ~> Lists.foldl applyTypeApplication (var "t0") (var "rest")) @@
      (P.many @@ (boundedPostfixType @@ cont)))

-- | Apply one parsed type to another, spanning both.
applyTypeApplication :: TypedTerm (Type -> Type -> Type)
applyTypeApplication = "f" ~> "a" ~>
  Positions.annotateTypeApplicationSpan @@ var "f" @@ var "a" @@ Core.typeApplication (Core.applicationType (var "f") (var "a"))

-- | Parse the function-arrow level for types (syntax.md #3 precedence 3): one application-level
-- type, then if '→' follows, recurse for the right side and build FunctionType -- right-
-- associative via ordinary recursive descent (no left-recursion risk on the right side). Named
-- 'typeFunctionLevel', not 'typeFunction', to avoid colliding with the Model constructor
-- typeFunction (FunctionType -> Type).
typeFunctionLevel :: TypedTermDefinition (Parser Type)
typeFunctionLevel = define "typeFunction" $
  doc "Parse a function type: application-level type, optionally followed by '→' and a recursive right side" $
  P.bind @@ typeApplicationLevel @@ ("dom" ~>
    P.alt
      @@ (P.bind @@ (symbolOrAscii 8594 "->") @@ (constant $    -- '→' or '->'
            P.map @@ ("cod" ~> mkFunctionType @@ var "dom" @@ var "cod") @@
              (P.lazy @@ (constant $ asTerm typeFunctionLevel))))
      @@ (P.pure @@ var "dom"))

-- | 'typeFunctionLevel' for a parameter or result position: the application levels on both sides of each arrow use
-- 'boundedPostfixType' with the given lookahead (#857).
boundedTypeFunction :: TypedTermDefinition (Parser () -> Parser Type)
boundedTypeFunction = define "boundedTypeFunction" $
  doc "Parse a function type in a parameter or result position, leaving a final '@' suffix for the parameter or result" $
  "cont" ~>
  P.bind @@ boundedTypeApplicationLevel (var "cont") @@ ("dom" ~>
    P.alt
      @@ (P.bind @@ (symbolOrAscii 8594 "->") @@ (constant $    -- '→' or '->'
            P.map @@ ("cod" ~> mkFunctionType @@ var "dom" @@ var "cod") @@
              (P.lazy @@ (constant $ boundedTypeFunction @@ var "cont"))))
      @@ (P.pure @@ var "dom"))

-- | Build a function type from a parsed domain and codomain, spanning both.
mkFunctionType :: TypedTerm (Type -> Type -> Type)
mkFunctionType = "d" ~> "c" ~>
  Positions.annotateTypeApplicationSpan @@ var "d" @@ var "c" @@ Core.typeFunction (Core.functionType (var "d") (var "c"))

-- | Parse a type application suffix on a term: '⟨' type '⟩', or ASCII 'f.<T>'. Exposed separately from
-- 'postfixTerm' since the application-term postfix loop needs to try this alongside '@'
-- annotation at the same precedence level.
typeApplicationSuffix :: TypedTermDefinition (Parser Type)
typeApplicationSuffix = define "typeApplicationSuffix" $
  doc "Parse a term-level type-application suffix: '⟨' type '⟩', or its ASCII form '.<' type '>' abutting the term (#857)" $
  P.alt
    @@ (P.bind @@ (lexeme @@ (P.char @@ int32 10216)) @@ (constant $    -- '⟨'
          P.bind @@ (P.lazy @@ (constant $ asTerm type_)) @@ ("t" ~>
            P.bind @@ (lexeme @@ (P.char @@ int32 10217)) @@ (constant $    -- '⟩'
              P.pure @@ var "t"))))
    -- ASCII form (#857 D2, Java style): '.<' abutting the term. No term or type begins with '<', and '.' has no
    -- other meaning after a term, so '<' and '>' are always comparison operators.
    @@ (P.try @@ (P.bind @@ abutting @@ (constant $
          P.bind @@ (lexeme @@ (P.string_ @@ string ".<")) @@ (constant $
            P.bind @@ (P.lazy @@ (constant $ asTerm type_)) @@ ("t" ~>
              P.bind @@ (lexeme @@ (P.char @@ int32 62)) @@ (constant $    -- '>'
                P.pure @@ var "t"))))))

-- | Parse an '@' annotation suffix (shared by terms and types): '@' term. The payload is an atomic term, per
-- syntax.md #3's note that larger payloads must be parenthesized by the writer. It takes no '@' suffix of its own,
-- so 'T@{a}@{b}' chains left as (T@{a})@{b} rather than annotating T with the payload '{a}@{b}' (#857).
annotSuffix :: TypedTermDefinition (Parser Term)
annotSuffix = define "annot" $
  doc "Parse a term-level or type-level '@' annotation suffix" $
  P.bind @@ (lexeme @@ (P.char @@ int32 64)) @@ (constant $    -- '@'
    asTerm atomicTerm)

-- | Parse a top-level type: the full function-arrow level.
topType :: TypedTermDefinition (Parser Type)
topType = define "topType" $
  doc "Parse a type at function-arrow precedence (the full type grammar)" $
  asTerm typeFunctionLevel

-- | Parse a type (the full grammar, top-level entry point).
type_ :: TypedTermDefinition (Parser Type)
type_ = define "type" $
  doc "Parse a full type" $
  asTerm typeFunctionLevel

-- | Run the type parser on a full input string, requiring all input to be consumed. The parsed type is
-- run through 'Positions.stripTypeSpans' to remove the source spans the parser attaches to every parsed type
-- (and to any term nested in an '@{...}' annotation), which a hand-built type never has; this keeps the
-- round-trip contract (#497, #711, #833).
parseType :: TypedTermDefinition (String -> Either String Type)
parseType = define "parseType" $
  doc "Parse a complete type from a string, requiring the parse to consume all input" $
  "input" ~>
  Eithers.map (asTerm Positions.stripTypeSpans) (parseTypeWithSpans @@ var "input")

-- | Like 'parseType', but keeps the source spans: every parsed type node is wrapped in a span-only annotation layer
-- (see hydra.core.positions) recording the codepoint range [start, end) it was parsed from.
parseTypeWithSpans :: TypedTermDefinition (String -> Either String Type)
parseTypeWithSpans = define "parseTypeWithSpans" $
  doc ("Parse a complete type from a string, keeping source spans as reserved annotations. Use"
    <> " hydra.core.positions.spanAtTypePath to resolve a SubtypePath to a span, and"
    <> " hydra.core.positions.stripTypeSpans to recover the span-free type.") $
  "input" ~>
  match _ParseResult (P.runParser @@ (P.bind @@ whitespace @@ (constant $ asTerm type_)) @@ var "input") Nothing [
    _ParseResult_success>>: "s" ~>
      "remainder" <~ Parsing.parseSuccessRemainder (var "s") $
      Logic.ifElse (Lists.isEmpty (Parsing.parseInputCodepoints $ var "remainder"))
        (right (Parsing.parseSuccessValue (var "s")))
        (left (Positions.formatParseFailure @@ var "input" @@ (Parsing.parseInputOffset $ var "remainder") @@ string "trailing input after type")),
    _ParseResult_failure>>: "e" ~> left (Positions.formatParseFailure @@ var "input" @@ (Parsing.parseInputOffset $ Parsing.parseErrorRemainder $ var "e") @@ (Parsing.parseErrorMessage $ var "e"))]

----------------------------------------------------------------------------------------------
-- Type schemes

-- | Parse a constraint: className typeVariable (e.g. 'ordering a'). The class name is read as a
-- bare name (a single name token, not the general dotted-greedy 'name' parser, since a
-- constraint's class name is immediately followed by its type-variable argument with no
-- separator other than whitespace).
constraint :: TypedTermDefinition (Parser (Name, Name))
constraint = define "constraint" $
  doc "Parse a type-class constraint: className typeVariable" $
  P.bind @@ (asTerm name) @@ ("cls" ~>
    P.map @@ ("v" ~> pair (var "cls") (var "v")) @@ (asTerm name))

-- | The keyword introducing a trailing constraint clause (#857 D4), e.g. '∀x. x → x → boolean where equality x'.
-- Kept in one place so the spelling can be switched (e.g. to 'with') without touching the grammar.
constraintClauseKeyword :: String
constraintClauseKeyword = "where"

-- | Parse an optional trailing constraint clause (#857 D4): the constraint-clause keyword followed by
-- 'className typeVariable' constraints separated by commas (a trailing comma is allowed). Yields the empty
-- list when there is no clause. The header form '(constraints) ⇒' stays accepted alongside it.
trailingConstraints :: TypedTerm (Parser [(Name, Name)])
trailingConstraints = P.alt
  @@ (P.bind @@ (termKeyword @@ string constraintClauseKeyword) @@ (constant $
        sepEndBy1 @@ (asTerm constraint) @@ (termKeyword @@ string ",")))
  @@ (P.pure @@ list ([] :: [TypedTerm (Name, Name)]))

-- | Succeed with the given value iff every trailing constraint names a type variable bound by the header;
-- otherwise fail, rather than silently dropping the constraint.
checkConstraintVars :: TypedTerm ([Name] -> [(Name, Name)] -> a -> Parser a)
checkConstraintVars = "vars" ~> "cs" ~> "x" ~>
  Logic.ifElse (Lists.isEmpty (Lists.filter
      ("p" ~> Logic.not (Sets.member (Pairs.second (var "p")) (Sets.fromList (var "vars")))) (var "cs")))
    (P.pure @@ var "x")
    (P.fail @@ (Strings.concat2 (string constraintClauseKeyword)
      (string " clause constrains a type variable not bound by the signature's header")))

-- | Add trailing constraints (#857 D4) to a term signature's type parameters.
withSignatureConstraints :: TypedTerm ([(Name, Name)] -> TermSignature -> TermSignature)
withSignatureConstraints = "cs" ~> "sig" ~> Typing.termSignature
  (Lists.map ("tp" ~> Typing.typeParameter (Typing.typeParameterName (var "tp"))
      (Lists.concat2 (Typing.typeParameterConstraints (var "tp"))
        (Lists.map ("p" ~> Core.typeClassConstraintSimple (Pairs.first (var "p")))
          (Lists.filter ("p" ~> Equality.equal (Pairs.second (var "p")) (Typing.typeParameterName (var "tp")))
            (var "cs")))))
    (Typing.termSignatureTypeParameters (var "sig")))
  (Typing.termSignatureParameters (var "sig"))
  (Typing.termSignatureResult (var "sig"))

-- | Add trailing constraints (#857 D4) to a type scheme's constraint map, merging classes per variable.
withSchemeConstraints :: TypedTerm ([(Name, Name)] -> TypeScheme -> TypeScheme)
withSchemeConstraints = "cs" ~> "ts" ~> Core.typeScheme
  (Core.typeSchemeVariables (var "ts"))
  (Core.typeSchemeBody (var "ts"))
  (Lists.foldl ("m" ~> "p" ~>
      Maps.insert (Pairs.second (var "p"))
        (Core.typeVariableConstraints (Sets.insert (Core.typeClassConstraintSimple (Pairs.first (var "p")))
          (Optionals.match (Maps.lookup (Pairs.second (var "p")) (var "m"))
            (Sets.empty :: TypedTerm (S.Set TypeClassConstraint))
            ("c" ~> Core.typeVariableConstraintsClasses (var "c")))))
        (var "m"))
    (Core.typeSchemeConstraints (var "ts"))
    (var "cs"))

-- | Parse a typeScheme: '∀' [binderName (',' binderName)*] '.' [schemeConstraints '⇒'] type, or
-- (when there are no type variables) a bare type with no '∀.' header at all -- mirroring
-- 'termSignature's identical convention (#711): a monomorphic type definition prints without the
-- superfluous header, so the parser must accept that form too.
typeScheme :: TypedTermDefinition (Parser TypeScheme)
typeScheme = define "typeScheme" $
  doc "Parse a type scheme: '∀' [binderName (',' binderName)*] '.' [constraints '⇒'] type, or a bare type with no '∀.' header when there are no type variables" $
  P.bind @@ (
    P.alt
      @@ (P.bind @@ (lexeme @@ (P.char @@ int32 8704)) @@ (constant $    -- '∀'
            P.bind @@ (sepEndBy @@ (asTerm binderName) @@ (lexeme @@ (P.char @@ int32 44))) @@ ("vars" ~>    -- ','
              P.bind @@ (lexeme @@ (P.char @@ int32 46)) @@ (constant $    -- '.'
                -- constraintsBlock and a parenthesized function-type body share a leading '(':
                -- wrap in 'try' so a failed constraints-block attempt (e.g. '(a → c) → ...', not a
                -- constraint list) rewinds cleanly instead of hard-failing the whole typeScheme (#711).
                P.bind @@ (P.optional @@ (P.try @@ constraintsBlock)) @@ ("mcs" ~>
                  P.map @@ ("body" ~> Core.typeScheme (var "vars") (var "body")
                      (Maps.fromList (Lists.map (asTerm toConstraintsEntry) (Optionals.withDefault (list ([] :: [TypedTerm (Name, Name)])) (var "mcs"))))) @@
                    (P.map @@ ("typ" ~> Positions.stripTypeSpans @@ var "typ") @@ (P.lazy @@ (constant $ asTerm type_))))))))
      -- No '∀' at all: a monomorphic scheme, equivalent to the '∀' branch with no variables and no
      -- constraints.
      @@ (P.map @@ ("body" ~> Core.typeScheme (list ([] :: [TypedTerm Name])) (var "body") (Maps.empty :: TypedTerm (M.Map Name TypeVariableConstraints))) @@
            (P.map @@ ("typ" ~> Positions.stripTypeSpans @@ var "typ") @@ (P.lazy @@ (constant $ asTerm type_)))))
  @@ ("sig0" ~> P.bind @@ trailingConstraints @@ ("wcs" ~>
    checkConstraintVars @@ (Core.typeSchemeVariables (var "sig0")) @@ var "wcs" @@ (withSchemeConstraints @@ var "wcs" @@ var "sig0")))
  where
    constraintsBlock =
      P.bind @@ (termKeyword @@ string "(") @@ (constant $
        P.bind @@ (sepEndBy1 @@ (asTerm constraint) @@ (termKeyword @@ string ",")) @@ ("cs" ~>
          P.bind @@ (termKeyword @@ string ")") @@ (constant $
            P.bind @@ (symbolOrAscii 8658 "=>") @@ (constant $    -- '⇒' or '=>'
              P.pure @@ var "cs"))))
    -- Group constraints by type variable: multiple (class, var) pairs sharing a var collapse
    -- into one TypeVariableConstraints with a multi-element classes set.
    toConstraintsEntry = "p" ~> pair (Pairs.second (var "p"))
      (Core.typeVariableConstraints (Sets.fromList (list [Core.typeClassConstraintSimple (Pairs.first (var "p"))])))

-- | Parse one unnamed position of a signature: an optional 'lazy' keyword (#800), an application-level type, and an
-- optional trailing '@{...}' annotation, which annotates the parameter rather than its type (#857; see
-- 'boundedPostfixType'). The result is an unnamed Parameter; the caller names it, or turns it into a Result.
parameterPosition :: TypedTermDefinition (Parser Parameter)
parameterPosition = define "parameterPosition" $
  doc "Parse one unnamed position of a signature: ['lazy'] application-level type, then an optional trailing '@{...}' giving the parameter's description and annotations" $
  P.bind @@ (P.optional @@ (typeKeyword @@ string "lazy")) @@ ("mlazy" ~>
    P.bind @@ (P.map @@ ("typ" ~> Positions.stripTypeSpans @@ var "typ") @@ boundedTypeApplicationLevel applicationContinuation) @@ ("t" ~>
      P.map @@ ("da" ~> Typing.parameter Phantoms.nothing
          (Pairs.first (var "da" :: TypedTerm (Maybe String, Maybe (M.Map Name Term))))
          (var "t")
          (Optionals.isGiven $ var "mlazy")
          (Pairs.second (var "da"))) @@
        (asTerm trailingAnnotations)))

-- | Parse an optional trailing '@{key = value, ...}' annotation on a parameter or result (#857), as (description,
-- other annotations). The 'description' key, whose value must be a string literal, goes to the description field;
-- the remaining entries, if any, are the annotations. No annotation gives (none, none).
trailingAnnotations :: TypedTermDefinition (Parser (Maybe String, Maybe (M.Map Name Term)))
trailingAnnotations = define "trailingAnnotations" $
  doc "Parse an optional trailing '@{key = value, ...}' annotation on a parameter or result, splitting out its description" $
  P.bind @@ (P.optional @@ (asTerm annotSuffix)) @@ ("mann" ~>
    Optionals.match (var "mann")
      (P.pure @@ pair (Phantoms.nothing :: TypedTerm (Maybe String)) (Phantoms.nothing :: TypedTerm (Maybe (M.Map Name Term))))
      ("ann" ~> match _Term (Positions.stripSpans @@ var "ann")
        (Just $ P.fail @@ string "a parameter or result annotation must be a map: @{key = value, ...}") [
        _Term_map>>: "m" ~>
          "entries" <~ Optionals.givens (Lists.map
            ("kv" ~> match _Term (Pairs.first (var "kv" :: TypedTerm (Term, Term)))
              (Just Phantoms.nothing) [
              _Term_variable>>: "k" ~> Phantoms.just (pair (var "k") (Pairs.second (var "kv")))])
            (Maps.toList (var "m" :: TypedTerm (M.Map Term Term)))) $
          Logic.ifElse (Logic.not (Equality.equal (Lists.length (var "entries")) (Maps.size (var "m"))))
            (P.fail @@ string "the keys of a parameter or result annotation must be names")
            ("anns" <~ (Maps.fromList (var "entries") :: TypedTerm (M.Map Name Term)) $
              "rest" <~ Maps.delete descriptionKey (var "anns") $
              "others" <~ Logic.ifElse (Maps.isEmpty (var "rest")) Phantoms.nothing (Phantoms.just (var "rest")) $
              Optionals.match (Maps.lookup descriptionKey (var "anns"))
                (P.pure @@ pair (Phantoms.nothing :: TypedTerm (Maybe String)) (var "others"))
                ("d" ~> match _Term (var "d")
                  (Just $ P.fail @@ string "the description of a parameter or result must be a string literal") [
                  _Term_literal>>: "lit" ~> match _Literal (var "lit")
                    (Just $ P.fail @@ string "the description of a parameter or result must be a string literal") [
                    _Literal_string>>: "s" ~> P.pure @@ pair (Phantoms.just (var "s")) (var "others")]]))]))
  where
    -- The annotation key lifted into a parameter's or result's description field (hydra.core.constants.keyDescription,
    -- spelled out here rather than adding a module dependency).
    descriptionKey = Core.name (string "description")

-- | Parse the arrow chain of a term signature (syntax.md #3 precedence 3, signature variant):
-- one 'parameterPosition', then if '→' follows, recurse for the right side --
-- right-associative, mirroring typeFunctionLevel, but gathering the parameter positions
-- alongside the final (result) position, instead of building a Type, since only a
-- term signature's Parameters (not Type.function) can carry a laziness flag (#800). Mirrors the
-- "peel" accumulator in Scoping.typeSchemeToTermSignature, but built directly during parsing
-- (right-associative recursion naturally yields the result type first, then each domain
-- prepended as recursion unwinds) rather than by peeling a pre-built Type afterward.
-- NOTE: must be a registered 'define'd TypedTermDefinition, NOT a bare TypedTerm, because it
-- self-references recursively below. AsTerm's instance for TypedTermDefinition converts the
-- self-reference to a lightweight TermVariable; the instance for a bare TypedTerm is 'id', which
-- would embed this term's entire (self-referencing) body inline at the recursive call site --
-- an infinite Haskell-level term graph that overflows the stack the instant anything traverses it
-- (discovered via #800's own stack-space-overflow failure in checkUndeclaredDependencies).
termSignatureArrowChain :: TypedTermDefinition (Parser ([Parameter], Parameter))
termSignatureArrowChain = define "termSignatureArrowChain" $
  doc "Parse the arrow chain of a term signature, gathering the unnamed parameter positions alongside the final (result) position" $
  P.bind @@ (asTerm parameterPosition) @@ ("dom" ~>
    P.alt
      @@ (P.bind @@ (symbolOrAscii 8594 "->") @@ (constant $    -- '→' or '->'
            P.map @@ ("rest" ~> pair
                (Lists.cons (var "dom") (Pairs.first (var "rest" :: TypedTerm ([Parameter], Parameter))))
                (Pairs.second (var "rest"))) @@
              (P.lazy @@ (constant $ asTerm termSignatureArrowChain))))
      @@ (P.pure @@ pair (list ([] :: [TypedTerm Parameter])) (var "dom")))

-- | Parse a term signature: '∀' [binderName (',' binderName)*] '.' [schemeConstraints '⇒']
-- arrow chain, where each parameter position (all but the last) may carry a 'lazy' keyword
-- (#800), setting that Parameter's isLazy. Value-parameter names are synthesized as
-- arg0, arg1, ..., mirroring Scoping.typeSchemeToTermSignature's convention -- this is the
-- parser counterpart used at term/primitive-definition sites (Parse/Packaging.hs), deliberately
-- bypassing the lossy TypeScheme->TermSignature bridge (Scoping.hs), which always defaults
-- isLazy to false. The header (vars/constraints) parsing is identical to typeScheme's.
termSignature :: TypedTermDefinition (Parser TermSignature)
termSignature = define "termSignature" $
  doc "Parse a term signature: either '∀' [binderName (',' binderName)*] '.' [constraints '⇒'] arrow chain, or (when there are no type variables) a bare arrow chain with no '∀.' header at all" $
  P.bind @@ (
    P.alt
      @@ (P.bind @@ forallKeyword @@ (constant $    -- '∀', or ASCII 'forall' in scheme position (#857)
            P.bind @@ (sepEndBy @@ (asTerm binderName) @@ (lexeme @@ (P.char @@ int32 44))) @@ ("vars" ~>    -- ','
              P.bind @@ (lexeme @@ (P.char @@ int32 46)) @@ (constant $    -- '.'
                -- 'try' needed here for the same reason as typeScheme's header (#711): a
                -- constraints block and a parenthesized parameter type (e.g. bimap's
                -- '(a → c) → ...') share a leading '(', so a failed constraints-block attempt
                -- must rewind, not hard-fail.
                P.bind @@ (P.optional @@ (P.try @@ constraintsBlock)) @@ ("mcs" ~>
                  sigFromVarsAndConstraints @@ var "vars" @@ var "mcs")))))
      -- No '∀' at all: a monomorphic signature, printed without the superfluous header (#711).
      -- Equivalent to the '∀' branch with no variables and no constraints.
      @@ (sigFromVarsAndConstraints @@ (list ([] :: [TypedTerm Name])) @@ Phantoms.nothing))
  @@ ("sig0" ~> P.bind @@ trailingConstraints @@ ("wcs" ~>
    checkConstraintVars @@ (Lists.map ("tp" ~> Typing.typeParameterName (var "tp")) (Typing.termSignatureTypeParameters (var "sig0"))) @@ var "wcs" @@ (withSignatureConstraints @@ var "wcs" @@ var "sig0")))
  where
    sigFromVarsAndConstraints = "vars" ~> "mcs" ~>
      "typeParams" <~ Lists.map
        ("v" ~> Typing.typeParameter (var "v")
          (Optionals.withDefault (list ([] :: [TypedTerm TypeClassConstraint]))
            (Maps.lookup (var "v" :: TypedTerm Name)
              (Maps.fromList (Lists.map (asTerm toTypeParamConstraintsEntry) (Optionals.withDefault (list ([] :: [TypedTerm (Name, Name)])) (var "mcs")))))))
        (var "vars") $
      P.map @@ ("chain" ~>
          -- The chain accumulator is already in forward (left-to-right, domain-first) order:
          -- each level of the right-associative recursion prepends its OWN (outer, earlier)
          -- domain onto the inner recursive result as it returns, so the leftmost-parsed
          -- domain ends up at the head of the list.
          "fwdParams" <~ Pairs.first (var "chain" :: TypedTerm ([Parameter], Parameter)) $
          "res" <~ Pairs.second (var "chain") $
          -- The synthesized names stay until every published host reads unnamed parameters (#857).
          -- TODO(#857): once 0.18.2 is published, leave the parameters unnamed here, together
          -- with Scoping.typeSchemeToTermSignature and the arg<i> exemption in checkParameterNameMismatch.
          "params" <~ Lists.zipWith
            ("i" ~> "p" ~> Typing.parameterWithName (var "p")
              (Phantoms.just $ Core.name $ Strings.concat2 (string "arg") (Literals.printInt32 (var "i"))))
            (Math.range (int32 0) (Lists.length $ var "fwdParams"))
            (var "fwdParams") $
          "result" <~ Typing.result (Typing.parameterDescription $ var "res") (Typing.parameterType $ var "res")
            (Typing.parameterAnnotations $ var "res") $
          Typing.termSignature (var "typeParams") (var "params") (var "result")) @@
        (asTerm termSignatureArrowChain)
    constraintsBlock =
      P.bind @@ (termKeyword @@ string "(") @@ (constant $
        P.bind @@ (sepEndBy1 @@ (asTerm constraint) @@ (termKeyword @@ string ",")) @@ ("cs" ~>
          P.bind @@ (termKeyword @@ string ")") @@ (constant $
            P.bind @@ (symbolOrAscii 8658 "=>") @@ (constant $    -- '⇒' or '=>'
              P.pure @@ var "cs"))))
    -- Map each type variable to its constraints, keyed by variable name. Mirrors typeScheme's own
    -- toConstraintsEntry/Maps.fromList pattern exactly, including its pre-existing limitation:
    -- multiple (class, var) pairs sharing a variable are not merged, since Maps.fromList keeps
    -- only the last entry per key -- out of scope for #800, which concerns 'lazy' only.
    toTypeParamConstraintsEntry = "p" ~> pair (Pairs.second (var "p"))
      (list [Core.typeClassConstraintSimple (Pairs.first (var "p"))])

-- | Parse a primitive's signature, in either of two forms. The curried form (#857 D3) is
-- ': [∀vars.[constraints⇒]] (name1: [lazy] type1) → [lazy] type2 → ... → resultType', where each parameter
-- may be named or not. The #837 form, still accepted, is '[∀vars.[constraints⇒]] (name1: [lazy] type1, ...) : resultType'
-- (#837 card 87, option A) -- a NAMED, parenthesized parameter list and an explicit result type,
-- rather than termSignature's bare arrow chain (which can only synthesize positional arg0/arg1
-- names). The header (type variables/constraints) parsing is identical to termSignature's; only
-- the value-parameter/result grammar differs. Parameter and result descriptions normally come from the
-- definition's '##' doc-comment '@param'/'@return' lines (attachPrimitiveSignatureDocs in Parse/Packaging.hs
-- fills them in afterward, by name/position). A trailing '@{...}' after a parameter's or the result's type
-- annotates that parameter or result (#857), and may also give a description, which a doc line overrides.
primitiveSignature :: TypedTermDefinition (Parser TermSignature)
primitiveSignature = define "primitiveSignature" $
  doc "Parse a primitive signature: ['∀' vars '.' [constraints '⇒']] '(' [name ':' ['lazy'] type (',' ...)] ')' ':' resultType (#837), or ':' ['∀' vars '.' [constraints '⇒']] followed by an arrow chain of named '(name: type)' or unnamed parameter types ending in the result type (#857), with an optional trailing 'where' clause" $
  -- The #837 form is tried first; the curried form (#857 D3) is introduced by ':' after the primitive's name.
  P.bind @@ (
    P.alt
      @@ (P.try @@ withHeader parenthesizedParams)
      @@ (P.bind @@ (termKeyword @@ string ":") @@ (constant $ withHeader curriedParams)))
  @@ ("sig0" ~> P.bind @@ trailingConstraints @@ ("wcs" ~>
    checkConstraintVars @@ (Lists.map ("tp" ~> Typing.typeParameterName (var "tp")) (Typing.termSignatureTypeParameters (var "sig0"))) @@ var "wcs" @@ (withSignatureConstraints @@ var "wcs" @@ var "sig0")))
  where
    -- The optional '∀vars. [constraints ⇒]' header, followed by the given value-parameter grammar.
    withHeader :: TypedTerm (Parser ([Parameter], Result)) -> TypedTerm (Parser TermSignature)
    withHeader valueParams = P.alt
      @@ (P.bind @@ forallKeyword @@ (constant $    -- '∀', or ASCII 'forall' in scheme position (#857)
            P.bind @@ (sepEndBy @@ (asTerm binderName) @@ (lexeme @@ (P.char @@ int32 44))) @@ ("vars" ~>    -- ','
              P.bind @@ (lexeme @@ (P.char @@ int32 46)) @@ (constant $    -- '.'
                P.bind @@ (P.optional @@ (P.try @@ constraintsBlock)) @@ ("mcs" ~>
                  sigFromVarsAndConstraints valueParams @@ var "vars" @@ var "mcs")))))
      @@ (sigFromVarsAndConstraints valueParams @@ (list ([] :: [TypedTerm Name])) @@ Phantoms.nothing)
    sigFromVarsAndConstraints :: TypedTerm (Parser ([Parameter], Result))
      -> TypedTerm ([Name] -> Maybe [(Name, Name)] -> Parser TermSignature)
    sigFromVarsAndConstraints valueParams = "vars" ~> "mcs" ~>
      "typeParams" <~ Lists.map
        ("v" ~> Typing.typeParameter (var "v")
          (Optionals.withDefault (list ([] :: [TypedTerm TypeClassConstraint]))
            (Maps.lookup (var "v" :: TypedTerm Name)
              (Maps.fromList (Lists.map (asTerm toTypeParamConstraintsEntry) (Optionals.withDefault (list ([] :: [TypedTerm (Name, Name)])) (var "mcs")))))))
        (var "vars") $
      P.map @@ ("pr" ~>
          Typing.termSignature (var "typeParams") (Pairs.first (var "pr" :: TypedTerm ([Parameter], Result)))
            (Pairs.second (var "pr"))) @@
        valueParams
    -- The #837 form: '(' [name ':' [lazy] type (',' ...)] ')' ':' resultType. Still accepted (#857).
    parenthesizedParams :: TypedTerm (Parser ([Parameter], Result))
    parenthesizedParams =
      P.bind @@ (termKeyword @@ string "(") @@ (constant $
        P.bind @@ (sepEndBy @@ namedParameter @@ (termKeyword @@ string ",")) @@ ("params" ~>
          P.bind @@ (termKeyword @@ string ")") @@ (constant $
            P.bind @@ (termKeyword @@ string ":") @@ (constant $
              P.bind @@ (P.map @@ ("typ" ~> Positions.stripTypeSpans @@ var "typ") @@ (boundedTypeFunction @@ functionContinuation)) @@ ("rt" ~>
                P.map @@ ("da" ~> pair (var "params")
                    (Typing.result (Pairs.first (var "da" :: TypedTerm (Maybe String, Maybe (M.Map Name Term))))
                      (var "rt") (Pairs.second (var "da")))) @@
                  (asTerm trailingAnnotations))))))
    -- The curried form (#857 D3): positions separated by arrows, each either a named '(name: [lazy] type)'
    -- or an unnamed '[lazy] type'. The last position is the result, which must be unnamed and strict.
    -- Unnamed positions give unnamed parameters, which primitive validation rejects (checkPrimitiveParameterNames).
    curriedParams :: TypedTerm (Parser ([Parameter], Result))
    curriedParams =
      P.bind @@ (P.sepBy1 @@ curriedPosition @@ (symbolOrAscii 8594 "->")) @@ ("positions" ~>    -- '→' or '->'
        Optionals.match (Lists.uncons (Lists.reverse (var "positions")))
          (P.fail @@ string "empty primitive signature")
          ("uc" ~>
            "res" <~ Pairs.first (var "uc") $
            Logic.ifElse (Logic.or (Optionals.isGiven (Typing.parameterName $ var "res")) (Typing.parameterIsLazy $ var "res"))
              (P.fail @@ string "the result of a primitive signature cannot be named or lazy")
              (P.pure @@ pair
                (Lists.reverse (Pairs.second (var "uc" :: TypedTerm (Parameter, [Parameter]))))
                (Typing.result (Typing.parameterDescription $ var "res") (Typing.parameterType $ var "res")
                  (Typing.parameterAnnotations $ var "res")))))
    -- One position of the curried form: a named '(name: [lazy] type [@{...}])', whose type is read at function level,
    -- or an unnamed 'parameterPosition'.
    curriedPosition :: TypedTerm (Parser Parameter)
    curriedPosition = P.alt
      @@ (P.try @@ (P.bind @@ (termKeyword @@ string "(") @@ (constant $
            P.bind @@ (asTerm binderName) @@ ("pname" ~>
              P.bind @@ (termKeyword @@ string ":") @@ (constant $
                P.bind @@ (P.optional @@ (typeKeyword @@ string "lazy")) @@ ("mlazy" ~>
                  P.bind @@ (P.map @@ ("typ" ~> Positions.stripTypeSpans @@ var "typ") @@ (boundedTypeFunction @@ functionContinuation)) @@ ("t" ~>
                    P.bind @@ (asTerm trailingAnnotations) @@ ("da" ~>
                      P.bind @@ (termKeyword @@ string ")") @@ (constant $
                        P.pure @@ Typing.parameter (Phantoms.just (var "pname"))
                          (Pairs.first (var "da" :: TypedTerm (Maybe String, Maybe (M.Map Name Term))))
                          (var "t")
                          (Optionals.isGiven (var "mlazy"))
                          (Pairs.second (var "da")))))))))))
      @@ (asTerm parameterPosition)
    -- A single 'name: [lazy] type [@{...}]' entry inside the parenthesized parameter list.
    namedParameter :: TypedTerm (Parser Parameter)
    namedParameter =
      P.bind @@ (asTerm binderName) @@ ("pname" ~>
        P.bind @@ (termKeyword @@ string ":") @@ (constant $
          P.map @@ ("p" ~> Typing.parameterWithName (var "p") (Phantoms.just (var "pname"))) @@
            (asTerm parameterPosition)))
    constraintsBlock =
      P.bind @@ (termKeyword @@ string "(") @@ (constant $
        P.bind @@ (sepEndBy1 @@ (asTerm constraint) @@ (termKeyword @@ string ",")) @@ ("cs" ~>
          P.bind @@ (termKeyword @@ string ")") @@ (constant $
            P.bind @@ (symbolOrAscii 8658 "=>") @@ (constant $    -- '⇒' or '=>'
              P.pure @@ var "cs"))))
    toTypeParamConstraintsEntry = "p" ~> pair (Pairs.second (var "p"))
      (list [Core.typeClassConstraintSimple (Pairs.first (var "p"))])

-- | Run the term-signature parser on a full input string, requiring all input to be consumed.
parseTermSignature :: TypedTermDefinition (String -> Either String TermSignature)
parseTermSignature = define "parseTermSignature" $
  doc "Parse a complete term signature from a string, requiring the parse to consume all input" $
  "input" ~>
  match _ParseResult (P.runParser @@ (P.bind @@ whitespace @@ (constant $ asTerm termSignature)) @@ var "input") Nothing [
    _ParseResult_success>>: "s" ~>
      "remainder" <~ Parsing.parseSuccessRemainder (var "s") $
      Logic.ifElse (Lists.isEmpty (Parsing.parseInputCodepoints $ var "remainder"))
        (right (Parsing.parseSuccessValue (var "s")))
        (left (Positions.formatParseFailure @@ var "input" @@ (Parsing.parseInputOffset $ var "remainder") @@ string "trailing input after term signature")),
    _ParseResult_failure>>: "e" ~> left (Positions.formatParseFailure @@ var "input" @@ (Parsing.parseInputOffset $ Parsing.parseErrorRemainder $ var "e") @@ (Parsing.parseErrorMessage $ var "e"))]

-- | Run the type-scheme parser on a full input string, requiring all input to be consumed.
parseTypeScheme :: TypedTermDefinition (String -> Either String TypeScheme)
parseTypeScheme = define "parseTypeScheme" $
  doc "Parse a complete type scheme from a string, requiring the parse to consume all input" $
  "input" ~>
  match _ParseResult (P.runParser @@ (P.bind @@ whitespace @@ (constant $ asTerm typeScheme)) @@ var "input") Nothing [
    _ParseResult_success>>: "s" ~>
      "remainder" <~ Parsing.parseSuccessRemainder (var "s") $
      Logic.ifElse (Lists.isEmpty (Parsing.parseInputCodepoints $ var "remainder"))
        (right (Parsing.parseSuccessValue (var "s")))
        (left (Positions.formatParseFailure @@ var "input" @@ (Parsing.parseInputOffset $ var "remainder") @@ string "trailing input after type scheme")),
    _ParseResult_failure>>: "e" ~> left (Positions.formatParseFailure @@ var "input" @@ (Parsing.parseInputOffset $ Parsing.parseErrorRemainder $ var "e") @@ (Parsing.parseErrorMessage $ var "e"))]
