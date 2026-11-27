{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Kernel.Terms.Parse.Core where

-- Standard imports for kernel terms modules (slightly modified for conflict avoidance)
import Hydra.Kernel hiding (literalType, map)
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
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([P.ns, Positions.ns, PrintCore.ns, Rewriting.ns] L.++ kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just
              "Parsers for hydra.core.model types, per docs/specification/syntax.md. The counterpart to hydra.core.print.model.")}
  where
   definitions = [
     toDefinition additiveLevel,
     toDefinition andLevel,
     toDefinition annotSuffix,
     toDefinition atomicTerm,
     toDefinition backtickedName,
     toDefinition bareNameSegmentChar,
     toDefinition binderName,
     toDefinition binding,
     toDefinition braceConstruct,
     toDefinition braceContent,
     toDefinition bracketEliminate,
     toDefinition caseSugarField,
     toDefinition caseSugarTerm,
     toDefinition caseTerm,
     toDefinition caseTermField,
     toDefinition comparisonLevel,
     toDefinition constraint,
     toDefinition decimalDigits,
     toDefinition doClause,
     toDefinition doTerm,
     toDefinition eitherTerm,
     toDefinition escapeHex4,
     toDefinition escapeHexDigit,
     toDefinition escapeHexDigitValue,
     toDefinition escapedChar,
     toDefinition floatSuffix,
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
     toDefinition numericLit,
     toDefinition optionalTerm,
     toDefinition orLevel,
     toDefinition pairPattern,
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
     toDefinition rawName,
     toDefinition recordPattern,
     toDefinition recordTerm,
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
     toDefinition type_,
     toDefinition typeApplicationSuffix,
     toDefinition typeAtom,
     toDefinition typeFunctionLevel,
     toDefinition typeKeyword,
     toDefinition typeScheme,
     toDefinition unaryNotLevel,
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
  doc "Compute the numeric value of a hex digit character code (0-15), or Nothing if not a hex digit" $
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
      @@ (P.try @@ (asTerm escapedChar))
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
      @@ (P.try @@ (asTerm escapedChar))
      @@ (P.satisfy @@ ("c" ~> Logic.and
            (Logic.not (Equality.equal (var "c") (int32 96)))
            (Logic.not (Equality.equal (var "c") (int32 92)))))

-- | Parse a name in a binder head (syntax.md #2.4 case 3): here a dot is structural (it
-- terminates the binder head), so a bare binder name must be a single dot-free segment --
-- UNLIKE 'name' above, which reads dotted names greedily. A reserved word is rejected in bare
-- form here too, for the same reason as 'name'.
binderName :: TypedTermDefinition (Parser Name)
binderName = define "binderName" $
  doc "Parse a binder-head name: a single dot-free bare segment, or a backtick-escaped name" $
  P.map @@ ("s" ~> Core.name (var "s")) @@ (P.alt @@ bareSegment @@ backtickedName)
  where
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

-- | Parse a '{' name '}' term-fields block of exactly one field, for 'inject'/'unwrap'/'wrap'.
oneFieldBlock :: TypedTerm (Parser Field)
oneFieldBlock =
  P.bind @@ (termKeyword @@ string "{") @@ (constant $
    P.bind @@ (asTerm name) @@ ("fname" ~>
      P.bind @@ (termKeyword @@ string "=") @@ (constant $
        P.bind @@ (P.lazy @@ (constant $ asTerm term)) @@ ("t" ~>
          P.bind @@ (termKeyword @@ string "}") @@ (constant $
            P.pure @@ Core.field (var "fname") (var "t"))))))

-- | Parse a termField ('name' '=' term) inside a termFields block.
termField :: TypedTermDefinition (Parser Field)
termField = define "termField" $
  doc "Parse a single term field: name '=' term" $
  P.bind @@ (asTerm name) @@ ("fname" ~>
    P.bind @@ (termKeyword @@ string "=") @@ (constant $
      P.map @@ ("t" ~> Core.field (var "fname") (var "t")) @@ (P.lazy @@ (constant $ asTerm term))))

-- | Parse a termFields block: '{' [termField (',' termField)*] '}'.
termFields :: TypedTermDefinition (Parser [Field])
termFields = define "termFields" $
  doc "Parse a brace-delimited, comma-separated list of term fields (possibly empty)" $
  P.bind @@ (termKeyword @@ string "{") @@ (constant $
    P.bind @@ (P.sepBy @@ (asTerm termField) @@ (termKeyword @@ string ",")) @@ ("flds" ~>
      P.bind @@ (termKeyword @@ string "}") @@ (constant $
        P.pure @@ var "flds")))

-- | Parse a 'name '(' name ')'' construct-head shared by case/inject/project/record/unwrap/wrap:
-- a keyword, then a parenthesized name.
parenName :: TypedTerm String -> TypedTerm (Parser Name)
parenName kw =
  P.bind @@ (termKeyword @@ kw) @@ (constant $
    P.bind @@ (termKeyword @@ string "(") @@ (constant $
      P.bind @@ (asTerm name) @@ ("n" ~>
        P.bind @@ (termKeyword @@ string ")") @@ (constant $
          P.pure @@ var "n"))))

-- | Parse a caseTerm: 'case' '(' name ')' termFields, with a trailing '_' field (if present)
-- extracted as the default handler (syntax.md #3: "the default handler, if present, appears
-- LAST as the wildcard field '_'").
caseTerm :: TypedTermDefinition (Parser Term)
caseTerm = define "caseTerm" $
  doc "Parse a case term: 'cases' '(' name ')' termFields, splitting off a trailing '_' default field" $
  P.bind @@ (parenName (string "cases")) @@ ("tname" ~>
    P.map @@ ("flds" ~>
      "isDefault" <~ ("f" ~> Equality.equal (Core.unName (Core.fieldName (var "f"))) (string "_")) $
      "defFields" <~ Lists.filter (var "isDefault") (var "flds") $
      "caseFields" <~ Lists.filter ("f" ~> Logic.not (var "isDefault" @@ var "f")) (var "flds") $
      "mdef" <~ Optionals.match (Lists.head (var "defFields")) nothing ("f" ~> just (Core.fieldTerm (var "f"))) $
      "alts" <~ Lists.map ("f" ~> Core.caseAlternative (Core.fieldName (var "f")) (Core.fieldTerm (var "f"))) (var "caseFields") $
      Core.termCases (Core.caseStatement (var "tname") (var "mdef") (var "alts"))) @@
    (P.bind @@ (termKeyword @@ string "{") @@ (constant $
      P.bind @@ (P.sepBy @@ (asTerm caseTermField) @@ (termKeyword @@ string ",")) @@ ("flds" ~>
        P.bind @@ (termKeyword @@ string "}") @@ (constant $
          P.pure @@ var "flds")))))

-- | Parse one field of a raw 'cases' block (#822): the wildcard default '_ = term', or an ordinary
-- termField. '_' is a reserved word and not a bare-name segment char, so it is matched as a literal
-- token (as in caseSugarField) rather than via 'name'; this keeps '_' out of record/other termFields.
caseTermField :: TypedTermDefinition (Parser Field)
caseTermField = define "caseTermField" $
  doc "Parse a raw cases field: '_' '=' term (default handler) or an ordinary term field (#822)" $
  P.choice @@ list [
    P.bind @@ (termKeyword @@ string "_") @@ (constant $
      P.bind @@ (termKeyword @@ string "=") @@ (constant $
        P.map @@ ("body" ~> Core.field (Core.name $ string "_") (var "body")) @@
          (P.lazy @@ (constant $ asTerm term)))),
    asTerm termField ]

-- | Parse one branch of the applied 'case' sugar (#809 Wave 2): 'name [binder] = body', or the
-- default '_ = body'. A branch with a binder desugars its handler to 'λbinder. body' (binding the
-- variant's payload); a branch without a binder keeps 'body' as-is (a handler is any term in the
-- underlying 'cases' form, so a nullary/unit variant maps to a plain value with no spurious lambda).
-- Yields the field 'name = handler'; the caller splits off a '_' field as the default.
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
    -- variant branch: 'name [binder] = body'
    P.bind @@ (asTerm name) @@ ("vname" ~>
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
-- parser sugar producing an ordinary Application of a Term.cases (the printer re-emits the
-- 'cases(...)' applied form, not this spelling). The scrutinee is parsed at postfix level, so a
-- compound scrutinee must be parenthesized: 'case T (f y) {...}'. A trailing '_' field becomes the
-- caseStatement default handler, mirroring 'caseTerm'. The 'case' keyword is free (#810 renamed the
-- raw case-statement keyword to 'cases'); this atom is tried after 'caseTerm' and under 'P.try' so
-- a variable merely beginning with 'case' (e.g. 'caseload', or a bare 'case') rewinds cleanly.
caseSugarTerm :: TypedTermDefinition (Parser Term)
caseSugarTerm = define "caseSugarTerm" $
  doc "Parse applied case sugar: 'case' TypeName scrutinee '{' branches '}', desugaring to an applied cases (#809)" $
  P.bind @@ (termKeyword @@ string "case") @@ (constant $
    P.bind @@ (asTerm name) @@ ("tname" ~>
      P.bind @@ (asTerm postfixTerm) @@ ("scrutinee" ~>
        P.bind @@ (termKeyword @@ string "{") @@ (constant $
          P.bind @@ (P.sepBy @@ (asTerm caseSugarField) @@ (termKeyword @@ string ",")) @@ ("flds" ~>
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
        P.bind @@ (P.sepBy1 @@ (asTerm doClause) @@ (termKeyword @@ string ",")) @@ ("clauses" ~>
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
  doc "Parse an either term: 'left' '(' term ')' or 'right' '(' term ')'" $
  P.choice @@ list [
    P.map @@ ("t" ~> Core.termEither (asTerm (left (var "t")))) @@ side (string "left"),
    P.map @@ ("t" ~> Core.termEither (asTerm (right (var "t")))) @@ side (string "right")]
  where
    side :: TypedTerm String -> TypedTerm (Parser Term)
    side kw = P.bind @@ (termKeyword @@ kw) @@ (constant $
      P.bind @@ (termKeyword @@ string "(") @@ (constant $
        P.bind @@ (P.lazy @@ (constant $ asTerm term)) @@ ("t" ~>
          P.bind @@ (termKeyword @@ string ")") @@ (constant $
            P.pure @@ var "t"))))

-- | Parse an injectTerm: 'inject' '(' name ')' termFields with exactly one field.
injectTerm :: TypedTermDefinition (Parser Term)
injectTerm = define "injectTerm" $
  doc "Parse an inject term: 'inject' '(' name ')' '{' name '=' term '}'" $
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
-- and destructure it in the body (parse-only).
lambdaTerm :: TypedTermDefinition (Parser Term)
lambdaTerm = define "lambdaTerm" $
  doc "Parse a lambda: 'λ' (pair|record)Pattern '.' term (#811), or 'λ' lamBinder (',' lamBinder)* '.' term (#711)" $
  P.bind @@ (lexeme @@ (P.char @@ int32 955)) @@ (constant $    -- 'λ'
    P.choice @@ list [
      P.try @@ pairLambda,       -- 'λ(x,y). b'  — starts with '(', distinct from a name
      P.try @@ recordLambda,     -- 'λName{a,b}. b' — name then '{'; P.try rewinds if no '{'
      multiBinderLambda])        -- 'λv[:t][, v2[:t2]]*. b'
  where
    -- 'λp1, p2. body' = 'λp1. λp2. body': comma-separated binders fold to a nested-lambda chain (#711).
    multiBinderLambda =
      P.bind @@ (P.sepBy1 @@ (asTerm lamBinder) @@ (lexeme @@ (P.char @@ int32 44))) @@ ("binders" ~>    -- ','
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
  doc "Parse a let: 'let' binding (',' binding)* 'in' term, or a pair/typed-record destructuring let (#811 Wave 3)" $
  P.bind @@ (termKeyword @@ string "let") @@ (constant $
    P.choice @@ list [
      P.try @@ pairLet,
      P.try @@ recordLet,
      plainLet])
  where
    inBody = P.bind @@ (termKeyword @@ string "in") @@ (constant $ P.lazy @@ (constant $ asTerm term))
    plainLet =
      P.bind @@ (P.sepBy1 @@ (asTerm binding) @@ (termKeyword @@ string ",")) @@ ("bs" ~>
        P.bind @@ (termKeyword @@ string "in") @@ (constant $
          P.map @@ ("body" ~> Core.termLet (Core.let_ (var "bs") (var "body"))) @@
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
    P.bind @@ (P.sepBy @@ (P.lazy @@ (constant $ asTerm term)) @@ (termKeyword @@ string ",")) @@ ("els" ~>
      P.bind @@ (termKeyword @@ string "]") @@ (constant $
        P.pure @@ Core.termList (var "els"))))

-- | Parse an optionalTerm: 'given' '(' term ')' | 'none'.
optionalTerm :: TypedTermDefinition (Parser Term)
optionalTerm = define "optionalTerm" $
  doc "Parse an optional term: 'given' '(' term ')' or 'none'" $
  P.choice @@ list [
    P.bind @@ (termKeyword @@ string "none") @@ (constant $ P.pure @@ Core.termOptional nothing),
    P.bind @@ (termKeyword @@ string "given") @@ (constant $
      P.bind @@ (termKeyword @@ string "(") @@ (constant $
        P.bind @@ (P.lazy @@ (constant $ asTerm term)) @@ ("t" ~>
          P.bind @@ (termKeyword @@ string ")") @@ (constant $
            P.pure @@ Core.termOptional (just (var "t"))))))]

-- | Parse a projectTerm: 'project' '(' name ')' '{' name '}'.
projectTerm :: TypedTermDefinition (Parser Term)
projectTerm = define "projectTerm" $
  doc "Parse a project term: 'project' '(' name ')' '{' name '}'" $
  P.bind @@ (parenName (string "project")) @@ ("tname" ~>
    P.bind @@ (termKeyword @@ string "{") @@ (constant $
      P.bind @@ (asTerm name) @@ ("fname" ~>
        P.bind @@ (termKeyword @@ string "}") @@ (constant $
          P.pure @@ Core.termProject (Core.projection (var "tname") (var "fname"))))))

-- | Parse a recordTerm: 'record' '(' name ')' termFields.
recordTerm :: TypedTermDefinition (Parser Term)
recordTerm = define "recordTerm" $
  doc "Parse a record term: 'record' '(' name ')' '{' [termField (',' termField)*] '}'" $
  P.bind @@ (parenName (string "record")) @@ ("tname" ~>
    P.map @@ ("flds" ~> Core.termRecord (Core.record (var "tname") (var "flds"))) @@ (asTerm termFields))

-- | Parse an unwrapTerm: 'unwrap' '(' name ')'.
unwrapTerm :: TypedTermDefinition (Parser Term)
unwrapTerm = define "unwrapTerm" $
  doc "Parse an unwrap term: 'unwrap' '(' name ')'" $
  P.map @@ ("n" ~> Core.termUnwrap (var "n")) @@ (parenName (string "unwrap"))

-- | Parse a wrapTerm: 'wrap' '(' name ')' '{' term '}'.
wrapTerm :: TypedTermDefinition (Parser Term)
wrapTerm = define "wrapTerm" $
  doc "Parse a wrap term: 'wrap' '(' name ')' '{' term '}'" $
  P.bind @@ (parenName (string "wrap")) @@ ("tname" ~>
    P.bind @@ (termKeyword @@ string "{") @@ (constant $
      P.bind @@ (P.lazy @@ (constant $ asTerm term)) @@ ("t" ~>
        P.bind @@ (termKeyword @@ string "}") @@ (constant $
          P.pure @@ Core.termWrap (Core.wrappedTerm (var "tname") (var "t"))))))

-- | Parse one entry of a nominal-construction-sugar field list (#809): either 'name = term', or a
-- bare 'name' abbreviating 'name = unit' (the bareword unit-field shorthand). Shared by the record
-- and injection sugar (both read as a field list; the record/injection distinction is resolved
-- later, against the schema graph, in the packaging pass).
sugarField :: TypedTermDefinition (Parser Field)
sugarField = define "sugarField" $
  doc "Parse a sugar field: 'name = term', or a bare 'name' abbreviating 'name = unit' (#809)" $
  P.bind @@ (asTerm name) @@ ("fname" ~>
    P.alt
      @@ (P.bind @@ (termKeyword @@ string "=") @@ (constant $
            P.map @@ ("t" ~> Core.field (var "fname") (var "t")) @@ (P.lazy @@ (constant $ asTerm term))))
      @@ (P.pure @@ Core.field (var "fname") Core.termUnit))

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
          P.try @@ (P.bind @@ (P.sepBy @@ (asTerm sugarField) @@ (termKeyword @@ string ",")) @@ ("flds" ~>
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
  doc "Parse nominal elimination sugar: 'Name[field]' (projection) or 'Name[]' (unwrap) (#809)" $
  P.bind @@ (asTerm rawName) @@ ("tname" ~>
    P.bind @@ (P.char @@ int32 91) @@ (constant $    -- '[', raw (must abut the name)
      P.bind @@ whitespace @@ (constant $
        P.choice @@ list [
          -- '[]' ⇒ unwrap
          P.bind @@ (termKeyword @@ string "]") @@ (constant $
            P.pure @@ Core.termUnwrap (var "tname")),
          -- '[' name ']' ⇒ projection
          P.bind @@ (asTerm name) @@ ("fname" ~>
            P.bind @@ (termKeyword @@ string "]") @@ (constant $
              P.pure @@ Core.termProject (Core.projection (var "tname") (var "fname"))))])))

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
    -- (e.g. 'caseload', or a bare 'case' — 'case' is unreserved) rewinds to the name fallback below.
    P.try @@ (asTerm caseSugarTerm),
    P.try @@ (asTerm doTerm),
    P.try @@ (asTerm eitherTerm),
    P.try @@ (asTerm injectTerm),
    asTerm lambdaTerm,
    P.try @@ (asTerm letTerm),
    asTerm listTerm,
    P.map @@ ("l" ~> Core.termLiteral (var "l")) @@ (asTerm literalLit),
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
    -- 'Λa,b.body' desugars to the same nested-type-lambda chain as 'Λa.Λb.body' (#711, same
    -- multi-binder treatment as λ/forall/∀).
    typeLambdaTermParser =
      P.bind @@ (lexeme @@ (P.char @@ int32 923)) @@ (constant $    -- 'Λ'
        P.bind @@ (P.sepBy1 @@ (asTerm binderName) @@ (lexeme @@ (P.char @@ int32 44))) @@ ("vs" ~>    -- ','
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
-- forms are reserved for other syntax ('Person/name' is projection, 'f<int32>' is type application), so
-- 'a/b' and 'a<b' never parse as operators. Under 'P.try', a token without the required whitespace fails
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
    P.bind @@ (asTerm orLevel) @@ ("t0" ~>
      P.map @@ ("rest" ~> Lists.foldl (asTerm applyRev) (var "t0") (var "rest")) @@
        (P.many @@ pipeRhs)))
  where
    pipeRhs = P.bind @@ binaryOp "|>" @@ (constant $ asTerm orLevel)
    applyRev = "x" ~> "f" ~>
      Positions.annotateApplicationSpan @@ var "f" @@ var "x"
        @@ Core.termApplication (Core.application (var "f") (var "x"))

-- | Parse a term (the full grammar, top-level entry point): the loosest operator band (pipeline),
-- which chains down through the operator precedence bands to application and the atoms. (Pre-#811
-- this was exactly 'applicationLevel'; Wave 2 inserted the operator bands between.)
term :: TypedTermDefinition (Parser Term)
term = define "term" $
  doc "Parse a full term: operator-precedence bands down to application of postfix-level terms" $
  asTerm pipelineLevel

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
        (right (Parsing.parseSuccessValue (var "s")))
        (left (Positions.formatParseFailure @@ var "input" @@ (Parsing.parseInputOffset $ var "remainder") @@ string "trailing input after term")),
    _ParseResult_failure>>: "e" ~> left (Positions.formatParseFailure @@ var "input" @@ (Parsing.parseInputOffset $ Parsing.parseErrorRemainder $ var "e") @@ (Parsing.parseErrorMessage $ var "e"))]

-- | Run the term parser on a full input string, requiring all input to be consumed (after
-- trailing whitespace/comments). Returns the parse error message on failure or trailing input.
parseTerm :: TypedTermDefinition (String -> Either String Term)
parseTerm = define "parseTerm" $
  doc "Parse a complete term from a string, requiring the parse to consume all input" $
  "input" ~>
  match _ParseResult (P.runParser @@ (P.bind @@ whitespace @@ (constant $ asTerm term)) @@ var "input") Nothing [
    _ParseResult_success>>: "s" ~>
      "remainder" <~ Parsing.parseSuccessRemainder (var "s") $
      Logic.ifElse (Lists.isEmpty (Parsing.parseInputCodepoints $ var "remainder"))
        (right (Positions.stripSpans @@ (Parsing.parseSuccessValue $ var "s")))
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
    P.bind @@ (P.sepBy @@ typeFieldParser @@ (typeFieldsPunct @@ string ",")) @@ ("flds" ~>
      P.bind @@ (typeFieldsPunct @@ string "}") @@ (constant $
        P.pure @@ var "flds")))
  where
    -- Non-comment-consuming lexeme: skip the keyword, then plain whitespace only (no '#' lines).
    typeFieldsPunct = "kw" ~>
      P.bind @@ (P.string_ @@ var "kw") @@ (constant $
        P.bind @@ plainWhitespace @@ (constant $ P.pure @@ var "kw"))
    plainWhitespace =
      P.map @@ ("_" ~> unit) @@ (P.many @@ (P.satisfy @@ ("c" ~> Chars.isSpace (var "c"))))
    -- An optional '## text' line (plus its own trailing plain whitespace, so multiple consecutive
    -- '##' lines -- not expected from this printer, but not disallowed either -- don't each need
    -- their own separate skip): '#' '#' ' '? (not newline)* , consumed only up to end of line.
    fieldDocComment =
      P.optional @@ (
        P.bind @@ (P.char @@ int32 35) @@ (constant $    -- '#'
          P.bind @@ (P.char @@ int32 35) @@ (constant $    -- '#'
            P.bind @@ (P.optional @@ (P.char @@ int32 32)) @@ (constant $    -- optional ' '
              P.bind @@ (P.map @@ ("cs" ~> Strings.fromList (var "cs")) @@
                  (P.many @@ (P.satisfy @@ ("c" ~> Logic.not (Equality.equal (var "c") (int32 10)))))) @@ ("s" ~>
                P.bind @@ plainWhitespace @@ (constant $
                  P.pure @@ var "s"))))))
    withDescription = "mdesc" ~> "t" ~> Optionals.match (var "mdesc") (var "t")
      ("d" ~> Core.typeAnnotated (Core.annotatedType (var "t")
        (Core.termMap (Maps.fromList (list [pair (Core.termVariable (Core.name $ string "description")) (Core.termLiteral $ Core.literalString (var "d"))])))))
    typeFieldParser =
      P.bind @@ fieldDocComment @@ ("mdesc" ~>
        P.bind @@ (asTerm name) @@ ("fname" ~>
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
  P.map @@ ("spanned" ~> Positions.annotateTypeSpan @@ (Pairs.second $ var "spanned") @@ (Pairs.first $ var "spanned")) @@
   (P.spanned @@ (P.choice @@ list [
    P.map @@ ("lt" ~> Core.typeLiteral (var "lt")) @@ (asTerm literalTypeLit),
    effectT, eitherT, forallT, listT, mapT, optionalT, recordT, setT, unionT,
    P.bind @@ (typeKeyword @@ string "unit") @@ (constant $ P.pure @@ Core.typeUnit),
    P.bind @@ (typeKeyword @@ string "void") @@ (constant $ P.pure @@ Core.typeVoid),
    wrapT,
    parenOrPairType,
    P.map @@ ("n" ~> Core.typeVariable (var "n")) @@ (asTerm name)]))
  where
    effectT = P.bind @@ (typeKeyword @@ string "effect") @@ (constant $ P.map @@ ("t" ~> Core.typeEffect (var "t")) @@ angleType)
    listT = P.bind @@ (typeKeyword @@ string "list") @@ (constant $ P.map @@ ("t" ~> Core.typeList (var "t")) @@ angleType)
    optionalT = P.bind @@ (typeKeyword @@ string "optional") @@ (constant $ P.map @@ ("t" ~> Core.typeOptional (var "t")) @@ angleType)
    setT = P.bind @@ (typeKeyword @@ string "set") @@ (constant $ P.map @@ ("t" ~> Core.typeSet (var "t")) @@ angleType)
    eitherT = P.bind @@ (typeKeyword @@ string "either") @@ (constant $
      P.bind @@ (typeKeyword @@ string "<") @@ (constant $
        P.bind @@ (P.lazy @@ (constant $ asTerm type_)) @@ ("l" ~>
          P.bind @@ (typeKeyword @@ string ",") @@ (constant $
            P.bind @@ (P.lazy @@ (constant $ asTerm type_)) @@ ("r" ~>
              P.bind @@ (typeKeyword @@ string ">") @@ (constant $
                P.pure @@ Core.typeEither (Core.eitherType (var "l") (var "r"))))))))
    mapT = P.bind @@ (typeKeyword @@ string "map") @@ (constant $
      P.bind @@ (typeKeyword @@ string "<") @@ (constant $
        P.bind @@ (P.lazy @@ (constant $ asTerm type_)) @@ ("k" ~>
          P.bind @@ (typeKeyword @@ string ",") @@ (constant $
            P.bind @@ (P.lazy @@ (constant $ asTerm type_)) @@ ("v" ~>
              P.bind @@ (typeKeyword @@ string ">") @@ (constant $
                P.pure @@ Core.typeMap (Core.mapType (var "k") (var "v"))))))))
    -- 'forall a, b, c. T' desugars to the same nested Type.forall chain as 'forall a. forall b.
    -- forall c. T' (#711, consistent with typeScheme's '∀x,y,z.' multi-binder form); the AST is
    -- unchanged, only the surface syntax gains a comma-separated binder list. The left-fold over
    -- REVERSED binders mirrors 'typeSchemeToFType's identical nested-forall construction
    -- (Scoping.hs), so the leftmost binder ends up outermost.
    forallT = P.bind @@ (typeKeyword @@ string "forall") @@ (constant $
      P.bind @@ (P.sepBy1 @@ (asTerm binderName) @@ (typeKeyword @@ string ",")) @@ ("vs" ~>
        P.bind @@ (typeKeyword @@ string ".") @@ (constant $
          P.map @@ ("body" ~>
              Lists.foldl
                ("t" ~> "v" ~> Core.typeForall $ Core.forallType (var "v") (var "t"))
                (var "body")
                (Lists.reverse $ var "vs")) @@
            (P.lazy @@ (constant $ asTerm type_)))))
    recordT = P.bind @@ (typeKeyword @@ string "record") @@ (constant $ P.map @@ ("flds" ~> Core.typeRecord (var "flds")) @@ typeFieldsBlock)
    unionT = P.bind @@ (typeKeyword @@ string "union") @@ (constant $ P.map @@ ("flds" ~> Core.typeUnion (var "flds")) @@ typeFieldsBlock)
    wrapT = P.bind @@ (typeKeyword @@ string "wrap") @@ (constant $
      P.bind @@ (typeKeyword @@ string "(") @@ (constant $
        P.bind @@ (P.lazy @@ (constant $ asTerm type_)) @@ ("t" ~>
          P.bind @@ (typeKeyword @@ string ")") @@ (constant $
            P.pure @@ Core.typeWrap (var "t")))))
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
    P.map @@ ("anns" ~> Lists.foldl (asTerm applyAnn) (var "t0") (var "anns")) @@
      (P.many @@ (P.spanned @@ (asTerm annotSuffix))))
  where
    -- An annotated type spans from the start of the annotated type to the end of the annotation.
    applyAnn = "t" ~> "ps" ~>
      "annotated" <~ Core.typeAnnotated (Core.annotatedType (var "t") (Pairs.first $ var "ps")) $
      Optionals.match (Positions.typeSpan @@ var "t") (var "annotated") ("ts" ~>
        Positions.annotateTypeSpan
          @@ (Parsing.sourceSpan (Parsing.sourceSpanStart $ var "ts") (Parsing.sourceSpanEnd $ Pairs.second $ var "ps"))
          @@ var "annotated")

-- | Parse the application level for types (syntax.md #3 precedence 2): one postfix-level type,
-- then greedily more, left-folding into nested ApplicationType.
typeApplicationLevel :: TypedTerm (Parser Type)
typeApplicationLevel =
  P.bind @@ (asTerm postfixType) @@ ("t0" ~>
    P.map @@ ("rest" ~> Lists.foldl (asTerm applyLeft) (var "t0") (var "rest")) @@
      (P.many @@ (asTerm postfixType)))
  where
    applyLeft = "f" ~> "a" ~>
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
      @@ (P.bind @@ (lexeme @@ (P.char @@ int32 8594)) @@ (constant $    -- '→'
            P.map @@ ("cod" ~> mkFunctionType @@ var "dom" @@ var "cod") @@
              (P.lazy @@ (constant $ asTerm typeFunctionLevel))))
      @@ (P.pure @@ var "dom"))
  where
    mkFunctionType = "d" ~> "c" ~>
      Positions.annotateTypeApplicationSpan @@ var "d" @@ var "c" @@ Core.typeFunction (Core.functionType (var "d") (var "c"))

-- | Parse a type application suffix on a term: '⟨' type '⟩'. Exposed separately from
-- 'postfixTerm' since the application-term postfix loop needs to try this alongside '@'
-- annotation at the same precedence level.
typeApplicationSuffix :: TypedTermDefinition (Parser Type)
typeApplicationSuffix = define "typeApplicationSuffix" $
  doc "Parse a term-level type-application suffix: '⟨' type '⟩'" $
  P.bind @@ (lexeme @@ (P.char @@ int32 10216)) @@ (constant $    -- '⟨'
    P.bind @@ (P.lazy @@ (constant $ asTerm type_)) @@ ("t" ~>
      P.bind @@ (lexeme @@ (P.char @@ int32 10217)) @@ (constant $    -- '⟩'
        P.pure @@ var "t")))

-- | Parse an '@' annotation suffix (shared by terms and types): '@' term. The payload is parsed
-- at the tightest (postfix) level, per syntax.md #3's note that larger payloads must be
-- parenthesized by the writer.
annotSuffix :: TypedTermDefinition (Parser Term)
annotSuffix = define "annot" $
  doc "Parse a term-level or type-level '@' annotation suffix" $
  P.bind @@ (lexeme @@ (P.char @@ int32 64)) @@ (constant $    -- '@'
    asTerm postfixTerm)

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

-- | Parse a typeScheme: '∀' [binderName (',' binderName)*] '.' [schemeConstraints '⇒'] type, or
-- (when there are no type variables) a bare type with no '∀.' header at all -- mirroring
-- 'termSignature's identical convention (#711): a monomorphic type definition prints without the
-- superfluous header, so the parser must accept that form too.
typeScheme :: TypedTermDefinition (Parser TypeScheme)
typeScheme = define "typeScheme" $
  doc "Parse a type scheme: '∀' [binderName (',' binderName)*] '.' [constraints '⇒'] type, or a bare type with no '∀.' header when there are no type variables" $
  P.alt
    @@ (P.bind @@ (lexeme @@ (P.char @@ int32 8704)) @@ (constant $    -- '∀'
          P.bind @@ (P.sepBy @@ (asTerm binderName) @@ (lexeme @@ (P.char @@ int32 44))) @@ ("vars" ~>    -- ','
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
          (P.map @@ ("typ" ~> Positions.stripTypeSpans @@ var "typ") @@ (P.lazy @@ (constant $ asTerm type_))))
  where
    constraintsBlock =
      P.bind @@ (termKeyword @@ string "(") @@ (constant $
        P.bind @@ (P.sepBy1 @@ (asTerm constraint) @@ (termKeyword @@ string ",")) @@ ("cs" ~>
          P.bind @@ (termKeyword @@ string ")") @@ (constant $
            P.bind @@ (lexeme @@ (P.char @@ int32 8658)) @@ (constant $    -- '⇒'
              P.pure @@ var "cs"))))
    -- Group constraints by type variable: multiple (class, var) pairs sharing a var collapse
    -- into one TypeVariableConstraints with a multi-element classes set.
    toConstraintsEntry = "p" ~> pair (Pairs.second (var "p"))
      (Core.typeVariableConstraints (Sets.fromList (list [Core.typeClassConstraintSimple (Pairs.first (var "p"))])))

-- | Parse one element of a term-signature arrow chain: an optional 'lazy' keyword (#800) followed
-- by an application-level type, yielding (isLazy, type).
lazyTypeApplicationLevel :: TypedTerm (Parser (Bool, Type))
lazyTypeApplicationLevel =
  P.bind @@ (P.optional @@ (typeKeyword @@ string "lazy")) @@ ("mlazy" ~>
    P.map @@ ("t" ~> pair (Optionals.isGiven $ var "mlazy") (var "t")) @@
      (P.map @@ ("typ" ~> Positions.stripTypeSpans @@ var "typ") @@ (asTerm typeApplicationLevel)))

-- | Parse the arrow chain of a term signature (syntax.md #3 precedence 3, signature variant):
-- one '[lazy] application-level type', then if '→' follows, recurse for the right side --
-- right-associative, mirroring typeFunctionLevel, but gathering (isLazy, type) parameter pairs
-- in REVERSE order alongside the final result type, instead of building a Type, since only a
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
termSignatureArrowChain :: TypedTermDefinition (Parser ([(Bool, Type)], Type))
termSignatureArrowChain = define "termSignatureArrowChain" $
  doc "Parse the arrow chain of a term signature, gathering (isLazy, type) parameter pairs alongside the final result type" $
  P.bind @@ (asTerm lazyTypeApplicationLevel) @@ ("dom" ~>
    P.alt
      @@ (P.bind @@ (lexeme @@ (P.char @@ int32 8594)) @@ (constant $    -- '→'
            P.map @@ ("rest" ~> pair
                (Lists.cons (var "dom") (Pairs.first (var "rest" :: TypedTerm ([(Bool, Type)], Type))))
                (Pairs.second (var "rest"))) @@
              (P.lazy @@ (constant $ asTerm termSignatureArrowChain))))
      @@ (P.pure @@ pair (list ([] :: [TypedTerm (Bool, Type)])) (Pairs.second (var "dom"))))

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
  P.alt
    @@ (P.bind @@ (lexeme @@ (P.char @@ int32 8704)) @@ (constant $    -- '∀'
          P.bind @@ (P.sepBy @@ (asTerm binderName) @@ (lexeme @@ (P.char @@ int32 44))) @@ ("vars" ~>    -- ','
            P.bind @@ (lexeme @@ (P.char @@ int32 46)) @@ (constant $    -- '.'
              -- 'try' needed here for the same reason as typeScheme's header (#711): a
              -- constraints block and a parenthesized parameter type (e.g. bimap's
              -- '(a → c) → ...') share a leading '(', so a failed constraints-block attempt
              -- must rewind, not hard-fail.
              P.bind @@ (P.optional @@ (P.try @@ constraintsBlock)) @@ ("mcs" ~>
                sigFromVarsAndConstraints @@ var "vars" @@ var "mcs")))))
    -- No '∀' at all: a monomorphic signature, printed without the superfluous header (#711).
    -- Equivalent to the '∀' branch with no variables and no constraints.
    @@ (sigFromVarsAndConstraints @@ (list ([] :: [TypedTerm Name])) @@ Phantoms.nothing)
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
          "fwdParams" <~ Pairs.first (var "chain" :: TypedTerm ([(Bool, Type)], Type)) $
          "resultType" <~ Pairs.second (var "chain") $
          -- Build Parameters with synthetic names arg0, arg1, ... via a (length-1)-indexed
          -- fold, since there is no DSL `range` helper -- same idiom as
          -- Scoping.typeSchemeToTermSignature.
          "params" <~ Lists.reverse (Pairs.first $ Lists.foldl
            ("acc" ~> "item" ~>
              "pairAcc" <~ Pairs.first (var "acc") $
              "i" <~ Pairs.second (var "acc") $
              pair
                (Lists.cons
                  (Typing.parameter
                    (Core.name $ Strings.concat (list [string "arg", Literals.printInt32 (var "i")]))
                    Phantoms.nothing
                    (Pairs.second (var "item" :: TypedTerm (Bool, Type)))
                    (Pairs.first (var "item")))
                  (var "pairAcc"))
                (Math.add (var "i") (int32 1)))
            (pair (list ([] :: [TypedTerm Parameter])) (int32 0))
            (var "fwdParams")) $
          "result" <~ Typing.result Phantoms.nothing (var "resultType") $
          Typing.termSignature (var "typeParams") (var "params") (var "result")) @@
        (asTerm termSignatureArrowChain)
    constraintsBlock =
      P.bind @@ (termKeyword @@ string "(") @@ (constant $
        P.bind @@ (P.sepBy1 @@ (asTerm constraint) @@ (termKeyword @@ string ",")) @@ ("cs" ~>
          P.bind @@ (termKeyword @@ string ")") @@ (constant $
            P.bind @@ (lexeme @@ (P.char @@ int32 8658)) @@ (constant $    -- '⇒'
              P.pure @@ var "cs"))))
    -- Map each type variable to its constraints, keyed by variable name. Mirrors typeScheme's own
    -- toConstraintsEntry/Maps.fromList pattern exactly, including its pre-existing limitation:
    -- multiple (class, var) pairs sharing a variable are not merged, since Maps.fromList keeps
    -- only the last entry per key -- out of scope for #800, which concerns 'lazy' only.
    toTypeParamConstraintsEntry = "p" ~> pair (Pairs.second (var "p"))
      (list [Core.typeClassConstraintSimple (Pairs.first (var "p"))])

-- | Parse a primitive's signature: '[∀vars.[constraints⇒]] (name1: [lazy] type1, ...) : resultType'
-- (#837 card 87, option A) -- a NAMED, parenthesized parameter list and an explicit result type,
-- rather than termSignature's bare arrow chain (which can only synthesize positional arg0/arg1
-- names). The header (type variables/constraints) parsing is identical to termSignature's; only
-- the value-parameter/result grammar differs. Parameter and result descriptions are NOT parsed
-- here -- they come from the definition's '##' doc-comment '@param'/'@return' lines instead
-- (attachPrimitiveSignatureDocs in Parse/Packaging.hs fills them in afterward, by name/position).
primitiveSignature :: TypedTermDefinition (Parser TermSignature)
primitiveSignature = define "primitiveSignature" $
  doc "Parse a primitive signature: ['∀' vars '.' [constraints '⇒']] '(' [name ':' ['lazy'] type (',' ...)] ')' ':' resultType (#837)" $
  P.alt
    @@ (P.bind @@ (lexeme @@ (P.char @@ int32 8704)) @@ (constant $    -- '∀'
          P.bind @@ (P.sepBy @@ (asTerm binderName) @@ (lexeme @@ (P.char @@ int32 44))) @@ ("vars" ~>    -- ','
            P.bind @@ (lexeme @@ (P.char @@ int32 46)) @@ (constant $    -- '.'
              P.bind @@ (P.optional @@ (P.try @@ constraintsBlock)) @@ ("mcs" ~>
                sigFromVarsAndConstraints @@ var "vars" @@ var "mcs")))))
    @@ (sigFromVarsAndConstraints @@ (list ([] :: [TypedTerm Name])) @@ Phantoms.nothing)
  where
    sigFromVarsAndConstraints = "vars" ~> "mcs" ~>
      "typeParams" <~ Lists.map
        ("v" ~> Typing.typeParameter (var "v")
          (Optionals.withDefault (list ([] :: [TypedTerm TypeClassConstraint]))
            (Maps.lookup (var "v" :: TypedTerm Name)
              (Maps.fromList (Lists.map (asTerm toTypeParamConstraintsEntry) (Optionals.withDefault (list ([] :: [TypedTerm (Name, Name)])) (var "mcs")))))))
        (var "vars") $
      P.bind @@ (termKeyword @@ string "(") @@ (constant $
        P.bind @@ (P.sepBy @@ (asTerm namedParameter) @@ (termKeyword @@ string ",")) @@ ("params" ~>
          P.bind @@ (termKeyword @@ string ")") @@ (constant $
            P.bind @@ (termKeyword @@ string ":") @@ (constant $
              P.map @@ ("resultType" ~>
                  "result" <~ Typing.result Phantoms.nothing (var "resultType") $
                  Typing.termSignature (var "typeParams") (var "params") (var "result")) @@
                (P.map @@ ("typ" ~> Positions.stripTypeSpans @@ var "typ") @@ (asTerm topType))))))
    -- A single 'name: [lazy] type' entry inside the parenthesized parameter list.
    namedParameter =
      P.bind @@ (asTerm binderName) @@ ("pname" ~>
        P.bind @@ (termKeyword @@ string ":") @@ (constant $
          P.map @@ ("lt" ~> Typing.parameter (var "pname") Phantoms.nothing
              (Pairs.second (var "lt" :: TypedTerm (Bool, Type))) (Pairs.first (var "lt"))) @@
            (asTerm lazyTypeApplicationLevel)))
    constraintsBlock =
      P.bind @@ (termKeyword @@ string "(") @@ (constant $
        P.bind @@ (P.sepBy1 @@ (asTerm constraint) @@ (termKeyword @@ string ",")) @@ ("cs" ~>
          P.bind @@ (termKeyword @@ string ")") @@ (constant $
            P.bind @@ (lexeme @@ (P.char @@ int32 8658)) @@ (constant $    -- '⇒'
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
