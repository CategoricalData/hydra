-- | Round-trip test cases for the textual syntax (#497/#710), focused on term-signature printing
-- and parsing (hydra.core.print.model's termSignature / hydra.core.parse.core's termSignature).
module Hydra.Sources.Test.Syntax where

-- Standard imports for shallow DSL tests
import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                 as Testing
import Hydra.Sources.Kernel.Types.All
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core          as Core
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms      as Phantoms hiding ((++))
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms         as Terms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types         as T
import qualified Hydra.Core.Dsl.Typing       as Typing
import qualified Hydra.Sources.Test.TestGraph as TestGraph
import qualified Hydra.Sources.Test.TestTerms as TestTerms
import qualified Hydra.Sources.Test.TestTypes as TestTypes
import qualified Data.List                    as L
import qualified Data.Map                     as M
import qualified Data.Set                     as S

import qualified Hydra.Core.Dsl.Lib.Eithers  as Eithers
import qualified Hydra.Core.Dsl.Lib.Lists    as Lists
import qualified Hydra.Core.Dsl.Lib.Sets     as Sets
import qualified Hydra.Core.Dsl.Lib.Literals as LibLiterals
import qualified Hydra.Core.Dsl.Lib.Maps     as Maps
import qualified Hydra.Core.Dsl.Lib.Optionals as Optionals
import qualified Hydra.Core.Dsl.Lib.Strings  as Strings
import qualified Hydra.Core.Dsl.Paths        as Paths
import qualified Hydra.Core.Dsl.Packaging     as Packaging
import qualified Hydra.Sources.Kernel.Terms.Print.Core as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Print.Packaging as PrintPackaging
import qualified Hydra.Sources.Kernel.Terms.Parse.Core as ParseCore
import qualified Hydra.Sources.Kernel.Terms.Parse.Packaging as ParsePackaging
import qualified Hydra.Sources.Kernel.Terms.Positions as Positions

import Hydra.Core.Testing


ns :: ModuleName
ns = ModuleName "hydra.core.test.syntax"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> ([TestGraph.ns, PrintCore.ns, PrintPackaging.ns, ParseCore.ns, ParsePackaging.ns, Positions.ns] ++ kernelTypesModuleNames),
            moduleMetadata = descriptionMetadata ((Just "Round-trip test cases for the textual syntax"))}
  where
    definitions = [
      Phantoms.toDefinition allTests,
      Phantoms.toDefinition annotationRoundtripGroup,
      Phantoms.toDefinition commentPreservationGroup,
      Phantoms.toDefinition corpusRoundtripGroup,
      Phantoms.toDefinition destructuringSugarGroup,
      Phantoms.toDefinition doSugarGroup,
      Phantoms.toDefinition forallMultiBinderGroup,
      Phantoms.toDefinition keywordPrefixedVariableGroup,
      Phantoms.toDefinition lambdaMultiBinderGroup,
      Phantoms.toDefinition lazyParameterRoundtripGroup,
      Phantoms.toDefinition mapSetLiteralGroup,
      Phantoms.toDefinition missingImportAliasGroup,
      Phantoms.toDefinition moduleAliasGroup,
      Phantoms.toDefinition multiLineDocCommentGroup,
      Phantoms.toDefinition nameLiteralGroup,
      Phantoms.toDefinition nominalSugarGroup,
      Phantoms.toDefinition operatorPrintGroup,
      Phantoms.toDefinition operatorSugarGroup,
      Phantoms.toDefinition optionalFieldOmissionGroup,
      Phantoms.toDefinition parameterAnnotationGroup,
      Phantoms.toDefinition parseModulesGroup,
      Phantoms.toDefinition precedenceGroup,
      Phantoms.toDefinition primitiveProvisionGroup,
      Phantoms.toDefinition primitiveSignatureSyntaxGroup,
      Phantoms.toDefinition quotationGroup,
      Phantoms.toDefinition sourcePositionGroup,
      Phantoms.toDefinition sourceSpanGroup,
      Phantoms.toDefinition spacedHeadGroup,
      Phantoms.toDefinition syntaxRevisionGroup,
      Phantoms.toDefinition termDocCommentGroup,
      Phantoms.toDefinition typeAndErrorCornersGroup,
      Phantoms.toDefinition typeSourceSpanGroup,
      Phantoms.toDefinition unqualifiedNamesGroup]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

allTests :: TypedTermDefinition TestGroup
allTests = define "allTests" $
    doc "Test cases for the textual syntax (#497/#710)" $
    Testing.testGroup (string "textual syntax") nothing (list subgroups) (list ([] :: [TypedTerm TestCaseWithMetadata]))
  where
    subgroups = [annotationRoundtripGroup, commentPreservationGroup, corpusRoundtripGroup, destructuringSugarGroup,
                 doSugarGroup, forallMultiBinderGroup, keywordPrefixedVariableGroup, lambdaMultiBinderGroup,
                 lazyParameterRoundtripGroup,
                 mapSetLiteralGroup, missingImportAliasGroup, moduleAliasGroup, multiLineDocCommentGroup, nameLiteralGroup,
                 nominalSugarGroup,
                 operatorPrintGroup, operatorSugarGroup, optionalFieldOmissionGroup, parameterAnnotationGroup, parseModulesGroup,
                 precedenceGroup, primitiveProvisionGroup, primitiveSignatureSyntaxGroup, quotationGroup, sourceSpanGroup, sourcePositionGroup,
                 spacedHeadGroup, syntaxRevisionGroup, termDocCommentGroup, typeAndErrorCornersGroup, typeSourceSpanGroup, unqualifiedNamesGroup]

-- | Print a term signature, then parse the printed text back, and show the round-tripped
-- signature. Compares against the original signature's own printed form, so the test both
-- confirms the 'lazy' keyword is emitted (via the printed text matching the expected string
-- elsewhere) and that it survives the round trip (parameterIsLazy flags intact).
signatureRoundtripTest :: String -> TypedTerm TermSignature -> TypedTerm TestCaseWithMetadata
signatureRoundtripTest testName sig = universalCase testName actual expected
  where
    printed = PrintCore.termSignature @@ sig
    actual = Eithers.either
      (Phantoms.lambda "e" $ Phantoms.var "e")
      (Phantoms.lambda "sig2" $ PrintCore.termSignature @@ Phantoms.var "sig2")
      (ParseCore.parseTermSignature @@ printed)
    expected = printed

-- | Print a term signature and compare against an exact expected string -- pins the 'lazy'
-- keyword's exact placement (#800), unlike signatureRoundtripTest which only self-compares.
signaturePrintTest :: String -> TypedTerm TermSignature -> String -> TypedTerm TestCaseWithMetadata
signaturePrintTest testName sig expectedStr = universalCase testName
  (PrintCore.termSignature @@ sig)
  (Phantoms.string expectedStr)

-- | A parameter with no laziness marking.
strictParam :: String -> TypedTerm Type -> TypedTerm Parameter
strictParam n ty = Typing.parameter (just $ Core.name $ Phantoms.string n) nothing ty false nothing

-- | A parameter marked lazy (#800): the position's value is passed thunked at call sites in
-- hosts that distinguish strict from lazy evaluation.
lazyParam :: String -> TypedTerm Type -> TypedTerm Parameter
lazyParam n ty = Typing.parameter (just $ Core.name $ Phantoms.string n) nothing ty true nothing

sigOf :: [TypedTerm Name] -> [TypedTerm Parameter] -> TypedTerm Type -> TypedTerm TermSignature
sigOf typeVars params resultTy = Typing.termSignature
  (Phantoms.list $ (\v -> Typing.typeParameter v (Phantoms.list ([] :: [TypedTerm TypeClassConstraint]))) <$> typeVars)
  (Phantoms.list params)
  (Typing.result nothing resultTy nothing)

-- | ifElse's signature (hydra.core.lib.logic.ifElse): boolean -> lazy t -> lazy t -> t. Both
-- branches (positions 1, 2) are lazy; the condition (position 0) is strict. The original gap
-- this issue (#800) was discovered against -- validated directly per the issue's request.
ifElseSignature :: TypedTerm TermSignature
ifElseSignature = sigOf [Core.name $ Phantoms.string "x"]
  [strictParam "p" T.boolean, lazyParam "t" (T.variable "x"), lazyParam "f" (T.variable "x")]
  (T.variable "x")

-- | findWithDefault's signature (hydra.core.lib.maps.findWithDefault): the default value
-- (position 0) is lazy, evaluated only when the key is absent.
findWithDefaultSignature :: TypedTerm TermSignature
findWithDefaultSignature = sigOf [Core.name $ Phantoms.string "k", Core.name $ Phantoms.string "v"]
  [lazyParam "def" (T.variable "v"), strictParam "key" (T.variable "k"),
   strictParam "m" (T.apply (T.apply (T.variable "Map") (T.variable "k")) (T.variable "v"))]
  (T.variable "v")

-- | optionals.match's signature (hydra.core.lib.optionals.match): the default value
-- (position 1) is lazy, evaluated only when the optional is none.
optionalsMatchSignature :: TypedTerm TermSignature
optionalsMatchSignature = sigOf [Core.name $ Phantoms.string "x", Core.name $ Phantoms.string "y"]
  [strictParam "m" (T.optional $ T.variable "x"), lazyParam "def" (T.variable "y"),
   strictParam "f" (T.function (T.variable "x") (T.variable "y"))]
  (T.variable "y")

-- | A signature with no lazy parameters at all -- confirms the 'lazy' keyword is absent when
-- no parameter needs it (no spurious markers).
noLazyParamsSignature :: TypedTerm TermSignature
noLazyParamsSignature = sigOf [Core.name $ Phantoms.string "x"]
  [strictParam "p" T.boolean, strictParam "q" (T.variable "x")]
  (T.variable "x")

lazyParameterRoundtripGroup :: TypedTermDefinition TestGroup
lazyParameterRoundtripGroup = define "lazyParameterRoundtripGroup" $
  doc "Round-trip and exact-print test cases for lazy parameter syntax (#800)" $
  Testing.testGroup (string "lazy parameter syntax") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    signaturePrintTest "ifElse: lazy then/else branches print with 'lazy' keyword"
      ifElseSignature
      "\8704x. boolean \8594 lazy x \8594 lazy x \8594 x",

    signatureRoundtripTest "ifElse: lazy then/else branches round-trip" ifElseSignature,

    signaturePrintTest "findWithDefault: lazy default value prints with 'lazy' keyword"
      findWithDefaultSignature
      "\8704k, v. lazy v \8594 k \8594 Map k v \8594 v",

    signatureRoundtripTest "findWithDefault: lazy default value round-trips" findWithDefaultSignature,

    signaturePrintTest "optionals.match: lazy default value prints with 'lazy' keyword"
      optionalsMatchSignature
      "\8704x, y. optional x \8594 lazy y \8594 (x \8594 y) \8594 y",

    signatureRoundtripTest "optionals.match: lazy default value round-trips" optionalsMatchSignature,

    signaturePrintTest "no lazy parameters: no 'lazy' keyword appears"
      noLazyParamsSignature
      "\8704x. boolean \8594 x \8594 x",

    signatureRoundtripTest "no lazy parameters: round-trips cleanly" noLazyParamsSignature])

-- | Empty-map vs. empty-set literal disambiguation (#711/#842): '{}' is reserved for the empty
-- SET (syntax.md #3/'braceContent's grammar: nonempty braces are a map exactly when entries
-- contain a top-level '='; '{}' is the empty set; '{=}' is the empty map). Printing an empty
-- TermMap as '{}' (indistinguishable from an empty TermSet) made an empty-map annotation payload
-- -- e.g. 'mapTermEmpty' in Test/Checking/Advanced.hs's 'annotationsInComplexContextsTests' --
-- round-trip back as a TermSet, not a TermMap, failing inference on the reparsed test module
-- ("cannot unify map<Name, t> with set<t>", #837's flipped-regen finding). Fixed in
-- 'PrintCore.term''s '_Term_map' case to special-case the empty map as '{=}'.
mapSetLiteralGroup :: TypedTermDefinition TestGroup
mapSetLiteralGroup = define "mapSetLiteralGroup" $
  doc "Empty-map vs. empty-set literal printing/round-trip (#711/#842)" $
  Testing.testGroup (string "map/set literal disambiguation") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    termPrintTest "empty map prints as 'map{}' (#857 R7)"
      (Core.termMap (Maps.empty :: TypedTerm (M.Map Term Term)))
      "map{}",

    termRoundtripTest "empty map round-trips to a map, not a set" (Core.termMap (Maps.empty :: TypedTerm (M.Map Term Term))),

    termPrintTest "nonempty map prints as 'map{k = v}' (#857 R7)"
      (Core.termMap $ Maps.fromList $ Phantoms.list [Phantoms.pair (strT "k") (strT "v")])
      "map{\"k\" = \"v\"}",

    termRoundtripTest "nonempty map round-trips" (Core.termMap $ Maps.fromList $ Phantoms.list [Phantoms.pair (strT "k") (strT "v")]),

    termPrintTest "empty set prints as 'set{}' (#857 R7)"
      (Core.termSet (Sets.empty :: TypedTerm (S.Set Term)))
      "set{}",

    termRoundtripTest "empty set round-trips to a set, not a map" (Core.termSet (Sets.empty :: TypedTerm (S.Set Term)))])

-- | Parse a module and render either the error string or the FIRST primitive definition's
-- requirement/recommendation provision name found (the empty string if it has none) --
-- for 'primitiveProvisionQualificationTest' (#711/#837).
firstProvisionNameText :: String -> TypedTerm String
firstProvisionNameText src = Eithers.either
  (Phantoms.lambda "e" $ Phantoms.var "e")
  (Phantoms.lambda "m" $
    "defs" <~ Packaging.moduleDefinitions (Phantoms.var "m") $
    "metas" <~ Optionals.givens (Lists.map ("d" ~> match _Definition (Phantoms.var "d") Nothing [
        _Definition_primitive>>: "pd" ~> Packaging.primitiveDefinitionMetadata (Phantoms.var "pd")]) (Phantoms.var "defs" :: TypedTerm [Definition])) $
    Optionals.match (Lists.head (var "metas" :: TypedTerm [EntityMetadata])) (Phantoms.string "") ("em" ~>
      "provs" <~ Packaging.entityMetadataProvisions (var "em") $
      Optionals.match (Lists.head (var "provs" :: TypedTerm [Provision])) (Phantoms.string "") ("p" ~>
        Core.unName $ Packaging.provisionName (var "p"))))
  (ParsePackaging.parseModule @@ (Phantoms.string src))

-- | A primitive's '@requirement' provision name must qualify as '<module>.<primitive>.<name>'
-- (matching dist/json's convention -- e.g.
-- 'hydra.core.lib.effects.apply.appliesEffectfulFunctionToEffectfulArgument'), not the generic
-- '<module>.<name>' 'parseProvisionLine' alone can produce without knowing which primitive the
-- doc comment belongs to (#711/#837).
primitiveProvisionQualificationTest :: TypedTerm TestCaseWithMetadata
primitiveProvisionQualificationTest = universalCase
  "a primitive's @requirement provision name qualifies as '<module>.<primitive>.<name>' (#711/#837)"
  (firstProvisionNameText (L.intercalate "\n" [
    "module test.prov",
    "",
    "## A test primitive.",
    "##",
    "## @requirement appliesThing: the thing is applied",
    "primitive apply (arg: int32) : int32"]))
  (Phantoms.string "test.prov.apply.appliesThing")

precedenceGroup :: TypedTermDefinition TestGroup
precedenceGroup = define "precedenceGroup" $
  doc "Precedence and associativity corners of the textual syntax (syntax.md §3, #711). Expected strings are hand-computed from the spec (unverified until run)" $
  Testing.testGroup (string "precedence corners") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    termPrintStringTest "precedence: prefix ! is looser than application: !f x is !(f x)"
      "!f x" "!(f x)",
    termPrintStringTest "precedence: prefix ! is tighter than *: !a * b is (not a) * b"
      "!a * b" "!a * b",
    termPrintStringTest "precedence: double negation prints with parentheses"
      "!!a" "!(!a)",
    termPrintStringTest "precedence: comparisons are left-associative on input: a < b == c is (a < b) == c"
      "a < b == c" "(a < b) == c",
    termPrintStringTest "precedence: a pipeline's right side may be an operator expression, printed prefix when over-applied"
      "x |> f + g" "hydra.core.lib.math.add f g x",
    termPrintStringTest "precedence: a lambda body extends over an operator expression"
      "λx. x + 1:int32" "λx. x + 1:int32",
    termPrintStringTest "precedence: a keyword constructor's argument is one postfix term: left f x is (left f) x"
      "left f x" "(left f) x",
    termPrintStringTest "precedence: a postfix annotation belongs to the keyword argument: left x@m is left (x@m)"
      "left x@m" "left (x@m)",
    termPrintStringTest "precedence: an annotated function applies to its argument without parentheses"
      "(f@m) x" "f@m x",
    termPrintStringTest "precedence: type applications chain left and bind tighter than application"
      "(f x)⟨a⟩⟨b⟩ y" "(f x)⟨a⟩⟨b⟩ y"])

primitiveProvisionGroup :: TypedTermDefinition TestGroup
primitiveProvisionGroup = define "primitiveProvisionGroup" $
  doc "Primitive '@requirement'/'@recommendation' provision-name qualification (#711/#837)" $
  Testing.testGroup (string "primitive provision qualification") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    primitiveProvisionQualificationTest])

-- | Parse the given text as a module and render either the error string or the module re-printed
-- -- a text -> module -> text round trip, for 'primitiveSignatureSyntaxTest' and similar whole-
-- definition syntax tests (#837 card 87). Unlike 'moduleRoundtripTest' (which starts from an
-- in-memory 'Module' value), this starts from HAND-WRITTEN TEXT, so it also exercises the
-- printer's own choices (spacing, layout) against the exact text a human would write -- the
-- strictest round-trip bar for a new piece of concrete syntax.
textRoundtripText :: String -> TypedTerm String
textRoundtripText src = Eithers.either
  (Phantoms.lambda "e" $ Phantoms.var "e")
  (Phantoms.lambda "m" $ PrintPackaging.module' @@ Phantoms.var "m")
  (ParsePackaging.parseModule @@ (Phantoms.string src))

-- | Card 87 (option A, #837): a primitive's signature NAMES its parameters directly
-- ('(name: type, ...) : resultType'), and parameter/result descriptions move into the leading
-- '##' doc comment as '@param <name>: <description>' / '@return <description>' lines -- Josh's
-- own example (2026-11-17), verbatim. Full TEXT round trip (not a fingerprint), the strictest bar:
-- confirms the printer reproduces exactly this hand-written layout, not just an equivalent one.
-- | The printer inserts 'import ... as ...' lines for every module whose names are referenced
-- (here, hydra.core.model/packaging/typing for int32/boolean/the signature machinery), even when
-- the hand-written source omits them -- so round-trip EXPECTATIONS must include them, though the
-- hand-written INPUT need not (#837 card 87).
primitiveSignatureSyntaxTest :: TypedTerm TestCaseWithMetadata
primitiveSignatureSyntaxTest = universalCase
  "a primitive's named-parameter signature with '@param'/'@return' doc lines round-trips (#837 card 87)"
  (textRoundtripText (L.intercalate "\n" [
    "module test.alpha",
    "",
    "## Test whether a character is alphabetic.",
    "##",
    "## @param char: the character to test, as a Unicode code point",
    "## @return true if the character is alphabetic",
    "primitive isAlpha (char: int32) : boolean"]))
  (Phantoms.string (L.intercalate "\n" [
    "# hydra-syntax: 3",
    "module test.alpha",
    "",
    "import hydra.core.model as model",
    "import hydra.core.packaging as packaging",
    "import hydra.core.typing as typing",
    "",
    "## Test whether a character is alphabetic.",
    "##",
    "## @param char: the character to test, as a Unicode code point",
    "## @return true if the character is alphabetic",
    "primitive isAlpha : (char: int32) \8594 boolean"]))

-- | The '@param' line of 'primitiveSignatureSyntaxTest' attaches to the parameter: a text round trip alone also
-- passes when the line stays in the description, as it does without the blank '##' before the tag block (#857).
primitiveParamDocAttachesTest :: TypedTerm TestCaseWithMetadata
primitiveParamDocAttachesTest = universalCase
  "a primitive's '@param' doc line sets the parameter's description"
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "m" $ Optionals.match (Lists.head (Packaging.moduleDefinitions $ Phantoms.var "m"))
      (Phantoms.string "no definitions")
      ("d" ~> Phantoms.match _Definition (Phantoms.var "d") (Just $ Phantoms.string "not a primitive") [
        _Definition_primitive>>: "pd" ~> Optionals.withDefault (Phantoms.string "no description")
          (Optionals.bind
            (Lists.head (Typing.termSignatureParameters (Packaging.primitiveDefinitionSignature $ Phantoms.var "pd")))
            (Phantoms.lambda "p" $ Typing.parameterDescription $ Phantoms.var "p"))]))
    (ParsePackaging.parseModule @@ Phantoms.string (L.intercalate "\n" [
      "module test.alpha",
      "",
      "## Test whether a character is alphabetic.",
      "##",
      "## @param char: the character to test, as a Unicode code point",
      "primitive isAlpha : (char: int32) \8594 boolean"])))
  (Phantoms.string "the character to test, as a Unicode code point")

-- | Card 87: a primitive with multiple named parameters, no doc comment at all -- confirms the
-- signature syntax alone (no '@param'/'@return' lines) round-trips, and that multiple parameters
-- are comma-separated correctly.
primitiveMultiParamSignatureTest :: TypedTerm TestCaseWithMetadata
primitiveMultiParamSignatureTest = universalCase
  "a primitive's multi-parameter named signature round-trips with no doc comment (#837 card 87)"
  (textRoundtripText "module test.multi\n\nprimitive add (x: int32, y: int32) : int32")
  (Phantoms.string (L.intercalate "\n" [
    "# hydra-syntax: 3",
    "module test.multi",
    "",
    "import hydra.core.model as model",
    "import hydra.core.packaging as packaging",
    "import hydra.core.typing as typing",
    "",
    "primitive add : (x: int32) → (y: int32) → int32"]))

-- | Card 87: a primitive with zero parameters -- confirms the empty parameter list prints as '()'
-- (not, say, a bare ':'), round-tripping correctly.
primitiveNoParamSignatureTest :: TypedTerm TestCaseWithMetadata
primitiveNoParamSignatureTest = universalCase
  "a primitive's zero-parameter named signature round-trips (#837 card 87)"
  (textRoundtripText "module test.noparam\n\nprimitive currentTime () : int32")
  (Phantoms.string (L.intercalate "\n" [
    "# hydra-syntax: 3",
    "module test.noparam",
    "",
    "import hydra.core.model as model",
    "import hydra.core.packaging as packaging",
    "import hydra.core.typing as typing",
    "",
    "primitive currentTime : int32"]))

-- | #999: a parameter named like a reserved word prints backticked, so the printed module parses again.
primitiveReservedParamNameTest :: TypedTerm TestCaseWithMetadata
primitiveReservedParamNameTest = universalCase
  "a primitive parameter named like a reserved word round-trips (#999)"
  (textRoundtripText (L.intercalate "\n" [
    "module test.reserved",
    "",
    "primitive f (`type`: int32, `list`: string) : string"]))
  (Phantoms.string (L.intercalate "\n" [
    "# hydra-syntax: 3",
    "module test.reserved",
    "",
    "import hydra.core.model as model",
    "import hydra.core.packaging as packaging",
    "import hydra.core.typing as typing",
    "",
    "primitive f : (`type`: int32) \8594 (`list`: string) \8594 string"]))

-- | #999: a type variable named 'lazy' prints backticked in a signature, where a bare 'lazy' reads as the keyword.
primitiveLazyTypeVariableTest :: TypedTerm TestCaseWithMetadata
primitiveLazyTypeVariableTest = universalCase
  "a primitive signature with a type variable named 'lazy' round-trips (#999)"
  (textRoundtripText (L.intercalate "\n" [
    "module test.lazyvar",
    "",
    "primitive i : \8704lazy. (x: `lazy`) \8594 `lazy`"]))
  (Phantoms.string (L.intercalate "\n" [
    "# hydra-syntax: 3",
    "module test.lazyvar",
    "",
    "import hydra.core.model as model",
    "import hydra.core.packaging as packaging",
    "import hydra.core.typing as typing",
    "",
    "primitive i : \8704lazy. (x: `lazy`) \8594 `lazy`"]))

primitiveSignatureSyntaxGroup :: TypedTermDefinition TestGroup
primitiveSignatureSyntaxGroup = define "primitiveSignatureSyntaxGroup" $
  doc "Primitive named-parameter signature syntax: '(name: type, ...) : resultType' plus '@param'/'@return' doc lines (#837 card 87)" $
  Testing.testGroup (string "primitive signature syntax") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    primitiveSignatureSyntaxTest,
    primitiveMultiParamSignatureTest,
    primitiveNoParamSignatureTest,
    primitiveParamDocAttachesTest,
    primitiveReservedParamNameTest,
    primitiveLazyTypeVariableTest])

-- | Fixture: 'forall a. a' -- a single-binder forall, unaffected by the multi-binder collapsing
-- (#711); the printer still emits exactly one binder before '.'.
forallSingleBinderType :: TypedTerm Type
forallSingleBinderType = Core.typeForall $ Core.forallType (nm "a") (T.variable "a")

-- | Fixture: 'forall a. forall b. forall c. a' -- three DIRECTLY nested Type.forall
-- constructors, built by hand (not via the parser) to isolate the printer's collapsing logic
-- from its own desugaring.
forallTripleNestedType :: TypedTerm Type
forallTripleNestedType =
  Core.typeForall $ Core.forallType (nm "a")
    (Core.typeForall $ Core.forallType (nm "b")
      (Core.typeForall $ Core.forallType (nm "c")
        (T.variable "a")))

-- | Fixture: 'forall a. (forall b. b)@{...}' -- the inner forall is nested under an annotation,
-- not directly under the outer forall, so collapsing must stop at the outer binder: the printer
-- emits 'forall a. (forall b. b)@{...}', NOT 'forall a, b. b'. The annotation value is an
-- arbitrary unit-valued term map entry; its exact content doesn't matter, only its presence as
-- an intervening non-forall wrapper.
forallNestedUnderAnnotationType :: TypedTerm Type
forallNestedUnderAnnotationType =
  Core.typeForall $ Core.forallType (nm "a")
    (Core.typeAnnotated $ Core.annotatedType
      (Core.typeForall $ Core.forallType (nm "b") (T.variable "b"))
      (Core.termMap $ Maps.fromList $ Phantoms.list [
        Phantoms.pair (Core.termVariable $ nm "tag") (Core.termLiteral $ Core.literalString $ Phantoms.string "x")]))

-- | Multi-binder 'forall' collapsing (#711): a directly-nested Type.forall chain prints as one
-- comma-separated binder list, consistent with typeScheme's existing '∀x,y,z.' notation.
forallMultiBinderGroup :: TypedTermDefinition TestGroup
forallMultiBinderGroup = define "forallMultiBinderGroup" $
  doc "Print/parse/round-trip cases for the multi-binder 'forall a, b.' syntax (#711) and the '∀' spelling (#857)" $
  Testing.testGroup (string "forall multi-binder syntax") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    typePrintTest "single binder: prints as 'forall a.' (unaffected by collapsing)"
      forallSingleBinderType
      "forall a. a",

    typeRoundtripTest "single binder: round-trips" forallSingleBinderType,

    typePrintTest "three directly-nested foralls collapse into one 'forall a, b, c.'"
      forallTripleNestedType
      "forall a, b, c. a",

    typeRoundtripTest "three directly-nested foralls round-trip" forallTripleNestedType,

    typePrintTest "forall nested under an annotation does NOT collapse across the annotation"
      forallNestedUnderAnnotationType
      "forall a. (forall b. b)@{tag = \"x\"}",

    typeRoundtripTest "forall nested under an annotation round-trips" forallNestedUnderAnnotationType,

    -- #857: a type accepts the quantifier in either spelling, '∀' or ASCII 'forall', as a scheme header does.
    typeParseTest "'forall' with one binder parses to Type.forall" "forall a. a" forallSingleBinderType,

    typeParseTest "'∀' with one binder parses to the same Type.forall" "∀a. a" forallSingleBinderType,

    typeParseTest "'forall' with several binders parses to a nested Type.forall chain" "forall a, b, c. a"
      forallTripleNestedType,

    typeParseTest "'∀' with several binders parses to the same chain" "∀a, b, c. a" forallTripleNestedType,

    -- #857: in a type definition, a '∀a.' header is NOT a type scheme with bound variables but the same
    -- Type.forall chain as 'forall a.' and as a declared parameter. The printer emits a '∀' header only for a
    -- scheme that carries variables, so equal printed text means the parsed definitions are identical.
    universalCase "a type definition's '∀a.' header parses to the same Type.forall as 'forall a.'"
      (textRoundtripText "module test.forall\n\ntype Track = ∀a. record{id: a, items: list a}")
      (textRoundtripText "module test.forall\n\ntype Track = forall a. record{id: a, items: list a}"),

    universalCase "a type definition's '∀a.' header parses to the same Type.forall as a declared parameter"
      (textRoundtripText "module test.forall\n\ntype Track = ∀a. record{id: a, items: list a}")
      (textRoundtripText "module test.forall\n\ntype Track a = record{id: a, items: list a}"),

    universalCase "declared parameters stay outermost before a '∀' header's variables"
      (textRoundtripText "module test.forall\n\ntype Pair a = ∀b. record{first: a, second: b}")
      (textRoundtripText "module test.forall\n\ntype Pair = forall a, b. record{first: a, second: b}")])

-- | Build a bare (no signature, no pre-existing metadata) TermDefinition for the given body
-- term, for exercising 'PrintPackaging.termDefinition's description-hoisting directly (#711
-- second readability pass) without needing a whole module fixture.
termDefOf :: String -> TypedTerm Term -> TypedTerm TermDefinition
termDefOf localName body = Packaging.termDefinition (nm localName) nothing nothing body

-- | Print a bare TermDefinition (no module context, empty alias map) and compare against an
-- exact expected string.
termDefinitionPrintTest :: String -> TypedTerm TermDefinition -> String -> TypedTerm TestCaseWithMetadata
termDefinitionPrintTest testName td expectedStr = universalCase testName
  (PrintPackaging.termDefinition @@ PrintCore.noAliases @@ td)
  (Phantoms.string expectedStr)

-- | A single-key description annotation: '<body>@{description="<d>"}'.
withDescriptionAnn :: String -> TypedTerm Term -> TypedTerm Term
withDescriptionAnn d body = Core.termAnnotated $ Core.annotatedTerm body
  (Core.termMap $ Maps.fromList $ Phantoms.list [
    Phantoms.pair (Core.termVariable $ nm "description") (strT d)])

-- | A two-key annotation: description plus one other key, to check that only 'description' is
-- hoisted and the other key stays in a trailing '@{...}' (#711).
withDescriptionAndOtherAnn :: String -> String -> TypedTerm Term -> TypedTerm Term
withDescriptionAndOtherAnn d otherVal body = Core.termAnnotated $ Core.annotatedTerm body
  (Core.termMap $ Maps.fromList $ Phantoms.list [
    Phantoms.pair (Core.termVariable $ nm "description") (strT d),
    Phantoms.pair (Core.termVariable $ nm "availableSince") (strT otherVal)])

-- | Term-definition description hoisting (#711, second readability pass): a term definition's
-- trailing '@{description=...}' annotation prints as a leading '## ...' comment instead, the
-- same treatment type definitions already receive. Any OTHER annotation keys alongside
-- 'description' stay in a trailing '@{...}' suffix; only 'description' is hoisted. An inner
-- (non-outermost) description annotation is left untouched.
termDocCommentGroup :: TypedTermDefinition TestGroup
termDocCommentGroup = define "termDocCommentGroup" $
  doc "Print/parse/round-trip cases for term-definition '##' doc comments (#711)" $
  Testing.testGroup (string "term doc comments") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    termDefinitionPrintTest "single-line description hoists to a leading '##'"
      (termDefOf "capitalize" (withDescriptionAnn "Capitalize the first letter of a string" (varT "mapFirstLetter")))
      "## Capitalize the first letter of a string\nterm capitalize = mapFirstLetter",

    termDefinitionPrintTest "no description: no leading '##', body prints unchanged"
      (termDefOf "identity" (varT "x"))
      "term identity = x",

    termDefinitionPrintTest "description plus another key: description hoists, other key stays trailing"
      (termDefOf "charAt" (withDescriptionAndOtherAnn "Get a character by index" "0.17.6" (varT "impl")))
      "## Get a character by index\nterm charAt = impl@{availableSince = \"0.17.6\"}",

    termDefinitionPrintTest "inner (non-outermost) description is NOT hoisted"
      (termDefOf "wrapped" (Core.termApplication $ Core.application (varT "f") (withDescriptionAnn "inner desc" (varT "x"))))
      "term wrapped = f x@{description = \"inner desc\"}",

    -- #711/#837: a module-level print -> parse -> re-print round trip, not just a bare
    -- TermDefinition print, so a parser-side regression in reattaching the description to the
    -- body (as opposed to leaving it on EntityMetadata) is caught too -- 'moduleRoundtripTest'
    -- compares full re-printed text against the original, and 'termDefinition' only ever peels a
    -- description off the BODY (never off metadata), so a dropped reattachment shows up as a
    -- missing leading '##' line in the re-print.
    moduleRoundtripTest "self-recursive term description round-trips (whole module, #837)"
      (moduleWithSelfRecursiveTermDescription "test.selfrec.term" "Loop until done."),

    moduleRoundtripTest "term description plus another annotation key round-trips (whole module)"
      (moduleWithTermDescriptionAndOtherAnn "test.descplusann.term" "Get a character by index" "0.17.6")])

-- | Re-print raw '.hydra' text through the plain 'parseModule'/'module'' pair and show the result:
-- the error string on 'Left', or the re-printed text on 'Right'.
reprintModuleText :: String -> TypedTerm String
reprintModuleText input = Eithers.either
  (Phantoms.lambda "e" $ Phantoms.var "e")
  (Phantoms.lambda "m" $ PrintPackaging.module' @@ Phantoms.var "m")
  (ParsePackaging.parseModule @@ Phantoms.string input)

-- | A discard case (#888): ordinary '#' comments are whitespace, so text with comments re-prints
-- exactly as the same text without them.
commentDiscardTest :: String -> String -> String -> TypedTerm TestCaseWithMetadata
commentDiscardTest testName commented plain = universalCase testName
  (reprintModuleText commented) (reprintModuleText plain)

-- | Comment discarding (#888, supersedes #842's comment preservation): a '#' comment is discarded
-- by the parser wherever it appears, so it never reaches the Module or the printed text. A retained
-- comment is written '## @comment ...'.
commentPreservationGroup :: TypedTermDefinition TestGroup
commentPreservationGroup = define "commentPreservationGroup" $
  doc "'#' comments are whitespace: discarded by the parser, never part of a definition, term or type (#888)" $
  Testing.testGroup (string "comment discarding") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    commentDiscardTest "a '#' comment before a term definition's body is discarded"
      "# hydra-syntax: 3\nmodule test.comment.term\n\nterm greeting =\n  # Say hello to the given name\n  \"Hello\""
      "# hydra-syntax: 3\nmodule test.comment.term\n\nterm greeting =\n  \"Hello\"",

    commentDiscardTest "a '#' comment before a type definition's body is discarded"
      "# hydra-syntax: 3\nmodule test.comment.type\n\ntype Age =\n  # A person's age in whole years, never negative\n  int32"
      "# hydra-syntax: 3\nmodule test.comment.type\n\ntype Age =\n  int32",

    commentDiscardTest "a '#' comment before a let body is discarded"
      "# hydra-syntax: 3\nmodule test.comment.let\n\nterm compute =\n  let x := 1 in\n    # Return the bound value unchanged\n    x"
      "# hydra-syntax: 3\nmodule test.comment.let\n\nterm compute =\n  let x := 1 in\n    x",

    commentDiscardTest "a '#' comment before a lambda body is discarded"
      "# hydra-syntax: 3\nmodule test.comment.lambda\n\nterm double = λx.\n  # Return the parameter unchanged\n  x"
      "# hydra-syntax: 3\nmodule test.comment.lambda\n\nterm double = λx.\n  x",

    commentDiscardTest "a '#' comment before a case alternative's body is discarded"
      "# hydra-syntax: 3\nmodule test.comment.case\n\nterm describe = cases(Bool){\n  true =\n    # The boolean true case\n    \"yes\",\n  false = \"no\"}"
      "# hydra-syntax: 3\nmodule test.comment.case\n\nterm describe = cases(Bool){\n  true =\n    \"yes\",\n  false = \"no\"}",

    commentDiscardTest "a '#' comment between list elements is discarded"
      "# hydra-syntax: 3\nmodule test.comment.list\n\nterm xs = [1, # one\n  2]"
      "# hydra-syntax: 3\nmodule test.comment.list\n\nterm xs = [1, 2]",

    commentDiscardTest "a '##' doc comment is kept while a '#' body comment is discarded"
      "# hydra-syntax: 3\nmodule test.comment.withdoc\n\n## Says hello\nterm greeting =\n  # Returns a greeting string\n  \"Hello\""
      "# hydra-syntax: 3\nmodule test.comment.withdoc\n\n## Says hello\nterm greeting =\n  \"Hello\""])

-- | Build a bare (no pre-existing metadata) TypeDefinition for the given type scheme body, for
-- exercising 'PrintPackaging.typeDefinition's description-hoisting directly (#711).
typeDefOf :: String -> TypedTerm Type -> TypedTerm TypeDefinition
typeDefOf localName body = Packaging.typeDefinition (nm localName) nothing (monoScheme body)

-- | Print a bare TypeDefinition (no module context, empty alias map) and compare against an
-- exact expected string.
typeDefinitionPrintTest :: String -> TypedTerm TypeDefinition -> String -> TypedTerm TestCaseWithMetadata
typeDefinitionPrintTest testName td expectedStr = universalCase testName
  (PrintPackaging.typeDefinition @@ PrintCore.noAliases @@ td)
  (Phantoms.string expectedStr)

-- | A single-key description annotation on a TYPE: '<body>@{description="<d>"}' (the type-level
-- analog of 'withDescriptionAnn').
withTypeDescriptionAnn :: String -> TypedTerm Type -> TypedTerm Type
withTypeDescriptionAnn d body = Core.typeAnnotated $ Core.annotatedType body
  (Core.termMap $ Maps.fromList $ Phantoms.list [
    Phantoms.pair (Core.termVariable $ nm "description") (strT d)])

-- | Build a ModuleName from a String literal.
nsLit :: String -> TypedTerm ModuleName
nsLit s = Packaging.moduleName2 $ Phantoms.string s

-- | Build a minimal single-definition module with the given module-level description, for
-- exercising 'PrintPackaging.module''s multi-line '##' doc-comment printing directly (#711).
moduleWithDescription :: String -> String -> TypedTerm Module
moduleWithDescription nsStr d = Packaging.module_
  (nsLit nsStr)
  (Phantoms.just (Packaging.entityMetadata
    (Phantoms.just $ Phantoms.string d)
    (Phantoms.list ([] :: [TypedTerm String])) (Phantoms.list ([] :: [TypedTerm EntityReference])) Phantoms.nothing
    (Phantoms.list ([] :: [TypedTerm Provision]))))
  (Phantoms.list ([] :: [TypedTerm ModuleDependency]))
  (Phantoms.list [Packaging.definitionTerm (termDefOf "x" (varT "y"))])

-- | Build a minimal single-definition module with the given module-level description and comments,
-- for round-tripping '@comment' lines (#878).
moduleWithDescriptionAndComments :: String -> String -> [String] -> TypedTerm Module
moduleWithDescriptionAndComments nsStr d cs = Packaging.module_
  (nsLit nsStr)
  (Phantoms.just (Packaging.entityMetadata
    (Phantoms.just $ Phantoms.string d)
    (Phantoms.list (Phantoms.string <$> cs)) (Phantoms.list ([] :: [TypedTerm EntityReference])) Phantoms.nothing
    (Phantoms.list ([] :: [TypedTerm Provision]))))
  (Phantoms.list ([] :: [TypedTerm ModuleDependency]))
  (Phantoms.list [Packaging.definitionTerm (termDefOf "x" (varT "y"))])

-- | Build a minimal, no-module-metadata module whose sole type definition is a record with one
-- described field, for round-tripping multi-line field docs (#878).
moduleWithFieldDescription :: String -> String -> TypedTerm Module
moduleWithFieldDescription nsStr d = Packaging.module_
  (nsLit nsStr) Phantoms.nothing
  (Phantoms.list ([] :: [TypedTerm ModuleDependency]))
  (Phantoms.list [Packaging.definitionType (typeDefOf "Pet"
    (Core.typeRecord (Phantoms.list [Core.fieldType (nm "name") (withTypeDescriptionAnn d T.string)])))])

-- | Build a minimal, no-module-metadata module whose sole term definition carries the given
-- multi-line description (hoisted to leading '##' lines by 'termDefinition'), for round-tripping
-- the whole module (#711).
moduleWithTermDescription :: String -> String -> TypedTerm Module
moduleWithTermDescription nsStr d = Packaging.module_
  (nsLit nsStr) Phantoms.nothing
  (Phantoms.list ([] :: [TypedTerm ModuleDependency]))
  (Phantoms.list [Packaging.definitionTerm (termDefOf "impl" (withDescriptionAnn d (varT "y")))])

-- | Build a minimal, no-module-metadata module whose sole type definition carries the given
-- multi-line description (hoisted to leading '##' lines by 'typeDefinition'), for round-tripping
-- the whole module (#711).
moduleWithTypeDescription :: String -> String -> TypedTerm Module
moduleWithTypeDescription nsStr d = Packaging.module_
  (nsLit nsStr) Phantoms.nothing
  (Phantoms.list ([] :: [TypedTerm ModuleDependency]))
  (Phantoms.list [Packaging.definitionType (typeDefOf "Config" (withTypeDescriptionAnn d T.string))])

-- | Build a minimal, no-module-metadata module whose sole term definition is SELF-RECURSIVE (its
-- lambda body applies its own fully-qualified name) and carries the given description, for
-- round-tripping the whole module (#711/#837): a prior validator bug was first surfaced by a
-- real self-recursive definition ('hydra.core.json.yaml.encode.jsonToYaml'), on the hypothesis
-- that self-recursion specifically interacted with doc-comment reattachment. That hypothesis was
-- disproven by direct repro (both the self-recursive and a sibling non-recursive definition
-- parsed to the identical correct shape; the real bug was a stale, short-circuiting validator --
-- see 'Validate.Packaging.checkDefinitionDocumentation'), but this fixture pins the self-recursive
-- shape as a standing regression case regardless.
moduleWithSelfRecursiveTermDescription :: String -> String -> TypedTerm Module
moduleWithSelfRecursiveTermDescription nsStr d = Packaging.module_
  (nsLit nsStr) Phantoms.nothing
  (Phantoms.list ([] :: [TypedTerm ModuleDependency]))
  (Phantoms.list [Packaging.definitionTerm (termDefOf "loop"
    (withDescriptionAnn d (lamT "x" (appT (refT (nsStr L.++ ".loop")) (varT "x")))))])

-- | Build a minimal, no-module-metadata module whose sole term definition carries a description
-- PLUS another annotation key (#711/#837's round-trip regression case for the byte-identity
-- normalization decision: a definition's description must reattach to the body as the OUTERMOST
-- annotation, merged with -- not nested around -- any other annotation key already present).
moduleWithTermDescriptionAndOtherAnn :: String -> String -> String -> TypedTerm Module
moduleWithTermDescriptionAndOtherAnn nsStr d otherVal = Packaging.module_
  (nsLit nsStr) Phantoms.nothing
  (Phantoms.list ([] :: [TypedTerm ModuleDependency]))
  (Phantoms.list [Packaging.definitionTerm (termDefOf "impl"
    (withDescriptionAndOtherAnn d otherVal (varT "y")))])

-- | Print a module and compare against an exact expected string.
modulePrintTest :: String -> TypedTerm Module -> String -> TypedTerm TestCaseWithMetadata
modulePrintTest testName m expectedStr = universalCase testName
  (PrintPackaging.module' @@ m)
  (Phantoms.string expectedStr)

-- | print -> parse -> re-print a module, comparing the RE-PRINTED text against the ORIGINAL
-- printed text (a fixpoint test, like 'typeRoundtripTest' but at the whole-module level and
-- comparing full text rather than a fingerprint -- unlike 'roundtripFingerprint', which
-- deliberately excludes metadata/doc-comment text, this test is specifically about the '##'
-- comment TEXT surviving the round-trip, so the fingerprint approach would not catch a
-- regression here).
moduleRoundtripTest :: String -> TypedTerm Module -> TypedTerm TestCaseWithMetadata
moduleRoundtripTest testName m = universalCase testName actual expected
  where
    printed = PrintPackaging.module' @@ m
    actual = Eithers.either
      (Phantoms.lambda "e" $ Phantoms.var "e")
      (Phantoms.lambda "m2" $ PrintPackaging.module' @@ Phantoms.var "m2")
      (ParsePackaging.parseModule @@ printed)
    expected = printed

-- | Multi-line doc-comment descriptions (#711): a DSL-authored 'doc' string containing embedded
-- '\n's (e.g. a multi-paragraph or bulleted-list description, as in
-- hydra.core.unification's unifyTypeConstraints) must print as one '##'-prefixed line PER source
-- line, not as a single '## ' line with a raw embedded newline -- the latter produces a bare,
-- non-'##' continuation line that the parser's 'docCommentLines' cannot recognize as part of the
-- comment block, breaking the round-trip. Covers all three places a description can appear: a
-- term definition's hoisted '##' (termDefinition), a type definition's hoisted '##'
-- (typeDefinition), and a module's own leading '##' block (entityMetadataDoc). Each case prints
-- as a bare definition/module (an exact-string check against the expected '##' lines) and also
-- round-trips the WHOLE containing module (print -> parse -> re-print, comparing full text), so
-- a regression that only breaks the parser (not the printer) is caught too.
multiLineDocCommentGroup :: TypedTermDefinition TestGroup
multiLineDocCommentGroup = define "multiLineDocCommentGroup" $
  doc "Print/parse/round-trip cases for multi-line and multi-paragraph '##' doc comments (#711/#878)" $
  Testing.testGroup (string "multi-line doc comments") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    termDefinitionPrintTest "multi-line term description hoists to one '##' line per source line"
      (termDefOf "unifyTypeConstraints" (withDescriptionAnn "Robinson's algorithm.\nSee the reference." (varT "impl")))
      "## Robinson's algorithm.\n## See the reference.\nterm unifyTypeConstraints = impl",

    moduleRoundtripTest "multi-line term description round-trips (whole module)"
      (moduleWithTermDescription "test.multiline.term" "Robinson's algorithm.\nSee the reference."),

    typeDefinitionPrintTest "multi-line type description hoists to one '##' line per source line"
      (typeDefOf "Config" (withTypeDescriptionAnn "Configuration options.\nSee the manual." T.string))
      "## Configuration options.\n## See the manual.\ntype Config = string",

    moduleRoundtripTest "multi-line type description round-trips (whole module)"
      (moduleWithTypeDescription "test.multiline.type" "Configuration options.\nSee the manual."),

    modulePrintTest "multi-line module description hoists to one '##' line per source line"
      (moduleWithDescription "test.multiline" "Utilities for X.\nSee the reference.")
      "# hydra-syntax: 3\n## Utilities for X.\n## See the reference.\nmodule test.multiline\n\nterm x = y",

    moduleRoundtripTest "multi-line module description round-trips (whole module)"
      (moduleWithDescription "test.multiline.module" "Utilities for X.\nSee the reference."),

    -- #878: a blank line in a description prints as a bare '##' and parses back as a paragraph break
    typeDefinitionPrintTest "multi-paragraph type description prints a bare '##' between paragraphs (#878)"
      (typeDefOf "Config" (withTypeDescriptionAnn "First paragraph.\n\nSecond paragraph." T.string))
      "## First paragraph.\n##\n## Second paragraph.\ntype Config = string",

    moduleRoundtripTest "multi-paragraph type description round-trips (#878)"
      (moduleWithTypeDescription "test.paragraphs.type" "First paragraph.\n\nSecond paragraph.\nStill second."),

    moduleRoundtripTest "multi-paragraph term description round-trips (#878)"
      (moduleWithTermDescription "test.paragraphs.term" "First paragraph.\n\nSecond paragraph."),

    moduleRoundtripTest "module description and multi-line comments round-trip (#878)"
      (moduleWithDescriptionAndComments "test.paragraphs.module" "First paragraph.\n\nSecond paragraph."
        ["A one-line comment.", "A comment,\nover two lines."]),

    moduleRoundtripTest "multi-paragraph field description round-trips (#878)"
      (moduleWithFieldDescription "test.paragraphs.field" "Name, line one\n\nName, line two"),

    universalCase "a hand-written multi-line field doc parses (#878)"
      (textRoundtripText (L.intercalate "\n" [
        "module test.fielddoc",
        "",
        "type Pet = record{",
        "",
        "  ## Name, line one",
        "  ## Name, line two",
        "  name: string}"]))
      (Phantoms.string (L.intercalate "\n" [
        "# hydra-syntax: 3",
        "module test.fielddoc",
        "",
        "type Pet = record{",
        "",
        "  ## Name, line one",
        "  ## Name, line two",
        "  name: string}"])),

    universalCase "a hand-written multi-paragraph type doc keeps its paragraph order (#878)"
      (textRoundtripText (L.intercalate "\n" [
        "module test.typedoc",
        "",
        "## A pet, first paragraph.",
        "##",
        "## A pet, second paragraph.",
        "type Pet = record{",
        "",
        "  ## Name",
        "  name: string}"]))
      (Phantoms.string (L.intercalate "\n" [
        "# hydra-syntax: 3",
        "module test.typedoc",
        "",
        "## A pet, first paragraph.",
        "##",
        "## A pet, second paragraph.",
        "type Pet = record{",
        "",
        "  ## Name",
        "  name: string}"]))])

-- | Fixture: 'λa.λb.λc.a' -- three directly-nested Term.lambda constructors, no domain types.
lambdaTripleNestedTerm :: TypedTerm Term
lambdaTripleNestedTerm = lamT "a" (lamT "b" (lamT "c" (varT "a")))

-- | Fixture: 'λa:int32.λb:string.a' -- two directly-nested lambdas, each with its own domain
-- type, to check the printer emits 'λa:int32,b:string.' (not dropping either type).
lambdaTypedNestedTerm :: TypedTerm Term
lambdaTypedNestedTerm = Core.termLambda (Core.lambda (nm "a") (just T.int32)
  (Core.termLambda (Core.lambda (nm "b") (just T.string) (varT "a"))))

-- | Fixture: 'λa.(λb.b)@{...}' -- the inner lambda is nested under an annotation, not directly
-- under the outer lambda, so collapsing must stop at the outer binder.
lambdaNestedUnderAnnotationTerm :: TypedTerm Term
lambdaNestedUnderAnnotationTerm = lamT "a" (withDescriptionAnn "inner" (lamT "b" (varT "b")))

-- | Fixture: 'Λa.Λb.Λc.a' -- three directly-nested Term.typeLambda constructors.
typeLambdaTripleNestedTerm :: TypedTerm Term
typeLambdaTripleNestedTerm = Core.termTypeLambda $ Core.typeLambda (nm "a")
  (Core.termTypeLambda $ Core.typeLambda (nm "b")
    (Core.termTypeLambda $ Core.typeLambda (nm "c") (varT "a")))

-- | Multi-binder λ/Λ collapsing (#711, third readability pass): a directly-nested lambda or
-- type-lambda chain prints as one comma-separated binder list, consistent with forall/∀.
lambdaMultiBinderGroup :: TypedTermDefinition TestGroup
lambdaMultiBinderGroup = define "lambdaMultiBinderGroup" $
  doc "Print/parse/round-trip cases for multi-binder 'λa, b.'/'Λa, b.' syntax (#711)" $
  Testing.testGroup (string "lambda/type-lambda multi-binder syntax") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    termPrintTest "three directly-nested λ's collapse into one 'λa, b, c.'"
      lambdaTripleNestedTerm
      "λa, b, c. a",

    termRoundtripTest "three directly-nested λ's round-trip" lambdaTripleNestedTerm,

    termPrintTest "typed binders collapse with each binder keeping its own domain type"
      lambdaTypedNestedTerm
      "λa:int32, b:string. a",

    termRoundtripTest "typed binders round-trip" lambdaTypedNestedTerm,

    termPrintTest "λ nested under an annotation does NOT collapse across the annotation"
      lambdaNestedUnderAnnotationTerm
      "λa. (λb. b)@{description = \"inner\"}",

    termRoundtripTest "λ nested under an annotation round-trips" lambdaNestedUnderAnnotationTerm,

    termPrintTest "three directly-nested Λ's collapse into one 'Λa, b, c.'"
      typeLambdaTripleNestedTerm
      "Λa, b, c. a",

    termRoundtripTest "three directly-nested Λ's round-trip" typeLambdaTripleNestedTerm])

-- #804 introduced bare (unqualified) cross-module imports, gated by actual LOCAL-NAME collisions
-- rather than module-name-suffix collisions: a dependency module was imported BARE (no 'as') iff
-- none of its referenced local names collided with another bare import's (or with the printed
-- module's own declared names), with genuine collisions resolved by the shortest-unique-suffix
-- alias machinery (#803's growAliasesStep) and the bare/alias split chosen by
-- 'PrintPackaging.mwisSolve' (a Maximum-Weight Independent Set over the local-name conflict
-- graph, weight = reference count).
--
-- #804's bare imports turned out to be unparseable in general (#805): a single-file parser has no
-- access to a bare import's own declared names, so it can never re-qualify a bare body reference
-- back to the module it came from -- not in the no-collision case (#711) and not in the
-- split-bare-vs-aliased collision case (#805) #804 itself surfaced. Per Josh's 2026-10-31
-- Decision Desk ruling (card '711-bare-import-roundtrip'), the required contract is
-- 'module -> print -> parse == original module' (structural identity), which a bare cross-module
-- import can never satisfy. The fix (folded into #711): 'moduleAliases' no longer leaves any
-- cross-module dependency bare -- every one gets a real alias from the existing shortest-suffix
-- fixed point; 'mwisSolve' and the bare/alias MWIS split it solved are removed as dead code. The
-- tests below are updated accordingly: no import line is ever bare, and the round-trip test now
-- asserts true module-definitions identity, not just printed-text stability.

-- | A monomorphic type scheme (no quantified variables, no constraints) wrapping the given type.
monoScheme :: TypedTerm Type -> TypedTerm TypeScheme
monoScheme ty = Core.typeScheme (Phantoms.list ([] :: [TypedTerm Name])) ty Maps.empty

-- | A module with the given name, dependencies (each a bare ModuleDependency on the given
-- ModuleName string), and type definitions (each a 'type <Local> = <scheme>').
testModule :: String -> [String] -> [(String, TypedTerm TypeScheme)] -> TypedTerm Module
testModule modName deps typeDefs = Packaging.module_
  (Packaging.moduleName2 $ Phantoms.string modName)
  nothing
  (Phantoms.list [Packaging.moduleDependency (Packaging.moduleName2 $ Phantoms.string d) nothing | d <- deps])
  (Phantoms.list [
    Packaging.definitionType (Packaging.typeDefinition
      (Core.name $ Phantoms.string (modName L.++ "." L.++ local)) nothing scheme)
    | (local, scheme) <- typeDefs])

-- | The former #804 no-collision example: FilePath (hydra.core.file) and FileError
-- (hydra.core.error.file) have DIFFERENT local names, so leaving either bare would have
-- introduced no local-name collision -- but since 2026-10-31 every cross-module import is
-- aliased regardless (see 'PrintPackaging.moduleAliases'), both still get a real alias from the
-- shortest-unique-suffix fixed point: 'hydra.core.file' -> 'file' (its one-segment suffix is
-- already unique), 'hydra.core.error.file' -> 'error.file' (its one-segment suffix 'file'
-- collides with the former, so it grows one segment).
aliasExampleModule :: TypedTerm Module
aliasExampleModule = testModule "hydra.example.app"
  ["hydra.core.error.file", "hydra.core.file"]
  [("Thing", monoScheme (T.pair (T.variable "hydra.core.file.FilePath") (T.variable "hydra.core.error.file.FileError")))]

-- | Exact-print test: every import is aliased, even with no local-name collision (2026-10-31
-- round-trip-identity ruling superseding #804's bare-import case).
moduleAliasPrintTest :: TypedTerm TestCaseWithMetadata
moduleAliasPrintTest = universalCase "no local-name collision: imports are still aliased (round-trip identity)"
  (PrintPackaging.module' @@ aliasExampleModule)
  (Phantoms.string $ L.intercalate "\n" [
    "# hydra-syntax: 3",
    "module hydra.example.app",
    "",
    "import hydra.core.error.file as error.file",
    "import hydra.core.file as file",
    "",
    "type Thing = (file.FilePath, error.file.FileError)"])

-- | A genuine two-module collision: both hydra.a and hydra.b contribute a local name 'Foo'. Under
-- #804 this chose a bare/aliased split by MWIS weight; since 2026-10-31 both are unconditionally
-- aliased by the (unchanged) shortest-unique-suffix rule: 'hydra.a' -> 'a', 'hydra.b' -> 'b'.
collisionModule :: TypedTerm Module
collisionModule = testModule "hydra.app"
  ["hydra.a", "hydra.b"]
  [("T1", monoScheme (T.variable "hydra.a.Foo")),
   ("T2", monoScheme (T.pair (T.variable "hydra.a.Foo") (T.variable "hydra.b.Foo")))]

moduleCollisionPrintTest :: TypedTerm TestCaseWithMetadata
moduleCollisionPrintTest = universalCase "local-name collision: both sides are aliased, never bare"
  (PrintPackaging.module' @@ collisionModule)
  (Phantoms.string $ L.intercalate "\n" [
    "# hydra-syntax: 3",
    "module hydra.app",
    "",
    "import hydra.a as a",
    "import hydra.b as b",
    "",
    "type T1 = a.Foo",
    "",
    "type T2 = (a.Foo, b.Foo)"])

-- | Three dependency modules, formerly exercising #804's MWIS path case (A-B-C: A and C each
-- collide only with B). Since bareness is no longer a printer choice at all, the MWIS weighting
-- that used to decide which side of each collision stayed bare is moot -- all three simply get
-- their shortest-unique-suffix alias ('aa', 'bb', 'cc', none colliding with each other).
pathModule :: TypedTerm Module
pathModule = testModule "hydra.app"
  ["hydra.aa", "hydra.bb", "hydra.cc"]
  [("D1", monoScheme (T.pair (T.variable "hydra.aa.X") (T.variable "hydra.bb.X"))),
   ("D2", monoScheme (T.pair (T.variable "hydra.bb.Y") (T.variable "hydra.cc.Y"))),
   ("D3", monoScheme (T.variable "hydra.aa.X"))]

-- | Expected print of 'pathModule': all three dependencies aliased by their one-segment suffix
-- (none collide with each other), so every body reference is qualified.
moduleAliasPathTest :: TypedTerm TestCaseWithMetadata
moduleAliasPathTest = universalCase "three non-colliding dependencies: all three are still aliased"
  (PrintPackaging.module' @@ pathModule)
  (Phantoms.string $ L.intercalate "\n" [
    "# hydra-syntax: 3",
    "module hydra.app",
    "",
    "import hydra.aa as aa",
    "import hydra.bb as bb",
    "import hydra.cc as cc",
    "",
    "type D1 = (aa.X, bb.X)",
    "",
    "type D2 = (bb.Y, cc.Y)",
    "",
    "type D3 = aa.X"])

-- | Structural round-trip fingerprint for a module: its name plus every definition's LOCAL name
-- and FULLY-QUALIFIED (alias-independent, 'PrintCore.noAliases') type/term text. Deliberately
-- excludes 'moduleDependencies' (the printer may choose different import lines on reprint -- "the
-- import structure need not be preserved", 2026-10-31 ruling) and metadata (doc-comment parsing
-- is a separate, already-tracked gap). Comparing fully-qualified bodies rather than the aliased
-- printed text means this fingerprint is itself immune to any alias-choice difference between two
-- prints of structurally-identical modules -- exactly the identity bar the round-trip tests below
-- must satisfy: 'module -> print -> parse' must yield a module whose fingerprint matches the
-- original's.
moduleFingerprint :: TypedTerm Module -> TypedTerm String
moduleFingerprint m =
  Strings.concat (Phantoms.list [
    Packaging.unModuleName (Packaging.moduleName m), Phantoms.string "\n",
    Strings.join (Phantoms.string "\n") (Lists.map ("d" ~> defFingerprint (Phantoms.var "d")) (Packaging.moduleDefinitions m))])
  where
    defFingerprint :: TypedTerm Definition -> TypedTerm String
    defFingerprint d = Phantoms.match _Definition d Nothing [
      _Definition_type>>: "td" ~> Strings.concat (Phantoms.list [
        Core.unName (Packaging.typeDefinitionName (var "td")), Phantoms.string " = ",
        PrintCore.typeScheme @@ (Packaging.typeDefinitionBody (var "td"))]),
      _Definition_term>>: "td" ~> Strings.concat (Phantoms.list [
        Core.unName (Packaging.termDefinitionName (var "td")), Phantoms.string " = ",
        PrintCore.term @@ (Packaging.termDefinitionBody (var "td"))]),
      _Definition_primitive>>: "pd" ~> Core.unName (Packaging.primitiveDefinitionName (var "pd"))]

-- | print -> parse -> fingerprint of a module (yielding the parse error message on failure).
roundtripFingerprint :: TypedTerm Module -> TypedTerm String
roundtripFingerprint m = Eithers.either
  (Phantoms.lambda "e" $ Phantoms.var "e")
  (Phantoms.lambda "mod2" $ moduleFingerprint (Phantoms.var "mod2"))
  (ParsePackaging.parseModule @@ (PrintPackaging.module' @@ m))

-- | Round-trip identity test for the former #804 no-collision module: 'module -> print -> parse'
-- must yield a module whose fingerprint matches the original -- the 2026-10-31 Decision Desk bar
-- (card '711-bare-import-roundtrip'), folding #711's no-collision symptom into a real fix rather
-- than an accepted gap. Every cross-module import now being aliased (see 'moduleAliasPrintTest')
-- gives the parser a lookup key for every body reference, so this holds unconditionally.
moduleAliasRoundtripTest :: TypedTerm TestCaseWithMetadata
moduleAliasRoundtripTest = universalCase "no-collision module round-trips to an identical module (module->print->parse)"
  (roundtripFingerprint aliasExampleModule)
  (moduleFingerprint aliasExampleModule)

-- | Round-trip identity test for the former #805 collision module: same bar as
-- 'moduleAliasRoundtripTest', now also covering the split-bare-vs-aliased collision case #805
-- found unparseable under #804. Since both sides of a collision are now always aliased (see
-- 'moduleCollisionPrintTest'), the parser has a lookup key for both, and this holds too -- #805 is
-- closed by the same fix, not by a separate parser change.
moduleCollisionRoundtripTest :: TypedTerm TestCaseWithMetadata
moduleCollisionRoundtripTest = universalCase "collision module round-trips to an identical module (module->print->parse, #805)"
  (roundtripFingerprint collisionModule)
  (moduleFingerprint collisionModule)

-- | A module whose sole term BODY is a bare reference to another module's declared name
-- (ensuring the printer actually emits the import line -- it only prints an import for a
-- dependency it detects as referenced, and the printer does not look inside annotation
-- payloads either, same blind spot as the parser before this fix), ALSO annotated with a map
-- payload containing its OWN SEPARATE bare reference to the same name ('{variable = Thing}',
-- mirroring the real 'hydra.core.bootstrap' scenario -- '{variable: Type}' referencing
-- 'hydra.core.model.Type') -- for 'annotationPayloadBareRefRoundtripTest' (#711/#837:
-- variables inside annotation MAP PAYLOADS were never resolved, only variables in ordinary
-- term positions).
annotationPayloadBareRefModule :: TypedTerm Module
annotationPayloadBareRefModule = testModule2 "test.annPayloadUser" ["test.annPayloadDep"]
  (Core.termAnnotated $ Core.annotatedTerm (varT "test.annPayloadDep.Thing")
    (Core.termMap $ Maps.fromList $ Phantoms.list [
      Phantoms.pair (Core.termVariable $ nm "variable") (varT "test.annPayloadDep.Thing")]))

-- | A module with the given name, bare dependency names, and ONE term definition ('impl') whose
-- body is the given term -- for 'annotationPayloadBareRefRoundtripTest', which needs a term
-- definition (not a type), unlike 'testModule'. The definition name is FULLY QUALIFIED under
-- 'modName' (matching 'testModule'/'termsOnlyModule's convention), since 'moduleFingerprint'
-- prints a term definition's raw (unprocessed) name, and a parsed module's term definition names
-- are always fully qualified by 'qualifyLocalName' -- a bare name here would make the expected
-- and actual fingerprints disagree on qualification alone, independent of what the test is
-- actually checking.
testModule2 :: String -> [String] -> TypedTerm Term -> TypedTerm Module
testModule2 modName deps body = Packaging.module_
  (Packaging.moduleName2 $ Phantoms.string modName)
  nothing
  (Phantoms.list [Packaging.moduleDependency (Packaging.moduleName2 $ Phantoms.string d) nothing | d <- deps])
  (Phantoms.list [Packaging.definitionTerm (termDefOf (modName L.++ ".impl") body)])

-- | A bare variable reference INSIDE an annotation map payload must resolve through the
-- universe exactly like an ordinary term-position reference (#711/#837): 'Thing' (declared only
-- in 'test.annPayloadDep') must come back fully qualified as 'test.annPayloadDep.Thing' after a
-- print -> parse round trip, not stay bare (which 'resolveNameRefsInTermWith''s '_Term_annotated'
-- case previously never even visited -- it recursed into the annotated BODY only, leaving the
-- annotation PAYLOAD -- itself a Term -- untouched).
annotationPayloadBareRefRoundtripTest :: TypedTerm TestCaseWithMetadata
annotationPayloadBareRefRoundtripTest = moduleWithUniverseRoundtripTest
  "a bare variable inside an annotation map payload resolves through the universe (#711/#837)"
  annotationPayloadBareRefModule
  [universeEntry "test.annPayloadDep" ["Thing"], universeEntry "test.annPayloadUser" ["impl"]]

-- | Parse a module's source text against a universe, reporting "ok" or the error (#884).
missingAliasParseTest :: String -> String -> TypedTerm TestCaseWithMetadata
missingAliasParseTest testName expectedStr = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "m" $ Phantoms.string "ok")
    (ParsePackaging.parseModuleWith @@ universe @@ (Sets.empty :: TypedTerm (S.Set Name)) @@ Phantoms.string (sourceFor testName)))
  (Phantoms.string expectedStr)
  where
    universe = Maps.fromList $ Phantoms.list [Phantoms.pair k v | (k, v) <- [
      universeEntry "hydra.core.lib.math" ["cos"],
      universeEntry "math" ["cos"]]]
    sourceFor name
      | name == bareName = "module test.alias\n\nimport hydra.core.lib.math\n\nterm foo = math.cos\n"
      | name == aliasedName = "module test.alias\n\nimport hydra.core.lib.math as math\n\nterm foo = math.cos\n"
      | otherwise = "module test.alias\n\nimport hydra.core.lib.math\nimport math\n\nterm foo = math.cos\n"

bareName, aliasedName :: String
bareName = "a bare import does not make its last segment an alias: the error names the missing alias"
aliasedName = "an 'as math' import still resolves math.cos"

-- | A dotted name whose prefix is the last segment of a bare import is reported with the missing alias (#884).
missingImportAliasGroup :: TypedTermDefinition TestGroup
missingImportAliasGroup = define "missingImportAliasGroup" $
  doc "A dotted name that needs an import alias fails with an error naming the alias (#884)" $
  Testing.testGroup (string "missing import alias") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    missingAliasParseTest bareName
      "math.cos: no binding; did you mean `import hydra.core.lib.math as math`?",
    missingAliasParseTest aliasedName "ok",
    missingAliasParseTest "an absolute name that resolves in a module in scope is not flagged" "ok"])

-- | A minimal module with one dependency, published by the given package, for the
-- 'from <package>' clause of an import (#980). The body references 'hydra.dep', because an unreferenced
-- import is not printed at all.
moduleWithPackagedImport :: String -> String -> TypedTerm Module
moduleWithPackagedImport nsStr pkg = Packaging.module_
  (nsLit nsStr) Phantoms.nothing
  (Phantoms.list [Packaging.moduleDependency (nsLit "hydra.dep") (Phantoms.just $ Packaging.packageName2 $ Phantoms.string pkg)])
  (Phantoms.list [Packaging.definitionType (Packaging.typeDefinition
    (Core.name $ Phantoms.string (nsStr L.++ ".T")) nothing (monoScheme (T.variable "hydra.dep.X")))])

moduleAliasGroup :: TypedTermDefinition TestGroup
moduleAliasGroup = define "moduleAliasGroup" $
  doc "Import aliasing: every cross-module dependency is aliased, and module->print->parse round-trips to an identical module (#711, #804, #805)" $
  Testing.testGroup (string "import aliases") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    moduleAliasPrintTest,
    moduleCollisionPrintTest,
    moduleAliasPathTest,
    moduleAliasRoundtripTest,
    moduleCollisionRoundtripTest,
    annotationPayloadBareRefRoundtripTest,
    noCollisionPrintTest,
    noCollisionRoundtripTest,
    perReferencePrintTest,
    perReferenceRoundtripTest,
    modulePrintTest "a hyphenated package name is backtick-escaped in 'from' (#980)"
      (moduleWithPackagedImport "hydra.app" "hydra-kernel")
      "# hydra-syntax: 3\nmodule hydra.app\n\nimport hydra.dep as dep from `hydra-kernel`\n\ntype T = dep.X",
    modulePrintTest "a bare package name is not escaped in 'from' (#980)"
      (moduleWithPackagedImport "hydra.app" "kernel")
      "# hydra-syntax: 3\nmodule hydra.app\n\nimport hydra.dep as dep from kernel\n\ntype T = dep.X",
    modulePrintTest "a dotted package name is backtick-escaped in 'from' (#980)"
      (moduleWithPackagedImport "hydra.app" "hydra.kernel")
      "# hydra-syntax: 3\nmodule hydra.app\n\nimport hydra.dep as dep from `hydra.kernel`\n\ntype T = dep.X",
    moduleRoundtripTest "a hyphenated package name round-trips through 'from' (#980)"
      (moduleWithPackagedImport "hydra.app" "hydra-kernel"),
    moduleRoundtripTest "a dotted package name round-trips through 'from' (#980)"
      (moduleWithPackagedImport "hydra.app" "hydra.kernel")])

-- | A universe entry: (module name, its full set of declared names). The universe map's values
-- are FULLY QUALIFIED 'Name's ('module.local', matching 'Names.qname's own construction and
-- 'Print.Packaging.moduleAliasesWith'/'Parse.Packaging.resolveNameRefWith's membership checks
-- against it), built here from the module name plus a list of local-name strings for test
-- brevity.
universeEntry :: String -> [String] -> (TypedTerm ModuleName, TypedTerm (S.Set Name))
universeEntry modName localNames = (Packaging.moduleName2 $ Phantoms.string modName,
  Sets.fromList (Phantoms.list [Core.name (Phantoms.string (modName L.++ "." L.++ n)) | n <- localNames]))

-- | Print a module given an explicit universe map (#5/#711).
moduleWithUniversePrintTest :: String -> TypedTerm Module -> [(TypedTerm ModuleName, TypedTerm (S.Set Name))] -> String -> TypedTerm TestCaseWithMetadata
moduleWithUniversePrintTest testName m universeEntries expectedStr = universalCase testName
  (PrintPackaging.moduleDefinitionWith @@ (Maps.fromList $ Phantoms.list [Phantoms.pair k v | (k, v) <- universeEntries]) @@ m)
  (Phantoms.string expectedStr)

-- | print(universe) -> parse(SAME universe) -> fingerprint round-trip test (#5/#711): unlike
-- 'roundtripFingerprint' (which always uses the context-free 'module''/'parseModule'), this drives
-- both sides through the SAME explicit universe map, exactly mirroring how a real caller (the
-- build/sync, loading all modules together) would use 'moduleDefinitionWith'/'parseModuleWith' in
-- tandem.
-- | 'parseModuleWith' is self-contained given 'universe': it scopes its own resolution to the
-- printed text's own recovered import lines (every real dependency, aliased or bare-safe, always
-- has one -- staging's 2026-11-01 ruling), using 'universe' only to look up each import's
-- declared names. So this test helper passes the SAME 'universeMap' to both the printer and the
-- parser -- no narrowing needed, matching how a real caller (which only has the universe, not
-- the original in-memory 'Module') would use it.
moduleWithUniverseRoundtripTest :: String -> TypedTerm Module -> [(TypedTerm ModuleName, TypedTerm (S.Set Name))] -> TypedTerm TestCaseWithMetadata
moduleWithUniverseRoundtripTest testName m universeEntries = universalCase testName actual expected
  where
    universeMap = Maps.fromList $ Phantoms.list [Phantoms.pair k v | (k, v) <- universeEntries]
    printed = PrintPackaging.moduleDefinitionWith @@ universeMap @@ m
    actual = Eithers.either
      (Phantoms.lambda "e" $ Phantoms.var "e")
      (Phantoms.lambda "mod2" $ moduleFingerprint (Phantoms.var "mod2"))
      (ParsePackaging.parseModuleWith @@ universeMap @@ (Sets.empty :: TypedTerm (S.Set Name)) @@ printed)
    expected = moduleFingerprint m

-- | Two modules that both declare 'Foo', with 'hydra.a' also declaring 'Solo' (#906). 'T3' references only 'Solo', which no
-- other import declares.
perReferenceModule :: TypedTerm Module
perReferenceModule = testModule "hydra.app"
  ["hydra.a", "hydra.b"]
  [("T1", monoScheme (T.variable "hydra.a.Foo")),
   ("T2", monoScheme (T.pair (T.variable "hydra.a.Foo") (T.variable "hydra.b.Foo"))),
   ("T3", monoScheme (T.variable "hydra.a.Solo"))]

perReferenceUniverse :: [(TypedTerm ModuleName, TypedTerm (S.Set Name))]
perReferenceUniverse = [
  universeEntry "hydra.a" ["Foo", "Solo"],
  universeEntry "hydra.b" ["Foo"]]

-- | With a universe, a colliding name is prefixed and a unique name from the same module stays bare, while the module
-- that has an ambiguous reference is the only one that needs an alias (#906).
perReferencePrintTest :: TypedTerm TestCaseWithMetadata
perReferencePrintTest = moduleWithUniversePrintTest
  "only the ambiguous references carry the alias prefix (#906)"
  perReferenceModule
  perReferenceUniverse
  (L.intercalate "\n" [
    "# hydra-syntax: 3",
    "module hydra.app",
    "",
    "import hydra.a as a",
    "import hydra.b as b",
    "",
    "type T1 = a.Foo",
    "",
    "type T2 = (a.Foo, b.Foo)",
    "",
    "type T3 = Solo"])

-- | Print and reparse against the same universe: the bare 'Solo' resolves to 'hydra.a.Solo' and the prefixed names to their
-- own modules (#906).
perReferenceRoundtripTest :: TypedTerm TestCaseWithMetadata
perReferenceRoundtripTest = moduleWithUniverseRoundtripTest
  "a module with colliding and unique imports round-trips through per-reference printing (#906)"
  perReferenceModule
  perReferenceUniverse

-- | Without a collision every import prints bare, and so does every reference (#906).
noCollisionModule :: TypedTerm Module
noCollisionModule = testModule "hydra.app"
  ["hydra.a", "hydra.c"]
  [("T1", monoScheme (T.pair (T.variable "hydra.a.Foo") (T.variable "hydra.c.Bar")))]

noCollisionUniverse :: [(TypedTerm ModuleName, TypedTerm (S.Set Name))]
noCollisionUniverse = [
  universeEntry "hydra.a" ["Foo"],
  universeEntry "hydra.c" ["Bar"]]

noCollisionPrintTest :: TypedTerm TestCaseWithMetadata
noCollisionPrintTest = moduleWithUniversePrintTest
  "without a collision every import and reference prints bare (#906)"
  noCollisionModule
  noCollisionUniverse
  (L.intercalate "\n" [
    "# hydra-syntax: 3",
    "module hydra.app",
    "",
    "import hydra.a",
    "import hydra.c",
    "",
    "type T1 = (Foo, Bar)"])

noCollisionRoundtripTest :: TypedTerm TestCaseWithMetadata
noCollisionRoundtripTest = moduleWithUniverseRoundtripTest
  "a module with no collisions round-trips through per-reference printing (#906)"
  noCollisionModule
  noCollisionUniverse

-- | Staging's original counterexample (2026-11-11) argued that module A importing 'logic'
-- (referencing only 'logic.ifElse') and 'foo' (an UNRELATED, never-referenced import that also
-- declares a local name 'ifElse') should force 'ifElse' to print qualified, since the FULL
-- declared set of every DECLARED import -- not just what A references -- was the collision scope
-- at the time. That scope was later found to break round-trip IDEMPOTENCE on real kernel modules
-- (print(m) != print(parse(print(m))), since a module's full DECLARED dependency list is not
-- recoverable from the printed text -- only its ACTUALLY-REFERENCED imports are, because those
-- are exactly what gets a printed import line). The collision scope is now exactly the
-- actually-referenced module set ('nssAsList'), so an import that is declared but never
-- referenced -- like 'foo' here -- can never appear in the printed text and so poses no real
-- collision risk; 'ifElse' now correctly prints BARE. This test is kept to document and lock in
-- that narrowing (2026-11-12), not to assert the original qualified-output claim.
ambiguousOwnerCounterexampleModule :: TypedTerm Module
ambiguousOwnerCounterexampleModule = testModule "hydra.example.ambiguous"
  ["hydra.logic", "hydra.foo"]
  [("UsesIfElse", monoScheme (T.variable "hydra.logic.ifElse"))]

ambiguousOwnerCounterexampleUniverse :: [(TypedTerm ModuleName, TypedTerm (S.Set Name))]
ambiguousOwnerCounterexampleUniverse = [
  universeEntry "hydra.logic" ["ifElse", "and", "or"],
  universeEntry "hydra.foo" ["ifElse", "bar"]]

ambiguousOwnerCounterexamplePrintTest :: TypedTerm TestCaseWithMetadata
ambiguousOwnerCounterexamplePrintTest = moduleWithUniversePrintTest
  "an UNREFERENCED import's declared name never forces qualification (collision scope = referenced modules only, 2026-11-12)"
  ambiguousOwnerCounterexampleModule
  ambiguousOwnerCounterexampleUniverse
  (L.intercalate "\n" [
    "# hydra-syntax: 3",
    "module hydra.example.ambiguous",
    "",
    "import hydra.logic",
    "",
    "type UsesIfElse = ifElse"])

ambiguousOwnerCounterexampleRoundtripTest :: TypedTerm TestCaseWithMetadata
ambiguousOwnerCounterexampleRoundtripTest = moduleWithUniverseRoundtripTest
  "the unreferenced-import case round-trips (module->print->parse with the same universe)"
  ambiguousOwnerCounterexampleModule
  ambiguousOwnerCounterexampleUniverse

-- | A dependency module whose local name collides with one of the PRINTED module's own
-- definitions: 'hydra.lib' declares 'Widget' (among others), and the printed module ALSO defines
-- its own 'Widget'. Per 'parseModuleWith's resolution order (local binder, THEN own definitions,
-- THEN imports), a bare 'Widget' reference would resolve to the module's OWN 'Widget' on reparse
-- -- not 'hydra.lib.Widget' -- so the import's reference to 'Widget' must print qualified, even
-- though 'Widget' is otherwise unique among the imports in scope.
ownNameCollisionModule :: TypedTerm Module
ownNameCollisionModule = testModule "hydra.example.ownclash"
  ["hydra.lib"]
  [("Widget", monoScheme T.string),
   ("UsesLibWidget", monoScheme (T.variable "hydra.lib.Widget"))]

ownNameCollisionUniverse :: [(TypedTerm ModuleName, TypedTerm (S.Set Name))]
ownNameCollisionUniverse = [universeEntry "hydra.lib" ["Widget", "Thing"]]

ownNameCollisionPrintTest :: TypedTerm TestCaseWithMetadata
ownNameCollisionPrintTest = moduleWithUniversePrintTest
  "an import's local name colliding with the module's OWN definition forces qualification"
  ownNameCollisionModule
  ownNameCollisionUniverse
  (L.intercalate "\n" [
    "# hydra-syntax: 3",
    "module hydra.example.ownclash",
    "",
    "import hydra.lib as lib",
    "",
    "type Widget = string",
    "",
    "type UsesLibWidget = lib.Widget"])

ownNameCollisionRoundtripTest :: TypedTerm TestCaseWithMetadata
ownNameCollisionRoundtripTest = moduleWithUniverseRoundtripTest
  "own-definition/import local-name collision round-trips, resolving the bare name to the module's own definition"
  ownNameCollisionModule
  ownNameCollisionUniverse

-- | Staging's scope refinement (2026-11-11): the collision check that gates bareness must be
-- scoped to the printed module's own definitions plus its ACTUAL imports, never every module the
-- universe happens to contain -- 'parseModuleWith' only ever resolves a bare name against the
-- module's own definitions and its declared imports, so an UNIMPORTED module sharing a common
-- local name poses no real ambiguity risk. 'hydra.unrelated' here also declares 'ifElse' (same
-- local name as 'hydra.logic.ifElse', the one actually referenced), but since
-- 'hydra.example.unimported' never imports 'hydra.unrelated' at all, that collision must NOT force
-- qualification -- 'ifElse' should print bare.
unimportedCollisionModule :: TypedTerm Module
unimportedCollisionModule = testModule "hydra.example.unimported"
  ["hydra.logic"]
  [("UsesIfElse", monoScheme (T.variable "hydra.logic.ifElse"))]

unimportedCollisionUniverse :: [(TypedTerm ModuleName, TypedTerm (S.Set Name))]
unimportedCollisionUniverse = [
  universeEntry "hydra.logic" ["ifElse", "and", "or"],
  universeEntry "hydra.unrelated" ["ifElse", "somethingElse"]]

unimportedCollisionPrintTest :: TypedTerm TestCaseWithMetadata
unimportedCollisionPrintTest = moduleWithUniversePrintTest
  "a same-local-name module that is NOT imported does not block bareness (scoped collision check)"
  unimportedCollisionModule
  unimportedCollisionUniverse
  (L.intercalate "\n" [
    "# hydra-syntax: 3",
    "module hydra.example.unimported",
    "",
    "import hydra.logic",
    "",
    "type UsesIfElse = ifElse"])

unimportedCollisionRoundtripTest :: TypedTerm TestCaseWithMetadata
unimportedCollisionRoundtripTest = moduleWithUniverseRoundtripTest
  "scoped-collision bare module round-trips (module->print->parse with the same universe)"
  unimportedCollisionModule
  unimportedCollisionUniverse

-- | Verify PRINT->PARSE->PRINT idempotence (the printed TEXT is stable under a second
-- parse+print pass, not just that the printed text parses back to a module with the same
-- fingerprint, which 'moduleWithUniverseRoundtripTest'/'moduleFingerprint' check and which is NOT
-- sufficient to catch a collision-scope asymmetry between the original in-memory 'Module' and the
-- one 'parseModuleWith' reconstructs from text, per 2026-11-12's bug: using 'moduleDependencies'
-- (a module's full DECLARED dependency list, which can include entries never referenced, and so
-- never recoverable from the printed text) in the printer's collision scope let a FIRST print see
-- a collision the SECOND print (of the reparsed module, whose 'moduleDependencies' is reconstructed
-- from only the printed import lines) no longer sees, so the two printed strings differed.
moduleWithUniverseIdempotenceTest :: String -> TypedTerm Module -> [(TypedTerm ModuleName, TypedTerm (S.Set Name))] -> TypedTerm TestCaseWithMetadata
moduleWithUniverseIdempotenceTest testName m universeEntries = universalCase testName actual expected
  where
    universeMap = Maps.fromList $ Phantoms.list [Phantoms.pair k v | (k, v) <- universeEntries]
    printed1 = PrintPackaging.moduleDefinitionWith @@ universeMap @@ m
    actual = Eithers.either
      (Phantoms.lambda "e" $ Phantoms.var "e")
      (Phantoms.lambda "mod2" $ PrintPackaging.moduleDefinitionWith @@ universeMap @@ (Phantoms.var "mod2"))
      (ParsePackaging.parseModuleWith @@ universeMap @@ (Sets.empty :: TypedTerm (S.Set Name)) @@ printed1)
    expected = printed1

-- | A module whose DECLARED dependency list ('moduleDependencies', via 'testModule's explicit
-- deps) includes a module ('hydra.unreferencedclash') that is never actually referenced in the
-- body, and which happens to declare the same local name ('shared') as a module that IS
-- referenced ('hydra.used'). Mirrors the real-kernel shape that broke idempotence (a blanket-style
-- declared-but-unreferenced dependency colliding with a referenced one): the collision scope must
-- be exactly the actually-referenced module set, or the first print (seeing the full declared
-- list) could alias 'used' while the reparsed module's narrower, text-recovered dependency list no
-- longer does, differing from the first print.
idempotenceClashModule :: TypedTerm Module
idempotenceClashModule = testModule "hydra.example.idempotenceclash"
  ["hydra.used", "hydra.unreferencedclash"]
  [("UsesShared", monoScheme (T.variable "hydra.used.shared"))]

idempotenceClashUniverse :: [(TypedTerm ModuleName, TypedTerm (S.Set Name))]
idempotenceClashUniverse = [
  universeEntry "hydra.used" ["shared", "other"],
  universeEntry "hydra.unreferencedclash" ["shared", "unrelated"]]

idempotenceClashIdempotenceTest :: TypedTerm TestCaseWithMetadata
idempotenceClashIdempotenceTest = moduleWithUniverseIdempotenceTest
  "a declared-but-unreferenced dependency colliding with a referenced one does not break print->parse->print idempotence (2026-11-12)"
  idempotenceClashModule
  idempotenceClashUniverse

-- | A module whose term body constructs a one-field record/injection-sugar term over a type
-- defined in ANOTHER module ('hydra.shapes.Shape', a union). 'correctInjectionsInTerm' (run inside
-- the base 'parseModule', before any universe is in play) only sees THIS module's own type
-- definitions, so it cannot tell that 'shapes.Shape{circle}' is an injection, not a record, without
-- cross-module type-shape info (#5/#837). Verifies both that the printed text round-trips AND that
-- the reparsed term is actually a 'Term.inject' (not a 'Term.record' that merely happens to print
-- the same way), by fingerprinting the term's own constructor tag alongside its field.
crossModuleInjectionModule :: TypedTerm Module
crossModuleInjectionModule = Packaging.module_
  (Packaging.moduleName2 $ Phantoms.string "hydra.example.crossmoduleinject")
  nothing
  (Phantoms.list [Packaging.moduleDependency (Packaging.moduleName2 $ Phantoms.string "hydra.shapes") nothing])
  (Phantoms.list [
    Packaging.definitionTerm (Packaging.termDefinition (nm "hydra.example.crossmoduleinject.makeCircle") nothing nothing
      (Core.termRecord (Core.record (nm "hydra.shapes.Shape") (Phantoms.list [unitFld "circle"]))))])

crossModuleInjectionUniverse :: [(TypedTerm ModuleName, TypedTerm (S.Set Name))]
crossModuleInjectionUniverse = [universeEntry "hydra.shapes" ["Shape"]]

crossModuleInjectionUnionNames :: TypedTerm (S.Set Name)
crossModuleInjectionUnionNames = Sets.fromList (Phantoms.list [nm "hydra.shapes.Shape"])

-- | Verify the cross-module injection correction directly: parse a one-field
-- 'hydra.shapes.Shape{circle}' construct against the union-names set and confirm the resulting
-- term is actually a 'Term.inject', not a 'Term.record' (the grammar prints both identically, so
-- only the parsed AST's own shape distinguishes them).
crossModuleInjectionCorrectionTest :: TypedTerm TestCaseWithMetadata
crossModuleInjectionCorrectionTest = universalCase
  "a cross-module one-field construct over a KNOWN union type name parses as an injection, not a record (#5/#837)"
  actual
  expected
  where
    printed = PrintPackaging.moduleDefinitionWith @@ (Maps.fromList $ Phantoms.list [Phantoms.pair k v | (k, v) <- crossModuleInjectionUniverse]) @@ crossModuleInjectionModule
    universeMap = Maps.fromList $ Phantoms.list [Phantoms.pair k v | (k, v) <- crossModuleInjectionUniverse]
    actual = Eithers.either
      (Phantoms.lambda "e" $ Phantoms.var "e")
      (Phantoms.lambda "mod2" $ isInjectBodyOfFirstTermDef (Phantoms.var "mod2"))
      (ParsePackaging.parseModuleWith @@ universeMap @@ crossModuleInjectionUnionNames @@ printed)
    expected = Phantoms.string "inject"
    isInjectBodyOfFirstTermDef m = Optionals.match
      (Lists.head (Packaging.moduleDefinitions m))
      (Phantoms.string "no-definitions")
      ("d" ~> Phantoms.match _Definition (Phantoms.var "d") (Just $ Phantoms.string "not-a-term") [
        _Definition_term>>: "td" ~> Phantoms.match _Term (Packaging.termDefinitionBody (Phantoms.var "td")) (Just $ Phantoms.string "not-record-or-inject") [
          _Term_record>>: constant $ Phantoms.string "record",
          _Term_inject>>: constant $ Phantoms.string "inject"]])

unqualifiedNamesGroup :: TypedTermDefinition TestGroup
unqualifiedNamesGroup = define "unqualifiedNamesGroup" $
  doc "Unqualified (bare) cross-module name printing when provably safe, and the universe-aware parser resolution that makes it round-trip (#5/#711)" $
  Testing.testGroup (string "unqualified names") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    ambiguousOwnerCounterexamplePrintTest,
    ambiguousOwnerCounterexampleRoundtripTest,
    crossModuleInjectionCorrectionTest,
    idempotenceClashIdempotenceTest,
    ownNameCollisionPrintTest,
    ownNameCollisionRoundtripTest,
    unimportedCollisionPrintTest,
    unimportedCollisionRoundtripTest])

----------------------------------------------------------------------------------------------
-- #809: nominal construction/elimination sugar (Wave 1 -- record/injection/wrap + project/unwrap).
-- These are graph-free string round-trips (print -> parse -> print). Note: an injection prints as
-- the SAME one-field record-style construct string 'Name{field}', so its string round-trip passes
-- without the packaging-pass injection correction (which operates at the AST level against a schema
-- graph, exercised separately once Parse/Packaging.hs's correction lands).

-- | Print a term, parse the printed text back, and re-print -- compares to the original printed
-- form (self-comparing string round-trip, mirroring 'signatureRoundtripTest').
termRoundtripTest :: String -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
termRoundtripTest testName t = universalCase testName actual expected
  where
    printed = PrintCore.term @@ t
    actual = Eithers.either
      (Phantoms.lambda "e" $ Phantoms.var "e")
      (Phantoms.lambda "t2" $ PrintCore.term @@ Phantoms.var "t2")
      (ParseCore.parseTerm @@ printed)
    expected = printed

-- | Print a term and compare against an exact expected string -- pins the canonical sugar form.
termPrintTest :: String -> TypedTerm Term -> String -> TypedTerm TestCaseWithMetadata
termPrintTest testName t expectedStr = universalCase testName
  (PrintCore.term @@ t)
  (Phantoms.string expectedStr)

-- | Print a type and compare against an exact expected string -- pins the canonical sugar form
-- (mirrors 'termPrintTest'). Used for the multi-binder 'forall a, b.' collapsing (#711): a plain
-- round-trip test alone would not catch a regression that collapses too eagerly or not at all,
-- since the self-comparing round-trip only checks print-parse-print stability, not which
-- surface form the printer actually chose.
typePrintTest :: String -> TypedTerm Type -> String -> TypedTerm TestCaseWithMetadata
typePrintTest testName t expectedStr = universalCase testName
  (PrintCore.type_ @@ t)
  (Phantoms.string expectedStr)

-- | Print a type, parse the printed text back, and re-print -- compares to the original printed
-- form (self-comparing string round-trip, mirroring 'termRoundtripTest'/'signatureRoundtripTest').
typeRoundtripTest :: String -> TypedTerm Type -> TypedTerm TestCaseWithMetadata
typeRoundtripTest testName t = universalCase testName actual expected
  where
    printed = PrintCore.type_ @@ t
    actual = Eithers.either
      (Phantoms.lambda "e" $ Phantoms.var "e")
      (Phantoms.lambda "t2" $ PrintCore.type_ @@ Phantoms.var "t2")
      (ParseCore.parseType @@ printed)
    expected = printed

-- | Parse an input string, re-print the parsed term, and compare to the printed form of an expected
-- term. Used for the applied 'case' sugar (#809 Wave 2), which is PARSE-ONLY: 'case T x {…}'
-- desugars to 'application(cases(T){…}) x', and the printer re-emits only that desugared form, so a
-- self-round-trip would not reproduce the 'case' spelling. This checks the desugaring directly:
-- parse('case …') must equal the hand-built applied-'cases' term (compared via their printed forms).
caseSugarParseTest :: String -> String -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
caseSugarParseTest testName input expected = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "t2" $ PrintCore.term @@ Phantoms.var "t2")
    (ParseCore.parseTerm @@ Phantoms.string input))
  (PrintCore.term @@ expected)

-- Applied-case desugaring builders (#809 Wave 2).
lamT :: String -> TypedTerm Term -> TypedTerm Term
lamT v body = Core.termLambda (Core.lambda (nm v) nothing body)

varT :: String -> TypedTerm Term
varT v = Core.termVariable (nm v)

appT :: TypedTerm Term -> TypedTerm Term -> TypedTerm Term
appT f a = Core.termApplication (Core.application f a)

-- cases(T){alts}, with optional default
casesT :: String -> [TypedTerm Field] -> Maybe (TypedTerm Term) -> TypedTerm Term
casesT tname alts mdef = Core.termCases (Core.caseStatement (nm tname)
  (maybe nothing just mdef)
  (Phantoms.list [Core.caseAlternative (Core.fieldName f) (Core.fieldTerm f) | f <- alts]))

-- Expected desugaring of: case example.Color x { red y = "r", green = "g", _ = "c" }
--   → application(cases(example.Color){ red = λy. "r", green = "g", _default = "c" }) x
caseSugarExpected :: TypedTerm Term
caseSugarExpected = appT
  (casesT "example.Color"
    [fld "red" (lamT "y" (strT "r")), fld "green" (strT "g")]
    (Just (strT "c")))
  (varT "x")

-- | Parse a term and print the body under its outermost annotation, or "not annotated". This checks which node a
-- '@' suffix attached to: two parses can print alike while their trees differ (#857).
termAnnotationBodyTest :: String -> String -> String -> TypedTerm TestCaseWithMetadata
termAnnotationBodyTest testName input expectedBody = universalCase testName actual (Phantoms.string expectedBody)
  where
    actual = Eithers.either
      (Phantoms.lambda "e" $ Phantoms.var "e")
      (Phantoms.lambda "t" $ Phantoms.match _Term (Phantoms.var "t") (Just $ Phantoms.string "not annotated") [
        _Term_annotated>>: "at" ~> PrintCore.term @@ Core.annotatedTermBody (Phantoms.var "at")])
      (ParseCore.parseTerm @@ Phantoms.string input)

-- | Parse a sugared input string and compare the PRINTED parse result against the printed form of an
-- expected (hand-built, already-desugared) term. This is the test shape for #811 PARSE-ONLY sugar:
-- the printer never emits these forms, so round-trip can't exercise them; instead we assert that
-- 'parse(sugar)' yields exactly the explicit desugared term. Comparing printed strings (rather than
-- the raw 'Either') keeps a parse failure legible (the error message surfaces as the actual value).
termParseTest :: String -> String -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
termParseTest testName input expectedTerm = universalCase testName actual expected
  where
    actual = Eithers.either
      (Phantoms.lambda "e" $ Phantoms.var "e")
      (Phantoms.lambda "t2" $ PrintCore.term @@ Phantoms.var "t2")
      (ParseCore.parseTerm @@ Phantoms.string input)
    expected = PrintCore.term @@ expectedTerm

-- | Assert that an input does NOT parse as a term (e.g. an operator lacking its required surrounding
-- whitespace, #857). A parse failure yields the fixed string "no parse"; an unexpected success yields the
-- printed term, so a failing case shows what the input was misread as.
termRejectTest :: String -> String -> TypedTerm TestCaseWithMetadata
termRejectTest testName input = universalCase testName actual (Phantoms.string "no parse")
  where
    actual = Eithers.either
      (Phantoms.lambda "e" $ Phantoms.string "no parse")
      (Phantoms.lambda "t2" $ PrintCore.term @@ Phantoms.var "t2")
      (ParseCore.parseTerm @@ Phantoms.string input)

-- Term builders (shallow DSL) for the sugar fixtures.
nm :: String -> TypedTerm Name
nm s = Core.name $ Phantoms.string s

strT :: String -> TypedTerm Term
strT s = Core.termLiteral (Core.literalString $ Phantoms.string s)

i32T :: Int -> TypedTerm Term
i32T n = Core.termLiteral (Core.literalInteger (Core.integerValueInt32 (Phantoms.int32 n)))

fld :: String -> TypedTerm Term -> TypedTerm Field
fld n t = Core.field (nm n) t

unitFld :: String -> TypedTerm Field
unitFld n = Core.field (nm n) Core.termUnit

-- record Person{firstName = "Alice", age = 30:int32}
recordPersonTerm :: TypedTerm Term
recordPersonTerm = Core.termRecord (Core.record (nm "example.Person")
  (Phantoms.list [fld "firstName" (strT "Alice"), fld "age" (i32T 30)]))

-- record Person{contactInfo, firstName = "Arthur"} -- bareword unit field
recordBarewordTerm :: TypedTerm Term
recordBarewordTerm = Core.termRecord (Core.record (nm "example.Person")
  (Phantoms.list [unitFld "contactInfo", fld "firstName" (strT "Arthur")]))

-- injection Color{red} -- unit-valued variant (prints identically to a one-bare-field record)
injectUnitTerm :: TypedTerm Term
injectUnitTerm = Core.termInject (Core.injection (nm "example.Color") (unitFld "red"))

-- injection Length{meters = 1.0:float64-ish} -- data-carrying variant (use int for simplicity)
injectDataTerm :: TypedTerm Term
injectDataTerm = Core.termInject (Core.injection (nm "example.Length") (fld "meters" (i32T 1)))

-- wrap Meters{100:int32} -- literal body, sugars safely
wrapLiteralTerm :: TypedTerm Term
wrapLiteralTerm = Core.termWrap (Core.wrappedTerm (nm "example.Meters") (i32T 100))

-- wrap Meters{x} -- variable body, must keep keyword form 'wrap(...)'
wrapVariableTerm :: TypedTerm Term
wrapVariableTerm = Core.termWrap (Core.wrappedTerm (nm "example.Meters") (Core.termVariable (nm "x")))

-- project Person[firstName]
projectTermVal :: TypedTerm Term
projectTermVal = Core.termProject (Core.projection (nm "example.Person") (nm "firstName"))

-- unwrap Meters[]
unwrapTermVal :: TypedTerm Term
unwrapTermVal = Core.termUnwrap (nm "example.Meters")

-- A name literal's expected parse: the wrapped string 'Name{"s"}' (#847).
nameLitT :: String -> TypedTerm Term
nameLitT s = Core.termWrap (Core.wrappedTerm (nm "hydra.core.model.Name") (strT s))

nameLiteralGroup :: TypedTermDefinition TestGroup
nameLiteralGroup = define "nameLiteralGroup" $
  doc "Name literal sugar (#847): &name is a Name, resolved against the module scope; &\"s\" is verbatim" $
  Testing.testGroup (string "name literals") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    termParseTest "qualified name literal"
      "&hydra.core.model.Term" (nameLitT "hydra.core.model.Term"),
    termParseTest "unqualified name literal outside a module is taken verbatim (nothing to resolve against)"
      "&cx" (nameLitT "cx"),
    termParseTest "string-literal name literal is always verbatim"
      "&\"weird name\"" (nameLitT "weird name"),
    termParseTest "backticked name literal admits any name"
      "&`weird name`" (nameLitT "weird name"),
    termParseTest "backticked name literal admits a reserved word"
      "&`type`" (nameLitT "type"),
    termParseTest "name literal as a function argument"
      "f &x" (appT (Core.termVariable (nm "f")) (nameLitT "x")),
    termParseTest "name literal as a record field value"
      "hydra.core.model.Type{variable = &hydra.core.graph.Graph}"
      (Core.termRecord (Core.record (nm "hydra.core.model.Type")
        (Phantoms.list [fld "variable" (nameLitT "hydra.core.graph.Graph")]))),
    nameLiteralOwnDefinitionTest,
    nameLiteralImportTest,
    nameLiteralIgnoresBindersTest,
    nameLiteralVerbatimInModuleTest,
    nameLiteralUnresolvedTest])

-- | In a module, an unqualified '&name' resolves to the module's own definition, like a bare reference (#847)
nameLiteralOwnDefinitionTest :: TypedTerm TestCaseWithMetadata
nameLiteralOwnDefinitionTest = universalCase "name literal resolves to the module's own definition"
  (parseModulesResultText [] [
    ("a.hydra", "module test.a\n\nterm base = 1:int32\nterm n = &base\n")])
  (moduleFingerprint (termsOnlyModule "test.a" [("base", i32T 1), ("n", nameLitT "test.a.base")]))

-- | An unqualified '&name' declared by an import resolves to that import's qualified name (#847)
nameLiteralImportTest :: TypedTerm TestCaseWithMetadata
nameLiteralImportTest = universalCase "name literal resolves through an import"
  (parseModulesResultText [] [
    ("a.hydra", "module test.a\n\nimport test.b\n\nterm n = &helper\n"),
    ("b.hydra", "module test.b\n\nterm helper = 1:int32\n")])
  (Strings.concat $ list [
    moduleFingerprint (termsOnlyModule "test.a" [("n", nameLitT "test.b.helper")]),
    string "\n",
    moduleFingerprint (termsOnlyModule "test.b" [("helper", i32T 1)])])

-- | A name literal names a declaration, so a local binder of the same name does not capture it (#847)
nameLiteralIgnoresBindersTest :: TypedTerm TestCaseWithMetadata
nameLiteralIgnoresBindersTest = universalCase "name literal is not captured by a local binder"
  (parseModulesResultText [] [
    ("a.hydra", "module test.a\n\nterm base = 1:int32\nterm n = λbase. &base\n")])
  (moduleFingerprint (termsOnlyModule "test.a" [
    ("base", i32T 1),
    ("n", Core.termLambda (Core.lambda (nm "base") nothing (nameLitT "test.a.base")))]))

-- | The string form '&"s"' is verbatim even inside a module (#847)
nameLiteralVerbatimInModuleTest :: TypedTerm TestCaseWithMetadata
nameLiteralVerbatimInModuleTest = universalCase "string-literal name literal is verbatim inside a module"
  (parseModulesResultText [] [
    ("a.hydra", "module test.a\n\nterm base = 1:int32\nterm n = &\"base\"\n")])
  (moduleFingerprint (termsOnlyModule "test.a" [("base", i32T 1), ("n", nameLitT "base")]))

-- | An unqualified '&name' that nothing declares is a hard error, like a bare reference (#847)
nameLiteralUnresolvedTest :: TypedTerm TestCaseWithMetadata
nameLiteralUnresolvedTest = universalCase "unresolvable name literal is an error"
  (parseModulesResultText [] [
    ("a.hydra", "module test.a\n\nterm n = &nope\n")])
  (string "a.hydra: unresolved bare name reference: 'nope' is not a local binder, not one of the module's own definitions, and not declared by any module in scope")

-- Builders for the encoded (quoted) form of terms and types (#847).
encInj :: String -> String -> TypedTerm Term -> TypedTerm Term
encInj tname fname t = Core.termInject (Core.injection (nm tname) (fld fname t))

encRec :: String -> [TypedTerm Field] -> TypedTerm Term
encRec tname flds = Core.termRecord (Core.record (nm tname) (Phantoms.list flds))

encVar :: String -> TypedTerm Term
encVar v = encInj "hydra.core.model.Term" "variable" (nameLitT v)

encApp :: TypedTerm Term -> TypedTerm Term -> TypedTerm Term
encApp f a = encInj "hydra.core.model.Term" "application"
  (encRec "hydra.core.model.Application" [fld "function" f, fld "argument" a])

encLam :: TypedTerm Term -> TypedTerm Term -> TypedTerm Term
encLam v body = encInj "hydra.core.model.Term" "lambda"
  (encRec "hydra.core.model.Lambda" [fld "parameter" v, fld "domain" (Core.termOptional nothing), fld "body" body])

quotationGroup :: TypedTermDefinition TestGroup
quotationGroup = define "quotationGroup" $
  doc "Quotation sugar (#847): 'quote term t' / 'quote type T' denote the Term/Type encoding, with '$x' / '$(e)' unquotes" $
  Testing.testGroup (string "quotation") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    termParseTest "quoted variable"
      "quote term x" (encVar "x"),
    termParseTest "quoted names are verbatim"
      "quote term hydra.core.model.Term" (encVar "hydra.core.model.Term"),
    termParseTest "quoted application"
      "quote term (f x)" (encApp (encVar "f") (encVar "x")),
    termParseTest "a quote takes a postfix-level argument, like 'left'"
      "quote term f x" (appT (encVar "f") (varT "x")),
    termParseTest "unquoted name in term position"
      "quote term (f $x)" (encApp (encVar "f") (varT "x")),
    termParseTest "unquoted parenthesized term in term position"
      "quote term (f $(g y))" (encApp (encVar "f") (appT (varT "g") (varT "y"))),
    termParseTest "unquotes in binder (Name) and body (Term) positions"
      "quote term (λ$n.$b)" (encLam (varT "n") (varT "b")),
    termParseTest "a lambda may follow 'quote term' without parentheses"
      "quote term λ$n.f $b" (encLam (varT "n") (encApp (encVar "f") (varT "b"))),
    termParseTest "unquote in type position inside a term quote"
      "quote term f⟨$t⟩" (encInj "hydra.core.model.Term" "typeApplication"
        (encRec "hydra.core.model.TypeApplicationTerm" [fld "body" (encVar "f"), fld "type" (varT "t")])),
    termParseTest "quoted record, with no parentheses"
      "quote term Person{name = $n}" (encInj "hydra.core.model.Term" "record"
        (encRec "hydra.core.model.Record" [fld "typeName" (nameLitT "Person"),
          fld "fields" (Core.termList $ Phantoms.list [encRec "hydra.core.model.Field" [fld "name" (nameLitT "name"), fld "term" (varT "n")]])])),
    termParseTest "quote inside an unquote"
      "quote term (f $(quote term g))" (encApp (encVar "f") (encVar "g")),
    termParseTest "quoted type"
      "quote type hydra.core.model.Term" (encInj "hydra.core.model.Type" "variable" (nameLitT "hydra.core.model.Term")),
    termParseTest "unquote in a quoted type"
      "quote type (list $t)" (encInj "hydra.core.model.Type" "list" (varT "t")),
    termParseTest "a name merely starting with 'quote' is a variable"
      "quoted" (varT "quoted"),
    universalCase "an unquote outside any quote is an error"
      (Eithers.either (Phantoms.lambda "e" $ Phantoms.var "e") (Phantoms.lambda "t" $ PrintCore.term @@ Phantoms.var "t")
        (ParseCore.parseTerm @@ Phantoms.string "f $(g x)"))
      (string "unquote outside a quote: $(g x)"),
    -- The failure is reported as 'line:col: message'; keep only the message (it has no ': ' of its own).
    universalCase "a projection chain inside a quote is an error"
      (Eithers.either
        (Phantoms.lambda "e" $ Optionals.withDefault (Phantoms.string "")
          (Lists.last (Strings.splitOn (Phantoms.string ": ") (Phantoms.var "e"))))
        (Phantoms.lambda "t" $ PrintCore.term @@ Phantoms.var "t")
        (ParseCore.parseTerm @@ Phantoms.string "quote term T/f1/f2"))
      (string "a projection chain cannot be quoted (T/f1/f2), so write each step as its own projection")])

nominalSugarGroup :: TypedTermDefinition TestGroup
nominalSugarGroup = define "nominalSugarGroup" $
  doc "Nominal construction/elimination sugar: print + round-trip (#809)" $
  Testing.testGroup (string "nominal sugar") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    termPrintTest "record sugar: multi-field"
      recordPersonTerm "example.Person{firstName = \"Alice\", age = 30:int32}",
    termRoundtripTest "record sugar: multi-field round-trips" recordPersonTerm,

    termPrintTest "record sugar: bareword unit field"
      recordBarewordTerm "example.Person{contactInfo, firstName = \"Arthur\"}",
    termRoundtripTest "record sugar: bareword unit field round-trips" recordBarewordTerm,

    termPrintTest "injection sugar: unit variant prints as bareword record-style construct"
      injectUnitTerm "example.Color{red}",
    termRoundtripTest "injection sugar: unit variant string round-trips" injectUnitTerm,

    termPrintTest "injection sugar: data variant"
      injectDataTerm "example.Length{meters = 1:int32}",
    termRoundtripTest "injection sugar: data variant string round-trips" injectDataTerm,

    termPrintTest "wrap sugar: literal body"
      wrapLiteralTerm "example.Meters{100:int32}",
    termRoundtripTest "wrap sugar: literal body round-trips" wrapLiteralTerm,

    termPrintTest "wrap: variable body keeps keyword form (ambiguous as record field otherwise)"
      wrapVariableTerm "wrap(example.Meters){x}",
    termRoundtripTest "wrap: variable body keyword form round-trips" wrapVariableTerm,

    termPrintTest "project sugar: Name/field (#857 R13)"
      projectTermVal "example.Person/firstName",
    termPrintTest "project sugar: a lowercase type name keeps Name[field] (#857 R13)"
      (Core.termProject (Core.projection (nm "example.person") (nm "firstName"))) "example.person[firstName]",
    termRoundtripTest "project sugar: lowercase type name round-trips"
      (Core.termProject (Core.projection (nm "example.person") (nm "firstName"))),
    termRoundtripTest "project sugar round-trips" projectTermVal,

    termPrintTest "unwrap sugar: Name/ (#857 R13, card 157)"
      unwrapTermVal "example.Meters/",
    termPrintTest "unwrap sugar: a lowercase type name keeps Name[]"
      (Core.termUnwrap (nm "example.meters")) "example.meters[]",
    termRoundtripTest "unwrap sugar: lowercase type name round-trips" (Core.termUnwrap (nm "example.meters")),
    termPrintTest "unwrap sugar: an applied unwrap keeps its space"
      (appT unwrapTermVal (varT "x")) "example.Meters/ x",
    termRoundtripTest "unwrap sugar: an applied unwrap round-trips" (appT unwrapTermVal (varT "x")),
    termRoundtripTest "unwrap sugar round-trips" unwrapTermVal,

    -- #822: raw 'cases' with a '_' default handler must round-trip print -> parse -> print.
    termRoundtripTest "cases: '_' default handler round-trips"
      (casesT "example.Color" [fld "red" (strT "stop"), fld "green" (strT "go")] (Just (strT "caution"))),
    termRoundtripTest "cases: '_' default only round-trips"
      (casesT "example.Color" [] (Just (strT "caution"))),

    -- #809 Wave 2: applied 'case' sugar (parse-only; desugars to an applied 'cases').
    caseSugarParseTest "case sugar: binder branch → λ-handler, nullary branch as-is, default"
      "case example.Color x { red y = \"r\", green = \"g\", _ = \"c\" }"
      caseSugarExpected,

    caseSugarParseTest "case sugar: single nullary branch desugars to applied cases"
      "case example.Color x { red = \"stop\" }"
      (appT (casesT "example.Color" [fld "red" (strT "stop")] Nothing) (varT "x")),

    -- edge: a binder branch alone → λ-handler binding the payload (no default)
    caseSugarParseTest "case sugar: binder branch desugars handler to a lambda over the payload"
      "case example.Length len { meters m = m }"
      (appT (casesT "example.Length" [fld "meters" (lamT "m" (varT "m"))] Nothing) (varT "len")),

    -- edge: a no-binder (nullary) branch keeps the handler as-is, no spurious lambda
    caseSugarParseTest "case sugar: no-binder branch keeps handler as-is"
      "case example.Color c { red = \"r\", green = \"g\" }"
      (appT (casesT "example.Color" [fld "red" (strT "r"), fld "green" (strT "g")] Nothing) (varT "c")),

    -- edge: a compound scrutinee must be parenthesized (scrutinee parsed at postfix level)
    caseSugarParseTest "case sugar: parenthesized compound scrutinee"
      "case example.Color (f y) { red = \"r\" }"
      (appT (casesT "example.Color" [fld "red" (strT "r")] Nothing) (appT (varT "f") (varT "y")))])

-- #811 'do'-block fixtures ------------------------------------------------------------------------
-- (reuses appT/lamT/varT from the #809 Wave 2 builders above; adds refT/bindT)

-- A primitive/variable reference term, e.g. the bind primitive or a plain variable.
refT :: String -> TypedTerm Term
refT s = Core.termVariable (nm s)

-- '<tag>s.bind e k' == app (app bindRef e) k
bindT :: String -> TypedTerm Term -> TypedTerm Term -> TypedTerm Term
bindT bindPrim e k = appT (appT (refT bindPrim) e) k

-- Expected desugaring of 'do either { x := e1, y := e2, r }':
--   eithers.bind e1 (λx. eithers.bind e2 (λy. r))
-- (e1 = readFile, e2 = decode applied to x; kept abstract as variable applications.)
doEitherExpected :: TypedTerm Term
doEitherExpected =
  bindT "hydra.core.lib.eithers.bind" (appT (refT "readFile") (refT "path"))
    (lamT "x"
      (bindT "hydra.core.lib.eithers.bind" (appT (refT "decode") (refT "x"))
        (lamT "y" (refT "y"))))

-- Expected desugaring of a single-bind block 'do optional { x := e, x }':
--   optionals.bind e (λx. x)
doOptionalExpected :: TypedTerm Term
doOptionalExpected =
  bindT "hydra.core.lib.optionals.bind" (refT "e") (lamT "x" (refT "x"))

-- Expected desugaring of a bare (non-binding) non-final clause 'do effect { eff, r }':
--   effects.bind eff (λ_. r)   -- wildcard binder for a sequenced/discarded clause
doEffectSeqExpected :: TypedTerm Term
doEffectSeqExpected =
  bindT "hydra.core.lib.effects.bind" (refT "eff") (lamT "_" (refT "r"))

-- Expected desugaring of a single-clause block 'do list { r }': just the result, no bind.
doListSingleExpected :: TypedTerm Term
doListSingleExpected = refT "r"

keywordPrefixedVariableGroup :: TypedTermDefinition TestGroup
keywordPrefixedVariableGroup = define "keywordPrefixedVariableGroup" $
  doc "Variables whose names merely start with the 'true'/'false' literal keywords parse as variables (#711)" $
  Testing.testGroup (string "keyword-prefixed variables") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    termParseTest "variable starting with 'true'"
      "trueExpr" (varT "trueExpr"),
    termParseTest "variable starting with 'false'"
      "falseExpr" (varT "falseExpr"),
    termParseTest "both as application arguments"
      "f trueExpr falseExpr" (appT (appT (varT "f") (varT "trueExpr")) (varT "falseExpr")),
    termParseTest "the 'true' literal is still a literal"
      "f true" (appT (varT "f") (Core.termLiteral (Core.literalBoolean true))),
    termParseTest "the 'false' literal is still a literal"
      "f false" (appT (varT "f") (Core.termLiteral (Core.literalBoolean false)))])

doSugarGroup :: TypedTermDefinition TestGroup
doSugarGroup = define "doSugarGroup" $
  doc "Monadic 'do' sugar (#811): parse-only; 'do <tag> { clauses }' desugars to <tag>s.bind chains" $
  Testing.testGroup (string "monadic do sugar") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    termParseTest "do either: two binds + result"
      "do either { x := readFile path, y := decode x, y }" doEitherExpected,
    -- newlines are insignificant: same block, multi-line, must parse identically
    termParseTest "do either: multi-line (newlines insignificant)"
      "do either {\n  x := readFile path,\n  y := decode x,\n  y\n}" doEitherExpected,
    termParseTest "do optional: single bind"
      "do optional { x := e, x }" doOptionalExpected,
    termParseTest "do effect: bare non-final clause uses wildcard binder"
      "do effect { eff, r }" doEffectSeqExpected,
    termParseTest "do list: single result clause (no bind)"
      "do list { r }" doListSingleExpected])

-- | Print a parsed term and compare with the expected text (#711 operator printing).
termPrintStringTest :: String -> String -> String -> TypedTerm TestCaseWithMetadata
termPrintStringTest testName input expectedStr = universalCase testName actual (Phantoms.string expectedStr)
  where
    actual = Eithers.either
      (Phantoms.lambda "e" $ Phantoms.var "e")
      (Phantoms.lambda "t2" $ PrintCore.term @@ Phantoms.var "t2")
      (ParseCore.parseTerm @@ Phantoms.string input)

-- | Print, re-parse and print again: the second print must equal the first (#711 operator printing).
termPrintFixpointTest :: String -> String -> TypedTerm TestCaseWithMetadata
termPrintFixpointTest testName input = universalCase testName actual expected
  where
    actual = Eithers.either
      (Phantoms.lambda "e" $ Phantoms.var "e")
      (Phantoms.lambda "t2" $ Eithers.either
        (Phantoms.lambda "e2" $ Phantoms.var "e2")
        (Phantoms.lambda "t3" $ PrintCore.term @@ Phantoms.var "t3")
        (ParseCore.parseTerm @@ (PrintCore.term @@ Phantoms.var "t2")))
      (ParseCore.parseTerm @@ Phantoms.string input)
    expected = Eithers.either
      (Phantoms.lambda "e" $ Phantoms.var "e")
      (Phantoms.lambda "t2" $ PrintCore.term @@ Phantoms.var "t2")
      (ParseCore.parseTerm @@ Phantoms.string input)

operatorPrintGroup :: TypedTermDefinition TestGroup
operatorPrintGroup = define "operatorPrintGroup" $
  doc "Printing of operator sugar (#711): saturated calls of the sugared primitives print infix with minimal parentheses; everything else stays prefix" $
  Testing.testGroup (string "operator printing") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    termPrintStringTest "print: add prints infix"
      "a + b" "a + b",
    termPrintStringTest "print: sub prints infix"
      "a - b" "a - b",
    termPrintStringTest "print: mul prints infix"
      "a * b" "a * b",
    termPrintStringTest "print: divide prints infix"
      "a / b" "a / b",
    termPrintStringTest "print: equal prints infix"
      "a == b" "a == b",
    termPrintStringTest "print: lt prints infix"
      "a < b" "a < b",
    termPrintStringTest "print: lte prints infix"
      "a <= b" "a <= b",
    termPrintStringTest "print: gt prints infix"
      "a > b" "a > b",
    termPrintStringTest "print: gte prints infix"
      "a >= b" "a >= b",
    termPrintStringTest "print: and prints infix"
      "a && b" "a && b",
    termPrintStringTest "print: or prints infix"
      "a || b" "a || b",
    termPrintStringTest "print: not prints prefix"
      "!a" "!a",
    termPrintStringTest "print: sub of a negative literal"
      "a - -1:int32" "a - -1:int32",
    termPrintStringTest "print: sub from a negative literal"
      "-1:int32 - a" "-1:int32 - a",
    termPrintStringTest "print: left-associative sub: no parens"
      "a - b - c" "a - b - c",
    termPrintStringTest "print: right-nested sub keeps parens"
      "a - (b - c)" "a - (b - c)",
    termPrintStringTest "print: mul binds tighter than add"
      "a + b * c" "a + b * c",
    termPrintStringTest "print: add under mul keeps parens"
      "(a + b) * c" "(a + b) * c",
    termPrintStringTest "print: comparison of arithmetic"
      "a + b < c * d" "a + b < c * d",
    termPrintStringTest "print: comparison operand of a comparison keeps parens"
      "(a < b) == c" "(a < b) == c",
    termPrintStringTest "print: not over a comparison keeps parens"
      "!(a < b)" "!(a < b)",
    termPrintStringTest "print: not over an application keeps parens"
      "!(f x)" "!(f x)",
    termPrintStringTest "print: and binds tighter than or (left)"
      "a && b || c" "a && b || c",
    termPrintStringTest "print: and binds tighter than or (right)"
      "a || b && c" "a || b && c",
    termPrintStringTest "print: or under and keeps parens"
      "(a || b) && c" "(a || b) && c",
    termPrintStringTest "print: and is right-associative: no parens"
      "a && b && c" "a && b && c",
    termPrintStringTest "print: left-nested and keeps parens"
      "(a && b) && c" "(a && b) && c",
    termPrintStringTest "print: or is right-associative: no parens"
      "a || b || c" "a || b || c",
    termPrintStringTest "print: left-nested or keeps parens"
      "(a || b) || c" "(a || b) || c",
    termPrintStringTest "print: applications as operands"
      "f x + g y" "f x + g y",
    termPrintStringTest "print: operator as an argument keeps parens"
      "f (a + b)" "f (a + b)",
    termPrintStringTest "print: an operator applied to an extra argument stays prefix"
      "(a + b) c" "hydra.core.lib.math.add a b c",
    termPrintStringTest "print: operator in a list"
      "[a + b, c]" "[a + b, c]",
    termPrintStringTest "print: partially applied add stays prefix"
      "hydra.core.lib.math.add a" "hydra.core.lib.math.add a",
    termPrintStringTest "print: over-applied add stays prefix"
      "hydra.core.lib.math.add a b c" "hydra.core.lib.math.add a b c",
    termPrintStringTest "print: unapplied lt stays prefix"
      "hydra.core.lib.ordering.lt" "hydra.core.lib.ordering.lt",
    termPrintStringTest "print: over-applied not stays prefix"
      "hydra.core.lib.logic.not a b" "hydra.core.lib.logic.not a b",
    termPrintStringTest "print: partially applied and stays prefix"
      "hydra.core.lib.logic.and a" "hydra.core.lib.logic.and a",
    termPrintFixpointTest "print-parse-print: add"
      "a + b",
    termPrintFixpointTest "print-parse-print: sub"
      "a - b",
    termPrintFixpointTest "print-parse-print: mul"
      "a * b",
    termPrintFixpointTest "print-parse-print: divide"
      "a / b",
    termPrintFixpointTest "print-parse-print: equal"
      "a == b",
    termPrintFixpointTest "print-parse-print: lt"
      "a < b",
    termPrintFixpointTest "print-parse-print: lte"
      "a <= b",
    termPrintFixpointTest "print-parse-print: gt"
      "a > b",
    termPrintFixpointTest "print-parse-print: gte"
      "a >= b",
    termPrintFixpointTest "print-parse-print: and"
      "a && b",
    termPrintFixpointTest "print-parse-print: or"
      "a || b",
    termPrintFixpointTest "print-parse-print: not"
      "!a",
    termPrintFixpointTest "print-parse-print: a nested mixed expression"
      "!(a + b < c * d) && (e || f) && g - -1:int32 >= h / i"])

-- #811 Wave 2 operator-sugar fixtures ------------------------------------------------------------
-- All parse-only: each test asserts parse(sugar) desugars to the explicit primitive-application
-- term. Built with appT/refT (plain applications); comparison via printed form (termParseTest), so
-- the parser's span annotations don't affect equality.

-- 'prim a b' == primitive applied to two args.
op2 :: String -> TypedTerm Term -> TypedTerm Term -> TypedTerm Term
op2 prim a b = appT (appT (refT prim) a) b

operatorSugarGroup :: TypedTermDefinition TestGroup
operatorSugarGroup = define "operatorSugarGroup" $
  doc "Infix/prefix operator + pipeline sugar (#811 Wave 2): parse-only desugaring to hydra.core.lib.* applications" $
  Testing.testGroup (string "operator sugar") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    -- arithmetic
    termParseTest "add: a + b -> math.add a b"
      "a + b" (op2 "hydra.core.lib.math.add" (refT "a") (refT "b")),
    termParseTest "sub: a - b -> math.sub a b (binary minus)"
      "a - b" (op2 "hydra.core.lib.math.sub" (refT "a") (refT "b")),
    termParseTest "mul: a * b -> math.mul a b"
      "a * b" (op2 "hydra.core.lib.math.mul" (refT "a") (refT "b")),
    termParseTest "div: a / b -> math.divide a b"
      "a / b" (op2 "hydra.core.lib.math.divide" (refT "a") (refT "b")),
    -- precedence: '*' tighter than '+'  => a + (b*c)
    termParseTest "precedence: a + b * c -> math.add a (math.mul b c)"
      "a + b * c"
      (op2 "hydra.core.lib.math.add" (refT "a") (op2 "hydra.core.lib.math.mul" (refT "b") (refT "c"))),
    -- left-assoc: a - b - c => (a-b)-c
    termParseTest "left-assoc: a - b - c -> math.sub (math.sub a b) c"
      "a - b - c"
      (op2 "hydra.core.lib.math.sub" (op2 "hydra.core.lib.math.sub" (refT "a") (refT "b")) (refT "c")),
    -- binary minus vs negative literal: 'f -1:int32' is application of f to -1 (literal), NOT subtraction
    termParseTest "neg-literal: f -1:int32 is application (tighter than binary minus)"
      "f -1:int32" (appT (refT "f") (i32T (0 - 1))),
    -- comparison
    termParseTest "lt: a < b -> ordering.lt a b"
      "a < b" (op2 "hydra.core.lib.ordering.lt" (refT "a") (refT "b")),
    termParseTest "lte: a <= b -> ordering.lte a b (longer token not shadowed by '<')"
      "a <= b" (op2 "hydra.core.lib.ordering.lte" (refT "a") (refT "b")),
    termParseTest "eq: a == b -> equality.equal a b"
      "a == b" (op2 "hydra.core.lib.equality.equal" (refT "a") (refT "b")),
    termParseTest "gte: a >= b -> ordering.gte a b"
      "a >= b" (op2 "hydra.core.lib.ordering.gte" (refT "a") (refT "b")),
    termParseTest "gt: a > b -> ordering.gt a b"
      "a > b" (op2 "hydra.core.lib.ordering.gt" (refT "a") (refT "b")),
    -- comparison looser than arithmetic: a + b < c => (a+b) < c
    termParseTest "mixed: a + b < c -> ordering.lt (math.add a b) c"
      "a + b < c"
      (op2 "hydra.core.lib.ordering.lt" (op2 "hydra.core.lib.math.add" (refT "a") (refT "b")) (refT "c")),
    -- boolean
    termParseTest "and: a && b -> logic.and a b"
      "a && b" (op2 "hydra.core.lib.logic.and" (refT "a") (refT "b")),
    termParseTest "or: a || b -> logic.or a b"
      "a || b" (op2 "hydra.core.lib.logic.or" (refT "a") (refT "b")),
    -- '&&' right-assoc: a && b && c => and a (and b c)
    termParseTest "and right-assoc: a && b && c -> logic.and a (logic.and b c)"
      "a && b && c"
      (op2 "hydra.core.lib.logic.and" (refT "a") (op2 "hydra.core.lib.logic.and" (refT "b") (refT "c"))),
    -- '&&' tighter than '||': a && b || c => or (and a b) c
    termParseTest "and tighter than or: a && b || c -> logic.or (logic.and a b) c"
      "a && b || c"
      (op2 "hydra.core.lib.logic.or" (op2 "hydra.core.lib.logic.and" (refT "a") (refT "b")) (refT "c")),
    -- prefix not
    termParseTest "not: !a -> logic.not a"
      "!a" (appT (refT "hydra.core.lib.logic.not") (refT "a")),
    termParseTest "not unicode: \172a -> logic.not a"
      "\172a" (appT (refT "hydra.core.lib.logic.not") (refT "a")),
    -- pipeline: reversed application
    termParseTest "pipeline: x |> f -> f x"
      "x |> f" (appT (refT "f") (refT "x")),
    termParseTest "pipeline chain: x |> f |> g -> g (f x)"
      "x |> f |> g" (appT (refT "g") (appT (refT "f") (refT "x"))),
    -- composition: 'f >> g' = functions.compose g f; left-associative; tighter than '|>'
    termParseTest "compose: f >> g -> functions.compose g f"
      "f >> g" (op2 "hydra.core.lib.functions.compose" (refT "g") (refT "f")),
    termParseTest "compose chain: f >> g >> h -> compose h (compose g f)"
      "f >> g >> h"
      (op2 "hydra.core.lib.functions.compose" (refT "h") (op2 "hydra.core.lib.functions.compose" (refT "g") (refT "f"))),
    termParseTest "compose binds tighter than pipeline: x |> f >> g -> compose g f x"
      "x |> f >> g"
      (appT (op2 "hydra.core.lib.functions.compose" (refT "g") (refT "f")) (refT "x")),
    termParseTest "compose looser than or: a || b >> c"
      "a || b >> c"
      (op2 "hydra.core.lib.functions.compose" (refT "c") (op2 "hydra.core.lib.logic.or" (refT "a") (refT "b"))),
    termRejectTest "unspaced compose: f>>g is not composition (#857)" "f>>g",
    -- binary operators require surrounding whitespace (#857): abutting '/' is reserved for projection
    -- ('Person/name'), and the same rule applies to every binary operator for uniformity
    termRejectTest "unspaced div: a/b is not division (#857)" "a/b",
    termRejectTest "unspaced lt: a<b is not a comparison (#857)" "a<b",
    termRejectTest "half-spaced: a <b is not a comparison (#857)" "a <b",
    termRejectTest "half-spaced: a+ b is not addition (#857)" "a+ b"])

-- #811 Wave 3 destructuring fixtures ------------------------------------------------------------
-- Expected terms mirror the parser's desugar EXACTLY (same fresh-var names, same constructors), so
-- their printed forms match the parse result (termParseTest compares printed forms).

bindingT :: String -> TypedTerm Term -> TypedTerm Binding
bindingT n t = Core.binding (nm n) t nothing

letT :: [TypedTerm Binding] -> TypedTerm Term -> TypedTerm Term
letT bs body = Core.termLet (Core.let_ (Phantoms.list bs) body)

-- project(TypeName){field} applied to a scrutinee term
projFieldT :: String -> String -> TypedTerm Term -> TypedTerm Term
projFieldT tname fld scrut =
  appT (Core.termProject (Core.projection (nm tname) (nm fld))) scrut

-- Expected desugar of 'let (x,y) := e in b'  (fresh pair var '_hydra_destructure_pair')
pairLetExpected :: TypedTerm Term
pairLetExpected = letT
  [ bindingT "_hydra_destructure_pair" (refT "e"),
    bindingT "x" (appT (refT "hydra.core.lib.pairs.first")  (refT "_hydra_destructure_pair")),
    bindingT "y" (appT (refT "hydra.core.lib.pairs.second") (refT "_hydra_destructure_pair")) ]
  (appT (appT (refT "hydra.core.lib.math.add") (refT "x")) (refT "y"))

-- Expected desugar of 'λ(x,y). x'  = 'λ_hydra_destructure_arg. let (x,y):=arg in x'
pairLambdaExpected :: TypedTerm Term
pairLambdaExpected = lamT "_hydra_destructure_arg" (letT
  [ bindingT "_hydra_destructure_pair" (refT "_hydra_destructure_arg"),
    bindingT "x" (appT (refT "hydra.core.lib.pairs.first")  (refT "_hydra_destructure_pair")),
    bindingT "y" (appT (refT "hydra.core.lib.pairs.second") (refT "_hydra_destructure_pair")) ]
  (refT "x"))

-- Expected desugar of 'let example.Person{firstName, lastName} := e in firstName'
recordLetExpected :: TypedTerm Term
recordLetExpected = letT
  [ bindingT "_hydra_destructure_record" (refT "e"),
    bindingT "firstName" (projFieldT "example.Person" "firstName" (refT "_hydra_destructure_record")),
    bindingT "lastName"  (projFieldT "example.Person" "lastName"  (refT "_hydra_destructure_record")) ]
  (refT "firstName")

-- Expected desugar of 'λexample.Point{x, y}. x'
recordLambdaExpected :: TypedTerm Term
recordLambdaExpected = lamT "_hydra_destructure_arg" (letT
  [ bindingT "_hydra_destructure_record" (refT "_hydra_destructure_arg"),
    bindingT "x" (projFieldT "example.Point" "x" (refT "_hydra_destructure_record")),
    bindingT "y" (projFieldT "example.Point" "y" (refT "_hydra_destructure_record")) ]
  (refT "x"))

destructuringSugarGroup :: TypedTermDefinition TestGroup
destructuringSugarGroup = define "destructuringSugarGroup" $
  doc "let/λ destructuring sugar (#811 Wave 3): pair + typed-record, parse-only" $
  Testing.testGroup (string "destructuring sugar") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    termParseTest "pair let: let (x,y) := e in x + y"
      "let (x, y) := e in x + y" pairLetExpected,
    termParseTest "pair lambda: λ(x,y). x"
      "\955(x, y). x" pairLambdaExpected,
    termParseTest "typed-record let: let Person{firstName, lastName} := e in firstName"
      "let example.Person{firstName, lastName} := e in firstName" recordLetExpected,
    termParseTest "typed-record lambda: λPoint{x, y}. x"
      "\955example.Point{x, y}. x" recordLambdaExpected])

----------------------------------------------------------------------------------------------
-- #815: source spans

-- | Show an optional span as "[start,end)" (or "none")
showSpan :: TypedTerm (Maybe SourceSpan) -> TypedTerm String
showSpan m = Optionals.match m (string "none") (Phantoms.lambda "sp" $ Strings.concat (list [
  string "[",
  LibLiterals.printInt32 (Phantoms.project _SourceSpan _SourceSpan_start Phantoms.@@ Phantoms.var "sp"),
  string ",",
  LibLiterals.printInt32 (Phantoms.project _SourceSpan _SourceSpan_end Phantoms.@@ Phantoms.var "sp"),
  string ")"]))

-- | Parse with spans, resolve a subterm path, and show the resulting span
spanAtPathTest :: String -> String -> [TypedTerm SubtermStep] -> String -> TypedTerm TestCaseWithMetadata
spanAtPathTest testName input steps expectedStr = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "t" $ showSpan (Positions.spanAtPath @@ Paths.subtermPath (list steps) @@ Phantoms.var "t"))
    (ParseCore.parseTermWithSpans @@ string input))
  (string expectedStr)

-- | The span-free term recovered from a span-annotated parse prints identically to the plain parse
stripSpansTest :: String -> String -> TypedTerm TestCaseWithMetadata
stripSpansTest testName input = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "t" $ PrintCore.term @@ (Positions.stripSpans @@ Phantoms.var "t"))
    (ParseCore.parseTermWithSpans @@ string input))
  (Eithers.either (Phantoms.lambda "e" $ Phantoms.var "e") (Phantoms.lambda "t" $ PrintCore.term @@ Phantoms.var "t")
    (ParseCore.parseTerm @@ string input))

-- | The plain parser leaves no span annotations behind
plainParseHasNoSpansTest :: String -> String -> TypedTerm TestCaseWithMetadata
plainParseHasNoSpansTest testName input = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "t" $ showSpan (Positions.termSpan @@ Phantoms.var "t"))
    (ParseCore.parseTerm @@ string input))
  (string "none")

rootSpanTest :: String -> String -> String -> TypedTerm TestCaseWithMetadata
rootSpanTest testName input expectedStr = spanAtPathTest testName input [] expectedStr

-- | Run 'ParsePackaging.parseModules' and render the result as either the error string (on
-- 'Left') or every parsed module's fingerprint, newline-joined in input order (on 'Right') --
-- the two-pass downstream '.hydra'-sources entry point (#842), exercising its handling of bare
-- references BETWEEN the caller's own files (which a single-file 'parseModule'/'parseModuleWith'
-- call could never resolve on its own).
parseModulesResultText :: [TypedTerm Module] -> [(String, String)] -> TypedTerm String
parseModulesResultText depModules sources = Eithers.either
  (Phantoms.lambda "e" $ Phantoms.var "e")
  (Phantoms.lambda "mods" $ Strings.join (Phantoms.string "\n")
    (Lists.map ("m" ~> moduleFingerprint (Phantoms.var "m")) (Phantoms.var "mods")))
  (ParsePackaging.parseModules @@ (Phantoms.list depModules) @@
    (Phantoms.list [Phantoms.pair (Phantoms.string p) (Phantoms.string t) | (p, t) <- sources]))

-- | A minimal, no-module-metadata, no-dependency module whose term definitions are the given
-- (localName, body) pairs (bodies already fully qualified, as 'parseModules' is expected to
-- resolve them), each definition's OWN name also fully qualified ('nsStr.localName') -- matching
-- how a real parsed module stores its definitions (and how 'defFingerprint' prints
-- 'termDefinitionName' directly, unqualified-vs-qualified mismatches otherwise). For building
-- 'parseModulesCrossFileTest''s expected side directly, rather than via 'testModule' (which only
-- ever builds TYPE definitions).
termsOnlyModule :: String -> [(String, TypedTerm Term)] -> TypedTerm Module
termsOnlyModule nsStr termDefs = Packaging.module_
  (nsLit nsStr) Phantoms.nothing
  (Phantoms.list ([] :: [TypedTerm ModuleDependency]))
  (Phantoms.list [Packaging.definitionTerm (Packaging.termDefinition (nm (nsStr L.++ "." L.++ localName)) nothing nothing body) | (localName, body) <- termDefs])

-- | Two files referencing each other's declared names via BARE (unqualified) references:
-- 'test.a' declares 'base' and uses 'test.b''s 'helper'; 'test.b' declares 'helper' and uses
-- 'test.a''s 'base' right back -- confirming the universe built from pass 1 covers the full
-- cross-file cycle, not just one direction. The expected side has each bare reference resolved
-- to its FULLY QUALIFIED form, since that is what 'parseModuleWith' (pass 2) is expected to
-- produce.
parseModulesCrossFileTest :: TypedTerm TestCaseWithMetadata
parseModulesCrossFileTest = universalCase "parseModules resolves bare references between the caller's own files (#842)"
  (parseModulesResultText [] [
    ("a.hydra", "module test.a\n\nimport test.b\n\nterm base = 1:int32\nterm useB = helper\n"),
    ("b.hydra", "module test.b\n\nimport test.a\n\nterm helper = base\n")])
  (Strings.concat $ list [
    moduleFingerprint (termsOnlyModule "test.a" [("base", i32T 1), ("useB", varT "test.b.helper")]),
    string "\n",
    moduleFingerprint (termsOnlyModule "test.b" [("helper", varT "test.a.base")])])

-- | A duplicate module name across the caller's OWN inputs is rejected with a clear error,
-- before pass 2 ever runs (#842) -- otherwise one file's universe entry would silently overwrite
-- the other's. Exact-matches the error message 'parseModules' itself builds.
parseModulesDuplicateNameTest :: TypedTerm TestCaseWithMetadata
parseModulesDuplicateNameTest = universalCase "parseModules rejects a duplicate module name across inputs (#842)"
  (parseModulesResultText [] [
    ("a.hydra", "module test.dup\n\nterm x = 1\n"),
    ("b.hydra", "module test.dup\n\nterm y = 2\n")])
  (string "b.hydra: duplicate module name across inputs (or clashing with a dependency module): test.dup")

-- | A module name that duplicates one of the caller-supplied DEPENDENCY modules is rejected the
-- same way (#842) -- the clash check covers both input-vs-input and input-vs-dependency.
parseModulesDependencyClashTest :: TypedTerm TestCaseWithMetadata
parseModulesDependencyClashTest = universalCase "parseModules rejects an input clashing with a dependency module name (#842)"
  (parseModulesResultText [testModule "test.dep" [] ([] :: [(String, TypedTerm TypeScheme)])] [
    ("a.hydra", "module test.dep\n\nterm x = 1\n")])
  (string "a.hydra: duplicate module name across inputs (or clashing with a dependency module): test.dep")

-- | A unit-injection shorthand ('Choice{yes}') over a union type declared in ANOTHER of the caller's
-- files is parsed as an injection, even when that union carries a doc comment (#672). The doc comment
-- annotates the type body, and 'isUnionType' (which builds pass 2's union-name set) previously missed
-- annotated unions, so the shorthand stayed a one-field record. Only the second module is
-- fingerprinted ('Lists.drop 1'), so the expected side need not reproduce the type module.
parseModulesDocumentedUnionTest :: TypedTerm TestCaseWithMetadata
parseModulesDocumentedUnionTest = universalCase "parseModules corrects an injection over a documented union in another file (#672)"
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "mods" $ Strings.join (Phantoms.string "\n")
      (Lists.map ("m" ~> moduleFingerprint (Phantoms.var "m")) (Lists.drop (Phantoms.int32 1) (Phantoms.var "mods"))))
    (ParsePackaging.parseModules @@ (Phantoms.list ([] :: [TypedTerm Module])) @@ (Phantoms.list [
      Phantoms.pair (Phantoms.string "u.hydra")
        (Phantoms.string "module test.u\n\n## A documented union\ntype Choice = union{\n  yes: unit,\n  no: unit}\n"),
      Phantoms.pair (Phantoms.string "v.hydra")
        (Phantoms.string "module test.v\n\nimport test.u\n\nterm pick = Choice{yes}\n")])))
  (moduleFingerprint (termsOnlyModule "test.v"
    [("pick", Core.termInject (Core.injection (nm "test.u.Choice") (unitFld "yes")))]))

-- | The fingerprint of the LAST module parsed by 'parseModules' from the given sources (the earlier ones are
-- schema/dependency files), or the parse error.
parseModulesLastText :: [(String, String)] -> TypedTerm String
parseModulesLastText sources = Eithers.either
  (Phantoms.lambda "e" $ Phantoms.var "e")
  (Phantoms.lambda "mods" $ Strings.join (Phantoms.string "\n")
    (Lists.map ("m" ~> moduleFingerprint (Phantoms.var "m"))
      (Lists.drop (Phantoms.int32 (fromIntegral (length sources - 1))) (Phantoms.var "mods"))))
  (ParsePackaging.parseModules @@ (Phantoms.list ([] :: [TypedTerm Module])) @@
    (Phantoms.list [Phantoms.pair (Phantoms.string p) (Phantoms.string t) | (p, t) <- sources]))

-- | Projection chains (#949). The schema: Person.info : Info, Info.owner : Owner, Info.email : string.
chainSchema :: (String, String)
chainSchema = ("u.hydra", "module test.u\n\ntype Person = record{info: Info, tags: list string, maybe: optional Info}\n\ntype Info = record{email: string, owner: Owner}\n\ntype Owner = record{name: string}\n")

chainProj :: String -> String -> TypedTerm Term
chainProj tname fld = Core.termProject (Core.projection (nm tname) (nm fld))

chainSource :: String -> String -> [(String, String)]
chainSource imports body = [chainSchema, ("v.hydra", "module test.v\n\n" ++ imports ++ "term mk = " ++ body ++ "\n")]

chainTwoStepExpected :: TypedTerm Term
chainTwoStepExpected = lamT "p" (appT (chainProj "test.u.Info" "email") (appT (chainProj "test.u.Person" "info") (varT "p")))

-- | 'Person/info/email p' is 'Info/email (Person/info p)': the second step's type comes from the type of 'Person.info'.
parseModulesChainTwoStepTest :: TypedTerm TestCaseWithMetadata
parseModulesChainTwoStepTest = universalCase "parseModules desugars an applied two-step projection chain (#949)"
  (parseModulesLastText (chainSource "import test.u\n\n" "\955p. Person/info/email p"))
  (moduleFingerprint (termsOnlyModule "test.v" [("mk", chainTwoStepExpected)]))

-- | Three steps: each step takes its type from the previous field.
parseModulesChainThreeStepTest :: TypedTerm TestCaseWithMetadata
parseModulesChainThreeStepTest = universalCase "parseModules desugars an applied three-step projection chain (#949)"
  (parseModulesLastText (chainSource "import test.u\n\n" "\955p. Person/info/owner/name p"))
  (moduleFingerprint (termsOnlyModule "test.v"
    [("mk", lamT "p" (appT (chainProj "test.u.Owner" "name")
      (appT (chainProj "test.u.Info" "owner") (appT (chainProj "test.u.Person" "info") (varT "p")))))]))

-- | A chain through an imported, aliased type.
parseModulesChainAliasedTest :: TypedTerm TestCaseWithMetadata
parseModulesChainAliasedTest = universalCase "parseModules desugars a projection chain through an imported type (#949)"
  (parseModulesLastText (chainSource "import test.u as u\n\n" "\955p. u.Person/info/email p"))
  (moduleFingerprint (termsOnlyModule "test.v" [("mk", chainTwoStepExpected)]))

-- | The unapplied chain is the forward composition of its steps: 'functions.compose Info/email Person/info'.
parseModulesChainUnappliedTest :: TypedTerm TestCaseWithMetadata
parseModulesChainUnappliedTest = universalCase "parseModules desugars an unapplied projection chain to functions.compose (#949)"
  (parseModulesLastText (chainSource "import test.u\n\n" "Person/info/email"))
  (moduleFingerprint (termsOnlyModule "test.v"
    [("mk", appT (appT (varT "hydra.core.lib.functions.compose") (chainProj "test.u.Info" "email"))
      (chainProj "test.u.Person" "info"))]))

-- | A step through a list type is an error naming the step and the type found.
parseModulesChainErrorListTest :: TypedTerm TestCaseWithMetadata
parseModulesChainErrorListTest = universalCase "parseModules rejects a projection chain through a list (#949)"
  (parseModulesLastText (chainSource "import test.u\n\n" "\955p. Person/tags/x p"))
  (Phantoms.string "v.hydra: test.v.mk: projection chain step test.u.Person/tags has list type; a chain steps only through record types")

-- | A step through an optional type is an error naming the step and the type found.
parseModulesChainErrorOptionalTest :: TypedTerm TestCaseWithMetadata
parseModulesChainErrorOptionalTest = universalCase "parseModules rejects a projection chain through an optional (#949)"
  (parseModulesLastText (chainSource "import test.u\n\n" "\955p. Person/maybe/email p"))
  (Phantoms.string "v.hydra: test.v.mk: projection chain step test.u.Person/maybe has optional type; a chain steps only through record types")

-- | A chain whose first field does not exist is an error naming the type and the field.
parseModulesChainErrorUnknownFieldTest :: TypedTerm TestCaseWithMetadata
parseModulesChainErrorUnknownFieldTest = universalCase "parseModules rejects a projection chain whose step names a missing field (#949)"
  (parseModulesLastText (chainSource "import test.u\n\n" "\955p. Person/nope/email p"))
  (Phantoms.string "v.hydra: test.v.mk: projection chain: type test.u.Person has no field nope")

-- | 'Age{x}' over a wrapper type declared in another of the caller's files, with 'x' a local variable, becomes a
-- wrap term over that variable (#887); the lone name parses as a one-field record, and the loader corrects it.
parseModulesWrapperLocalVariableTest :: TypedTerm TestCaseWithMetadata
parseModulesWrapperLocalVariableTest = universalCase "parseModules turns T{x} over a wrapper type into a wrap of the variable (#887)"
  (parseModulesLastText [
    ("u.hydra", "module test.u\n\ntype Age = wrap int32\n"),
    ("v.hydra", "module test.v\n\nimport test.u\n\nterm mk = \955x. Age{x}\n")])
  (moduleFingerprint (termsOnlyModule "test.v"
    [("mk", lamT "x" (Core.termWrap (Core.wrappedTerm (nm "test.u.Age") (varT "x"))))]))

-- | 'u.Age{base}': the wrapper type is named through an import alias, and the wrapped bare name 'base' resolves
-- through the import list like any other bare name (#887).
parseModulesWrapperImportedDefinitionTest :: TypedTerm TestCaseWithMetadata
parseModulesWrapperImportedDefinitionTest = universalCase "parseModules resolves the wrapped name of T{x} through the imports and aliases (#887)"
  (parseModulesLastText [
    ("u.hydra", "module test.u\n\ntype Age = wrap int32\n"),
    ("d.hydra", "module test.d\n\nterm base = 1:int32\n"),
    ("v.hydra", "module test.v\n\nimport test.u as u\nimport test.d\n\nterm a = u.Age{base}\n")])
  (moduleFingerprint (termsOnlyModule "test.v"
    [("a", Core.termWrap (Core.wrappedTerm (nm "test.u.Age") (varT "test.d.base")))]))

-- | 'Pt{x}' over a RECORD type stays a one-field record (#887).
parseModulesRecordStaysRecordTest :: TypedTerm TestCaseWithMetadata
parseModulesRecordStaysRecordTest = universalCase "parseModules leaves T{x} over a record type as a record (#887)"
  (parseModulesLastText [
    ("u.hydra", "module test.u\n\ntype Pt = record{x: unit}\n"),
    ("v.hydra", "module test.v\n\nimport test.u\n\nterm p = Pt{x}\n")])
  (moduleFingerprint (termsOnlyModule "test.v"
    [("p", Core.termRecord (Core.record (nm "test.u.Pt") (Phantoms.list [unitFld "x"])))]))

-- | Two modules that both define 'foo' (test.a also defines 'solo'), as the
-- first two sources of the per-reference ambiguity tests (#906).
ambiguityBaseSources :: [(String, String)]
ambiguityBaseSources = [
  ("a.hydra", "module test.a\n\nterm foo = 1:int32\nterm solo = 2:int32\n"),
  ("b.hydra", "module test.b\n\nterm foo = 3:int32\n")]

-- | A bare reference to a name that exactly one import defines resolves, whether or not the import carries an alias,
-- even though another import ('test.b') shares the name 'foo' with it (#906, rules 1-3).
parseModulesUniqueBareAliasedTest :: TypedTerm TestCaseWithMetadata
parseModulesUniqueBareAliasedTest = universalCase "parseModules resolves a bare reference that one import defines, aliased or not (#906)"
  (parseModulesLastText (ambiguityBaseSources L.++ [
    ("v.hydra", "module test.v\n\nimport test.a as a\nimport test.b\n\nterm t = solo\nterm u = a.foo\n")]))
  (moduleFingerprint (termsOnlyModule "test.v"
    [("t", varT "test.a.solo"), ("u", varT "test.a.foo")]))

-- | A bare reference that two imports define is an error naming every candidate and the prefixed forms, even when
-- one of the imports is aliased (#906, rule 4).
parseModulesAmbiguousBareTest :: TypedTerm TestCaseWithMetadata
parseModulesAmbiguousBareTest = universalCase "parseModules rejects a bare reference that two imports define, naming both (#906)"
  (parseModulesLastText (ambiguityBaseSources L.++ [
    ("v.hydra", "module test.v\n\nimport test.a as x\nimport test.b\n\nterm t = foo\n")]))
  (string "v.hydra: ambiguous bare name reference: 'foo' is declared by 2 imported modules: test.a, test.b; write `a.foo` or `b.foo` (aliasing the module with `import <module> as <alias>` if it has no alias)")

-- | The module's own definition shadows an import that defines the same name (#906, rule 5).
parseModulesOwnShadowsImportTest :: TypedTerm TestCaseWithMetadata
parseModulesOwnShadowsImportTest = universalCase "parseModules lets a module's own definition shadow its imports (#906)"
  (parseModulesLastText (ambiguityBaseSources L.++ [
    ("v.hydra", "module test.v\n\nimport test.a\nimport test.b\n\nterm foo = 4:int32\nterm t = foo\n")]))
  (moduleFingerprint (termsOnlyModule "test.v"
    [("foo", i32T 4), ("t", varT "test.v.foo")]))

-- | A lambda binder shadows the module's own definition of the same name (#906, rule 5).
parseModulesLocalShadowsOwnTest :: TypedTerm TestCaseWithMetadata
parseModulesLocalShadowsOwnTest = universalCase "parseModules lets a local binder shadow the module's own definition (#906)"
  (parseModulesLastText (ambiguityBaseSources L.++ [
    ("v.hydra", "module test.v\n\nterm foo = 4:int32\nterm t = \955foo. foo\n")]))
  (moduleFingerprint (termsOnlyModule "test.v"
    [("foo", i32T 4), ("t", lamT "foo" (varT "foo"))]))

-- | A fully qualified reference resolves even where the bare name is ambiguous (#906, rule 6).
parseModulesFullyQualifiedTest :: TypedTerm TestCaseWithMetadata
parseModulesFullyQualifiedTest = universalCase "parseModules resolves a fully qualified reference to an ambiguous name (#906)"
  (parseModulesLastText (ambiguityBaseSources L.++ [
    ("v.hydra", "module test.v\n\nimport test.a\nimport test.b\n\nterm t = test.b.foo\n")]))
  (moduleFingerprint (termsOnlyModule "test.v"
    [("t", varT "test.b.foo")]))

-- | A single-entry annotation map {key = "value"}, as a parameter's or result's annotations.
annMap :: String -> String -> TypedTerm (M.Map Name Term)
annMap k v = Maps.fromList $ Phantoms.list [Phantoms.pair (nm k) (strT v)]

-- | The same single-entry annotation, as a type annotation: '<type>@{key = "value"}'.
annotatedT :: String -> String -> TypedTerm Type -> TypedTerm Type
annotatedT k v t = Core.typeAnnotated $ Core.annotatedType t
  (Core.termMap $ Maps.fromList $ Phantoms.list [Phantoms.pair (Core.termVariable $ nm k) (strT v)])

-- | A term with a one-entry '@{tag = "x"}' annotation.
annotatedTagT :: TypedTerm Term -> TypedTerm Term
annotatedTagT t = Core.termAnnotated $ Core.annotatedTerm t
  (Core.termMap $ Maps.fromList $ Phantoms.list [Phantoms.pair (Core.termVariable $ nm "tag") (strT "x")])

-- | A monomorphic term signature with a single parameter.
unarySig :: TypedTerm Parameter -> TypedTerm Result -> TypedTerm TermSignature
unarySig p r = Typing.termSignature (Phantoms.list ([] :: [TypedTerm TypeParameter])) (Phantoms.list [p]) r

-- | Parse a term signature and print it back, or show the parse error.
reprintedSignature :: String -> TypedTerm String
reprintedSignature src = Eithers.either
  (Phantoms.lambda "e" $ Phantoms.var "e")
  (Phantoms.lambda "sig" $ PrintCore.termSignature @@ Phantoms.var "sig")
  (ParseCore.parseTermSignature @@ Phantoms.string src)

-- | 'int32 @{description = "the input", tag = "x"} → string @{description = "the output"}': a parameter with a
-- description and another annotation, and a result with a description.
annotatedParameterSignature :: TypedTerm TermSignature
annotatedParameterSignature = unarySig
  (Typing.parameter (just $ nm "x") (just $ Phantoms.string "the input") T.int32 false (just $ annMap "tag" "x"))
  (Typing.result (just $ Phantoms.string "the output") T.string nothing)

-- | '(int32@{tag = "x"}) → string': the parameter's TYPE is annotated, not the parameter.
annotatedParameterTypeSignature :: TypedTerm TermSignature
annotatedParameterTypeSignature = unarySig
  (strictParam "x" (annotatedT "tag" "x" T.int32))
  (Typing.result nothing T.string nothing)

-- | Inline annotations on parameters and results (#857): a trailing '@{...}' after a parameter's or the result's type
-- annotates the parameter or result, with its 'description' key lifted into the description field. An annotation the
-- type continues past, or one inside parentheses, still annotates the type.
parameterAnnotationGroup :: TypedTermDefinition TestGroup
parameterAnnotationGroup = define "parameterAnnotationGroup" $
  doc "Inline '@{...}' annotations on signature parameters and results (#857)" $
  Testing.testGroup (string "parameter and result annotations") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    signaturePrintTest "a parameter's and the result's annotations print after their types"
      annotatedParameterSignature
      "int32 @{description = \"the input\", tag = \"x\"} \8594 string @{description = \"the output\"}",

    signatureRoundtripTest "a parameter's and the result's annotations round-trip" annotatedParameterSignature,

    signaturePrintTest "an annotated parameter type prints in parentheses"
      annotatedParameterTypeSignature
      "(int32@{tag = \"x\"}) \8594 string",

    signatureRoundtripTest "an annotated parameter type round-trips as the type's annotation"
      annotatedParameterTypeSignature,

    universalCase "a trailing annotation after a type argument annotates the parameter"
      (reprintedSignature "list int32 @{tag = \"x\"} -> string")
      (PrintCore.termSignature @@ unarySig
        (Typing.parameter (just $ nm "x") nothing (T.list T.int32) false (just $ annMap "tag" "x"))
        (Typing.result nothing T.string nothing)),

    universalCase "a parenthesized trailing annotation annotates the type"
      (reprintedSignature "(list int32 @{tag = \"x\"}) -> string")
      (PrintCore.termSignature @@ unarySig
        (strictParam "x" (T.list $ annotatedT "tag" "x" T.int32))
        (Typing.result nothing T.string nothing)),

    universalCase "an annotation followed by another type argument annotates that argument"
      (reprintedSignature "map int32 @{tag = \"x\"} string -> string")
      (PrintCore.termSignature @@ unarySig
        (strictParam "x" (T.map (annotatedT "tag" "x" T.int32) T.string))
        (Typing.result nothing T.string nothing)),

    universalCase "a trailing annotation on the result annotates the result"
      (reprintedSignature "int32 -> string @{tag = \"y\"}")
      (PrintCore.termSignature @@ unarySig
        (strictParam "x" T.int32)
        (Typing.result nothing T.string (just $ annMap "tag" "y"))),

    universalCase "the description key is lifted into the parameter's description field"
      (Eithers.either
        (Phantoms.lambda "e" $ Phantoms.var "e")
        (Phantoms.lambda "sig" $
          "mp" <~ Lists.head (Typing.termSignatureParameters $ Phantoms.var "sig") $
          Strings.concat $ Phantoms.list [
            Optionals.withDefault (Phantoms.string "none") (Optionals.bind (Phantoms.var "mp")
              (Phantoms.lambda "p" $ Typing.parameterDescription $ Phantoms.var "p")),
            Phantoms.string ", ",
            Optionals.match (Optionals.bind (Phantoms.var "mp") (Phantoms.lambda "p" $ Typing.parameterAnnotations $ Phantoms.var "p"))
              (Phantoms.string "no other annotations")
              (Phantoms.lambda "m" $ Phantoms.string "other annotations")])
        (ParseCore.parseTermSignature @@ Phantoms.string "int32 @{description = \"d\"} -> string"))
      (Phantoms.string "d, no other annotations"),

    universalCase "a parameter annotation which is not a map is rejected"
      (Eithers.either
        (Phantoms.lambda "e" $ Phantoms.string "rejected")
        (Phantoms.lambda "sig" $ Phantoms.string "accepted")
        (ParseCore.parseTermSignature @@ Phantoms.string "int32 @foo -> string"))
      (Phantoms.string "rejected"),

    universalCase "a primitive's parameter and result annotations round-trip"
      (textRoundtripText "module test.pann\n\nprimitive f (x: int32 @{tag = \"x\"}) : string @{tag = \"y\"}")
      (Phantoms.string (L.intercalate "\n" [
        "# hydra-syntax: 3",
        "module test.pann",
        "",
        "import hydra.core.model as model",
        "import hydra.core.packaging as packaging",
        "import hydra.core.typing as typing",
        "",
        "primitive f : (x: int32 @{tag = \"x\"}) → string @{tag = \"y\"}"]))])

parseModulesGroup :: TypedTermDefinition TestGroup
parseModulesGroup = define "parseModulesGroup" $
  doc "'parseModules': the downstream '.hydra'-sources two-pass entry point (#842)" $
  Testing.testGroup (string "parseModules") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    parseModulesAmbiguousBareTest,
    parseModulesCrossFileTest,
    parseModulesDuplicateNameTest,
    parseModulesDependencyClashTest,
    parseModulesChainAliasedTest,
    parseModulesChainErrorListTest,
    parseModulesChainErrorOptionalTest,
    parseModulesChainErrorUnknownFieldTest,
    parseModulesChainThreeStepTest,
    parseModulesChainTwoStepTest,
    parseModulesChainUnappliedTest,
    parseModulesDocumentedUnionTest,
    parseModulesFullyQualifiedTest,
    parseModulesLocalShadowsOwnTest,
    parseModulesOwnShadowsImportTest,
    parseModulesRecordStaysRecordTest,
    parseModulesUniqueBareAliasedTest,
    parseModulesWrapperImportedDefinitionTest,
    parseModulesWrapperLocalVariableTest])

sourceSpanGroup :: TypedTermDefinition TestGroup
sourceSpanGroup = define "sourceSpanGroup" $
  doc "Source spans recorded by the term parser, and SubtermPath-to-span resolution (#815)" $
  Testing.testGroup (string "source spans") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    rootSpanTest "literal" "42:int32" "[0,8)",
    rootSpanTest "span excludes leading whitespace" "  x" "[2,3)",
    rootSpanTest "span excludes trailing whitespace" "x   " "[0,1)",
    rootSpanTest "span excludes trailing comment" "x # note\n" "[0,1)",
    rootSpanTest "application spans function through argument" "f x" "[0,3)",
    rootSpanTest "chained application" "f x y" "[0,5)",
    spanAtPathTest "application function" "f x" [inject _SubtermStep _SubtermStep_applicationFunction unit] "[0,1)",
    spanAtPathTest "application argument" "f x" [inject _SubtermStep _SubtermStep_applicationArgument unit] "[2,3)",
    spanAtPathTest "nested application argument" "f g x"
      [inject _SubtermStep _SubtermStep_applicationFunction unit,
       inject _SubtermStep _SubtermStep_applicationArgument unit] "[2,3)",
    spanAtPathTest "list element" "[1:int32, 22:int32]" [inject _SubtermStep _SubtermStep_listElement (Phantoms.int32 1)] "[10,18)",
    spanAtPathTest "lambda body" "\955x . x" [inject _SubtermStep _SubtermStep_lambdaBody unit] "[5,6)",
    spanAtPathTest "path that cannot be followed yields the last node reached" "f x"
      [inject _SubtermStep _SubtermStep_lambdaBody unit] "[0,3)",
    spanAtPathTest "parenthesized term" "(x)" [] "[0,3)",
    rootSpanTest "do block spans the whole construct" "do either { x := f a, g x }" "[0,27)",
    spanAtPathTest "do clause expression keeps its own span" "do either { x := f a, g x }"
      [inject _SubtermStep _SubtermStep_applicationFunction unit,
       inject _SubtermStep _SubtermStep_applicationArgument unit] "[17,20)",
    spanAtPathTest "do result expression keeps its own span" "do either { x := f a, g x }"
      [inject _SubtermStep _SubtermStep_applicationArgument unit,
       inject _SubtermStep _SubtermStep_lambdaBody unit] "[22,25)",
    spanAtPathTest "do bind primitive falls back to the do block's span" "do either { x := f a, g x }"
      [inject _SubtermStep _SubtermStep_applicationFunction unit,
       inject _SubtermStep _SubtermStep_applicationFunction unit] "[0,27)",
    stripSpansTest "strip spans: do block" "do either { x := f a, g x }",
    stripSpansTest "strip spans: application" "f x y",
    stripSpansTest "strip spans: lambda" "\955x . f x",
    stripSpansTest "strip spans: list" "[1:int32, 2:int32]",
    plainParseHasNoSpansTest "plain parse records no spans" "f x"])

-- | Parse a type with spans, resolve a subtype path, and show the resulting span
spanAtTypePathTest :: String -> String -> [TypedTerm SubtypeStep] -> String -> TypedTerm TestCaseWithMetadata
spanAtTypePathTest testName input steps expectedStr = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "t" $ showSpan (Positions.spanAtTypePath @@ Paths.subtypePath (list steps) @@ Phantoms.var "t"))
    (ParseCore.parseTypeWithSpans @@ string input))
  (string expectedStr)

typeRootSpanTest :: String -> String -> String -> TypedTerm TestCaseWithMetadata
typeRootSpanTest testName input expectedStr = spanAtTypePathTest testName input [] expectedStr

-- | The span-free type recovered from a span-annotated parse prints identically to the plain parse
stripTypeSpansTest :: String -> String -> TypedTerm TestCaseWithMetadata
stripTypeSpansTest testName input = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "t" $ PrintCore.type_ @@ (Positions.stripTypeSpans @@ Phantoms.var "t"))
    (ParseCore.parseTypeWithSpans @@ string input))
  (Eithers.either (Phantoms.lambda "e" $ Phantoms.var "e") (Phantoms.lambda "t" $ PrintCore.type_ @@ Phantoms.var "t")
    (ParseCore.parseType @@ string input))

-- | The plain type parser leaves no span annotations anywhere: stripping again changes nothing
plainTypeParseHasNoSpansTest :: String -> String -> TypedTerm TestCaseWithMetadata
plainTypeParseHasNoSpansTest testName input = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "t" $ PrintCore.type_ @@ Phantoms.var "t")
    (ParseCore.parseType @@ string input))
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "t" $ PrintCore.type_ @@ (Positions.stripTypeSpans @@ Phantoms.var "t"))
    (ParseCore.parseType @@ string input))

-- | The plain term parser leaves no span annotations anywhere, including inside embedded types
plainTermParseHasNoSpansInTypesTest :: String -> String -> TypedTerm TestCaseWithMetadata
plainTermParseHasNoSpansInTypesTest testName input = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "t" $ PrintCore.term @@ Phantoms.var "t")
    (ParseCore.parseTerm @@ string input))
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "t" $ PrintCore.term @@ (Positions.stripSpans @@ Phantoms.var "t"))
    (ParseCore.parseTerm @@ string input))

-- | Parse a type and print it back, or show the parse error.
typePrintStringTest :: String -> String -> String -> TypedTerm TestCaseWithMetadata
typePrintStringTest testName input expectedStr = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "t2" $ PrintCore.type_ @@ Phantoms.var "t2")
    (ParseCore.parseType @@ Phantoms.string input))
  (Phantoms.string expectedStr)

-- | A term that must not parse: the actual value is "parse error" whatever the message.
termParseErrorTest :: String -> String -> TypedTerm TestCaseWithMetadata
termParseErrorTest testName input = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.string "parse error")
    (Phantoms.lambda "t2" $ PrintCore.term @@ Phantoms.var "t2")
    (ParseCore.parseTerm @@ Phantoms.string input))
  (Phantoms.string "parse error")

typeAndErrorCornersGroup :: TypedTermDefinition TestGroup
typeAndErrorCornersGroup = define "typeAndErrorCornersGroup" $
  doc "Type-precedence and parse-error corners of the textual syntax (syntax.md §2.6, §3, #711). Expected values are hand-computed from the spec (unverified until run)" $
  Testing.testGroup (string "type and parse-error corners") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    typePrintStringTest "type precedence: → is right-associative and type application binds tighter: list a → b → c"
      "list a -> (b -> c)" "list a → b → c",
    typePrintStringTest "type precedence: a forall inside a function codomain parses without parentheses (binder body extends right)"
      "a → forall b. b" "a → (forall b. b)",
    termParseErrorTest "parse error precedence: a numeric suffix must abut the digits"
      "42 :int32",
    termParseErrorTest "parse error precedence: a binary operator must be surrounded by whitespace"
      "a +b",
    termParseErrorTest "parse error precedence: a projection chain must be applied to an argument"
      "Person/info/email"])

typeSourceSpanGroup :: TypedTermDefinition TestGroup
typeSourceSpanGroup = define "typeSourceSpanGroup" $
  doc "Source spans recorded by the type parser, and SubtypePath-to-span resolution (#833)" $
  Testing.testGroup (string "type source spans") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    typeRootSpanTest "variable" "a" "[0,1)",
    typeRootSpanTest "span excludes leading whitespace" "  a" "[2,3)",
    typeRootSpanTest "span excludes trailing whitespace" "a   " "[0,1)",
    typeRootSpanTest "span excludes trailing comment" "a # note\n" "[0,1)",
    typeRootSpanTest "function type spans domain through codomain" "a \8594 list<b>" "[0,11)",
    spanAtTypePathTest "function domain" "a \8594 list<b>"
      [inject _SubtypeStep _SubtypeStep_functionDomain unit] "[0,1)",
    spanAtTypePathTest "function codomain" "a \8594 list<b>"
      [inject _SubtypeStep _SubtypeStep_functionCodomain unit] "[4,11)",
    spanAtTypePathTest "list element within codomain" "a \8594 list<b>"
      [inject _SubtypeStep _SubtypeStep_functionCodomain unit,
       inject _SubtypeStep _SubtypeStep_listElement unit] "[9,10)",
    spanAtTypePathTest "path that cannot be followed yields the last type reached" "a \8594 list<b>"
      [inject _SubtypeStep _SubtypeStep_functionDomain unit,
       inject _SubtypeStep _SubtypeStep_listElement unit] "[0,1)",
    typeRootSpanTest "type application spans function through argument" "f x" "[0,3)",
    spanAtTypePathTest "type application argument" "f x"
      [inject _SubtypeStep _SubtypeStep_applicationArgument unit] "[2,3)",
    stripTypeSpansTest "strip type spans: function" "a \8594 list<b>",
    stripTypeSpansTest "strip type spans: application" "f x y",
    stripTypeSpansTest "strip type spans: record" "record{x: int32, y: list<string>}",
    plainTypeParseHasNoSpansTest "plain type parse records no spans" "a \8594 list<b>",
    plainTypeParseHasNoSpansTest "plain type parse records no spans in nested types" "record{x: list<a \8594 b>}",
    stripSpansTest "strip spans: lambda domain" "\955x:list<int32>.x",
    stripSpansTest "strip spans: type application" "f\10216int32 \8594 int32\10217",
    plainTermParseHasNoSpansInTypesTest "plain term parse records no spans in a lambda domain" "\955x:list<int32>.x",
    plainTermParseHasNoSpansInTypesTest "plain term parse records no spans in a type application" "f\10216int32 \8594 int32\10217",
    plainTermParseHasNoSpansInTypesTest "plain term parse records no spans in a binding type scheme"
      "let x:(int32) := 1:int32 in x"])

-- | Convert an offset in a text to a position and show it as "line:column"
positionTest :: String -> String -> Int -> String -> TypedTerm TestCaseWithMetadata
positionTest testName text offset expectedStr = universalCase testName
  (Strings.concat (list [
    LibLiterals.printInt32 (Phantoms.project _SourcePosition _SourcePosition_line Phantoms.@@ pos),
    string ":",
    LibLiterals.printInt32 (Phantoms.project _SourcePosition _SourcePosition_column Phantoms.@@ pos)]))
  (string expectedStr)
  where
    pos = Positions.offsetToPosition @@ string text @@ Phantoms.int32 offset

sourcePositionGroup :: TypedTermDefinition TestGroup
sourcePositionGroup = define "sourcePositionGroup" $
  doc "Conversion of codepoint offsets to (line, column) positions, with UTF-16 column accounting (#815)" $
  Testing.testGroup (string "source positions") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    positionTest "start of text" "abc" 0 "0:0",
    positionTest "within first line" "abc" 2 "0:2",
    positionTest "end of text" "abc" 3 "0:3",
    positionTest "after LF" "ab\ncd" 3 "1:0",
    positionTest "within second line" "ab\ncd" 4 "1:1",
    positionTest "at the LF itself" "ab\ncd" 2 "0:2",
    positionTest "after CR LF counts one line break" "ab\r\ncd" 4 "1:0",
    positionTest "between CR and LF" "ab\r\ncd" 3 "0:3",
    positionTest "lone CR is a line break" "ab\rcd" 3 "1:0",
    positionTest "blank lines" "a\n\n\nb" 4 "3:0",
    positionTest "BMP non-ASCII is one UTF-16 unit" "\233a" 2 "0:2",
    positionTest "astral codepoint is two UTF-16 units" "\128512a" 2 "0:3",
    positionTest "astral codepoint then next line" "\128512\na" 2 "1:0",
    positionTest "offset beyond end is clamped" "ab" 10 "0:2",
    positionTest "empty text" "" 0 "0:0"])

----------------------------------------------------------------------------------------------
-- #497 close-out: a general print->parse->print sweep over the existing kernel test-fixture
-- corpus (Hydra.Sources.Test.TestTerms/TestTypes), plus explicit annotation round-trip cases
-- tied to syntax.md #1's named provisions. Scoped term-level only, per the issue's own narrowing
-- (module/packaging-level syntax is separate, future work). Uses the same self-comparing
-- print->parse->print string shape as termRoundtripTest/typeRoundtripTest/signatureRoundtripTest
-- throughout this file, not raw structural equality (universalCase ultimately compares
-- String-typed terms; see those helpers' own docs).

corpusRoundtripGroup :: TypedTermDefinition TestGroup
corpusRoundtripGroup = define "corpusRoundtripGroup" $
  doc "General print->parse->print round-trip sweep over the kernel test-fixture corpus (#497)" $
  Testing.testGroup (string "fixture corpus round-trips") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    -- Terms (Hydra.Sources.Test.TestTerms): a nominal record fixture.
    termRoundtripTest "corpus: testDataArthur (nominal record)" (Phantoms.asTerm TestTerms.testDataArthur),

    -- Types (Hydra.Sources.Test.TestTypes): one representative of each major shape in the
    -- corpus -- record, monomorphic/polymorphic/recursive union, wrap, multi-variable forall,
    -- and the built-in container types (optional/list/set/map/either/function).
    typeRoundtripTest "corpus: testTypePerson (record)" (Phantoms.asTerm TestTypes.testTypePerson),
    typeRoundtripTest "corpus: testTypeUnionMonomorphic (monomorphic union)" (Phantoms.asTerm TestTypes.testTypeUnionMonomorphic),
    typeRoundtripTest "corpus: testTypeLatLonPoly (polymorphic record, single forall)" (Phantoms.asTerm TestTypes.testTypeLatLonPoly),
    typeRoundtripTest "corpus: testTypeTriple (triple forall)" (Phantoms.asTerm TestTypes.testTypeTriple),
    typeRoundtripTest "corpus: testTypeList (self-recursive polymorphic record)" (Phantoms.asTerm TestTypes.testTypeList),
    typeRoundtripTest "corpus: testTypeUnionPolymorphicRecursive (self-recursive polymorphic union)"
      (Phantoms.asTerm TestTypes.testTypeUnionPolymorphicRecursive),
    typeRoundtripTest "corpus: testTypeUnionPolymorphicRecursiveListWrapped (list-wrapped recursive union)"
      (Phantoms.asTerm TestTypes.testTypeUnionPolymorphicRecursiveListWrapped),
    typeRoundtripTest "corpus: testTypeStringAlias (wrap)" (Phantoms.asTerm TestTypes.testTypeStringAlias),
    typeRoundtripTest "corpus: testTypePolymorphicWrapper (forall + wrap + list)" (Phantoms.asTerm TestTypes.testTypePolymorphicWrapper),
    typeRoundtripTest "corpus: testTypeSymmetricTriple (two-variable forall + wrap + applied type)"
      (Phantoms.asTerm TestTypes.testTypeSymmetricTriple),
    typeRoundtripTest "corpus: optionalStringType" (Phantoms.asTerm TestTypes.optionalStringType),
    typeRoundtripTest "corpus: listOfSetOfStringsType (nested containers)" (Phantoms.asTerm TestTypes.listOfSetOfStringsType),
    typeRoundtripTest "corpus: mapOfStringsToIntsType" (Phantoms.asTerm TestTypes.mapOfStringsToIntsType),
    typeRoundtripTest "corpus: eitherStringOrInt8Type" (Phantoms.asTerm TestTypes.eitherStringOrInt8Type),
    typeRoundtripTest "corpus: concatType (curried function type)" (Phantoms.asTerm TestTypes.concatType),
    typeRoundtripTest "corpus: testTypeTimestamp (union with a uint64 variant)" (Phantoms.asTerm TestTypes.testTypeTimestamp)])

-- | An annotation payload matching the spec's own canonical example (syntax.md #3's annot note:
-- "common case: t @{description = \"...\"}"): a one-entry Name->Term map.
descriptionAnnotation :: String -> TypedTerm Term
descriptionAnnotation text = Terms.annotationMapToTerm $ Maps.fromList $ Phantoms.list [
  Phantoms.pair (nm "description") (strT text)]

annotationRoundtripGroup :: TypedTermDefinition TestGroup
annotationRoundtripGroup = define "annotationRoundtripGroup" $
  doc "Annotation round-trip cases tied to syntax.md #1's HYDRA-SYN-ROUND-TRIP / HYDRA-SYN-PRINTER-FAITHFUL provisions (#497)" $
  Testing.testGroup (string "annotation round-trips") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    -- [HYDRA-SYN-PRINTER-FAITHFUL]: a literal, variable, and application each carrying a single
    -- annotation -- the printer must emit the annotation and the parser must recover it, not drop
    -- it. Round-trip only (self-comparing print->parse->print), not an exact-string pin -- see
    -- termRoundtripTest's own doc for why that is the established, safe comparison shape here.
    termRoundtripTest "annotated literal round-trips" (Terms.annotatedTerm (i32T 42) (descriptionAnnotation "the answer")),

    termRoundtripTest "annotated variable round-trips" (Terms.annotatedTerm (varT "x") (descriptionAnnotation "a variable")),

    termRoundtripTest "annotated application round-trips"
      (Terms.annotatedTerm (appT (varT "f") (varT "x")) (descriptionAnnotation "a call")),

    -- [HYDRA-SYN-ROUND-TRIP] "stacked annotations are structure: they print as nested and parse
    -- back as nested" -- x @m1 @m2 == annotated(annotated(x, m1), m2), chains left.
    termRoundtripTest "stacked annotations round-trip (chains left)"
      (Terms.annotatedTerm (Terms.annotatedTerm (varT "x") (descriptionAnnotation "inner")) (descriptionAnnotation "outer")),

    -- An annotation payload that is itself compound (not a bare literal/variable) must print
    -- parenthesized per the postfix-annotation precedence rule, and still round-trip.
    termRoundtripTest "annotation with a compound (non-atomic) payload round-trips"
      (Terms.annotatedTerm (varT "x") (appT (varT "f") (varT "y"))),

    -- The type-level mirror of the same contract: annotated types must round-trip too.
    typeRoundtripTest "annotated type round-trips"
      (T.annot (Maps.fromList $ Phantoms.list [Phantoms.pair (nm "description") (strT "a type")]) T.string),

    typeRoundtripTest "stacked type annotations round-trip (chains left)"
      (T.annot (Maps.fromList $ Phantoms.list [Phantoms.pair (nm "outer") (strT "o")])
        (T.annot (Maps.fromList $ Phantoms.list [Phantoms.pair (nm "inner") (strT "i")]) T.string))])

----------------------------------------------------------------------------------------------
-- #857: syntax revision. Wave A: the parser accepts the new forms alongside the old ones, with an
-- unchanged AST; the printer emits the decided forms (R1 field names, R2 binder spacing, R3 'case',
-- R4 branch binders).

-- | Parse a type and print the body under its outermost annotation, or "not annotated"; the type counterpart of
-- 'termAnnotationBodyTest'.
typeAnnotationBodyTest :: String -> String -> String -> TypedTerm TestCaseWithMetadata
typeAnnotationBodyTest testName input expectedBody = universalCase testName actual (Phantoms.string expectedBody)
  where
    actual = Eithers.either
      (Phantoms.lambda "e" $ Phantoms.var "e")
      (Phantoms.lambda "t" $ Phantoms.match _Type (Phantoms.var "t") (Just $ Phantoms.string "not annotated") [
        _Type_annotated>>: "at" ~> PrintCore.type_ @@ Core.annotatedTypeBody (Phantoms.var "at")])
      (ParseCore.parseType @@ Phantoms.string input)

-- | Parse a type from text and compare its printed form to the printed form of an expected type.
typeParseTest :: String -> String -> TypedTerm Type -> TypedTerm TestCaseWithMetadata
typeParseTest testName input expectedType = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.var "e")
    (Phantoms.lambda "t2" $ PrintCore.type_ @@ Phantoms.var "t2")
    (ParseCore.parseType @@ Phantoms.string input))
  (PrintCore.type_ @@ expectedType)

-- | Parse two term signatures and compare their printed forms (#857 D4: a trailing constraint clause
-- must parse to the same signature as the header form).
signatureParseEquivTest :: String -> String -> String -> TypedTerm TestCaseWithMetadata
signatureParseEquivTest testName input1 input2 = universalCase testName (printParsed input1) (printParsed input2)
  where
    printParsed input = Eithers.either
      (Phantoms.lambda "e" $ Phantoms.var "e")
      (Phantoms.lambda "sig" $ PrintCore.termSignature @@ Phantoms.var "sig")
      (ParseCore.parseTermSignature @@ Phantoms.string input)

-- | Parse two type schemes and compare their printed forms.
schemeParseEquivTest :: String -> String -> String -> TypedTerm TestCaseWithMetadata
schemeParseEquivTest testName input1 input2 = universalCase testName (printParsed input1) (printParsed input2)
  where
    printParsed input = Eithers.either
      (Phantoms.lambda "e" $ Phantoms.var "e")
      (Phantoms.lambda "ts" $ PrintCore.typeScheme @@ Phantoms.var "ts")
      (ParseCore.parseTypeScheme @@ Phantoms.string input)

-- | Parse two one-primitive modules and compare their printed forms (#857 D3: the curried primitive
-- signature must parse to the same signature as the #837 parenthesized form).
primitiveFormsEquivTest :: String -> String -> String -> TypedTerm TestCaseWithMetadata
primitiveFormsEquivTest testName def1 def2 = universalCase testName
  (textRoundtripText ("module test.prims\n\n" ++ def1))
  (textRoundtripText ("module test.prims\n\n" ++ def2))

-- | Check only that a term signature fails to parse.
signatureParseFailsTest :: String -> String -> TypedTerm TestCaseWithMetadata
signatureParseFailsTest testName input = universalCase testName
  (Eithers.either
    (Phantoms.lambda "e" $ Phantoms.string "parse error")
    (Phantoms.lambda "sig" $ PrintCore.termSignature @@ Phantoms.var "sig")
    (ParseCore.parseTermSignature @@ Phantoms.string input))
  (Phantoms.string "parse error")

-- record example.Rec{type = 1:int32, list = "x"}: field labels that are reserved words
reservedLabelRecordTerm :: TypedTerm Term
reservedLabelRecordTerm = Core.termRecord (Core.record (nm "example.Rec")
  (Phantoms.list [fld "type" (i32T 1), fld "list" (strT "x")]))

-- cases(example.Length){meters = λm.m, _ = 0:int32} applied to len
caseApplicationTerm :: TypedTerm Term
caseApplicationTerm = appT
  (casesT "example.Length" [fld "meters" (lamT "m" (varT "m")), fld "feet" (strT "f")] (Just (i32T 0)))
  (varT "len")

-- An all-ASCII module and its Unicode twin; both must parse to the same module (#857 R9).
asciiModuleText :: String
asciiModuleText = L.intercalate "\n" [
  "module test.ascii",
  "",
  "type Pair a b = record{first: a, second: b}",
  "type Fn = int32 -> list string",
  "term apply : forall a, b. (a -> b) -> a -> b = \\f, x. f x",
  "term poly = /\\t. \\x:t. x",
  "term inst = apply.<int32>.<int32>",
  "term pick = \\e. case test.ascii.E e {left l = l, right _ = 0:int32}",
  ""]

unicodeModuleText :: String
unicodeModuleText = L.intercalate "\n" [
  "module test.ascii",
  "",
  "type Pair = ∀a, b. record{first: a, second: b}",
  "type Fn = int32 → list<string>",
  "term apply : ∀a, b. (a → b) → a → b = λf, x.f x",
  "term poly = Λt.λx:t. x",    -- 't.x' would read as a qualified type name, so the body needs its space
  "term inst = apply⟨int32⟩⟨int32⟩",
  "term pick = λe.cases(test.ascii.E){left = λl.l, right = λ`_`.0:int32} e",
  ""]

syntaxRevisionGroup :: TypedTermDefinition TestGroup
syntaxRevisionGroup = define "syntaxRevisionGroup" $
  doc "Syntax revision (#857): new forms parse to the same AST as the old ones; the printer emits the decided forms" $
  Testing.testGroup (string "syntax revision") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    -- R1: field names are never escaped; '_' is a bare wildcard binder
    termPrintTest "R1: reserved-word field labels print bare"
      reservedLabelRecordTerm "example.Rec{type = 1:int32, list = \"x\"}",
    termRoundtripTest "R1: reserved-word field labels round-trip" reservedLabelRecordTerm,
    termParseTest "R1: backticked labels still parse"
      "example.Rec{`type` = 1:int32, `list` = \"x\"}" reservedLabelRecordTerm,
    termPrintTest "R1: a reserved bare unit field keeps its backticks"
      (Core.termRecord (Core.record (nm "example.Rec") (Phantoms.list [unitFld "none"]))) "example.Rec{`none`}",
    termPrintTest "R1: projection of a reserved field name prints bare"
      (Core.termProject (Core.projection (nm "example.Rec") (nm "type"))) "example.Rec/type",
    termParseTest "R1: bare '_' binder" "λ_. x" (lamT "_" (varT "x")),
    termPrintTest "R1: '_' binder prints bare" (lamT "_" (varT "x")) "λ_. x",

    -- #897: a name segment that starts with a digit is backticked, so it cannot read back as a number
    termPrintTest "#897: a digit-leading variable prints backticked" (varT "0abc") "`0abc`",
    termPrintTest "#897: an exponent-like variable prints backticked" (varT "7e5") "`7e5`",
    termPrintTest "#897: a letter-leading alphanumeric variable prints bare" (varT "abc123") "abc123",
    termRoundtripTest "#897: digit-leading variables round-trip" (varT "4ep2x"),
    -- 'λ' and 'Λ' are letters, but a segment starting with one would read back as a lambda or a type lambda
    termPrintTest "#897: a variable starting with '\955' prints backticked" (varT "\955x") "`\955x`",
    termRoundtripTest "#897: a variable starting with '\955' round-trips" (varT "\955x"),
    termRoundtripTest "#897: a variable starting with '\923' round-trips" (varT "\923t"),

    -- #971: a backtick inside a backticked name prints as an escape that the parser reads back
    termPrintTest "#971: a backtick in a variable prints escaped" (varT "a`b") "`a\\`b`",
    termParseTest "#971: an escaped backtick parses" "`a\\`b`" (varT "a`b"),
    termRoundtripTest "#971: a backtick, a backslash and a control character round-trip" (varT "a`b\\c\n"),

    -- R2: a space after the binder dot
    termPrintTest "R2: lambda" (lamT "x" (appT (varT "f") (varT "x"))) "λx. f x",
    termPrintTest "R2: type lambda"
      (Core.termTypeLambda (Core.typeLambda (nm "t") (varT "x"))) "Λt. x",

    -- R3 + R4: an applied cases prints as 'case T x {...}', with branch binders
    termPrintTest "R3/R4: applied cases prints in case form with branch binders"
      caseApplicationTerm "case example.Length len {meters m = m, feet = \"f\", _ = 0:int32}",
    termRoundtripTest "R3/R4: case form round-trips" caseApplicationTerm,
    termParseTest "R4: branch binders in raw cases"
      "cases(example.Length){meters m = m, feet = \"f\", _ = 0:int32} len" caseApplicationTerm,
    termPrintTest "R3: a further argument follows the case form"
      (appT caseApplicationTerm (varT "y")) "case example.Length len {meters m = m, feet = \"f\", _ = 0:int32} y",

    -- R5: keyword arguments by juxtaposition
    termParseTest "R5: cases by juxtaposition"
      "cases example.Length {meters m = m, feet = \"f\", _ = 0:int32} len" caseApplicationTerm,
    termParseTest "R5: left by juxtaposition" "left x" (Core.termEither (asTerm (left (varT "x")))),
    termParseTest "R5: right by juxtaposition, compound argument"
      "right (f x)" (Core.termEither (asTerm (right (appT (varT "f") (varT "x"))))),
    termParseTest "R5: given by juxtaposition" "given x" (Core.termOptional (just (varT "x"))),
    termParseTest "R5: left(...) still parses" "left(x)" (Core.termEither (asTerm (left (varT "x")))),
    termParseTest "R5: project by juxtaposition" "project example.Person firstName" projectTermVal,
    termParseTest "R5: unwrap by juxtaposition" "unwrap example.Meters" unwrapTermVal,
    termParseTest "R5: inject by juxtaposition" "inject example.Length {meters = 1:int32}" injectDataTerm,
    termParseTest "R5: record by juxtaposition"
      "record example.Person {firstName = \"Alice\", age = 30:int32}" recordPersonTerm,
    termParseTest "R5: wrap by juxtaposition" "wrap example.Meters 100:int32" wrapLiteralTerm,
    termParseTest "R5: wrap(...){...} still parses" "wrap(example.Meters){100:int32}" wrapLiteralTerm,
    termPrintTest "R5: left prints by juxtaposition" (Core.termEither (asTerm (left (varT "x")))) "left x",
    termPrintTest "R5: a compound argument is parenthesized"
      (Core.termOptional (just (appT (varT "f") (varT "x")))) "given (f x)",
    termPrintTest "R5: a keyword application as an argument is parenthesized"
      (appT (varT "f") (Core.termEither (asTerm (right (varT "x"))))) "f (right x)",
    termRoundtripTest "R5: nested keyword applications round-trip"
      (Core.termOptional (just (Core.termEither (asTerm (left (appT (varT "f") (varT "x"))))))),
    termPrintTest "R5: an annotated argument is parenthesized"
      (Core.termOptional (just (annotatedTagT (varT "x")))) "given (x@{tag = \"x\"})",
    termRoundtripTest "R5: an annotated compound argument round-trips"
      (Core.termOptional (just (annotatedTagT (appT (varT "f") (varT "x"))))),
    termPrintTest "R7: an annotation map prints without a head"
      (annotatedTagT (varT "x")) "x@{tag = \"x\"}",
    -- Stacked annotations chain left: 'x@{a}@{b}' is (x@{a})@{b}, never x annotated with the payload '{a}@{b}'.
    termAnnotationBodyTest "stacked term annotations chain left"
      "x@{inner = \"i\"}@{outer = \"o\"}" "x@{inner = \"i\"}",
    typeAnnotationBodyTest "stacked type annotations chain left"
      "string@{inner = \"i\"}@{outer = \"o\"}" "string@{inner = \"i\"}",
    -- #990: parsing strips only the 'comment' key, so a layer whose map was already empty survives.
    termAnnotationBodyTest "an empty annotation layer is kept" "x@map{}" "x",
    termRoundtripTest "an empty annotation layer round-trips"
      (Core.termAnnotated $ Core.annotatedTerm (varT "x") (Core.termMap Maps.empty)),
    termPrintTest "an annotated annotation payload is parenthesized"
      (Core.termAnnotated $ Core.annotatedTerm (varT "x") (annotatedTagT (varT "m"))) "x@(m@{tag = \"x\"})",
    termRoundtripTest "an annotated annotation payload round-trips"
      (Core.termAnnotated $ Core.annotatedTerm (varT "x") (annotatedTagT (varT "m"))),

    -- R8: type application by juxtaposition for built-in type constructors
    typeParseTest "R8: list T" "list int32" (T.list T.int32),
    typeParseTest "R8: map K V" "map string (list int32)" (T.map T.string (T.list T.int32)),
    typeParseTest "R8: either L R" "either string int32" (T.either_ T.string T.int32),
    typeParseTest "R8: optional (set T)" "optional (set string)" (T.optional (T.set T.string)),
    typeParseTest "R8: wrap T" "wrap int32" (Core.typeWrap T.int32),
    typeParseTest "R8: list<T> still parses" "list<int32>" (T.list T.int32),
    typeParseTest "R8: wrap(T) still parses" "wrap(int32)" (Core.typeWrap T.int32),
    typePrintTest "R8: list prints by juxtaposition" (T.list T.int32) "list int32",
    typePrintTest "R8: a compound argument is parenthesized" (T.map T.string (T.list T.int32)) "map string (list int32)",
    typePrintTest "R8: wrap prints by juxtaposition" (Core.typeWrap T.int32) "wrap int32",
    typePrintTest "R8: an application is a function domain without parentheses"
      (T.function (T.optional (T.set T.string)) (T.either_ T.string T.int32))
      "optional (set string) \8594 either string int32",
    typeRoundtripTest "R8: nested constructors round-trip"
      (T.map (T.either_ T.string (T.list T.int32)) (T.optional (Core.typeWrap T.string))),
    -- An annotated keyword argument is parenthesized, so that it cannot be mistaken for an annotated application.
    typePrintTest "R8: an annotated argument is parenthesized"
      (Core.typeWrap (annotatedT "tag" "x" (T.list T.int32))) "wrap ((list int32)@{tag = \"x\"})",
    typeRoundtripTest "R8: an annotated argument round-trips"
      (Core.typeWrap (annotatedT "tag" "x" (T.list T.int32))),
    typeRoundtripTest "R8: an annotated keyword application round-trips"
      (annotatedT "tag" "x" (Core.typeWrap (T.list T.int32))),
    typeRoundtripTest "R8: an annotated variable argument round-trips"
      (T.list (annotatedT "tag" "x" (T.variable "a"))),
    -- A '@' after a parenthesized keyword argument annotates that argument, for 'wrap' as for every other keyword.
    typeParseTest "R8: an annotation after a parenthesized wrap argument annotates the argument"
      "wrap (list int32)@{tag = \"x\"}" (Core.typeWrap (annotatedT "tag" "x" (T.list T.int32))),
    typeAnnotationBodyTest "R8: an annotation after a parenthesized wrap argument leaves the wrap unannotated"
      "wrap (list int32)@{tag = \"x\"}" "not annotated",
    typeAnnotationBodyTest "R8: an annotation after a parenthesized wrap annotates the wrap"
      "(wrap (list int32))@{tag = \"x\"}" "wrap (list int32)",
    typeDefinitionPrintTest "R8: a leading forall chain prints as declared parameters"
      (typeDefOf "Pair" (Core.typeForall (Core.forallType (nm "a") (Core.typeForall (Core.forallType (nm "b")
        (T.pair (T.variable "a") (T.variable "b")))))))
      "type Pair a b = (a, b)",

    -- R9: ASCII alternatives
    termParseTest "R9: backslash for λ" "\\x. f x" (lamT "x" (appT (varT "f") (varT "x"))),
    termParseTest "R9: /\\ for Λ" "/\\t. x" (Core.termTypeLambda (Core.typeLambda (nm "t") (varT "x"))),
    termParseTest "R9: abutting .<T> for ⟨T⟩" "f.<int32>"
      (Core.termTypeApplication (Core.typeApplicationTerm (varT "f") T.int32)),
    termParseTest "D2: .<T> after a qualified name" "lists.map.<int32>"
      (Core.termTypeApplication (Core.typeApplicationTerm (varT "lists.map") T.int32)),
    termParseTest "D2: .<T> with an old-form angle type inside" "f.<list<int32>>"
      (Core.termTypeApplication (Core.typeApplicationTerm (varT "f") (T.list T.int32))),
    typeParseTest "R9: -> for →" "int32 -> string" (T.function T.int32 T.string),
    universalCase "R9: an all-ASCII module parses to the same module as its Unicode twin"
      (parseModulesResultText [] [("ascii.hydra", asciiModuleText)])
      (parseModulesResultText [] [("unicode.hydra", unicodeModuleText)]),

    -- R7: headed collection literals
    termParseTest "R7: map{...}" "map{\"a\" = 1:int32}"
      (Core.termMap (Maps.fromList (Phantoms.list [Phantoms.pair (strT "a") (i32T 1)]))),
    termParseTest "R7: empty map{}" "map{}"
      (Core.termMap (Maps.fromList (Phantoms.list ([] :: [TypedTerm (Term, Term)])))),
    termParseTest "R7: set {...} with a space" "set {1:int32}"
      (Core.termSet (Sets.fromList (Phantoms.list [i32T 1]))),
    termPrintTest "R7: a set prints with its head" (Core.termSet (Sets.fromList (Phantoms.list [i32T 1, i32T 2])))
      "set{1:int32, 2:int32}",

    -- R10: trailing commas
    termParseTest "R10: trailing comma in a list" "[1:int32, 2:int32,]"
      (Core.termList (Phantoms.list [i32T 1, i32T 2])),
    termParseTest "R10: trailing comma in record sugar"
      "example.Person{firstName = \"Alice\", age = 30:int32,}" recordPersonTerm,
    termParseTest "R10: trailing comma in case branches"
      "case example.Length len {meters m = m, feet = \"f\", _ = 0:int32,}" caseApplicationTerm,

    -- R13: 'Name/field' projection and 'Name/' unwrap
    termParseTest "R13: Name/field" "example.Person/firstName" projectTermVal,
    termParseTest "R13: Name/ unwrap" "example.Meters/" unwrapTermVal,
    termParseTest "R13: Name/ applied needs a space" "example.Meters/ x" (appT unwrapTermVal (varT "x")),

    -- D4: trailing constraint clause
    signatureParseEquivTest "D4: trailing where in a term signature"
      "forall x. x -> x -> boolean where equality x" "\8704x. (equality x) \8658 x \8594 x \8594 boolean",
    signatureParseEquivTest "D4: several trailing constraints, trailing comma"
      "forall k, v. k -> v -> boolean where ordering k, equality v,"
      "\8704k, v. (ordering k, equality v) \8658 k \8594 v \8594 boolean",
    schemeParseEquivTest "D4: trailing where in a type scheme"
      "\8704x. list x where ordering x" "\8704x. (ordering x) \8658 list x",
    signatureParseFailsTest "D4: a trailing constraint on an unbound variable is an error"
      "forall x. x -> boolean where equality y",
    universalCase "D4: constraints print as a trailing where clause"
      (reprintedSignature "\8704k, v. (ordering k, equality v) \8658 k \8594 v \8594 boolean")
      (Phantoms.string "\8704k, v. k \8594 v \8594 boolean where ordering k, equality v"),
    schemeParseEquivTest "D4: a printed scheme's where clause reads back"
      "\8704x. list x where ordering x" "\8704x. list x where ordering x",

    -- D3: curried primitive signatures with optionally named parameters. The #837 parenthesized form still parses,
    -- but the printer always writes the curried form.
    primitiveFormsEquivTest "D3: curried named primitive signature"
      "primitive add : (x: int32) -> (y: int32) -> int32"
      "primitive add (x: int32, y: int32) : int32",
    primitiveFormsEquivTest "D3: partial naming leaves the other parameters unnamed"
      "primitive add : (x: int32) -> int32 -> int32"
      "primitive add : (x: int32) \8594 int32 \8594 int32",
    primitiveFormsEquivTest "D3: header and a function-typed parameter"
      "primitive bind : forall x, y. (e: effect x) -> (f: x -> effect y) -> effect y"
      "primitive bind \8704x, y. (e: effect x, f: (x \8594 effect y)) : effect y",
    primitiveFormsEquivTest "D3: lazy parameters"
      "primitive pick : forall x. boolean -> (t: lazy x) -> (f: lazy x) -> x"
      "primitive pick : \8704x. boolean \8594 (t: lazy x) \8594 (f: lazy x) \8594 x",
    primitiveFormsEquivTest "D3 + D4: curried signature with a trailing where clause"
      "primitive same : forall x. (a: x) -> (b: x) -> boolean where equality x"
      "primitive same \8704x. (equality x) \8658 (a: x, b: x) : boolean"])

-- #877: none-valued optional fields may be left out of record terms. Module printing with a type
-- env leaves them out ('omitNoneFieldsInTerm', 'moduleDefinitionWithTypes'), and parsing against
-- the record type fills them back in ('fillOptionalFieldsInTerm', 'parseModule' for a module's own
-- types, 'parseModuleWithTypes' for the universe's), as the JSON format does.

-- type demo.pets.Pet = record{name: string, nickname: optional<string>, birthYear: optional<int32>, toys: list<string>}
omissionPetType :: TypedTerm Type
omissionPetType = Core.typeRecord $ Phantoms.list [
  Core.fieldType (nm "name") T.string,
  Core.fieldType (nm "nickname") (T.optional T.string),
  Core.fieldType (nm "birthYear") (T.optional T.int32),
  Core.fieldType (nm "toys") (T.list T.string)]

-- type demo.pets.Box = forall a. record{value: a, label: optional<string>}
omissionBoxType :: TypedTerm Type
omissionBoxType = Core.typeForall $ Core.forallType (nm "a") $ Core.typeRecord $ Phantoms.list [
  Core.fieldType (nm "value") (T.variable "a"),
  Core.fieldType (nm "label") (T.optional T.string)]

-- type demo.pets.Nested = record{value: optional<optional<int32>>}
omissionNestedType :: TypedTerm Type
omissionNestedType = Core.typeRecord $ Phantoms.list [
  Core.fieldType (nm "value") (T.optional (T.optional T.int32))]

omissionTypeEnv :: TypedTerm (M.Map Name Type)
omissionTypeEnv = Maps.fromList $ Phantoms.list [
  Phantoms.pair (nm "demo.pets.Pet") omissionPetType,
  Phantoms.pair (nm "demo.pets.Box") omissionBoxType,
  Phantoms.pair (nm "demo.pets.Nested") omissionNestedType]

omissionNone :: TypedTerm Term
omissionNone = Core.termOptional nothing

omissionPet :: [TypedTerm Field] -> TypedTerm Term
omissionPet flds = Core.termRecord (Core.record (nm "demo.pets.Pet") (Phantoms.list flds))

-- demo.pets.Pet{name = "Rex", nickname = none, birthYear = none, toys = []}
omissionPetFull :: TypedTerm Term
omissionPetFull = omissionPet [
  fld "name" (strT "Rex"), fld "nickname" omissionNone, fld "birthYear" omissionNone,
  fld "toys" (Core.termList $ Phantoms.list ([] :: [TypedTerm Term]))]

-- | The comma-separated field names of a record term, to check which fields a pass kept.
omissionFieldNames :: TypedTerm Term -> TypedTerm String
omissionFieldNames t = Phantoms.match _Term t (Just $ Phantoms.string "not-a-record") [
  _Term_record>>: "r" ~> Strings.join (Phantoms.string ",")
    (Lists.map ("f" ~> Core.unName (Core.fieldName $ Phantoms.var "f")) (Core.recordFields $ Phantoms.var "r"))]

-- | The field names of the body of a module's first term definition.
omissionModuleFieldNames :: TypedTerm Module -> TypedTerm String
omissionModuleFieldNames m = Optionals.match
  (Lists.head (Optionals.givens (Lists.map
    ("d" ~> Phantoms.match _Definition (Phantoms.var "d") (Just Phantoms.nothing) [
      _Definition_term>>: "td" ~> Phantoms.just (Packaging.termDefinitionBody (Phantoms.var "td"))])
    (Packaging.moduleDefinitions m))))
  (Phantoms.string "no-term-definitions")
  ("body" ~> omissionFieldNames (Phantoms.var "body"))

omissionFillPrint :: TypedTerm Term -> TypedTerm String
omissionFillPrint t = Eithers.either
  (Phantoms.lambda "e" $ Phantoms.var "e")
  (Phantoms.lambda "t2" $ PrintCore.term @@ Phantoms.var "t2")
  (ParsePackaging.fillOptionalFieldsInTerm @@ omissionTypeEnv @@ t)

omissionUniverse :: TypedTerm (M.Map ModuleName (S.Set Name))
omissionUniverse = Maps.fromList $ Phantoms.list [Phantoms.pair k v | (k, v) <- [universeEntry "demo.pets" ["Pet", "Box", "Nested"]]]

-- | A module in another namespace whose one term is a demo.pets.Pet with none-valued fields.
omissionAppModule :: TypedTerm Module
omissionAppModule = Packaging.module_
  (Packaging.moduleName2 $ Phantoms.string "demo.app")
  nothing
  (Phantoms.list [Packaging.moduleDependency (Packaging.moduleName2 $ Phantoms.string "demo.pets") nothing])
  (Phantoms.list [
    Packaging.definitionTerm (Packaging.termDefinition (nm "demo.app.rex") nothing nothing omissionPetFull)])

-- | The kind of the body's top-level node (looking through every leading lambda), for the spaced-head tests (#948).
spacedHeadDescribe :: TypedTerm Term -> TypedTerm String
spacedHeadDescribe b0 =
  "peel" <~ ("p" ~> Phantoms.match _Term (Phantoms.var "p") (Just $ Phantoms.var "p") [
      _Term_lambda>>: "l" ~> Phantoms.var "peel" @@ (Core.lambdaBody $ Phantoms.var "l")]) $
  "leaf" <~ ("b" ~> Phantoms.match _Term (Phantoms.var "b") (Just $ Phantoms.string "other") [
      _Term_record>>: "r" ~> Strings.concat (Phantoms.list [Phantoms.string "record ",
        Core.unName (Core.recordTypeName $ Phantoms.var "r"), Phantoms.string " ",
        Strings.join (Phantoms.string ",") (Lists.map ("f" ~> Core.unName (Core.fieldName $ Phantoms.var "f")) (Core.recordFields $ Phantoms.var "r"))]),
      _Term_inject>>: "i" ~> Strings.concat (Phantoms.list [Phantoms.string "inject ",
        Core.unName (Core.injectionTypeName $ Phantoms.var "i"), Phantoms.string " ",
        Core.unName (Core.fieldName (Core.injectionField $ Phantoms.var "i"))]),
      _Term_application>>: constant $ Phantoms.string "application",
      _Term_annotated>>: constant $ Phantoms.string "annotated"]) $
  Phantoms.var "leaf" @@ (Phantoms.var "peel" @@ b0)

-- | The kind of the body of a module's last term definition (#948).
spacedHeadLastTerm :: TypedTerm Module -> TypedTerm String
spacedHeadLastTerm m = Optionals.match
  (Lists.last (Optionals.givens (Lists.map
    ("d" ~> Phantoms.match _Definition (Phantoms.var "d") (Just Phantoms.nothing) [
      _Definition_term>>: "td" ~> Phantoms.just (Packaging.termDefinitionBody (Phantoms.var "td"))])
    (Packaging.moduleDefinitions m))))
  (Phantoms.string "no-term-definitions")
  ("b0" ~> spacedHeadDescribe (Phantoms.var "b0"))

spacedHeadGroup :: TypedTermDefinition TestGroup
spacedHeadGroup = define "spacedHeadGroup" $
  doc "Spaced record/injection heads 'N {f = e, ...}' read like 'N{...}' when the schema is in hand (#948)" $
  Testing.testGroup (string "spaced record heads") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    universalCase "a spaced head over a record type is a record, fields in the type's order"
      (Eithers.either (Phantoms.lambda "e" $ Phantoms.var "e") (Phantoms.lambda "m" $ spacedHeadLastTerm (Phantoms.var "m"))
        (ParsePackaging.parseModuleWithTypes @@ (Maps.empty :: TypedTerm (M.Map ModuleName (S.Set Name))) @@ (Maps.empty :: TypedTerm (M.Map Name Type)) @@ Phantoms.string (L.intercalate "\n" [
          "module demo.pets",
          "",
          "type Pet = record{name: string, age: int32}",
          "",
          "type Color = union{red: unit, green: unit}",
          "",
          "term t = Pet {age = 3:int32, name = \"Rex\"}"])))
      (Phantoms.string "record demo.pets.Pet name,age"),
    universalCase "a spaced head over a union type is an injection"
      (Eithers.either (Phantoms.lambda "e" $ Phantoms.var "e") (Phantoms.lambda "m" $ spacedHeadLastTerm (Phantoms.var "m"))
        (ParsePackaging.parseModuleWithTypes @@ (Maps.empty :: TypedTerm (M.Map ModuleName (S.Set Name))) @@ (Maps.empty :: TypedTerm (M.Map Name Type)) @@ Phantoms.string (L.intercalate "\n" [
          "module demo.pets",
          "",
          "type Pet = record{name: string, age: int32}",
          "",
          "type Color = union{red: unit, green: unit}",
          "",
          "term t = Color {red = unit}"])))
      (Phantoms.string "inject demo.pets.Color red"),
    universalCase "a spaced head whose name is locally bound stays an application"
      (Eithers.either (Phantoms.lambda "e" $ Phantoms.var "e") (Phantoms.lambda "m" $ spacedHeadLastTerm (Phantoms.var "m"))
        (ParsePackaging.parseModuleWithTypes @@ (Maps.empty :: TypedTerm (M.Map ModuleName (S.Set Name))) @@ (Maps.empty :: TypedTerm (M.Map Name Type)) @@ Phantoms.string (L.intercalate "\n" [
          "module demo.pets",
          "",
          "type Pet = record{name: string, age: int32}",
          "",
          "type Color = union{red: unit, green: unit}",
          "",
          "term t = λPet, age. Pet {age = age}"])))
      (Phantoms.string "application"),
    universalCase "a spaced head over a term name stays an application"
      (Eithers.either (Phantoms.lambda "e" $ Phantoms.var "e") (Phantoms.lambda "m" $ spacedHeadLastTerm (Phantoms.var "m"))
        (ParsePackaging.parseModuleWithTypes @@ (Maps.empty :: TypedTerm (M.Map ModuleName (S.Set Name))) @@ (Maps.empty :: TypedTerm (M.Map Name Type)) @@ Phantoms.string (L.intercalate "\n" [
          "module demo.pets",
          "",
          "type Pet = record{name: string, age: int32}",
          "",
          "type Color = union{red: unit, green: unit}",
          "",
          "term age = 3:int32",
          "",
          "term foo = λx. x",
          "",
          "term t = foo {age = age}"])))
      (Phantoms.string "application"),
    universalCase "a spaced brace that is not field-shaped stays an application"
      (Eithers.either (Phantoms.lambda "e" $ Phantoms.var "e") (Phantoms.lambda "m" $ spacedHeadLastTerm (Phantoms.var "m"))
        (ParsePackaging.parseModuleWithTypes @@ (Maps.empty :: TypedTerm (M.Map ModuleName (S.Set Name))) @@ (Maps.empty :: TypedTerm (M.Map Name Type)) @@ Phantoms.string (L.intercalate "\n" [
          "module demo.pets",
          "",
          "type Pet = record{name: string, age: int32}",
          "",
          "type Color = union{red: unit, green: unit}",
          "",
          "term t = Pet {1:int32, 2:int32}"])))
      (Phantoms.string "application"),
    universalCase "without a schema the spaced head stays an application"
      (Eithers.either (Phantoms.lambda "e" $ Phantoms.var "e") (Phantoms.lambda "b0" $ spacedHeadDescribe (Phantoms.var "b0"))
        (ParseCore.parseTerm @@ Phantoms.string "Pet {name = \"Ann\"}"))
      (Phantoms.string "application")])


optionalFieldOmissionGroup :: TypedTermDefinition TestGroup
optionalFieldOmissionGroup = define "optionalFieldOmissionGroup" $
  doc "None-valued optional fields: omitted when printing against a type env, filled in when parsing (#877)" $
  Testing.testGroup (string "optional field omission") nothing (list ([] :: [TypedTerm TestGroup])) (list [
    universalCase "omit: none-valued optional fields of a known record type are left out"
      (PrintCore.term @@ (PrintPackaging.omitNoneFieldsInTerm @@ omissionTypeEnv @@ omissionPetFull))
      (Phantoms.string "demo.pets.Pet{name = \"Rex\", toys = []}"),
    universalCase "omit: schema-free printing keeps none-valued fields"
      (PrintCore.term @@ omissionPetFull)
      (Phantoms.string "demo.pets.Pet{name = \"Rex\", nickname = none, birthYear = none, toys = []}"),
    universalCase "omit: an annotated none is kept"
      (omissionFieldNames (PrintPackaging.omitNoneFieldsInTerm @@ omissionTypeEnv @@ omissionPet [
        fld "name" (strT "Rex"), fld "nickname" (withDescriptionAnn "no nickname" omissionNone),
        fld "birthYear" omissionNone, fld "toys" (Core.termList $ Phantoms.list ([] :: [TypedTerm Term]))]))
      (Phantoms.string "name,nickname,toys"),
    universalCase "omit: a none-valued nested optional field is kept, as in JSON"
      (omissionFieldNames (PrintPackaging.omitNoneFieldsInTerm @@ omissionTypeEnv @@
        Core.termRecord (Core.record (nm "demo.pets.Nested") (Phantoms.list [fld "value" omissionNone]))))
      (Phantoms.string "value"),
    universalCase "omit: a record of a type not in the env is left as written"
      (omissionFieldNames (PrintPackaging.omitNoneFieldsInTerm @@ (Maps.empty :: TypedTerm (M.Map Name Type)) @@ omissionPetFull))
      (Phantoms.string "name,nickname,birthYear,toys"),
    universalCase "fill: missing optional fields become none, in the type's field order"
      (omissionFillPrint (omissionPet [fld "toys" (Core.termList $ Phantoms.list ([] :: [TypedTerm Term])), fld "name" (strT "Rex")]))
      (Phantoms.string "demo.pets.Pet{name = \"Rex\", nickname = none, birthYear = none, toys = []}"),
    universalCase "fill: a missing required field is an error naming the field and the record type"
      (omissionFillPrint (omissionPet [fld "toys" (Core.termList $ Phantoms.list ([] :: [TypedTerm Term]))]))
      (Phantoms.string "record term of type demo.pets.Pet is missing required field name"),
    universalCase "fill: a polymorphic record type is filled through its forall"
      (omissionFillPrint (Core.termRecord (Core.record (nm "demo.pets.Box") (Phantoms.list [fld "value" (i32T 1)]))))
      (Phantoms.string "demo.pets.Box{value = 1:int32, label = none}"),
    universalCase "fill: a record with a field its type lacks is left as written"
      (omissionFillPrint (omissionPet [fld "name" (strT "Rex"), fld "color" (strT "red")]))
      (Phantoms.string "demo.pets.Pet{name = \"Rex\", color = \"red\"}"),
    universalCase "fill: a record with every field present is left as written"
      (omissionFillPrint omissionPetFull)
      (PrintCore.term @@ omissionPetFull),
    universalCase "parseModule fills missing optional fields of the module's own record types"
      (Eithers.either (Phantoms.lambda "e" $ Phantoms.var "e") (Phantoms.lambda "m" $ omissionModuleFieldNames (Phantoms.var "m"))
        (ParsePackaging.parseModule @@ Phantoms.string (L.intercalate "\n" [
          "module demo.pets",
          "",
          "type Pet = record{name: string, nickname: optional<string>, toys: list<string>}",
          "",
          "term rex = demo.pets.Pet{name = \"Rex\", toys = []}"])))
      (Phantoms.string "name,nickname,toys"),
    universalCase "parseModuleWithTypes fills missing optional fields of another module's record types"
      (Eithers.either (Phantoms.lambda "e" $ Phantoms.var "e") (Phantoms.lambda "m" $ omissionModuleFieldNames (Phantoms.var "m"))
        (ParsePackaging.parseModuleWithTypes @@ omissionUniverse @@ omissionTypeEnv @@ Phantoms.string (L.intercalate "\n" [
          "module demo.app",
          "",
          "import demo.pets",
          "",
          "term rex = demo.pets.Pet{name = \"Rex\", toys = []}"])))
      (Phantoms.string "name,nickname,birthYear,toys"),
    universalCase "moduleDefinitionWithTypes leaves none-valued fields out of the printed text"
      (Eithers.either (Phantoms.lambda "e" $ Phantoms.var "e") (Phantoms.lambda "m" $ omissionModuleFieldNames (Phantoms.var "m"))
        (ParsePackaging.parseModule @@ (PrintPackaging.moduleDefinitionWithTypes @@ omissionUniverse @@ omissionTypeEnv @@ omissionAppModule)))
      (Phantoms.string "name,toys"),
    universalCase "compact module text parses back to the module with every field (#877 round trip)"
      (Eithers.either (Phantoms.lambda "e" $ Phantoms.var "e") (Phantoms.lambda "m" $ PrintPackaging.moduleDefinitionWith @@ omissionUniverse @@ Phantoms.var "m")
        (ParsePackaging.parseModuleWithTypes @@ omissionUniverse @@ omissionTypeEnv @@
          (PrintPackaging.moduleDefinitionWithTypes @@ omissionUniverse @@ omissionTypeEnv @@ omissionAppModule)))
      (PrintPackaging.moduleDefinitionWith @@ omissionUniverse @@ omissionAppModule),
    universalCase "full module text parses back to the same module (#877 round trip)"
      (Eithers.either (Phantoms.lambda "e" $ Phantoms.var "e") (Phantoms.lambda "m" $ PrintPackaging.moduleDefinitionWith @@ omissionUniverse @@ Phantoms.var "m")
        (ParsePackaging.parseModuleWithTypes @@ omissionUniverse @@ omissionTypeEnv @@
          (PrintPackaging.moduleDefinitionWith @@ omissionUniverse @@ omissionAppModule)))
      (PrintPackaging.moduleDefinitionWith @@ omissionUniverse @@ omissionAppModule)])
