module Hydra.Sources.Lisp.Language where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
import           Hydra.Core.File (_FileExtension)
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                   as Phantoms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Annotations                     as Annotations
import qualified Hydra.Core.Overlay.Haskell.Bootstrap                       as Bootstrap
import qualified Hydra.Core.Overlay.Haskell.Dsl.LiteralTypes                    as LiteralTypes
import qualified Hydra.Core.Overlay.Haskell.Dsl.Literals                        as Literals
import qualified Hydra.Core.Dsl.Paths                          as Paths
import qualified Hydra.Core.Dsl.Ast                             as Ast
import qualified Hydra.Core.Overlay.Haskell.Dsl.Base                       as MetaBase
import qualified Hydra.Core.Dsl.Coders                          as Coders
import qualified Hydra.Core.Dsl.Util                            as Compute
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core                       as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Graph                      as Graph
import qualified Hydra.Core.Dsl.Json.Model                      as Json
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
import qualified Hydra.Core.Dsl.Packaging                          as Packaging
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms                      as MetaTerms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                    as Testing
import qualified Hydra.Core.Dsl.Topology                        as Topology
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types                      as MetaTypes
import qualified Hydra.Core.Dsl.Typing                          as Typing
import qualified Hydra.Core.Dsl.Util                            as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants                   as Variants
import qualified Hydra.Core.Overlay.Haskell.Dsl.Prims                           as Prims
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Tabular                    as Tabular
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


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

module_ :: Module
module_ = Module {
            moduleName = (ModuleName "hydra.lisp.language"),
            moduleDefinitions = [toDefinition clojureLanguage, toDefinition commonLispLanguage, toDefinition emacsLispLanguage, toDefinition lispLanguage, toDefinition lispReservedWords, toDefinition schemeLanguage],
            moduleDependencies = Bootstrap.unqualifiedDep <$> [
              ModuleName "hydra.core.coders", ModuleName "hydra.core.file", ModuleName "hydra.core.lib.lists",
              ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.model", ModuleName "hydra.core.util",
              ModuleName "hydra.core.variants"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Language constraints and reserved words for Lisp (covering Clojure, Emacs Lisp, Common Lisp, and Scheme)")}
-- | Language constraints for Lisp.
--
-- Lisp is dynamically typed, so all Hydra types must be represented at the term level
-- (as runtime data structures) rather than through a static type system.
--
-- Type mapping strategy:
--   Hydra Type          -> Lisp representation
--   -----------------------------------------------
--   Record              -> defrecord (Clojure), defstruct (CL/Elisp), define-record-type (Scheme)
--   Union               -> Tagged data: keyword + value, dispatched with cond/case
--   List                -> Native list (cons cells or persistent list)
--   Map                 -> Hash map literal (Clojure), alist or hash-table (CL/Elisp/Scheme)
--   Set                 -> Hash set literal (Clojure), list-as-set (others)
--   Maybe               -> nil for Nothing, value for Just (with nil-punning caveats in Scheme)
--   Either              -> Tagged pair: (:left value) or (:right value)
--   Pair                -> Two-element list or vector
--   Wrap (newtype)      -> Transparent wrapper; unwrap at construction/access
--   Literal             -> Native literal (integer, float, string, boolean, character)
--   Function (A -> B)   -> Lambda / defun
--   Unit                -> nil or '()
--
-- Term mapping strategy:
--   Hydra Term          -> Lisp expression
--   -----------------------------------------------
--   Application          -> (f arg1 arg2 ...)
--   Lambda               -> (fn [params] body) / (lambda (params) body)
--   Variable             -> Symbol reference
--   Let                  -> (let [bindings] body) / (let ((bindings)) body)
--   Literal              -> Native literal
--   List                 -> '(elements) or (list elements)
--   Record construction  -> (make-RecordName field1 field2 ...) or (->RecordName field1 field2 ...)
--   Union injection      -> '(:variant value) or (list :variant value)
--   Elimination (record) -> (record-field instance) or (:field instance)
--   Elimination (union)  -> (cond (eq? tag :v1) ... (eq? tag :v2) ...) or case dispatch
--   Map construction     -> {:k1 v1 :k2 v2} (Clojure) or alist (others)
--   Set construction     -> #{elements} (Clojure) or list-to-set (others)
--   Maybe (Just v)       -> v
--   Maybe (Nothing)      -> nil / '()
--   Either (Left v)      -> '(:left v)
--   Either (Right v)     -> '(:right v)
--   Pair (a, b)          -> (list a b) or [a b]
--   Wrap                 -> value (transparent)
--   Unit                 -> nil / '()

-- | Language constraints for Clojure specifically (#727). Clojure, unlike the other three
-- Lisp dialects, has a native arbitrary-precision BigDecimal, so it can represent
-- hydra.core.model.Literal.decimal faithfully (including scale) instead of being downgraded to
-- float64 by adaptTerm.
clojureLanguage :: TypedTermDefinition Language
clojureLanguage = define "clojureLanguage" $
    doc "Language constraints for Clojure" $ lets [
    "literalVariants">: Sets.fromList $ list [
      Variants.literalVariantBinary, -- byte arrays / byte strings
      Variants.literalVariantBoolean, -- true/false, t/nil, #t/#f
      Variants.literalVariantDecimal, -- arbitrary-precision, scale-preserving (java.math.BigDecimal)
      Variants.literalVariantFloat, -- floating-point numbers
      Variants.literalVariantInteger, -- integers (all dialects have arbitrary-precision)
      Variants.literalVariantString], -- strings
    "floatTypes">: Sets.fromList $ list [
      Core.floatTypeFloat64], -- double-precision float (native in all dialects)
-- fn/lambda
    "integerTypes">: Sets.fromList $ list [
      Core.integerTypeBigint], -- all four dialects have arbitrary-precision integers
    "termVariants">: Sets.fromList $ list [
      Variants.termVariantAnnotated,
      Variants.termVariantApplication,
      Variants.termVariantEither,

      Variants.termVariantCases,

      Variants.termVariantLambda,

      Variants.termVariantProject,

      Variants.termVariantUnwrap,

      Variants.termVariantTypeApplication,

      Variants.termVariantTypeLambda,
      Variants.termVariantLet,
      Variants.termVariantList,
      Variants.termVariantLiteral,
      Variants.termVariantMap,
      Variants.termVariantOptional,
      Variants.termVariantPair,
      Variants.termVariantRecord,
      Variants.termVariantSet,
      Variants.termVariantInject,
      Variants.termVariantUnit,
      Variants.termVariantVariable,
      Variants.termVariantWrap],
    "typeVariants">: Sets.fromList $ list [
      Variants.typeVariantAnnotated,
      Variants.typeVariantApplication,
      Variants.typeVariantEither,
      Variants.typeVariantEffect,
      Variants.typeVariantFunction,
      Variants.typeVariantForall,
      Variants.typeVariantList,
      Variants.typeVariantLiteral,
      Variants.typeVariantMap,
      Variants.typeVariantOptional,
      Variants.typeVariantPair,
      Variants.typeVariantRecord,
      Variants.typeVariantSet,
      Variants.typeVariantUnion,
      Variants.typeVariantUnit,
      Variants.typeVariantVariable,
      Variants.typeVariantVoid,
      Variants.typeVariantWrap],
    "typePredicate">: constant true] $
    Coders.language
      (Coders.languageName2 $ string "hydra.lisp")
      (Coders.languageConstraints2
        (var "literalVariants")
        (var "floatTypes")
        (var "integerTypes")
        (var "termVariants")
        (var "typeVariants")
        (var "typePredicate"))
      (Sets.fromList $ list [
        Coders.languageFeaturePartialApplication,
        Coders.languageFeatureNestedCaseStatements,
        Coders.languageFeatureNestedPolymorphicLetBindings])
      (Coders.caseConventions
        Util.caseConventionUpperSnake Util.caseConventionLowerSnake Util.caseConventionLowerSnake
        Util.caseConventionLowerSnake Util.caseConventionLowerSnake Util.caseConventionLowerSnake
        Util.caseConventionLowerSnake Util.caseConventionLowerSnake Util.caseConventionLowerSnake
        Util.caseConventionLowerSnake)
      (wrap _FileExtension (string "clj"))

-- | Language constraints for Common Lisp specifically (#727). Common Lisp has native
-- arbitrary-precision integers (bignums), so a decimal can be represented exactly as a
-- (coefficient . scale) cons pair of a bignum and a non-negative scale, without downgrading
-- to float64.
commonLispLanguage :: TypedTermDefinition Language
commonLispLanguage = define "commonLispLanguage" $
    doc "Language constraints for Common Lisp" $ lets [
    "literalVariants">: Sets.fromList $ list [
      Variants.literalVariantBinary, -- byte arrays / byte strings
      Variants.literalVariantBoolean, -- true/false, t/nil, #t/#f
      Variants.literalVariantDecimal, -- arbitrary-precision, scale-preserving (coefficient . scale)
      Variants.literalVariantFloat, -- floating-point numbers
      Variants.literalVariantInteger, -- integers (all dialects have arbitrary-precision)
      Variants.literalVariantString], -- strings
    "floatTypes">: Sets.fromList $ list [
      Core.floatTypeFloat64], -- double-precision float (native in all dialects)
    "integerTypes">: Sets.fromList $ list [
      Core.integerTypeBigint], -- all four dialects have arbitrary-precision integers
    "termVariants">: Sets.fromList $ list [
      Variants.termVariantAnnotated,
      Variants.termVariantApplication,
      Variants.termVariantEither,

      Variants.termVariantCases,

      Variants.termVariantLambda,

      Variants.termVariantProject,

      Variants.termVariantUnwrap,

      Variants.termVariantTypeApplication,

      Variants.termVariantTypeLambda,
      Variants.termVariantLet,
      Variants.termVariantList,
      Variants.termVariantLiteral,
      Variants.termVariantMap,
      Variants.termVariantOptional,
      Variants.termVariantPair,
      Variants.termVariantRecord,
      Variants.termVariantSet,
      Variants.termVariantInject,
      Variants.termVariantUnit,
      Variants.termVariantVariable,
      Variants.termVariantWrap],
    "typeVariants">: Sets.fromList $ list [
      Variants.typeVariantAnnotated,
      Variants.typeVariantApplication,
      Variants.typeVariantEither,
      Variants.typeVariantEffect,
      Variants.typeVariantFunction,
      Variants.typeVariantForall,
      Variants.typeVariantList,
      Variants.typeVariantLiteral,
      Variants.typeVariantMap,
      Variants.typeVariantOptional,
      Variants.typeVariantPair,
      Variants.typeVariantRecord,
      Variants.typeVariantSet,
      Variants.typeVariantUnion,
      Variants.typeVariantUnit,
      Variants.typeVariantVariable,
      Variants.typeVariantVoid,
      Variants.typeVariantWrap],
    "typePredicate">: constant true] $
    Coders.language
      (Coders.languageName2 $ string "hydra.lisp")
      (Coders.languageConstraints2
        (var "literalVariants")
        (var "floatTypes")
        (var "integerTypes")
        (var "termVariants")
        (var "typeVariants")
        (var "typePredicate"))
      (Sets.fromList $ list [
        Coders.languageFeaturePartialApplication,
        Coders.languageFeatureNestedCaseStatements,
        Coders.languageFeatureNestedPolymorphicLetBindings])
      (Coders.caseConventions
        Util.caseConventionUpperSnake Util.caseConventionLowerSnake Util.caseConventionLowerSnake
        Util.caseConventionLowerSnake Util.caseConventionLowerSnake Util.caseConventionLowerSnake
        Util.caseConventionLowerSnake Util.caseConventionLowerSnake Util.caseConventionLowerSnake
        Util.caseConventionLowerSnake)
      (wrap _FileExtension (string "lisp"))

-- | Language constraints for Emacs Lisp specifically (#727). Emacs Lisp (27+) has native
-- arbitrary-precision integers (bignums, backed by GMP), so a decimal can be represented
-- exactly as a (coefficient . scale) cons pair of a bignum and a non-negative scale, without
-- downgrading to float64 -- the same representation as Common Lisp and Scheme.
emacsLispLanguage :: TypedTermDefinition Language
emacsLispLanguage = define "emacsLispLanguage" $
    doc "Language constraints for Emacs Lisp" $ lets [
    "literalVariants">: Sets.fromList $ list [
      Variants.literalVariantBinary, -- byte arrays / byte strings
      Variants.literalVariantBoolean, -- true/false, t/nil, #t/#f
      Variants.literalVariantDecimal, -- arbitrary-precision, scale-preserving (coefficient . scale)
      Variants.literalVariantFloat, -- floating-point numbers
      Variants.literalVariantInteger, -- integers (all dialects have arbitrary-precision)
      Variants.literalVariantString], -- strings
    "floatTypes">: Sets.fromList $ list [
      Core.floatTypeFloat64], -- double-precision float (native in all dialects)
    "integerTypes">: Sets.fromList $ list [
      Core.integerTypeBigint], -- all four dialects have arbitrary-precision integers
    "termVariants">: Sets.fromList $ list [
      Variants.termVariantAnnotated,
      Variants.termVariantApplication,
      Variants.termVariantEither,

      Variants.termVariantCases,

      Variants.termVariantLambda,

      Variants.termVariantProject,

      Variants.termVariantUnwrap,

      Variants.termVariantTypeApplication,

      Variants.termVariantTypeLambda,
      Variants.termVariantLet,
      Variants.termVariantList,
      Variants.termVariantLiteral,
      Variants.termVariantMap,
      Variants.termVariantOptional,
      Variants.termVariantPair,
      Variants.termVariantRecord,
      Variants.termVariantSet,
      Variants.termVariantInject,
      Variants.termVariantUnit,
      Variants.termVariantVariable,
      Variants.termVariantWrap],
    "typeVariants">: Sets.fromList $ list [
      Variants.typeVariantAnnotated,
      Variants.typeVariantApplication,
      Variants.typeVariantEither,
      Variants.typeVariantEffect,
      Variants.typeVariantFunction,
      Variants.typeVariantForall,
      Variants.typeVariantList,
      Variants.typeVariantLiteral,
      Variants.typeVariantMap,
      Variants.typeVariantOptional,
      Variants.typeVariantPair,
      Variants.typeVariantRecord,
      Variants.typeVariantSet,
      Variants.typeVariantUnion,
      Variants.typeVariantUnit,
      Variants.typeVariantVariable,
      Variants.typeVariantVoid,
      Variants.typeVariantWrap],
    "typePredicate">: constant true] $
    Coders.language
      (Coders.languageName2 $ string "hydra.lisp")
      (Coders.languageConstraints2
        (var "literalVariants")
        (var "floatTypes")
        (var "integerTypes")
        (var "termVariants")
        (var "typeVariants")
        (var "typePredicate"))
      (Sets.fromList $ list [
        Coders.languageFeaturePartialApplication,
        Coders.languageFeatureNestedCaseStatements,
        Coders.languageFeatureNestedPolymorphicLetBindings])
      (Coders.caseConventions
        Util.caseConventionUpperSnake Util.caseConventionLowerSnake Util.caseConventionLowerSnake
        Util.caseConventionLowerSnake Util.caseConventionLowerSnake Util.caseConventionLowerSnake
        Util.caseConventionLowerSnake Util.caseConventionLowerSnake Util.caseConventionLowerSnake
        Util.caseConventionLowerSnake)
      (wrap _FileExtension (string "el"))

lispLanguage :: TypedTermDefinition Language
lispLanguage = define "lispLanguage" $
    doc "Language constraints for Lisp" $ lets [
-- newtype unwrapping (transparent)
    "literalVariants">: Sets.fromList $ list [
      Variants.literalVariantBinary, -- byte arrays / byte strings
      Variants.literalVariantBoolean, -- true/false, t/nil, #t/#f
      Variants.literalVariantFloat, -- floating-point numbers
      Variants.literalVariantInteger, -- integers (all dialects have arbitrary-precision)
      Variants.literalVariantString], -- strings
    "floatTypes">: Sets.fromList $ list [
      Core.floatTypeFloat64], -- double-precision float (native in all dialects)
-- fn/lambda
    "integerTypes">: Sets.fromList $ list [
      Core.integerTypeBigint], -- all four dialects have arbitrary-precision integers
    "termVariants">: Sets.fromList $ list [
      Variants.termVariantAnnotated,
      Variants.termVariantApplication,
      Variants.termVariantEither,

      Variants.termVariantCases,

      Variants.termVariantLambda,

      Variants.termVariantProject,

      Variants.termVariantUnwrap,

      Variants.termVariantTypeApplication,

      Variants.termVariantTypeLambda,
      Variants.termVariantLet,
      Variants.termVariantList,
      Variants.termVariantLiteral,
      Variants.termVariantMap,
      Variants.termVariantOptional,
      Variants.termVariantPair,
      Variants.termVariantRecord,
      Variants.termVariantSet,
      Variants.termVariantInject,
      Variants.termVariantUnit,
      Variants.termVariantVariable,
      Variants.termVariantWrap],
    "typeVariants">: Sets.fromList $ list [
      Variants.typeVariantAnnotated,
      Variants.typeVariantApplication,
      Variants.typeVariantEither,
      Variants.typeVariantEffect,
      Variants.typeVariantFunction,
      Variants.typeVariantForall,
      Variants.typeVariantList,
      Variants.typeVariantLiteral,
      Variants.typeVariantMap,
      Variants.typeVariantOptional,
      Variants.typeVariantPair,
      Variants.typeVariantRecord,
      Variants.typeVariantSet,
      Variants.typeVariantUnion,
      Variants.typeVariantUnit,
      Variants.typeVariantVariable,
      Variants.typeVariantVoid,
      Variants.typeVariantWrap],
    "typePredicate">: constant true] $
    Coders.language
      (Coders.languageName2 $ string "hydra.lisp")
      (Coders.languageConstraints2
        (var "literalVariants")
        (var "floatTypes")
        (var "integerTypes")
        (var "termVariants")
        (var "typeVariants")
        (var "typePredicate"))
      (Sets.fromList $ list [
        Coders.languageFeaturePartialApplication,
        Coders.languageFeatureNestedCaseStatements,
        Coders.languageFeatureNestedPolymorphicLetBindings])
      -- Lisp dialects share one Language value; the per-dialect file/dir case
      -- convention (Camel for Clojure, LowerSnake for the others) is applied
      -- by the host driver's writeLispDialect helper, not from here.
      (Coders.caseConventions
        Util.caseConventionUpperSnake Util.caseConventionLowerSnake Util.caseConventionLowerSnake
        Util.caseConventionLowerSnake Util.caseConventionLowerSnake Util.caseConventionLowerSnake
        Util.caseConventionLowerSnake Util.caseConventionLowerSnake Util.caseConventionLowerSnake
        Util.caseConventionLowerSnake)
      (wrap _FileExtension (string "clj"))

lispReservedWords :: TypedTermDefinition (S.Set String)
lispReservedWords = define "lispReservedWords" $
  doc "A set of reserved words across all four Lisp dialects" $
  lets [
    -- Clojure keywords
    "clojureKeywords">:
      doc "Clojure special forms and reserved symbols" $
      list $ string <$> [
        "def", "defn", "defn-", "defmacro", "defrecord", "deftype", "defprotocol", "defmulti",
        "defmethod", "fn", "let", "loop", "recur", "if", "do", "cond", "case", "when", "when-not",
        "when-let", "if-let", "and", "or", "not", "nil", "true", "false", "throw", "try", "catch",
        "finally", "quote", "var", "ns", "require", "import", "use", "in-ns", "refer",
        "new", "set!", "monitor-enter", "monitor-exit"],

    -- Emacs Lisp keywords
    "emacsLispKeywords">:
      doc "Emacs Lisp special forms and reserved symbols" $
      list $ string <$> [
        "defun", "defvar", "defconst", "defmacro", "defsubst", "defadvice", "defcustom", "defgroup",
        "lambda", "let", "let*", "if", "cond", "progn", "prog1", "prog2", "while", "dolist",
        "dotimes", "and", "or", "not", "nil", "t", "quote", "function", "setq", "setq-default",
        "require", "provide", "condition-case", "unwind-protect", "save-excursion",
        "save-restriction", "catch", "throw", "interactive", "cl-defstruct",
        "cl-case", "cl-loop", "cl-labels", "cl-flet", "pcase", "pcase-let", "seq-let"],

    -- Common Lisp keywords
    "commonLispKeywords">:
      doc "Common Lisp special operators, macros, and reserved symbols" $
      list $ string <$> [
        "defun", "defvar", "defparameter", "defconstant", "defmacro", "defgeneric", "defmethod",
        "defclass", "defstruct", "deftype", "defpackage", "defsetf",
        "lambda", "let", "let*", "flet", "labels", "macrolet", "symbol-macrolet",
        "if", "cond", "case", "typecase", "etypecase", "ecase",
        "progn", "prog1", "prog2", "block", "return-from", "tagbody", "go",
        "and", "or", "not", "nil", "t",
        "quote", "function", "setq", "setf",
        "do", "do*", "dolist", "dotimes", "loop",
        "values", "multiple-value-bind", "multiple-value-list",
        "the", "declare", "declaim", "proclaim",
        "in-package", "use-package", "export", "import", "intern",
        "handler-case", "handler-bind", "restart-case", "condition",
        "unwind-protect", "catch", "throw",
        "eval-when", "load-time-value", "locally", "the",
        "pi"],

    -- Scheme R7RS keywords
    "schemeKeywords">:
      doc "Scheme R7RS keywords and special forms" $
      list $ string <$> [
        "define", "define-syntax", "define-record-type", "define-library", "define-values",
        "lambda", "let", "let*", "letrec", "letrec*", "let-values", "let*-values",
        "if", "cond", "case", "when", "unless",
        "and", "or", "not",
        "begin", "do",
        "quote", "quasiquote", "unquote", "unquote-splicing",
        "set!", "import", "export", "include", "include-ci",
        "syntax-rules", "syntax-case", "with-syntax",
        "call-with-current-continuation", "call/cc",
        "call-with-values", "values", "dynamic-wind",
        "guard", "parameterize",
        "else"],

    -- Words reserved by Hydra across all dialects
    "hydraLispKeywords">:
      doc "Reserved words specific to Hydra-Lisp code generation" $
      list $ string <$> ["Node"]] $

    Sets.fromList $ Lists.concat $ list [
      var "clojureKeywords",
      var "emacsLispKeywords",
      var "commonLispKeywords",
      var "schemeKeywords",
      var "hydraLispKeywords"]

-- | Language constraints for Scheme (R7RS) specifically (#727). Like Common Lisp, Scheme has
-- native arbitrary-precision integers (bignums), so a decimal can be represented exactly as a
-- (coefficient . scale) cons pair of a bignum and a non-negative scale, without downgrading to
-- float64. (Scheme also has native exact rationals, but they auto-reduce -- e.g. 110/100
-- normalizes to 11/10 -- which would destroy the scale information decimal must preserve, so
-- they're not used here.)
schemeLanguage :: TypedTermDefinition Language
schemeLanguage = define "schemeLanguage" $
    doc "Language constraints for Scheme (R7RS)" $ lets [
    "literalVariants">: Sets.fromList $ list [
      Variants.literalVariantBinary, -- byte arrays / byte strings
      Variants.literalVariantBoolean, -- true/false, t/nil, #t/#f
      Variants.literalVariantDecimal, -- arbitrary-precision, scale-preserving (coefficient . scale)
      Variants.literalVariantFloat, -- floating-point numbers
      Variants.literalVariantInteger, -- integers (all dialects have arbitrary-precision)
      Variants.literalVariantString], -- strings
    "floatTypes">: Sets.fromList $ list [
      Core.floatTypeFloat64], -- double-precision float (native in all dialects)
    "integerTypes">: Sets.fromList $ list [
      Core.integerTypeBigint], -- all four dialects have arbitrary-precision integers
    "termVariants">: Sets.fromList $ list [
      Variants.termVariantAnnotated,
      Variants.termVariantApplication,
      Variants.termVariantEither,

      Variants.termVariantCases,

      Variants.termVariantLambda,

      Variants.termVariantProject,

      Variants.termVariantUnwrap,

      Variants.termVariantTypeApplication,

      Variants.termVariantTypeLambda,
      Variants.termVariantLet,
      Variants.termVariantList,
      Variants.termVariantLiteral,
      Variants.termVariantMap,
      Variants.termVariantOptional,
      Variants.termVariantPair,
      Variants.termVariantRecord,
      Variants.termVariantSet,
      Variants.termVariantInject,
      Variants.termVariantUnit,
      Variants.termVariantVariable,
      Variants.termVariantWrap],
    "typeVariants">: Sets.fromList $ list [
      Variants.typeVariantAnnotated,
      Variants.typeVariantApplication,
      Variants.typeVariantEither,
      Variants.typeVariantEffect,
      Variants.typeVariantFunction,
      Variants.typeVariantForall,
      Variants.typeVariantList,
      Variants.typeVariantLiteral,
      Variants.typeVariantMap,
      Variants.typeVariantOptional,
      Variants.typeVariantPair,
      Variants.typeVariantRecord,
      Variants.typeVariantSet,
      Variants.typeVariantUnion,
      Variants.typeVariantUnit,
      Variants.typeVariantVariable,
      Variants.typeVariantVoid,
      Variants.typeVariantWrap],
    "typePredicate">: constant true] $
    Coders.language
      (Coders.languageName2 $ string "hydra.lisp")
      (Coders.languageConstraints2
        (var "literalVariants")
        (var "floatTypes")
        (var "integerTypes")
        (var "termVariants")
        (var "typeVariants")
        (var "typePredicate"))
      (Sets.fromList $ list [
        Coders.languageFeaturePartialApplication,
        Coders.languageFeatureNestedCaseStatements,
        Coders.languageFeatureNestedPolymorphicLetBindings])
      (Coders.caseConventions
        Util.caseConventionUpperSnake Util.caseConventionLowerSnake Util.caseConventionLowerSnake
        Util.caseConventionLowerSnake Util.caseConventionLowerSnake Util.caseConventionLowerSnake
        Util.caseConventionLowerSnake Util.caseConventionLowerSnake Util.caseConventionLowerSnake
        Util.caseConventionLowerSnake)
      (wrap _FileExtension (string "scm"))
