{-# LANGUAGE ScopedTypeVariables #-}

-- | Lisp code generator in Hydra DSL.
-- This module provides DSL versions of Lisp code generation functions.
-- Type definitions are mapped to record/struct definitions and tagged unions;
-- term definitions are mapped to function definitions and variable bindings.
-- The coder produces a dialect-neutral Lisp AST; per-dialect serializers render
-- the concrete syntax for Clojure, Emacs Lisp, Common Lisp, or Scheme.

module Hydra.Sources.Lisp.Coder where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Overlay.Haskell.Libraries
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                   as Phantoms
import qualified Hydra.Core.Dsl.Lib.Eithers                as Eithers
import qualified Hydra.Core.Dsl.Lib.Equality               as Equality
import qualified Hydra.Core.Dsl.Lib.Ordering as Ordering
import qualified Hydra.Core.Dsl.Lib.Lists                  as Lists
import qualified Hydra.Core.Dsl.Lib.Logic                  as Logic
import qualified Hydra.Core.Dsl.Lib.Maps                   as Maps
import qualified Hydra.Core.Dsl.Lib.Optionals                 as Optionals
import qualified Hydra.Core.Dsl.Lib.Pairs                  as Pairs
import qualified Hydra.Core.Dsl.Lib.Literals               as Literals
import qualified Hydra.Core.Dsl.Lib.Math                   as Math
import qualified Hydra.Core.Dsl.Lib.Sets                   as Sets
import qualified Hydra.Core.Dsl.Coders                          as Coders
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core                       as Core
import qualified Hydra.Core.Dsl.Errors                           as Error
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Graph                      as Graph
import qualified Hydra.Core.Dsl.Packaging                          as Packaging
import qualified Hydra.Core.Dsl.Typing                          as Typing
import qualified Hydra.Core.Dsl.Util                            as Util
import qualified Hydra.Sources.Kernel.Terms.Formatting     as Formatting
import qualified Hydra.Sources.Kernel.Terms.Names          as Names
import qualified Hydra.Sources.Kernel.Terms.Strip          as Strip
import qualified Hydra.Sources.Kernel.Terms.Variables      as Variables
import qualified Hydra.Sources.Kernel.Terms.Predicates    as Predicates
import qualified Hydra.Sources.Kernel.Terms.Analysis      as Analysis
import qualified Hydra.Sources.Kernel.Terms.Environment   as Environment
import qualified Hydra.Sources.Kernel.Terms.Print.Core      as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Sorting        as Sorting
import qualified Hydra.Sources.Kernel.Types.All            as KernelTypes
import qualified Hydra.Sources.Kernel.Terms.Lexical        as Lexical
import           Prelude hiding ((++))
import qualified Data.Int                                  as I
import qualified Data.List                                 as L
import qualified Data.Map                                  as M
import qualified Data.Set                                  as S
import qualified Data.Maybe                                as Y

-- Additional imports for Lisp AST
import qualified Hydra.Lisp.Syntax as L
import qualified Hydra.Sources.Lisp.Syntax as LispSyntax
import qualified Hydra.Sources.Lisp.Language as LispLanguageSource


ns :: ModuleName
ns = ModuleName "hydra.lisp.coder"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> [
              ModuleName "hydra.core.analysis", ModuleName "hydra.core.environment",
              ModuleName "hydra.core.formatting", ModuleName "hydra.core.graph",
              ModuleName "hydra.core.lib.eithers", ModuleName "hydra.core.lib.equality",
              ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.literals",
              ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps",
              ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.ordering",
              ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.lib.sets",
              ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.model", ModuleName "hydra.core.names",
              ModuleName "hydra.core.packaging", ModuleName "hydra.core.predicates",
              ModuleName "hydra.core.print.model", ModuleName "hydra.core.sorting", ModuleName "hydra.core.strip",
              ModuleName "hydra.core.typing", ModuleName "hydra.core.variables", ModuleName "hydra.lisp.language",
              ModuleName "hydra.lisp.syntax"],
            moduleMetadata = descriptionMetadata (Just "Lisp code generator: converts Hydra type and term modules to Lisp AST")}
  where
    definitions = [
      toDefinition dialectCadr,
      toDefinition dialectCar,
      toDefinition dialectConstructorPrefix,
      toDefinition dialectEqual,
      toDefinition dialectSupportsLetrec,
      toDefinition encodeApplication,
      toDefinition encodeFieldDef,
      toDefinition encodeLambdaTerm,
      toDefinition encodeLetAsLambdaApp,
      toDefinition encodeLetAsNative,
      toDefinition encodeLiteral,
      toDefinition encodeProjectionElim,
      toDefinition encodeTerm,
      toDefinition encodeTermDefinition,
      toDefinition encodeType,
      toDefinition encodeTypeBody,
      toDefinition encodeTypeDefinition,
      toDefinition encodeUnionElim,
      toDefinition encodeUnwrapElim,
      toDefinition isNullaryEffectPrimitive,
      toDefinition isPrimitiveRef,
      toDefinition lazyFlagsForPrimitiveTerm,
      toDefinition lispApp,
      toDefinition lispKeyword,
      toDefinition lispLambdaExpr,
      toDefinition lispListExpr,
      toDefinition lispLitExpr,
      toDefinition lispNamedLambdaExpr,
      toDefinition lispNilExpr,
      toDefinition lispSymbol,
      toDefinition lispTopForm,
      toDefinition lispTopFormWithComments,
      toDefinition lispVar,
      toDefinition moduleExports,
      toDefinition moduleImports,
      toDefinition moduleToLisp,
      toDefinition primHeadName,
      toDefinition primIsLazyAt,
      toDefinition qualifiedSnakeName,
      toDefinition qualifiedTypeName,
      toDefinition wrapInThunk]


def :: String -> TypedTerm a -> TypedTermDefinition a
def = definitionInModule module_

-- | Dialect-aware name for "cadr" (second element of a list)
-- Clojure: "second", others: "cadr"
dialectCadr :: TypedTermDefinition (L.Dialect -> String)
dialectCadr = def "dialectCadr" $
  doc "Dialect-aware name for \"cadr\" (second element of a list); Clojure uses \"second\", other dialects use \"cadr\"" $
  lambda "d" $ match L._Dialect (var "d") (Just $ string "cadr") [
    L._Dialect_clojure>>: constant $ string "second"]

-- | Dialect-aware name for "car" (first element of a list)
-- Clojure: "first", others: "car"
dialectCar :: TypedTermDefinition (L.Dialect -> String)
dialectCar = def "dialectCar" $
  doc "Dialect-aware name for \"car\" (first element of a list); Clojure uses \"first\", other dialects use \"car\"" $
  lambda "d" $ match L._Dialect (var "d") (Just $ string "car") [
    L._Dialect_clojure>>: constant $ string "first"]

-- | Dialect-aware constructor prefix for record types
-- Clojure: "->", others: "make-"
dialectConstructorPrefix :: TypedTermDefinition (L.Dialect -> String)
dialectConstructorPrefix = def "dialectConstructorPrefix" $
  doc "Dialect-aware constructor prefix for record types; Clojure uses \"->\", other dialects use \"make-\"" $
  lambda "d" $ match L._Dialect (var "d") (Just $ string "make-") [
    L._Dialect_clojure>>: constant $ string "->"]

-- | Dialect-aware name for "equal?" (equality test)
-- Clojure: "=", Common Lisp/Emacs Lisp: "equal", Scheme: "equal?"
dialectEqual :: TypedTermDefinition (L.Dialect -> String)
dialectEqual = def "dialectEqual" $
  doc "Dialect-aware name for \"equal?\" (equality test): Clojure uses \"=\", Common Lisp/Emacs Lisp use \"equal\", Scheme uses \"equal?\"" $
  lambda "d" $ match L._Dialect (var "d") (Just $ string "equal?") [
    L._Dialect_clojure>>: constant $ string "=",
    L._Dialect_commonLisp>>: constant $ string "equal",
    L._Dialect_emacsLisp>>: constant $ string "equal"]

-- | Whether a dialect provides a native letrec (mutually recursive let).
-- Clojure has only sequential let, requiring the coder to topologically sort
-- bindings and emit letfn for cyclic groups.
dialectSupportsLetrec :: TypedTermDefinition (L.Dialect -> Bool)
dialectSupportsLetrec = def "dialectSupportsLetrec" $
  doc "Whether a dialect provides a native letrec (mutually recursive let); Clojure has only sequential let" $
  lambda "d" $ match L._Dialect (var "d") (Just $ boolean True) [
    L._Dialect_clojure>>: constant $ boolean False]

-- | Encode a function application, detecting ifElse and other lazy primitives.
-- Transforms (((hydra.core.lib.logic.ifElse C) T) E) into native (if C T E).
-- For other lazy primitives, wraps the appropriate argument in a thunk.
encodeApplication :: TypedTermDefinition (L.Dialect -> S.Set String -> InferenceContext -> Graph -> Term -> Term -> Either Error L.Expression)
encodeApplication = def "encodeApplication" $
  doc "Encode a function application, detecting ifElse and other lazy primitives; transforms (((hydra.core.lib.logic.ifElse C) T) E) into native (if C T E)" $
  "dialect" ~> "overlaySubs" ~> "cx" ~> "g" ~> lambda "rawFun" $ lambda "rawArg" $
    "dFun" <~ (Strip.deannotateTerm @@ var "rawFun") $
    -- Helper: encode a normal (non-special) application. Wrapped in a 0-arg
    -- lambda so strict hosts (e.g. self-hosted Clojure) only evaluate it on
    -- the fallback path; otherwise every application encoded both the special
    -- and non-special form and the cost grew exponentially with nesting (#479).
    "normal" <~ ("_" ~>
      "fun" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "rawFun") $
      "arg" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "rawArg") $
        right (lispApp @@ var "fun" @@ list [var "arg"])) $
    -- Helper: encode a term
    "enc" <~ (lambda "t" $ encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "t") $
    match _Term (var "dFun") (Just $ var "normal" @@ unit)
    [_Term_application>>: lambda "app2" $
       "midFun" <~ Core.applicationFunction (var "app2") $
       "midArg" <~ Core.applicationArgument (var "app2") $
       "dMidFun" <~ (Strip.deannotateTerm @@ var "midFun") $
       -- 2-deep: dFun = App(midFun, midArg), applied to rawArg.
       -- midFun is the head; midArg is its first (position 0) argument. If the
       -- primitive is lazy in parameter 0 (e.g. fromLeft/fromRight/fromOptional),
       -- thunk midArg. Decision comes from isLazy metadata, not a name table (#391).
       "isLazy2" <~ (primIsLazyAt @@ var "g" @@ var "dMidFun" @@ int32 0) $
       Logic.ifElse (var "isLazy2")
         -- 2-arg lazy primitive: ((prim defVal) arg2) — wrap defVal in thunk
         ("ePrim" <<~ (var "enc" @@ var "midFun") $
         "eDef" <<~ (var "enc" @@ var "midArg") $
         "eArg" <<~ (var "enc" @@ var "rawArg") $
           right (lispApp @@ (lispApp @@ var "ePrim" @@ list [wrapInThunk @@ var "eDef"])
                          @@ list [var "eArg"]))
         -- Not a 2-arg lazy primitive — check for 3-deep patterns
         (match _Term (var "dMidFun") (Just $ var "normal" @@ unit)
         [_Term_application>>: lambda "app3" $
            "innerFun" <~ Core.applicationFunction (var "app3") $
            "innerArg" <~ Core.applicationArgument (var "app3") $
            "dInnerFun" <~ (Strip.deannotateTerm @@ var "innerFun") $
            -- 3-deep: ifElse, maybe, or cases
            Logic.ifElse (isPrimitiveRef @@ string "hydra.core.lib.logic.ifElse" @@ var "dInnerFun")
              -- ifElse: (((ifElse C) T) E) -> native (if C T E)
              ("eC" <<~ (var "enc" @@ var "innerArg") $
              "eT" <<~ (var "enc" @@ var "midArg") $
              "eE" <<~ (var "enc" @@ var "rawArg") $
                right (inject L._Expression L._Expression_if $
                  record L._IfExpression [
                    L._IfExpression_condition>>: var "eC",
                    L._IfExpression_then>>: var "eT",
                    L._IfExpression_else>>: just (var "eE")]))
              -- maybe: (((maybe defVal) f) m) — defVal is innerFun's position-0
              -- argument; thunk it when the primitive is lazy there (#391).
              (Logic.ifElse (primIsLazyAt @@ var "g" @@ var "dInnerFun" @@ int32 0)
                ("eP" <<~ (var "enc" @@ var "innerFun") $
                "eDef" <<~ (var "enc" @@ var "innerArg") $
                "eF" <<~ (var "enc" @@ var "midArg") $
                "eM" <<~ (var "enc" @@ var "rawArg") $
                  right (lispApp @@ (lispApp @@ (lispApp @@ var "eP" @@ list [wrapInThunk @@ var "eDef"])
                                             @@ list [var "eF"])
                                 @@ list [var "eM"]))
                -- cases: (((cases m) nothingVal) justFn) — nothingVal is the
                -- primitive's position-1 argument (midArg); thunk it when lazy there.
                (Logic.ifElse (primIsLazyAt @@ var "g" @@ var "dInnerFun" @@ int32 1)
                  ("eP" <<~ (var "enc" @@ var "innerFun") $
                  "eM" <<~ (var "enc" @@ var "innerArg") $
                  "eN" <<~ (var "enc" @@ var "midArg") $
                  "eJ" <<~ (var "enc" @@ var "rawArg") $
                    right (lispApp @@ (lispApp @@ (lispApp @@ var "eP" @@ list [var "eM"])
                                               @@ list [wrapInThunk @@ var "eN"])
                                   @@ list [var "eJ"]))
                  -- Not a special primitive — encode normally
                  (var "normal" @@ unit)))])]

-- | Encode a Hydra field type as a Lisp field definition
encodeFieldDef :: TypedTermDefinition (FieldType -> L.FieldDefinition)
encodeFieldDef = def "encodeFieldDef" $
  doc "Encode a Hydra field type as a Lisp field definition" $
  lambda "ft" $
    "fname" <~ Core.unName (Core.fieldTypeName (var "ft")) $
      record L._FieldDefinition [
        L._FieldDefinition_name>>: wrap L._Symbol (Formatting.convertCaseCamelToLowerSnake @@ var "fname"),
        L._FieldDefinition_defaultValue>>: nothing]

-- | Encode a Hydra lambda as a Lisp expression
encodeLambdaTerm :: TypedTermDefinition (L.Dialect -> S.Set String -> InferenceContext -> Graph -> Lambda -> Either Error L.Expression)
encodeLambdaTerm = def "encodeLambdaTerm" $
  doc "Encode a Hydra lambda as a Lisp expression" $
  "dialect" ~> "overlaySubs" ~> "cx" ~> "g" ~> lambda "lam" $
    "param" <~ (Formatting.convertCaseCamelOrUnderscoreToLowerSnake @@ (Formatting.sanitizeWithUnderscores @@ LispLanguageSource.lispReservedWords @@ Core.unName (Core.lambdaParameter (var "lam")))) $
    "body" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ Core.lambdaBody (var "lam")) $
      right (lispLambdaExpr @@ list [var "param"] @@ var "body")

-- | Encode let bindings as nested ((lambda (x) body) init) applications.
-- Used for self-referential non-lambda bindings (Y-combinator fixpoint pattern)
-- so that the loader's fix-letrec can transform them into proper letrec with thunking.
encodeLetAsLambdaApp :: TypedTermDefinition (L.Dialect -> S.Set String -> InferenceContext -> Graph -> [Binding] -> Term -> Either Error L.Expression)
encodeLetAsLambdaApp = def "encodeLetAsLambdaApp" $
  doc "Encode let bindings as nested ((lambda (x) body) init) applications, for self-referential non-lambda bindings" $
  "dialect" ~> "overlaySubs" ~> "cx" ~> "g" ~> lambda "bindings" $ lambda "body" $
    "bodyExpr" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "body") $
    Eithers.foldList
      (lambda "acc" $ lambda "b" $
        "bname" <~ (Formatting.convertCaseCamelOrUnderscoreToLowerSnake @@ (Formatting.sanitizeWithUnderscores @@ LispLanguageSource.lispReservedWords @@ Core.unName (Core.bindingName (var "b")))) $
        "bval" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ Core.bindingTerm (var "b")) $
          right (lispApp @@ (lispLambdaExpr @@ list [var "bname"] @@ var "acc") @@ list [var "bval"]))
      (var "bodyExpr")
      (Lists.reverse (var "bindings"))

-- | Encode let bindings as native let/let*/letrec expressions.
-- Self-referential bindings -> letrec (with eta-expansion for non-lambda self-refs)
-- Single non-self-ref binding -> let
-- Multiple non-self-ref bindings -> let* (sequential)
encodeLetAsNative :: TypedTermDefinition (L.Dialect -> S.Set String -> InferenceContext -> Graph -> [Binding] -> Term -> Either Error L.Expression)
encodeLetAsNative = def "encodeLetAsNative" $
  doc "Encode let bindings as native let, let*, or letrec expressions depending on self-reference and binding count" $
  "dialect" ~> "overlaySubs" ~> "cx" ~> "g" ~> lambda "bindings" $ lambda "body" $
    "bodyExpr" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "body") $
    -- Topologically sort bindings into strongly-connected components. Singleton
    -- SCCs flow through in dependency order (so non-cyclic forward references
    -- become valid sequential bindings), and any cycle (SCC of size > 1) marks
    -- the let as recursive: Clojure emits letfn, the other dialects emit letrec
    -- (which the loader transforms into the dialect's native rec form).
    "supportsLetrec" <~ (dialectSupportsLetrec @@ var "dialect") $
    "allNames" <~ (Sets.fromList (Lists.map (lambda "b" $ Core.bindingName (var "b")) (var "bindings")) :: TypedTerm (S.Set Name)) $
    "adjList" <~ (Lists.map (lambda "b" $
      pair (Core.bindingName (var "b"))
        (Sets.toList (Sets.intersection (var "allNames" :: TypedTerm (S.Set Name))
          (Variables.freeVariablesInTerm @@ Core.bindingTerm (var "b")))))
      (var "bindings") :: TypedTerm [(Name, [Name])]) $
    "sccs" <~ ((Sorting.topologicalSortComponents :: TypedTermDefinition ([(Name, [Name])] -> [[Name]])) @@ var "adjList") $
    "nameToBinding" <~ (Maps.fromList
      (Lists.map (lambda "b" $ pair (Core.bindingName (var "b")) (var "b")) (var "bindings")) :: TypedTerm (M.Map Name Binding)) $
    "sortedBindings" <~ Optionals.givens (Lists.map (lambda "name" $ Maps.lookup (var "name") (var "nameToBinding" :: TypedTerm (M.Map Name Binding)))
      (Lists.concat (var "sccs"))) $
    -- A cycle is any SCC of size greater than one.
    "hasCycle" <~ (Lists.foldl (lambda "acc" $ lambda "scc" $
      Logic.or (var "acc") (Ordering.gt (Lists.length (var "scc")) (int32 1)))
      (boolean False)
      (var "sccs")) $
    -- Encode each binding, eta-expanding self-referential non-lambda bindings
    -- so that letrec doesn't evaluate the self-reference during initialization.
    -- E.g., `recurse = f(fsub(recurse))` becomes `recurse = (lambda (_arg) ((f (fsub recurse)) _arg))`
    "encodedBindings" <<~ (Eithers.mapList
      (lambda "b" $
        "bname" <~ (Formatting.convertCaseCamelOrUnderscoreToLowerSnake @@ (Formatting.sanitizeWithUnderscores @@ LispLanguageSource.lispReservedWords @@ Core.unName (Core.bindingName (var "b")))) $
        "isSelfRef" <~ (Sets.member (Core.bindingName (var "b"))
          (Variables.freeVariablesInTerm @@ Core.bindingTerm (var "b"))) $
        "isLambda" <~ (match _Term (Strip.deannotateTerm @@ Core.bindingTerm (var "b"))
          (Just $ boolean False)
          [_Term_lambda>>: constant (boolean True)]) $
        "bval" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ Core.bindingTerm (var "b")) $
        -- Handle self-referential bindings:
        -- For Clojure: use named fn for self-reference (both lambda and eta-expanded)
        -- For others: use letrec (eta-expand non-lambda self-refs for letrec compat)
        "isClojure" <~ (Logic.not (var "supportsLetrec")) $
        "wrappedVal" <~ (Logic.ifElse (var "isClojure")
          -- Clojure path: use named fn for all self-referential bindings
          (Logic.ifElse (var "isSelfRef")
            (Logic.ifElse (var "isLambda")
              -- Lambda: add name to the lambda for (fn name [...] ...)
              (match L._Expression (var "bval") (Just $ var "bval") [
                L._Expression_lambda>>: lambda "lam" $
                  inject L._Expression L._Expression_lambda $
                    record L._Lambda [
                      L._Lambda_name>>: just (wrap L._Symbol (var "bname")),
                      L._Lambda_params>>: project L._Lambda L._Lambda_params @@ var "lam",
                      L._Lambda_restParam>>: project L._Lambda L._Lambda_restParam @@ var "lam",
                      L._Lambda_body>>: project L._Lambda L._Lambda_body @@ var "lam"]])
              -- Non-lambda self-ref: eta-expand with named fn
              (lispNamedLambdaExpr @@ var "bname" @@ list [string "_arg"] @@
                (lispApp @@ var "bval" @@ list [lispVar @@ string "_arg"])))
            (var "bval"))
          -- Non-Clojure path: eta-expand non-lambda self-refs for letrec
          (Logic.ifElse (Logic.and (var "isSelfRef") (Logic.not (var "isLambda")))
            (lispLambdaExpr @@ list [string "_arg"] @@
              (lispApp @@ var "bval" @@ list [lispVar @@ string "_arg"]))
            (var "bval"))) $
          right (pair (var "bname") (var "wrappedVal")))
      (var "sortedBindings")) $
    -- A self-referential singleton SCC has size 1 (with a self-loop) and is
    -- not caught by hasCycle, so detect self-references separately. The let
    -- is recursive whenever any binding self-references or any SCC is a cycle.
    "hasSelfRef" <~ (Lists.foldl
      (lambda "acc" $ lambda "b" $
        Logic.or (var "acc")
          (Sets.member (Core.bindingName (var "b"))
            (Variables.freeVariablesInTerm @@ Core.bindingTerm (var "b"))))
      (boolean False)
      (var "bindings")) $
    "isRecursive" <~ (Logic.or (var "hasSelfRef") (var "hasCycle")) $
    "letKind" <~ (Logic.ifElse (var "isRecursive")
      (inject L._LetKind L._LetKind_recursive unit)
      (Logic.ifElse (Ordering.lte (Lists.length (var "bindings")) (int32 1))
        (inject L._LetKind L._LetKind_parallel unit)
        (inject L._LetKind L._LetKind_sequential unit))) $
    "lispBindings" <~ (Lists.map
      (lambda "eb" $
        inject L._LetBinding L._LetBinding_simple $
          record L._SimpleBinding [
            L._SimpleBinding_name>>: wrap L._Symbol (Pairs.first (var "eb")),
            L._SimpleBinding_value>>: Pairs.second (var "eb")])
      (var "encodedBindings")) $
      right (inject L._Expression L._Expression_let $
        record L._LetExpression [
          L._LetExpression_kind>>: var "letKind",
          L._LetExpression_bindings>>: var "lispBindings",
          L._LetExpression_body>>: list [var "bodyExpr"]])

-- | Encode a Hydra literal as a Lisp expression
encodeLiteral :: TypedTermDefinition (Literal -> L.Expression)
encodeLiteral = def "encodeLiteral" $
  doc "Encode a Hydra literal as a Lisp expression" $
  lambda "lit" $ match _Literal (var "lit") Nothing [
    _Literal_boolean>>: lambda "b" $
      inject L._Expression L._Expression_literal $
        inject L._Literal L._Literal_boolean (var "b"),
    _Literal_decimal>>: lambda "d" $
      -- #727: only dialects whose Language (clojureLanguage, commonLispLanguage) admits
      -- decimal through adaptTerm reach this branch; Emacs Lisp and Scheme have no native
      -- arbitrary-precision decimal yet and stay on lispLanguage (adaptTerm downgrades their
      -- decimals to float64 before this coder ever sees them). printDecimal renders the exact
      -- scale-preserving digit string (e.g. "1.10", not "1.1"); literalToExpr dispatches the
      -- dialect-specific syntax (a BigDecimal suffix M in Clojure, a (coefficient . scale)
      -- cons pair in Common Lisp).
      inject L._Expression L._Expression_literal $
        inject L._Literal L._Literal_decimal $
          record L._DecimalLiteral [
            L._DecimalLiteral_digits>>: Literals.printDecimal (var "d")],
    _Literal_string>>: lambda "s" $
      inject L._Expression L._Expression_literal $
        inject L._Literal L._Literal_string (var "s"),
    _Literal_float>>: lambda "fv" $
      match _FloatValue (var "fv") Nothing [
        _FloatValue_float32>>: lambda "f" $
          inject L._Expression L._Expression_literal $
            inject L._Literal L._Literal_float $
              record L._FloatLiteral [
                L._FloatLiteral_value>>: Literals.float32ToFloat64 (var "f"),
                L._FloatLiteral_precision>>: nothing],
        _FloatValue_float64>>: lambda "f" $
          inject L._Expression L._Expression_literal $
            inject L._Literal L._Literal_float $
              record L._FloatLiteral [
                L._FloatLiteral_value>>: var "f",
                L._FloatLiteral_precision>>: nothing]],
    _Literal_integer>>: lambda "iv" $
      match _IntegerValue (var "iv") Nothing [
        _IntegerValue_int8>>: lambda "i" $
          inject L._Expression L._Expression_literal $
            inject L._Literal L._Literal_integer $
              record L._IntegerLiteral [
                L._IntegerLiteral_value>>: Literals.int8ToBigint (var "i"),
                L._IntegerLiteral_bigint>>: boolean False],
        _IntegerValue_int16>>: lambda "i" $
          inject L._Expression L._Expression_literal $
            inject L._Literal L._Literal_integer $
              record L._IntegerLiteral [
                L._IntegerLiteral_value>>: Literals.int16ToBigint (var "i"),
                L._IntegerLiteral_bigint>>: boolean False],
        _IntegerValue_int32>>: lambda "i" $
          inject L._Expression L._Expression_literal $
            inject L._Literal L._Literal_integer $
              record L._IntegerLiteral [
                L._IntegerLiteral_value>>: Literals.int32ToBigint (var "i"),
                L._IntegerLiteral_bigint>>: boolean False],
        _IntegerValue_int64>>: lambda "i" $
          inject L._Expression L._Expression_literal $
            inject L._Literal L._Literal_integer $
              record L._IntegerLiteral [
                L._IntegerLiteral_value>>: Literals.int64ToBigint (var "i"),
                L._IntegerLiteral_bigint>>: boolean False],
        _IntegerValue_uint8>>: lambda "i" $
          inject L._Expression L._Expression_literal $
            inject L._Literal L._Literal_integer $
              record L._IntegerLiteral [
                L._IntegerLiteral_value>>: Literals.uint8ToBigint (var "i"),
                L._IntegerLiteral_bigint>>: boolean False],
        _IntegerValue_uint16>>: lambda "i" $
          inject L._Expression L._Expression_literal $
            inject L._Literal L._Literal_integer $
              record L._IntegerLiteral [
                L._IntegerLiteral_value>>: Literals.uint16ToBigint (var "i"),
                L._IntegerLiteral_bigint>>: boolean False],
        _IntegerValue_uint32>>: lambda "i" $
          inject L._Expression L._Expression_literal $
            inject L._Literal L._Literal_integer $
              record L._IntegerLiteral [
                L._IntegerLiteral_value>>: Literals.uint32ToBigint (var "i"),
                L._IntegerLiteral_bigint>>: boolean False],
        _IntegerValue_uint64>>: lambda "i" $
          inject L._Expression L._Expression_literal $
            inject L._Literal L._Literal_integer $
              record L._IntegerLiteral [
                L._IntegerLiteral_value>>: Literals.uint64ToBigint (var "i"),
                L._IntegerLiteral_bigint>>: boolean False],
        _IntegerValue_bigint>>: lambda "i" $
          inject L._Expression L._Expression_literal $
            inject L._Literal L._Literal_integer $
              record L._IntegerLiteral [
                L._IntegerLiteral_value>>: var "i",
                L._IntegerLiteral_bigint>>: boolean True]],
    _Literal_binary>>: lambda "b" $
      -- Encode binary as a vector of byte values
      "byteValues" <~ Literals.binaryToBytes (var "b") $
      inject L._Expression L._Expression_vector $
        record L._VectorLiteral [
          L._VectorLiteral_elements>>:
            Lists.map (lambda "bv" $
              inject L._Expression L._Expression_literal $
                inject L._Literal L._Literal_integer $
                  record L._IntegerLiteral [
                    L._IntegerLiteral_value>>: Literals.int32ToBigint (var "bv"),
                    L._IntegerLiteral_bigint>>: boolean False])
              (var "byteValues")]]

-- | Encode a Hydra record projection as a Lisp expression.
-- Takes an optional argument for applied projections.
encodeProjectionElim :: TypedTermDefinition (L.Dialect -> S.Set String -> InferenceContext -> Graph -> Projection -> Maybe Term -> Either Error L.Expression)
encodeProjectionElim = def "encodeProjectionElim" $
  doc "Encode a Hydra record projection as a Lisp expression, with an optional argument for applied projections" $
  "dialect" ~> "overlaySubs" ~> "cx" ~> "g" ~> lambda "proj" $ lambda "marg" $
      -- Record projection: (:field record) or (record-type-field record)
        "fname" <~ (Formatting.convertCaseCamelToLowerSnake @@ Core.unName (Core.projectionFieldName (var "proj"))) $
        "tname" <~ (qualifiedSnakeName @@ Core.projectionTypeName (var "proj")) $
        Optionals.match (var "marg")
          -- Unapplied: (lambda (__rec) (record-type-field __rec))
          -- The eta-wrapper param must not collide with names commonly bound
          -- in kernel code (e.g., `v` in sorting's strong_connect). Under EL
          -- byte-compilation, this eta-wrapper at deep closure nesting
          -- shadowed kernel `v` and the byte-compiler emitted a free `v`
          -- reference that triggered `(void-variable v)` at run time across
          -- ~100 inference tests. See issue #428.
          (right (lispLambdaExpr @@ list [string "__rec"] @@
            (inject L._Expression L._Expression_fieldAccess $
              record L._FieldAccess [
                L._FieldAccess_recordType>>: wrap L._Symbol (var "tname"),
                L._FieldAccess_field>>: wrap L._Symbol (var "fname"),
                L._FieldAccess_target>>: lispVar @@ string "__rec"])))
          (lambda "arg" $
            "sarg" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "arg") $
              right (inject L._Expression L._Expression_fieldAccess $
                record L._FieldAccess [
                  L._FieldAccess_recordType>>: wrap L._Symbol (var "tname"),
                  L._FieldAccess_field>>: wrap L._Symbol (var "fname"),
                  L._FieldAccess_target>>: var "sarg"]))

-- | Encode a Hydra term as a Lisp expression
encodeTerm :: TypedTermDefinition (L.Dialect -> S.Set String -> InferenceContext -> Graph -> Term -> Either Error L.Expression)
encodeTerm = def "encodeTerm" $
  doc "Encode a Hydra term as a Lisp expression" $
  "dialect" ~> "overlaySubs" ~> "cx" ~> "g" ~> lambda "term" $
    match _Term (var "term") Nothing
    [_Term_annotated>>: lambda "at" $
       encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ Core.annotatedTermBody (var "at"),

     _Term_application>>: lambda "app" $
       -- Check if this is a fully-applied ifElse: (((ifElse C) T) E) -> (if C T E)
       "rawFun" <~ Core.applicationFunction (var "app") $
       "rawArg" <~ Core.applicationArgument (var "app") $
       encodeApplication @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "rawFun" @@ var "rawArg",

     _Term_either>>: lambda "e" $
       Eithers.either
         (lambda "l" $
           "sl" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "l") $
             -- Left v -> (list :left v)
             right (lispApp @@ (lispVar @@ string "list") @@ list [
               lispKeyword @@ string "left",
               var "sl"]))
         (lambda "r" $
           "sr" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "r") $
             -- Right v -> (list :right v)
             right (lispApp @@ (lispVar @@ string "list") @@ list [
               lispKeyword @@ string "right",
               var "sr"]))
         (var "e"),

     _Term_lambda>>: lambda "lam" $
       encodeLambdaTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "lam",
     _Term_project>>: lambda "proj" $
       encodeProjectionElim @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "proj" @@ nothing,
     _Term_cases>>: lambda "cs" $
       encodeUnionElim @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "cs" @@ nothing,
     _Term_unwrap>>: lambda "name" $
       encodeUnwrapElim @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "name" @@ nothing,

     _Term_let>>: lambda "lt" $
       "bindings" <~ Core.letBindings (var "lt") $
       "body" <~ Core.letBody (var "lt") $
       encodeLetAsNative @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "bindings" @@ var "body",

     _Term_list>>: lambda "els" $
       "sels" <<~ (Eithers.mapList (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g") (var "els")) $
         right (lispListExpr @@ var "sels"),

     _Term_literal>>: lambda "lit" $
       right (encodeLiteral @@ var "lit"),

     _Term_map>>: lambda "m" $
       "pairs" <<~ (Eithers.mapList
         (lambda "entry" $
           "k" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ Pairs.first (var "entry")) $
           "v" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ Pairs.second (var "entry")) $
             right (record L._MapEntry [
               L._MapEntry_key>>: var "k",
               L._MapEntry_value>>: var "v"]))
         (Maps.toList (var "m" :: TypedTerm (M.Map Term Term)))) $
         right (inject L._Expression L._Expression_map $
           record L._MapLiteral [
             L._MapLiteral_entries>>: var "pairs"]),

     _Term_optional>>: lambda "mt" $
       Optionals.match (var "mt")
         -- None -> (list :none)
         (right (lispApp @@ (lispVar @@ string "list") @@ list [
           lispKeyword @@ string "none"]))
         -- Given val -> (list :given encodedVal)
         (lambda "val" $
           "sval" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "val") $
             right (lispApp @@ (lispVar @@ string "list") @@ list [
               lispKeyword @@ string "given",
               var "sval"])),

     _Term_pair>>: lambda "p" $
       "f" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ Pairs.first (var "p")) $
       "s" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ Pairs.second (var "p")) $
         right (lispListExpr @@ list [var "f", var "s"]),

     _Term_record>>: lambda "rec" $
       "rname" <~ Core.recordTypeName (var "rec") $
       "fields" <~ Core.recordFields (var "rec") $
       "sfields" <<~ (Eithers.mapList
         (lambda "f" $
           encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ Core.fieldTerm (var "f"))
         (var "fields")) $
       -- Dialect-aware constructor: (make-TypeName ...) or (->TypeName ...)
       "constructorName" <~ Strings.concat2 (dialectConstructorPrefix @@ var "dialect") (qualifiedSnakeName @@ var "rname") $
         right (lispApp @@ (lispVar @@ var "constructorName") @@ var "sfields"),

     _Term_set>>: lambda "s" $
       "sels" <<~ (Eithers.mapList (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g") (Sets.toList (var "s"))) $
         right (inject L._Expression L._Expression_set $
           record L._SetLiteral [
             L._SetLiteral_elements>>: var "sels"]),

     _Term_inject>>: lambda "inj" $
       "tname" <~ (Names.localNameOf @@ Core.injectionTypeName (var "inj")) $
       "field" <~ Core.injectionField (var "inj") $
       "fname" <~ Core.unName (Core.fieldName (var "field")) $
       "fterm" <~ Core.fieldTerm (var "field") $
       "dterm" <~ (Strip.deannotateTerm @@ var "fterm") $
       "isUnit" <~ (match _Term (var "dterm") (Just $ boolean False) [
         _Term_unit>>: constant $ boolean True,
         _Term_record>>: lambda "rt" $ Lists.isEmpty (Core.recordFields (var "rt"))]) $
       Logic.ifElse (var "isUnit")
         -- Unit variant: (list :variantName '())
         (right (lispApp @@ (lispVar @@ string "list") @@ list [
           lispKeyword @@ (Formatting.convertCaseCamelToLowerSnake @@ var "fname"),
           asTerm lispNilExpr]))
         -- Non-unit variant: (list :variantName value)
         ("sval" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "fterm") $
           right (lispApp @@ (lispVar @@ string "list") @@ list [
             lispKeyword @@ (Formatting.convertCaseCamelToLowerSnake @@ var "fname"),
             var "sval"])),

     _Term_unit>>: constant $
       right (asTerm lispNilExpr),

     -- #630/#729: a hydra.core.lib.<sub>.<fn> variable reference (five segments, post-#729
     -- package-rooted grammar) redirects to
     -- hydra.overlay.<langSeg>.lib.<sub>.<fn> IF that sub has an overlay implementation on
     -- this dialect (checked via overlaySubs), before case-conversion to the flat Lisp
     -- identifier form -- so e.g. hydra.core.lib.strings.concat2 becomes
     -- hydra_overlay_clojure_lib_strings_concat2 for a redirected sub, matching what the
     -- retired driver-level redirectLispFlat post-pass used to produce for the flat-namespace
     -- dialects. This "hydra.overlay." prefix (no "core") is used purely as an intermediate
     -- string to build the flattened call-site symbol -- convertCaseCamelOrUnderscoreToLowerSnake
     -- collapses every dot to an underscore regardless, so the same flat symbol name results
     -- whether the intermediate string said "hydra.overlay." or "hydra.core.overlay.". This
     -- matches every dialect's actual overlay var name (hydra_overlay_<langSeg>_lib_<sub>_<fn>,
     -- Clojure included -- see overlay/clojure/.../hydra/core/overlay/clojure/lib/*.clj, whose
     -- defs are named hydra_overlay_clojure_lib_*, even though the *namespace* declaring them is
     -- hydra.core.overlay.clojure.* -- see moduleImports below, which does need the dialect-
     -- specific namespace prefix for import declarations). Subs with no overlay stay canonical.
     _Term_variable>>: lambda "name" $
       "fullName" <~ Core.unName (var "name") $
       "parts" <~ Strings.splitOn (string ".") (var "fullName") $
       "sub" <~ Optionals.withDefault (string "") (Lists.at (int32 3) (var "parts")) $
       "redirectedName" <~ Logic.ifElse
         (Logic.and
           (Logic.and
             (Equality.equal (Lists.length (var "parts")) (int32 5))
             (Equality.equal (Lists.take (int32 3) (var "parts")) (list [string "hydra", string "core", string "lib"])))
           (Sets.member (var "sub") (var "overlaySubs" :: TypedTerm (S.Set String))))
         (Strings.concat (list [
           string "hydra.overlay.",
           (match L._Dialect (var "dialect") (Just $ string "lisp") [
             L._Dialect_clojure>>: constant $ string "clojure",
             L._Dialect_scheme>>: constant $ string "scheme",
             L._Dialect_commonLisp>>: constant $ string "common_lisp",
             L._Dialect_emacsLisp>>: constant $ string "emacs_lisp"]),
           string ".lib.",
           Strings.join (string ".") (Lists.drop (int32 3) (var "parts"))]))
         (var "fullName") $
       "symbol" <~ (lispVar @@ (Formatting.convertCaseCamelOrUnderscoreToLowerSnake @@ (Formatting.sanitizeWithUnderscores @@ LispLanguageSource.lispReservedWords @@ var "redirectedName"))) $
       -- A nullary effect primitive (e.g. getTime) is a thunk in every overlay, so that it runs when the
       -- effect runs rather than once at load time; reference it by calling it (#826).
       right (Logic.ifElse (isNullaryEffectPrimitive @@ var "g" @@ var "name")
         (lispApp @@ var "symbol" @@ list ([] :: [TypedTerm L.Expression]))
         (var "symbol")),

     _Term_typeApplication>>: lambda "ta" $
       encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ Core.typeApplicationTermBody (var "ta"),

     _Term_typeLambda>>: lambda "tl" $
       encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ Core.typeLambdaBody (var "tl"),

     _Term_wrap>>: lambda "wt" $
       encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ Core.wrappedTermBody (var "wt")]

-- | Encode a Hydra term definition as a Lisp top-level form
encodeTermDefinition :: TypedTermDefinition (L.Dialect -> S.Set String -> InferenceContext -> Graph -> TermDefinition -> Either Error L.TopLevelFormWithComments)
encodeTermDefinition = def "encodeTermDefinition" $
  doc "Encode a Hydra term definition as a Lisp top-level form" $
  "dialect" ~> "overlaySubs" ~> "cx" ~> "g" ~> lambda "tdef" $
    "name" <~ Packaging.termDefinitionName (var "tdef") $
    "term" <~ Packaging.termDefinitionBody (var "tdef") $
    "lname" <~ (qualifiedSnakeName @@ var "name") $
    "dterm" <~ (Strip.deannotateTerm @@ var "term") $
    -- Check if the term is a lambda (function) or a value
    match _Term (var "dterm") (Just $
      -- Non-function: encode as a variable definition
      "sterm" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "term") $
        right (lispTopForm @@ (inject L._TopLevelForm L._TopLevelForm_variable $
          record L._VariableDefinition [
            L._VariableDefinition_name>>: wrap L._Symbol (var "lname"),
            L._VariableDefinition_value>>: var "sterm",
            L._VariableDefinition_doc>>: nothing])))
    [_Term_lambda>>: lambda "lam" $
       -- Encode as (def name (fn [param] body)) to avoid Clojure compile-time
       -- symbol resolution issues with Y-combinator patterns in recursive bindings
       "sterm" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "term") $
         right (lispTopForm @@ (inject L._TopLevelForm L._TopLevelForm_variable $
           record L._VariableDefinition [
             L._VariableDefinition_name>>: wrap L._Symbol (var "lname"),
             L._VariableDefinition_value>>: var "sterm",
             L._VariableDefinition_doc>>: nothing]))]

-- | Encode a Hydra type as a Lisp type specifier (used for type annotations)
encodeType :: TypedTermDefinition (InferenceContext -> Graph -> Type -> Either Error L.TypeSpecifier)
encodeType = def "encodeType" $
  doc "Encode a Hydra type as a Lisp type specifier, used for type annotations" $
  "cx" ~> "g" ~> lambda "t" $
    "typ" <~ (Strip.deannotateType @@ var "t") $
    match _Type (var "typ") (Just $
      -- Default: named type referencing the Hydra type name
      right (inject L._TypeSpecifier L._TypeSpecifier_named $
        wrap L._Symbol (string "Any")))
    [_Type_annotated>>: lambda "at" $
       encodeType @@ var "cx" @@ var "g" @@ Core.annotatedTypeBody (var "at"),
     _Type_application>>: lambda "at" $
       encodeType @@ var "cx" @@ var "g" @@ Core.applicationTypeFunction (var "at"),
     _Type_unit>>: constant $
       right (inject L._TypeSpecifier L._TypeSpecifier_unit unit),
     _Type_literal>>: lambda "lt" $
       right (match _LiteralType (var "lt") Nothing [
         _LiteralType_binary>>: constant $
           inject L._TypeSpecifier L._TypeSpecifier_named $ wrap L._Symbol (string "ByteArray"),
         _LiteralType_boolean>>: constant $
           inject L._TypeSpecifier L._TypeSpecifier_named $ wrap L._Symbol (string "Boolean"),
         _LiteralType_decimal>>: constant $
           inject L._TypeSpecifier L._TypeSpecifier_named $ wrap L._Symbol (string "Decimal"),
         _LiteralType_float>>: constant $
           inject L._TypeSpecifier L._TypeSpecifier_named $ wrap L._Symbol (string "Float"),
         _LiteralType_integer>>: constant $
           inject L._TypeSpecifier L._TypeSpecifier_named $ wrap L._Symbol (string "Integer"),
         _LiteralType_string>>: constant $
           inject L._TypeSpecifier L._TypeSpecifier_named $ wrap L._Symbol (string "String")]),
     _Type_list>>: lambda "inner" $
       Eithers.map (lambda "enc" $
         inject L._TypeSpecifier L._TypeSpecifier_list (var "enc"))
         (encodeType @@ var "cx" @@ var "g" @@ var "inner"),
     _Type_set>>: lambda "inner" $
       Eithers.map (lambda "enc" $
         inject L._TypeSpecifier L._TypeSpecifier_set (var "enc"))
         (encodeType @@ var "cx" @@ var "g" @@ var "inner"),
     _Type_map>>: lambda "mt" $
       right (inject L._TypeSpecifier L._TypeSpecifier_named $
         wrap L._Symbol (string "Map")),
     _Type_optional>>: lambda "inner" $
       Eithers.map (lambda "enc" $
         inject L._TypeSpecifier L._TypeSpecifier_maybe (var "enc"))
         (encodeType @@ var "cx" @@ var "g" @@ var "inner"),
     _Type_either>>: lambda "et" $
       right (inject L._TypeSpecifier L._TypeSpecifier_named $
         wrap L._Symbol (string "Either")),
     -- effect<t> is transparent in the Lisp dialects (effect<t> = t), so encode it as the
     -- encoding of the inner type, mirroring _Type_optional/_Type_list. For #494.
     _Type_effect>>: lambda "inner" $
       encodeType @@ var "cx" @@ var "g" @@ var "inner",
     _Type_pair>>: lambda "pt" $
       right (inject L._TypeSpecifier L._TypeSpecifier_named $
         wrap L._Symbol (string "Pair")),
     _Type_function>>: lambda "ft" $
       right (inject L._TypeSpecifier L._TypeSpecifier_named $
         wrap L._Symbol (string "Function")),
     _Type_record>>: lambda "_" $
       right (inject L._TypeSpecifier L._TypeSpecifier_named $
         wrap L._Symbol (string "Record")),
     _Type_union>>: lambda "_" $
       right (inject L._TypeSpecifier L._TypeSpecifier_named $
         wrap L._Symbol (string "Union")),
     _Type_wrap>>: lambda "_" $
       right (inject L._TypeSpecifier L._TypeSpecifier_named $
         wrap L._Symbol (string "Wrapper")),
     _Type_variable>>: lambda "name" $
       right (inject L._TypeSpecifier L._TypeSpecifier_named $
         wrap L._Symbol (Core.unName (var "name"))),
     _Type_forall>>: lambda "fa" $
       encodeType @@ var "cx" @@ var "g" @@ Core.forallTypeBody (var "fa")]

-- | Encode a type body (after stripping annotations and foralls) as a Lisp top-level form.
--   Recurses through forall to reach the underlying record/union/wrap.
encodeTypeBody :: TypedTermDefinition (String -> Type -> Type -> Either Error L.TopLevelFormWithComments)
encodeTypeBody = def "encodeTypeBody" $
  doc "Encode a type body, after stripping annotations and foralls, as a Lisp top-level form" $
  lambda "lname" $ lambda "origTyp" $ lambda "typ" $
    match _Type (var "typ") (Just $
      -- Default: emit a comment for types we can't yet represent
      right (record L._TopLevelFormWithComments [
        L._TopLevelFormWithComments_doc>>: nothing,
        L._TopLevelFormWithComments_comment>>: just (record L._Comment [
          L._Comment_style>>: inject L._CommentStyle L._CommentStyle_line unit,
          L._Comment_text>>: Strings.concat2 (Strings.concat2 (var "lname") (string " = ")) (PrintCore.type_ @@ var "origTyp")]),
        L._TopLevelFormWithComments_form>>: inject L._TopLevelForm L._TopLevelForm_expression $
          inject L._Expression L._Expression_literal $
            inject L._Literal L._Literal_nil unit]))
    [_Type_forall>>: lambda "ft" $
       -- Strip forall and recurse on the body
       encodeTypeBody @@ var "lname" @@ var "origTyp" @@ Core.forallTypeBody (var "ft"),
     _Type_record>>: lambda "rt" $
       "fields" <~ (Lists.map (asTerm encodeFieldDef) (var "rt")) $
         right (lispTopForm @@ (inject L._TopLevelForm L._TopLevelForm_recordType $
           record L._RecordTypeDefinition [
             L._RecordTypeDefinition_name>>: wrap L._Symbol (var "lname"),
             L._RecordTypeDefinition_fields>>: var "fields",
             L._RecordTypeDefinition_doc>>: nothing])),
     _Type_union>>: lambda "rt" $
       -- Unions become a comment + constructor functions
       -- For now, generate a variable holding the list of variant names
       "variantNames" <~ (Lists.map
         (lambda "f" $
           inject L._Expression L._Expression_literal $
             inject L._Literal L._Literal_keyword $
               record L._Keyword [
                 L._Keyword_name>>: Formatting.convertCaseCamelToLowerSnake @@ Core.unName (Core.fieldTypeName (var "f")),
                 L._Keyword_namespace>>: nothing])
         (var "rt")) $
         right (lispTopForm @@ (inject L._TopLevelForm L._TopLevelForm_variable $
           record L._VariableDefinition [
             L._VariableDefinition_name>>: wrap L._Symbol (Strings.concat2 (var "lname") (string "-variants")),
             L._VariableDefinition_value>>: lispListExpr @@ var "variantNames",
             L._VariableDefinition_doc>>: just (wrap L._Docstring (Strings.concat2 (string "Variants of the ") (var "lname")))])),
     _Type_wrap>>: lambda "wt" $
       -- Newtypes become single-field records
       right (lispTopForm @@ (inject L._TopLevelForm L._TopLevelForm_recordType $
         record L._RecordTypeDefinition [
           L._RecordTypeDefinition_name>>: wrap L._Symbol (var "lname"),
           L._RecordTypeDefinition_fields>>: list [
             record L._FieldDefinition [
               L._FieldDefinition_name>>: wrap L._Symbol (string "value"),
               L._FieldDefinition_defaultValue>>: nothing]],
           L._RecordTypeDefinition_doc>>: nothing]))]

-- | Encode a Hydra type definition as a Lisp top-level form
encodeTypeDefinition :: TypedTermDefinition (InferenceContext -> Graph -> TypeDefinition -> Either Error L.TopLevelFormWithComments)
encodeTypeDefinition = def "encodeTypeDefinition" $
  doc "Encode a Hydra type definition as a Lisp top-level form" $
  "cx" ~> "g" ~> lambda "tdef" $
    "name" <~ Packaging.typeDefinitionName (var "tdef") $
    "typ" <~ (Core.typeSchemeBody $ Packaging.typeDefinitionBody (var "tdef")) $
    "lname" <~ (qualifiedSnakeName @@ var "name") $
    "dtyp" <~ (Strip.deannotateType @@ var "typ") $
    encodeTypeBody @@ var "lname" @@ var "typ" @@ var "dtyp"

-- | Encode a Hydra case statement (union elimination) as a Lisp expression.
-- Takes an optional argument for applied case statements.
encodeUnionElim :: TypedTermDefinition (L.Dialect -> S.Set String -> InferenceContext -> Graph -> CaseStatement -> Maybe Term -> Either Error L.Expression)
encodeUnionElim = def "encodeUnionElim" $
  doc "Encode a Hydra case statement (union elimination) as a Lisp expression, with an optional argument for applied case statements" $
  "dialect" ~> "overlaySubs" ~> "cx" ~> "g" ~> lambda "cs" $ lambda "marg" $
      -- Union elimination: cond dispatch on tagged values
        "tname" <~ (Names.localNameOf @@ Core.caseStatementTypeName (var "cs")) $
        "caseFields" <~ Core.caseStatementCases (var "cs") $
        "defCase" <~ Core.caseStatementDefault (var "cs") $
        -- Build cond clauses from each case field
        "clauses" <<~ (Eithers.mapList
          (lambda "cf" $
            "cfname" <~ (Formatting.convertCaseCamelToLowerSnake @@ Core.unName (Core.caseAlternativeName (var "cf"))) $
            "cfterm" <~ Core.caseAlternativeHandler (var "cf") $
            -- Each case applies the handler to the value: ((handler) v)
            -- Condition: (equal? (car __m) :variantName) or (= (first __m) :variantName)
            "condExpr" <~ (lispApp @@ (lispVar @@ (dialectEqual @@ var "dialect")) @@ list [
              lispApp @@ (lispVar @@ (dialectCar @@ var "dialect")) @@ list [lispVar @@ string "match_target"],
              lispKeyword @@ var "cfname"]) $
            -- Body: apply handler to (cadr __m)
            "bodyExpr" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ (Core.termApplication (Core.application (var "cfterm") (Core.termVariable (wrap _Name (string "match_value")))))) $
              right (record L._CondClause [
                L._CondClause_condition>>: var "condExpr",
                L._CondClause_body>>: var "bodyExpr"]))
          (var "caseFields")) $
        -- Default clause
        -- Default is a direct result value, NOT a handler function.
        -- The reducer returns the default as-is without applying it to the payload.
        "defExpr" <<~ (Optionals.match (var "defCase")
          (right nothing)
          (lambda "dt" $
            "defBody" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "dt") $
              right (just (var "defBody"))))  $
        -- Build the cond expression wrapped in a lambda taking "v"
        "condExpr" <~ (inject L._Expression L._Expression_cond $
          record L._CondExpression [
            L._CondExpression_clauses>>: var "clauses",
            L._CondExpression_default>>: var "defExpr"]) $
        -- Wrap in ((lambda (__mv) (cond ...)) (cadr __m)) or (second __m) for Clojure
        "innerExpr" <~ (lispApp @@
          (lispLambdaExpr @@ list [string "match_value"] @@ var "condExpr") @@
          list [lispApp @@ (lispVar @@ (dialectCadr @@ var "dialect")) @@ list [lispVar @@ string "match_target"]]) $
        Optionals.match (var "marg")
          -- Unapplied: (lambda (__m) ((lambda (__mv) (cond ...)) (second __m)))
          (right (lispLambdaExpr @@ list [string "match_target"] @@ var "innerExpr"))
          (lambda "arg" $
            "sarg" <<~ (encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "arg") $
              -- Applied: ((lambda (__m) ((lambda (__mv) (cond ...)) (second __m))) sarg)
              right (lispApp @@ (lispLambdaExpr @@ list [string "match_target"] @@ var "innerExpr") @@ list [var "sarg"]))

-- | Encode a Hydra wrap elimination (unwrap) as a Lisp expression.
-- Takes an optional argument for applied unwraps.
encodeUnwrapElim :: TypedTermDefinition (L.Dialect -> S.Set String -> InferenceContext -> Graph -> Name -> Maybe Term -> Either Error L.Expression)
encodeUnwrapElim = def "encodeUnwrapElim" $
  doc "Encode a Hydra wrap elimination (unwrap) as a Lisp expression, with an optional argument for applied unwraps" $
  "dialect" ~> "overlaySubs" ~> "cx" ~> "g" ~> lambda "name" $ lambda "marg" $
      -- Wrap elimination: transparent unwrap
        Optionals.match (var "marg")
          -- Unapplied: identity function. Param name must not collide with
          -- kernel-bound names like `v` (see #428 and encodeProjectionElim).
          (right (lispLambdaExpr @@ list [string "__rec"] @@ (lispVar @@ string "__rec")))
          (lambda "arg" $
            encodeTerm @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g" @@ var "arg")

-- | Extract the primitive/variable name a head term refers to (stripping
-- annotations, type applications, and type lambdas), or nothing if the head is
-- not a plain reference.
primHeadName :: TypedTermDefinition (Term -> Maybe Name)
primHeadName = def "primHeadName" $
  doc "Extract the primitive or variable name a head term refers to, or nothing if the head is not a plain reference" $
  lambda "term" $
    match _Term (var "term") (Just (nothing :: TypedTerm (Maybe Name))) [
      _Term_variable>>: lambda "name" $ just (var "name"),
      _Term_annotated>>: lambda "at" $
        primHeadName @@ Core.annotatedTermBody (var "at"),
      _Term_typeApplication>>: lambda "ta" $
        primHeadName @@ Core.typeApplicationTermBody (var "ta"),
      _Term_typeLambda>>: lambda "tl" $
        primHeadName @@ Core.typeLambdaBody (var "tl")]

-- | The per-parameter isLazy flags of the primitive a head term refers to, in
-- order; empty if the head is not a registered primitive. Single source of
-- truth for which arguments to thunk, replacing hard-coded name checks (#391).
lazyFlagsForPrimitiveTerm :: TypedTermDefinition (Graph -> Term -> [Bool])
lazyFlagsForPrimitiveTerm = def "lazyFlagsForPrimitiveTerm" $
  doc "The per-parameter isLazy flags of the primitive a head term refers to, in order; empty if the head is not a registered primitive" $
  "g" ~> "headTerm" ~>
    Optionals.match (primHeadName @@ var "headTerm")
      (list ([] :: [TypedTerm Bool]))
      ("name" ~> Optionals.match (Maps.lookup (var "name") (Graph.graphPrimitives (var "g")))
        (list ([] :: [TypedTerm Bool]))
        ("prim" ~>
          Lists.map ("p" ~> Typing.parameterIsLazy (var "p"))
            (Typing.termSignatureParameters
              (Packaging.primitiveDefinitionSignature
                (Graph.primitiveDefinition (var "prim"))))))

-- | Whether the primitive referenced by a head term is lazy in the parameter at
-- the given (0-based) position.
primIsLazyAt :: TypedTermDefinition (Graph -> Term -> Int -> Bool)
primIsLazyAt = def "primIsLazyAt" $
  doc "Whether the primitive referenced by a head term is lazy in the parameter at the given zero-based position" $
  "g" ~> "headTerm" ~> "i" ~>
    Optionals.withDefault false (Lists.at (var "i") (lazyFlagsForPrimitiveTerm @@ var "g" @@ var "headTerm"))

-- | Whether a name refers to a registered primitive that takes no parameters and returns an effect
-- (getTime, getWorkingDirectory, getEnvironment, readStdin). The Lisp overlays implement these as
-- thunks, so a reference must be emitted as a call (#826).
isNullaryEffectPrimitive :: TypedTermDefinition (Graph -> Name -> Bool)
isNullaryEffectPrimitive = def "isNullaryEffectPrimitive" $
  doc "Whether a name refers to a registered primitive with no parameters whose result type is an effect" $
  "g" ~> "name" ~>
    Optionals.match (Maps.lookup (var "name") (Graph.graphPrimitives (var "g")))
      false
      ("prim" ~>
        "sig" <~ Packaging.primitiveDefinitionSignature (Graph.primitiveDefinition (var "prim")) $
        Logic.and
          (Lists.isEmpty (Typing.termSignatureParameters (var "sig")))
          (match _Type (Strip.deannotateType @@ Typing.resultType (Typing.termSignatureResult (var "sig"))) (Just false) [
            _Type_effect>>: constant true]))

-- | Check if a term is a reference to a specific primitive, stripping type
-- applications, type lambdas, and annotations to find the underlying primitive.
isPrimitiveRef :: TypedTermDefinition (String -> Term -> Bool)
isPrimitiveRef = def "isPrimitiveRef" $
  doc "Check whether a term is a reference to a specific primitive, stripping type applications, type lambdas, and annotations" $
  lambda "primName" $ lambda "term" $
    match _Term (var "term") (Just $ boolean False) [
      _Term_variable>>: lambda "name" $
        Equality.equal (Core.unName (var "name")) (var "primName"),
      _Term_annotated>>: lambda "at" $
        isPrimitiveRef @@ var "primName" @@ Core.annotatedTermBody (var "at"),
      _Term_typeApplication>>: lambda "ta" $
        isPrimitiveRef @@ var "primName" @@ Core.typeApplicationTermBody (var "ta"),
      _Term_typeLambda>>: lambda "tl" $
        isPrimitiveRef @@ var "primName" @@ Core.typeLambdaBody (var "tl")]

-- | Function application expression
lispApp :: TypedTermDefinition (L.Expression -> [L.Expression] -> L.Expression)
lispApp = def "lispApp" $
  doc "A Lisp function application expression" $
  lambda "fun" $ lambda "args" $
    inject L._Expression L._Expression_application $
      record L._Application [
        L._Application_function>>: var "fun",
        L._Application_arguments>>: var "args"]

-- | Construct a Lisp keyword from a string
lispKeyword :: TypedTermDefinition (String -> L.Expression)
lispKeyword = def "lispKeyword" $
  doc "Construct a Lisp keyword expression from a string" $
  lambda "name" $
    inject L._Expression L._Expression_literal $
      inject L._Literal L._Literal_keyword $
        record L._Keyword [
          L._Keyword_name>>: var "name",
          L._Keyword_namespace>>: nothing]

-- | Lambda expression (unnamed)
lispLambdaExpr :: TypedTermDefinition ([String] -> L.Expression -> L.Expression)
lispLambdaExpr = def "lispLambdaExpr" $
  doc "An unnamed Lisp lambda expression" $
  lambda "params" $ lambda "body" $
    inject L._Expression L._Expression_lambda $
      record L._Lambda [
        L._Lambda_name>>: nothing,
        L._Lambda_params>>: Lists.map (lambda "p" $ wrap L._Symbol (var "p")) (var "params"),
        L._Lambda_restParam>>: nothing,
        L._Lambda_body>>: list [var "body"]]

-- | Construct a Lisp list expression
lispListExpr :: TypedTermDefinition ([L.Expression] -> L.Expression)
lispListExpr = def "lispListExpr" $
  doc "Construct a Lisp list expression" $
  lambda "elements" $
    inject L._Expression L._Expression_list $
      record L._ListLiteral [
        L._ListLiteral_elements>>: var "elements",
        L._ListLiteral_quoted>>: boolean False]

-- | Wrap a literal as an expression
lispLitExpr :: TypedTermDefinition (L.Literal -> L.Expression)
lispLitExpr = def "lispLitExpr" $
  doc "Wrap a Lisp literal as an expression" $
  lambda "lit" $
    inject L._Expression L._Expression_literal (var "lit")

-- | Named lambda expression (for Clojure self-referential fn)
lispNamedLambdaExpr :: TypedTermDefinition (String -> [String] -> L.Expression -> L.Expression)
lispNamedLambdaExpr = def "lispNamedLambdaExpr" $
  doc "A named Lisp lambda expression, for Clojure self-referential fn forms" $
  lambda "name" $ lambda "params" $ lambda "body" $
    inject L._Expression L._Expression_lambda $
      record L._Lambda [
        L._Lambda_name>>: just (wrap L._Symbol (var "name")),
        L._Lambda_params>>: Lists.map (lambda "p" $ wrap L._Symbol (var "p")) (var "params"),
        L._Lambda_restParam>>: nothing,
        L._Lambda_body>>: list [var "body"]]

-- | Nil expression
lispNilExpr :: TypedTermDefinition L.Expression
lispNilExpr = def "lispNilExpr" $
  doc "The Lisp nil expression" $
  inject L._Expression L._Expression_literal $
    inject L._Literal L._Literal_nil unit

-- | Construct a Lisp symbol from a string
lispSymbol :: TypedTermDefinition (String -> L.Symbol)
lispSymbol = def "lispSymbol" $
  doc "Construct a Lisp symbol expression from a string" $
  lambda "name" $
    wrap L._Symbol (var "name")

-- | Wrap a top-level form (no doc, no comment)
lispTopForm :: TypedTermDefinition (L.TopLevelForm -> L.TopLevelFormWithComments)
lispTopForm = def "lispTopForm" $
  doc "Wrap a Lisp top-level form with no doc comment" $
  lambda "form" $
    record L._TopLevelFormWithComments [
      L._TopLevelFormWithComments_doc>>: nothing,
      L._TopLevelFormWithComments_comment>>: nothing,
      L._TopLevelFormWithComments_form>>: var "form"]

-- | Wrap a top-level form with an optional docstring
lispTopFormWithComments :: TypedTermDefinition (Maybe String -> L.TopLevelForm -> L.TopLevelFormWithComments)
lispTopFormWithComments = def "lispTopFormWithComments" $
  doc "Wrap a Lisp top-level form with an optional docstring" $
  lambda "mdoc" $ lambda "form" $
    record L._TopLevelFormWithComments [
      L._TopLevelFormWithComments_doc>>: Optionals.map (lambda "d" $ wrap L._Docstring (var "d")) (var "mdoc"),
      L._TopLevelFormWithComments_comment>>: nothing,
      L._TopLevelFormWithComments_form>>: var "form"]

-- | Variable reference expression (Lisp-1 style, function namespace = false)
lispVar :: TypedTermDefinition (String -> L.Expression)
lispVar = def "lispVar" $
  doc "A Lisp variable-reference expression (Lisp-1 style, no separate function namespace)" $
  lambda "name" $
    inject L._Expression L._Expression_variable $
      record L._VariableReference [
        L._VariableReference_name>>: wrap L._Symbol (var "name"),
        L._VariableReference_functionNamespace>>: boolean False]

-- | Generate export declarations for all symbols defined in a module.
--   For record type definitions: the type name, constructor (make-X), predicate (X?), and field accessors.
--   For variable definitions: the variable name.
moduleExports :: TypedTermDefinition ([L.TopLevelFormWithComments] -> [L.ExportDeclaration])
moduleExports = def "moduleExports" $
  doc "Generate export declarations for all symbols defined in a module" $
  "forms" ~>
    "symbols" <~ Lists.concat (Lists.map ("fwc" ~>
      "form" <~ (project L._TopLevelFormWithComments L._TopLevelFormWithComments_form @@ var "fwc") $
      match L._TopLevelForm (var "form") (Just (list ([] :: [TypedTerm L.Symbol]))) [
        L._TopLevelForm_variable>>: "vd" ~>
          list [project L._VariableDefinition L._VariableDefinition_name @@ var "vd"],
        L._TopLevelForm_recordType>>: "rdef" ~>
          "rname" <~ (unwrap L._Symbol @@ (project L._RecordTypeDefinition L._RecordTypeDefinition_name @@ var "rdef")) $
          "fields" <~ (project L._RecordTypeDefinition L._RecordTypeDefinition_fields @@ var "rdef") $
          "fieldSyms" <~ Lists.map ("f" ~>
            "fn" <~ (unwrap L._Symbol @@ (project L._FieldDefinition L._FieldDefinition_name @@ var "f")) $
            wrap L._Symbol (Strings.concat (list [var "rname", string "-", var "fn"])))
            (var "fields") $
          Lists.concat (list [
            list [
              wrap L._Symbol (Strings.concat2 (string "make-") (var "rname")),
              wrap L._Symbol (Strings.concat2 (var "rname") (string "?"))],
            var "fieldSyms"])])
      (var "forms")) $
    Logic.ifElse (Lists.isEmpty (var "symbols"))
      (list ([] :: [TypedTerm L.ExportDeclaration]))
      (list [record L._ExportDeclaration [
        L._ExportDeclaration_symbols>>: var "symbols"]])

-- | Reorder definitions: type definitions first, then term definitions in topological order.
--   This ensures that all forward references are resolved, making the generated code

-- | Generate import declarations from the dependency namespaces of a module's definitions.
--
-- #630/#729: a hydra.core.lib.<sub> import (four segments, post-#729 package-rooted grammar)
-- redirects to the dialect's actual overlay namespace IF that sub actually has an overlay
-- implementation on this dialect (checked via overlaySubs, the caller-supplied on-disk
-- existence signal), otherwise it stays pointing at the generated def-module namespace. This
-- existence check happens at emission time, structurally on the ModuleName -- each dialect's
-- own AST-to-text serializer then renders the (possibly redirected) namespace in its native
-- import syntax unchanged. #630 retired the driver-level post-generation text passes
-- (redirectForSubs / redirectSchemeForSubs / redirectLispFlat) that used to do this rewrite
-- after the fact.
-- The redirected namespace prefix is NOT uniform across dialects: Clojure's overlay tree keeps
-- the hydra.core.overlay.clojure.* namespace (its ns forms / :require declarations must match
-- the namespace the overlay .clj source actually declares, per #501/#729 -- see
-- overlay/clojure/.../hydra/core/overlay/clojure/lib/*.clj), while Common Lisp, Scheme, and
-- Emacs Lisp are flat-namespace dialects whose overlay implementations are declared/resolved as
-- hydra.overlay.<langSeg>.lib.<sub> (no "core" segment -- see e.g.
-- overlay/common-lisp/.../hydra/core/overlay/common_lisp/lib/*.lisp, whose defvars are
-- hydra_overlay_common_lisp_lib_<sub>_<fn>, and Scheme's own (define-library (hydra overlay
-- scheme lib <sub>) ...) form). Call-site symbol references (see encodeTerm's _Term_variable
-- case) flatten to the same underscored name either way, but this import-declaration namespace
-- is rendered close to verbatim by each dialect's serializer, so it must match the dialect's
-- real namespace convention.
moduleImports :: TypedTermDefinition (L.Dialect -> S.Set String -> ModuleName -> [Definition] -> [L.ImportDeclaration])
moduleImports = def "moduleImports" $
  doc "Generate import declarations from the dependency namespaces of a module's definitions" $
  "dialect" ~> "overlaySubs" ~> "focusNs" ~> "defs" ~>
    "langSeg" <~ (match L._Dialect (var "dialect") (Just $ string "lisp") [
      L._Dialect_clojure>>: constant $ string "clojure",
      L._Dialect_scheme>>: constant $ string "scheme",
      L._Dialect_commonLisp>>: constant $ string "common_lisp",
      L._Dialect_emacsLisp>>: constant $ string "emacs_lisp"]) $
    "overlayNsPrefix" <~ (match L._Dialect (var "dialect") (Just $ string "hydra.overlay.") [
      L._Dialect_clojure>>: constant $ string "hydra.core.overlay."]) $
    "redirectedNsString" <~ ("ns" ~>
      "raw" <~ Packaging.unModuleName (var "ns") $
      "parts" <~ Strings.splitOn (string ".") (var "raw") $
      "sub" <~ Strings.join (string ".") (Lists.drop (int32 3) (var "parts")) $
      Logic.ifElse
        (Logic.and
          (Logic.and
            (Equality.equal (Lists.length (var "parts")) (int32 4))
            (Equality.equal (Lists.take (int32 3) (var "parts")) (list [string "hydra", string "core", string "lib"])))
          (Sets.member (var "sub") (var "overlaySubs" :: TypedTerm (S.Set String))))
        (Strings.concat (list [var "overlayNsPrefix", var "langSeg", string ".lib.", var "sub"]))
        (var "raw")) $
    "depNss" <~ Sets.toList (Sets.delete (var "focusNs")
      (Analysis.definitionDependencyModuleNames @@ var "defs")) $
    Lists.map ("ns" ~>
      record L._ImportDeclaration [
        L._ImportDeclaration_module>>: wrap L._NamespaceName (var "redirectedNsString" @@ var "ns"),
        L._ImportDeclaration_spec>>: inject L._ImportSpec L._ImportSpec_all unit])
      (var "depNss")

-- | Convert a Hydra module to a Lisp program.
moduleToLisp :: TypedTermDefinition (L.Dialect -> S.Set String -> Module -> [Definition] -> InferenceContext -> Graph -> Either Error L.Program)
moduleToLisp = def "moduleToLisp" $
  doc "Convert a Hydra module to a Lisp program" $
  "dialect" ~> "overlaySubs" ~> "mod" ~> "defs0" ~> "cx" ~> "g" ~>
    -- Reorder definitions: types first, then topologically sorted terms
    "defs" <~ (Environment.reorderDefs @@ var "defs0") $
    "partitioned" <~ (Environment.partitionDefinitions @@ var "defs") $
    "allTypeDefs" <~ Pairs.first (var "partitioned") $
    "termDefs" <~ Pairs.second (var "partitioned") $
    -- Filter out type aliases (non-nominal types)
    "typeDefs" <~ Lists.filter (lambda "td" $
      Predicates.isNominalType @@ (Core.typeSchemeBody $ Packaging.typeDefinitionBody (var "td")))
      (var "allTypeDefs") $
    "typeItems" <<~ (Eithers.mapList (encodeTypeDefinition @@ var "cx" @@ var "g") (var "typeDefs")) $
    "termItems" <<~ (Eithers.mapList (encodeTermDefinition @@ var "dialect" @@ var "overlaySubs" @@ var "cx" @@ var "g") (var "termDefs")) $
    "allItems" <~ Lists.concat2 (var "typeItems") (var "termItems") $
    "nsName" <~ Packaging.unModuleName (Packaging.moduleName (var "mod")) $
    "focusNs" <~ Packaging.moduleName (var "mod") $
    -- Generate imports from cross-module dependencies
    "imports" <~ (moduleImports @@ var "dialect" @@ var "overlaySubs" @@ var "focusNs" @@ var "defs") $
    -- Generate exports from all forms
    "exports" <~ (moduleExports @@ var "allItems") $
      right (record L._Program [
        L._Program_dialect>>: var "dialect",
        L._Program_module>>: just (record L._ModuleDeclaration [
          L._ModuleDeclaration_name>>: wrap L._NamespaceName (var "nsName"),
          L._ModuleDeclaration_doc>>: nothing]),
        L._Program_imports>>: var "imports",
        L._Program_exports>>: var "exports",
        L._Program_forms>>: var "allItems"])

-- | Convert a fully-qualified Hydra Name to a snake_case identifier string.
-- E.g. Name "hydra.core.reduction.alphaConvert" -> "hydra_reduction_alpha_convert"
-- E.g. Name "hydra.core.model.AnnotatedTerm" -> "hydra_core_annotated_term"
-- Splits on dots, converts each part to snake_case, joins with underscore.
-- Reserved words get a trailing underscore.
qualifiedSnakeName :: TypedTermDefinition (Name -> String)
qualifiedSnakeName = def "qualifiedSnakeName" $
  doc "Convert a fully-qualified Hydra Name to a snake_case identifier string" $
  lambda "name" $
    "raw" <~ Core.unName (var "name") $
    "parts" <~ Strings.splitOn (string ".") (var "raw") $
    "snakeParts" <~ Lists.map (lambda "p" $ Formatting.convertCaseCamelOrUnderscoreToLowerSnake @@ var "p") (var "parts") $
    "joined" <~ Strings.join (string "_") (var "snakeParts") $
    Formatting.sanitizeWithUnderscores @@ LispLanguageSource.lispReservedWords @@ var "joined"

-- | Convert a fully-qualified Hydra Name to a PascalCase type identifier string.
-- E.g. Name "hydra.core.model.AnnotatedTerm" -> "AnnotatedTerm"
-- Type names keep PascalCase for the local part, since they are used with define-record-type.
qualifiedTypeName :: TypedTermDefinition (Name -> String)
qualifiedTypeName = def "qualifiedTypeName" $
  doc "Convert a fully-qualified Hydra Name to a PascalCase type identifier string" $
  lambda "name" $
    Formatting.capitalize @@ (Names.localNameOf @@ var "name")

-- | Wrap an expression in a zero-argument lambda for lazy evaluation.
-- Produces (fn [] expr) in Clojure, (lambda () expr) in Scheme, etc.
wrapInThunk :: TypedTermDefinition (L.Expression -> L.Expression)
wrapInThunk = def "wrapInThunk" $
  doc "Wrap an expression in a zero-argument lambda for lazy evaluation" $
  "expr" ~>
    inject L._Expression L._Expression_lambda $
      record L._Lambda [
        L._Lambda_name>>: nothing,
        L._Lambda_params>>: list ([] :: [TypedTerm L.Symbol]),
        L._Lambda_restParam>>: nothing,
        L._Lambda_body>>: list [var "expr"]]
