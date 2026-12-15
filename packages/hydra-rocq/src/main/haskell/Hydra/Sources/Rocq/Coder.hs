{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Rocq code generator: converts Hydra type and term modules to Rocq source code (.v files).
-- This is a DSL port of the previously hand-written Hydra.Rocq.Coder.

module Hydra.Sources.Rocq.Coder where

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
import qualified Hydra.Core.Dsl.Lib.Sets                   as Sets
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core                       as Core
import qualified Hydra.Sources.Kernel.Terms.Formatting     as Formatting
import qualified Hydra.Sources.Rocq.Syntax                  as RocqSyntax
import qualified Hydra.Sources.Rocq.Environment             as RocqEnvironmentSource
import qualified Hydra.Sources.Rocq.Language                as RocqLanguage
import qualified Hydra.Sources.Rocq.Utils                   as RocqUtils
import           Prelude hiding ((++))
import qualified Data.Int                                  as I
import qualified Data.Map                                  as M
import qualified Data.Set                                  as S
import qualified Data.Maybe                                as Y

-- Additional imports for Rocq AST
import Hydra.Core.Ast
import qualified Hydra.Rocq.Syntax as C
import qualified Hydra.Rocq.Environment as CE


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.rocq.coder"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> [
              Formatting.ns, ModuleName "hydra.core.lib.eithers", ModuleName "hydra.core.lib.equality",
              ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.logic",
              ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.ordering",
              ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.lib.strings",
              ModuleName "hydra.core.model",
              RocqEnvironmentSource.ns, RocqLanguage.ns, RocqSyntax.ns, RocqUtils.ns],
            moduleMetadata = descriptionMetadata (Just "Rocq code generator: converts Hydra modules to Rocq source")}
  where
    definitions = [
      toDefinition rocqArrow,
      toDefinition rocqIdent,
      toDefinition rocqName,
      toDefinition rocqQualid,
      toDefinition rocqTermApp,
      toDefinition rocqTermCast,
      toDefinition rocqTermQualid,
      toDefinition rocqTypeTerm,
      toDefinition encodeAxiomDefinitionPair,
      toDefinition encodeFloatLiteral,
      toDefinition encodeLambdaTerm,
      toDefinition encodeLiteral,
      toDefinition encodeLiteralType,
      toDefinition encodeProjectionElim,
      toDefinition encodeTerm,
      toDefinition encodeTermDefinition,
      toDefinition encodeTermDefinitionPair,
      toDefinition encodeType,
      toDefinition encodeTypeDefinition,
      toDefinition encodeTypeDefinitionPair,
      toDefinition encodeUnionConstructor,
      toDefinition encodeUnionElim,
      toDefinition encodeWrapElim,
      toDefinition escapeRocqString,
      toDefinition extractLambdaBinders,
      toDefinition isUnitDomain,
      toDefinition isUnitLambda,
      toDefinition localTypeName,
      toDefinition moduleToRocq,
      toDefinition renameLibKeyword,
      toDefinition requireImportSentence,
      toDefinition resolveQualifiedName,
      toDefinition sanitizeStripped,
      toDefinition sanitizeVar,
      toDefinition standardImports,
      toDefinition stripLambdas,
      toDefinition termReferencesVar,
      toDefinition unionConstructorName,
      toDefinition unitLambdaBody]

-- | Build a Rocq arrow type "dom -> cod", represented as forall (_ : dom), cod.
rocqArrow :: TypedTermDefinition (C.Term -> C.Term -> C.Term)
rocqArrow = define "rocqArrow" $
  doc "Build the Rocq dependent-function term `forall (_ : dom), cod` used as the arrow type" $
  lambdas ["dom", "cod"] $
    inject C._Term C._Term_forallOrFun $
      inject C._ForallOrFun C._ForallOrFun_forall $
        record C._Forall [
          C._Forall_binders>>: inject C._OpenBinders C._OpenBinders_binders (list [
            inject C._Binder C._Binder_type $
              record C._TypeBinders [
                C._TypeBinders_names>>: list [wrap C._Name (nothing :: TypedTerm (Maybe C.Ident))],
                C._TypeBinders_type>>: rocqTypeTerm @@ var "dom"]]),
          C._Forall_type>>: rocqTypeTerm @@ var "cod"]

-- | Build a Rocq Ident from a string.
rocqIdent :: TypedTermDefinition (String -> C.Ident)
rocqIdent = define "rocqIdent" $
  doc "Build a Rocq Ident from a string" $
  lambda "s" $ wrap C._Ident $ wrap C._String $ var "s"

-- | Build a Rocq Name (optional Ident) from a string.
rocqName :: TypedTermDefinition (String -> C.Name)
rocqName = define "rocqName" $
  doc "Build a Rocq Name (optional Ident) from a string" $
  lambda "s" $ wrap C._Name $ just (rocqIdent @@ var "s")

-- | Build a simple Rocq Qualid from a string (no field-path components).
rocqQualid :: TypedTermDefinition (String -> C.Qualid)
rocqQualid = define "rocqQualid" $
  doc "Build a simple Rocq Qualid from a string (no field-path components)" $
  lambda "s" $ record C._Qualid [
    C._Qualid_id>>: rocqIdent @@ var "s",
    C._Qualid_fieldIds>>: list ([] :: [TypedTerm C.FieldIdent])]

-- | Build a Rocq function application term "f args..." (or just "f" when there are no args).
rocqTermApp :: TypedTermDefinition (C.Term -> [C.Term] -> C.Term)
rocqTermApp = define "rocqTermApp" $
  doc "Apply a Rocq term to a list of argument terms, parenthesising each" $
  lambdas ["f", "args"] $
    Logic.ifElse (Lists.isEmpty (var "args"))
      (var "f")
      (inject C._Term C._Term_term100 $
        inject C._Term100 C._Term100_term10 $
          inject C._Term10 C._Term10_application $
            inject C._Application C._Application_normal $
              record C._NormalApplication [
                C._NormalApplication_lhs>>:
                  inject C._Term1 C._Term1_term0 $
                    inject C._Term0 C._Term0_parens (var "f"),
                C._NormalApplication_rhs>>:
                  Lists.map
                    (lambda "a" $ inject C._Arg C._Arg_term $
                      inject C._Term1 C._Term1_term0 $
                        inject C._Term0 C._Term0_parens (var "a"))
                    (var "args")])

-- | Wrap a term in a Rocq type annotation: `(t : T)`. Used to force type
-- inference for empty containers like `None`, `nil`, and empty maps/sets,
-- whose element type cannot otherwise be inferred from context.
rocqTermCast :: TypedTermDefinition (C.Term -> C.Type -> C.Term)
rocqTermCast = define "rocqTermCast" $
  doc "Build a Rocq Term expressing `(t : T)` with the normal cast operator" $
  lambdas ["t", "ty"] $
    inject C._Term C._Term_term100 $
      inject C._Term100 C._Term100_cast $
        record C._TypeCast [
          C._TypeCast_term>>:
            inject C._Term10 C._Term10_oneTerm $
              inject C._OneTerm C._OneTerm_term1 $
                inject C._Term1 C._Term1_term0 $
                  inject C._Term0 C._Term0_parens (var "t"),
          C._TypeCast_type>>: var "ty",
          C._TypeCast_operator>>:
            inject C._TypeCastOperator C._TypeCastOperator_normal unit]

-- | Build a Rocq atomic term from a qualified name (unapplied).
rocqTermQualid :: TypedTermDefinition (String -> C.Term)
rocqTermQualid = define "rocqTermQualid" $
  doc "Build a Rocq Term that references a (possibly qualified) identifier" $
  lambda "s" $
    inject C._Term C._Term_term100 $
      inject C._Term100 C._Term100_term10 $
        inject C._Term10 C._Term10_oneTerm $
          inject C._OneTerm C._OneTerm_explicit $
            record C._QualidAnnotated [
              C._QualidAnnotated_qualid>>: rocqQualid @@ var "s",
              C._QualidAnnotated_univAnnot>>: (nothing :: TypedTerm (Maybe C.UnivAnnot))]

-- | Wrap a Term as a Type.
rocqTypeTerm :: TypedTermDefinition (C.Term -> C.Type)
rocqTypeTerm = define "rocqTypeTerm" $
  doc "Wrap a Term as a Type" $
  lambda "t" $ wrap C._Type $ var "t"

-- | Encode a (name, Type) pair as a Rocq Sentence containing an Axiom declaration.
-- Used for modules whose definitions cannot practically compile under rocq (e.g.
-- hydra.core.hoisting, hydra.core.inference) — their term definitions are replaced by
-- axioms of the same type, which the rest of the Rocq build can still consume.
encodeAxiomDefinitionPair :: TypedTermDefinition (CE.RocqEnvironment -> (String, Type) -> C.Sentence)
encodeAxiomDefinitionPair = define "encodeAxiomDefinitionPair" $
  doc "Produce `Axiom name : type.` from a (name, Hydra type) pair" $
  lambdas ["env", "nt"] $
    record C._Sentence [
      C._Sentence_comment>>: (nothing :: TypedTerm (Maybe C.Comment)),
      C._Sentence_content>>:
        inject C._SentenceContent C._SentenceContent_axiom $
          record C._AxiomDeclaration [
            C._AxiomDeclaration_name>>: rocqIdent @@ Pairs.first (var "nt"),
            C._AxiomDeclaration_type>>: rocqTypeTerm @@ (encodeType @@ var "env" @@ Pairs.second (var "nt"))]]

-- | Translate a float string (produced by `printFloat64`) to a Rocq Term.
-- Ordinary values become parenthesised `Q`-scope literals. IEEE 754 special
-- values (`Infinity`, `-Infinity`, `NaN`) have no representation in Rocq's
-- exact rationals, so they are emitted as references to the corresponding
-- `hydra_posInf`/`hydra_negInf`/`hydra_nan` axioms from `hydra.lib.base`.
encodeFloatLiteral :: TypedTermDefinition (String -> C.Term)
encodeFloatLiteral = define "encodeFloatLiteral" $
  doc "Map a Haskell-`show`n Double/Scientific to a Rocq term, routing NaN/Inf to base-lib axioms" $
  lambda "s" $
    Logic.ifElse (Equality.equal (var "s") (string "Infinity"))
      (rocqTermQualid @@ string "hydra_posInf") $
    Logic.ifElse (Equality.equal (var "s") (string "-Infinity"))
      (rocqTermQualid @@ string "hydra_negInf") $
    Logic.ifElse (Equality.equal (var "s") (string "NaN"))
      (rocqTermQualid @@ string "hydra_nan")
      (rocqTermQualid @@ Strings.concat (list [string "(", var "s", string ")"]))

-- | Encode a single Hydra Lambda term into a Rocq `fun` term.
encodeLambdaTerm :: TypedTermDefinition (CE.RocqEnvironment -> Lambda -> C.Term)
encodeLambdaTerm = define "encodeLambdaTerm" $
  doc "Encode a Lambda into a Rocq `fun` expression, sanitising the parameter name" $
  lambdas ["env", "lam"] $ lets [
    "paramName">: sanitizeVar @@ (unwrap _Name @@ (Core.lambdaParameter $ var "lam")),
    "binder">: Optionals.match (Core.lambdaDomain $ var "lam") (inject C._Binder C._Binder_name (rocqName @@ var "paramName")) (lambda "domTy" $ inject C._Binder C._Binder_type $
        record C._TypeBinders [
          C._TypeBinders_names>>: list [rocqName @@ var "paramName"],
          C._TypeBinders_type>>: rocqTypeTerm @@ (encodeType @@ var "env" @@ var "domTy")])] $
    inject C._Term C._Term_forallOrFun $
      inject C._ForallOrFun C._ForallOrFun_fun $
        record C._Fun [
          C._Fun_binders>>: inject C._OpenBinders C._OpenBinders_binders (list [var "binder"]),
          C._Fun_body>>: encodeTerm @@ var "env" @@ (Core.lambdaBody $ var "lam")]

-- | Encode a Hydra literal into a Rocq Term.
encodeLiteral :: TypedTermDefinition (Literal -> C.Term)
encodeLiteral = define "encodeLiteral" $
  doc "Translate a Hydra literal into its Rocq stdlib form, with disambiguating parentheses" $
  lambda "lit" $ match _Literal (var "lit") Nothing [
    _Literal_boolean>>: "b" ~>
      Logic.ifElse (var "b") (rocqTermQualid @@ string "true") (rocqTermQualid @@ string "false"),
    _Literal_decimal>>: "d" ~> rocqTermQualid @@ Strings.concat (list [
      string "(", Literals.printDecimal (var "d"), string ")"]),
    _Literal_float>>: "fv" ~> match _FloatValue (var "fv") Nothing [
      _FloatValue_float32>>: "v" ~> encodeFloatLiteral @@ Literals.printFloat64 (Literals.float32ToFloat64 $ var "v"),
      _FloatValue_float64>>: "v" ~> encodeFloatLiteral @@ Literals.printFloat64 (var "v")],
    _Literal_integer>>: "iv" ~> match _IntegerValue (var "iv") Nothing [
      _IntegerValue_bigint>>: "v" ~> rocqTermQualid @@ Strings.concat (list [
        string "(", Literals.printBigint (var "v"), string ")%Z"]),
      _IntegerValue_int8>>: "v" ~> rocqTermQualid @@ Strings.concat (list [
        string "(", Literals.printInt8 (var "v"), string ")%Z"]),
      _IntegerValue_int16>>: "v" ~> rocqTermQualid @@ Strings.concat (list [
        string "(", Literals.printInt16 (var "v"), string ")%Z"]),
      _IntegerValue_int32>>: "v" ~> rocqTermQualid @@ Strings.concat (list [
        string "(", Literals.printInt32 (var "v"), string ")%Z"]),
      _IntegerValue_int64>>: "v" ~> rocqTermQualid @@ Strings.concat (list [
        string "(", Literals.printInt64 (var "v"), string ")%Z"]),
      _IntegerValue_uint8>>: "v" ~> rocqTermQualid @@ Strings.concat (list [
        string "(", Literals.printUint8 (var "v"), string ")"]),
      _IntegerValue_uint16>>: "v" ~> rocqTermQualid @@ Strings.concat (list [
        string "(", Literals.printUint16 (var "v"), string ")"]),
      _IntegerValue_uint32>>: "v" ~> rocqTermQualid @@ Strings.concat (list [
        string "(", Literals.printUint32 (var "v"), string ")"]),
      _IntegerValue_uint64>>: "v" ~> rocqTermQualid @@ Strings.concat (list [
        string "(", Literals.printUint64 (var "v"), string ")"])],
    _Literal_string>>: "s" ~> rocqTermQualid @@ Strings.concat (list [
      string "\"", escapeRocqString @@ var "s", string "\"%string"]),
    _Literal_binary>>: constant (rocqTermQualid @@ string "\"\"")]

-- | Encode a Hydra LiteralType to a Rocq Term (qualid reference).
encodeLiteralType :: TypedTermDefinition (LiteralType -> C.Term)
encodeLiteralType = define "encodeLiteralType" $
  doc "Map a Hydra LiteralType to its Rocq stdlib counterpart" $
  lambda "lt" $ match _LiteralType (var "lt") Nothing [
    _LiteralType_boolean>>: constant (rocqTermQualid @@ string "bool"),
    _LiteralType_decimal>>: constant (rocqTermQualid @@ string "Q"),
    _LiteralType_float>>: constant (rocqTermQualid @@ string "Q"),
    _LiteralType_integer>>: "it" ~> match _IntegerType (var "it") Nothing [
      _IntegerType_bigint>>: constant (rocqTermQualid @@ string "Z"),
      _IntegerType_int8>>: constant (rocqTermQualid @@ string "Z"),
      _IntegerType_int16>>: constant (rocqTermQualid @@ string "Z"),
      _IntegerType_int32>>: constant (rocqTermQualid @@ string "Z"),
      _IntegerType_int64>>: constant (rocqTermQualid @@ string "Z"),
      _IntegerType_uint8>>: constant (rocqTermQualid @@ string "nat"),
      _IntegerType_uint16>>: constant (rocqTermQualid @@ string "nat"),
      _IntegerType_uint32>>: constant (rocqTermQualid @@ string "nat"),
      _IntegerType_uint64>>: constant (rocqTermQualid @@ string "nat")],
    _LiteralType_string>>: constant (rocqTermQualid @@ string "string"),
    _LiteralType_binary>>: constant (rocqTermQualid @@ string "string")]

-- | Encode a Hydra record projection as a Rocq `fun r_ => r_.(field)` term.
-- If the projection refers to a field that was sanitised to `unit` during
-- type generation (because of a positivity failure), emit an unreachable
-- stub instead. That replaces the former `replaceSanitizedAccessors` text
-- post-processor in `packages/hydra-rocq/.../Hydra/Rocq/Generate.hs`.
encodeProjectionElim :: TypedTermDefinition (CE.RocqEnvironment -> Projection -> C.Term)
encodeProjectionElim = define "encodeProjectionElim" $
  doc "Translate a Hydra record projection into a Rocq lambda that pulls out the field" $
  lambdas ["env", "p"] $ lets [
    "fname">: Core.projectionFieldName $ var "p",
    "rawFname">: unwrap _Name @@ var "fname",
    "sanitizedSet">: project CE._RocqEnvironment CE._RocqEnvironment_sanitizedAccessors @@ var "env"] $
    Logic.ifElse (Sets.member (var "rawFname" :: TypedTerm String) (var "sanitizedSet"))
      -- Sanitised accessor: the field is typed as `unit` in the generated
      -- record (positivity workaround). Any call site that projects it would
      -- get `tt`, which is never the real value. Emit `hydra_unreachable`
      -- so the caller traps rather than silently proceeding.
      (inject C._Term C._Term_forallOrFun $
        inject C._ForallOrFun C._ForallOrFun_fun $
          record C._Fun [
            C._Fun_binders>>: inject C._OpenBinders C._OpenBinders_binders (list [
              inject C._Binder C._Binder_name (rocqName @@ string "_")]),
            C._Fun_body>>: rocqTermQualid @@ string "hydra_unreachable"])
      (inject C._Term C._Term_forallOrFun $
        inject C._ForallOrFun C._ForallOrFun_fun $
          record C._Fun [
            C._Fun_binders>>: inject C._OpenBinders C._OpenBinders_binders (list [
              inject C._Binder C._Binder_name (rocqName @@ string "r_")]),
            C._Fun_body>>: rocqTermApp
              @@ (rocqTermQualid @@ var "rawFname")
              @@ list [rocqTermQualid @@ string "r_"]])

-- | Encode a Hydra Term into a Rocq Term.
encodeTerm :: TypedTermDefinition (CE.RocqEnvironment -> Term -> C.Term)
encodeTerm = define "encodeTerm" $
  doc "Translate a Hydra Term into its Rocq Term counterpart. The environment provides the constructor-count map used by encodeUnionElim (to decide whether a match is exhaustive) and the ambiguous-name set used by resolveQualifiedName (to decide whether cross-module references need to stay fully qualified)." $
  lambdas ["env", "tm"] $ match _Term (var "tm") Nothing [
    _Term_annotated>>: "at" ~> encodeTerm @@ var "env" @@ (Core.annotatedTermBody $ var "at"),
    _Term_application>>: "app" ~>
      rocqTermApp
        @@ (encodeTerm @@ var "env" @@ (Core.applicationFunction $ var "app"))
        @@ list [encodeTerm @@ var "env" @@ (Core.applicationArgument $ var "app")],
    _Term_cases>>: "cs" ~> encodeUnionElim @@ var "env" @@ var "cs",
    _Term_either>>: "e" ~> Eithers.either
      (lambda "l" $ rocqTermApp @@ (rocqTermQualid @@ string "inl") @@ list [encodeTerm @@ var "env" @@ var "l"])
      (lambda "r" $ rocqTermApp @@ (rocqTermQualid @@ string "inr") @@ list [encodeTerm @@ var "env" @@ var "r"])
      (var "e"),
    _Term_inject>>: "inj" ~> lets [
      "uname">: Core.injectionTypeName $ var "inj",
      "ufield">: Core.injectionField $ var "inj",
      "fname">: Core.fieldName $ var "ufield",
      "fterm">: Core.fieldTerm $ var "ufield",
      "constrName">: unionConstructorName
        @@ (unwrap _Name @@ var "uname")
        @@ (unwrap _Name @@ var "fname")] $
      rocqTermApp
        @@ (rocqTermQualid @@ (resolveQualifiedName @@ var "env" @@ var "constrName"))
        @@ list [encodeTerm @@ var "env" @@ var "fterm"],
    _Term_lambda>>: "lam" ~> encodeLambdaTerm @@ var "env" @@ var "lam",
    _Term_let>>: "lt" ~> lets [
      "bindings">: Core.letBindings $ var "lt",
      "body">: Core.letBody $ var "lt"] $
      Lists.foldr
        (lambdas ["binding", "acc"] $ lets [
          "bname">: Core.bindingName $ var "binding",
          "bterm">: Core.bindingTerm $ var "binding",
          "safeName">: sanitizeVar @@ (unwrap _Name @@ var "bname"),
          "recursive">: termReferencesVar @@ var "bname" @@ var "bterm",
          "recBody">: rocqTermApp @@ (rocqTermQualid @@ string "hydra_fix") @@ list [
            inject C._Term C._Term_forallOrFun $
              inject C._ForallOrFun C._ForallOrFun_fun $
                record C._Fun [
                  C._Fun_binders>>: inject C._OpenBinders C._OpenBinders_binders (list [
                    inject C._Binder C._Binder_name (rocqName @@ var "safeName")]),
                  C._Fun_body>>: encodeTerm @@ var "env" @@ var "bterm"]],
          "boundTerm">: Logic.ifElse (var "recursive") (var "recBody") (encodeTerm @@ var "env" @@ var "bterm")] $
          inject C._Term C._Term_let $
            record C._Let [
              C._Let_bindings>>:
                inject C._LetBindings C._LetBindings_named $
                  record C._LetNamed [
                    C._LetNamed_binder>>: record C._LetBinder [
                      C._LetBinder_name>>: rocqName @@ var "safeName",
                      C._LetBinder_type>>: (nothing :: TypedTerm (Maybe C.Type)),
                      C._LetBinder_term>>: var "boundTerm"],
                    C._LetNamed_binders>>: list ([] :: [TypedTerm C.LetBinder])],
              C._Let_in>>: var "acc"])
        (encodeTerm @@ var "env" @@ var "body")
        (var "bindings"),
    _Term_list>>: "xs" ~>
      Lists.foldr
        (lambdas ["el", "acc"] $ rocqTermApp @@ (rocqTermQualid @@ string "cons") @@ list [
          encodeTerm @@ var "env" @@ var "el", var "acc"])
        (rocqTermQualid @@ string "nil")
        (var "xs"),
    _Term_literal>>: "l" ~> encodeLiteral @@ var "l",
    -- Maps are encoded as Rocq association lists `list (k * v)`, matching
    -- the representation used by `hydra.core.lib.maps.*`. An empty map becomes
    -- bare `nil`; a non-empty map becomes `cons (pair k1 v1) (cons (pair k2 v2) ... nil)`.
    -- Rocq can infer the element type from surrounding context in almost all
    -- cases; bare-`nil` cases that need an explicit cast go through
    -- `_Term_typeApplication`.
    _Term_map>>: "mt" ~>
      Lists.foldr
        (lambdas ["kv", "acc"] $ rocqTermApp @@ (rocqTermQualid @@ string "cons") @@ list [
          rocqTermApp @@ (rocqTermQualid @@ string "pair") @@ list [
            encodeTerm @@ var "env" @@ Pairs.first (var "kv"),
            encodeTerm @@ var "env" @@ Pairs.second (var "kv")],
          var "acc"])
        (rocqTermQualid @@ string "nil")
        (Maps.toList (var "mt" :: TypedTerm (M.Map Term Term))),
    _Term_optional>>: "mt" ~> Optionals.match (var "mt") (rocqTermQualid @@ string "None") (lambda "v" $ rocqTermApp @@ (rocqTermQualid @@ string "Some") @@ list [encodeTerm @@ var "env" @@ var "v"]),
    _Term_pair>>: "p" ~>
      rocqTermApp @@ (rocqTermQualid @@ string "pair") @@ list [
        encodeTerm @@ var "env" @@ Pairs.first (var "p"),
        encodeTerm @@ var "env" @@ Pairs.second (var "p")],
    _Term_project>>: "pr" ~> encodeProjectionElim @@ var "env" @@ var "pr",
    _Term_record>>: "r" ~> lets [
      "rname">: Core.recordTypeName $ var "r",
      "rfields">: Core.recordFields $ var "r"] $
      Logic.ifElse (Lists.isEmpty $ var "rfields")
        (rocqTermQualid @@ string "tt")
        (rocqTermApp
          @@ (rocqTermQualid @@ (resolveQualifiedName @@ var "env"
                @@ (Strings.concat2 (string "Build_") (unwrap _Name @@ var "rname"))))
          @@ Lists.map
            (lambda "f" $ encodeTerm @@ var "env" @@ (Core.fieldTerm $ var "f"))
            (var "rfields")),
    -- Sets are encoded as deduplicated Rocq `list x`, matching the
    -- representation used by `hydra.core.lib.sets.*`. An empty set becomes
    -- bare `nil`; a non-empty set becomes `cons v1 (cons v2 ... nil)`.
    _Term_set>>: "st" ~>
      Lists.foldr
        (lambdas ["el", "acc"] $ rocqTermApp @@ (rocqTermQualid @@ string "cons") @@ list [
          encodeTerm @@ var "env" @@ var "el", var "acc"])
        (rocqTermQualid @@ string "nil")
        (Sets.toList (var "st" :: TypedTerm (S.Set Term))),
    _Term_typeApplication>>: "ta" ~> lets [
      "body">: Core.typeApplicationTermBody $ var "ta",
      "tyArg">: Core.typeApplicationTermType $ var "ta",
      "encoded">: encodeTerm @@ var "env" @@ var "body",
      -- A ground (free-variable-free) type argument can safely be emitted as
      -- a Rocq type annotation `(t : T)`. A type that mentions a Hydra type
      -- variable cannot, because such variables come from outer `TypeLambda`
      -- binders that Hydra erases in Rocq — the variable would be free.
      "isGround">: Sets.isEmpty (RocqUtils.collectFreeTypeVarsInType @@ var "tyArg")] $
      -- An empty container (None, [], empty map, empty set) cannot have its
      -- element type inferred by Rocq from the surrounding context. Emit an
      -- explicit `(None : option T)` / `(nil : list T)` cast using the type
      -- argument from the enclosing TypeApplication, but only when the type
      -- is ground. Non-empty bodies are left untouched.
      Logic.ifElse (Logic.not $ var "isGround") (var "encoded") $
      -- `_Term_optional Nothing` and `_Term_either (inl|inr)` need type
      -- annotations: Rocq cannot infer the "other" type parameter of `option`
      -- / `sum` from context when these appear as record fields or function
      -- arguments. Empty lists/maps/sets are NOT annotated here because the
      -- TypeApplication's `type` field does not always match the Rocq-side
      -- expected type (e.g. Hydra's `Map Name Term` vs Rocq's
      -- `list (Name * Term)`), so a blind cast would produce the wrong type.
      match _Term (var "body")
        (Just (var "encoded")) [
        _Term_optional>>: "mt" ~> Optionals.match (var "mt") (rocqTermCast @@ (rocqTermQualid @@ string "None")
            @@ (rocqTypeTerm @@ (rocqTermApp @@ (rocqTermQualid @@ string "option")
              @@ list [encodeType @@ var "env" @@ var "tyArg"]))) (constant $ var "encoded"),
        -- Empty list: annotate with `list <tyArg>` when the element type is
        -- compound (either, pair, map). This handles `lefts nil` / `rights nil`
        -- (tyArg = sum) and similar. Simple tyArgs like `Name` are skipped
        -- because Hydra sometimes passes a wrong single-type element (e.g.
        -- `Name` for an annotation field whose Rocq type is `list (Name * Term)`).
        _Term_list>>: "xs" ~> Logic.ifElse
          (Logic.and (Lists.isEmpty $ var "xs")
            (match _Type (var "tyArg") (Just (boolean False)) [
              _Type_either>>: constant (boolean True),
              _Type_pair>>: constant (boolean True),
              _Type_map>>: constant (boolean True)]))
          (rocqTermCast @@ (rocqTermQualid @@ string "nil")
            @@ (rocqTypeTerm @@ (rocqTermApp @@ (rocqTermQualid @@ string "list")
              @@ list [encodeType @@ var "env" @@ var "tyArg"])))
          (var "encoded"),
        -- For `_Term_either`, Hydra wraps in TWO nested TypeApplications
        -- (one per type parameter): `TypeApp (TypeApp (Either x) L) R`.
        -- We receive the outer one here. If `tyArg` is already a full
        -- `_Type_either`, use it directly. Otherwise, fall through.
        _Term_either>>: "e" ~>
          match _Type (var "tyArg")
            (Just (var "encoded")) [
            _Type_either>>: "et" ~> lets [
              "sumTy">: rocqTypeTerm @@ (rocqTermApp @@ (rocqTermQualid @@ string "sum") @@ list [
                encodeType @@ var "env" @@ (Core.eitherTypeLeft $ var "et"),
                encodeType @@ var "env" @@ (Core.eitherTypeRight $ var "et")])] $
              rocqTermCast @@ var "encoded" @@ var "sumTy"],
        -- Nested TypeApplication: body is another TypeApplication.
        -- Peel one layer and recurse. This handles `TypeApp (TypeApp (Either x) L) R`
        -- where the inner body is `_Term_either`.
        _Term_typeApplication>>: "innerTa" ~> lets [
          "innerBody">: Core.typeApplicationTermBody $ var "innerTa",
          "innerTyArg">: Core.typeApplicationTermType $ var "innerTa",
          "innerEncoded">: encodeTerm @@ var "env" @@ var "innerBody"] $
          match _Term (var "innerBody")
            (Just (var "encoded")) [
            _Term_either>>: "innerE" ~> lets [
              "sumTy">: rocqTypeTerm @@ (rocqTermApp @@ (rocqTermQualid @@ string "sum") @@ list [
                encodeType @@ var "env" @@ var "innerTyArg",
                encodeType @@ var "env" @@ var "tyArg"])] $
              rocqTermCast @@ var "innerEncoded" @@ var "sumTy"]],
    _Term_typeLambda>>: "tl" ~> encodeTerm @@ var "env" @@ (Core.typeLambdaBody $ var "tl"),
    _Term_unit>>: constant (rocqTermQualid @@ string "tt"),
    _Term_unwrap>>: "n" ~> encodeWrapElim @@ var "n",
    _Term_variable>>: "n" ~>
      rocqTermQualid @@ (resolveQualifiedName @@ var "env" @@ (unwrap _Name @@ var "n")),
    _Term_wrap>>: "wt" ~> encodeTerm @@ var "env" @@ (Core.wrappedTermBody $ var "wt")]

-- | Wrap an encoded term body as a Rocq Definition sentence content.
encodeTermDefinition :: TypedTermDefinition (CE.RocqEnvironment -> String -> Term -> C.SentenceContent)
encodeTermDefinition = define "encodeTermDefinition" $
  doc "Build a Rocq `Definition name := body.` sentence from a Hydra term" $
  lambdas ["env", "name", "body"] $
    inject C._SentenceContent C._SentenceContent_definition $
      record C._Definition [
        C._Definition_locality>>: (nothing :: TypedTerm (Maybe C.Locality)),
        C._Definition_name>>: rocqIdent @@ var "name",
        C._Definition_binders>>: list ([] :: [TypedTerm C.Binder]),
        C._Definition_type>>: (nothing :: TypedTerm (Maybe C.Type)),
        C._Definition_body>>: encodeTerm @@ var "env" @@ var "body"]

-- | Encode a (name, Term) pair as a Rocq Sentence.
encodeTermDefinitionPair :: TypedTermDefinition (CE.RocqEnvironment -> (String, Term) -> C.Sentence)
encodeTermDefinitionPair = define "encodeTermDefinitionPair" $
  doc "Wrap encodeTermDefinition in a Rocq Sentence with no leading comment" $
  lambdas ["env", "ed"] $
    record C._Sentence [
      C._Sentence_comment>>: (nothing :: TypedTerm (Maybe C.Comment)),
      C._Sentence_content>>: encodeTermDefinition @@ var "env" @@ Pairs.first (var "ed") @@ Pairs.second (var "ed")]

-- | Encode a Hydra Type to a Rocq Term.
encodeType :: TypedTermDefinition (CE.RocqEnvironment -> Type -> C.Term)
encodeType = define "encodeType" $
  doc "Translate a Hydra Type into a Rocq Term representing that type. The environment is consulted to resolve qualified type variable references" $
  lambdas ["env", "ty"] $ match _Type (var "ty") Nothing [
    _Type_annotated>>: "at" ~> encodeType @@ var "env" @@ (Core.annotatedTypeBody $ var "at"),
    _Type_application>>: "app" ~>
      rocqTermApp
        @@ (encodeType @@ var "env" @@ (Core.applicationTypeFunction $ var "app"))
        @@ list [encodeType @@ var "env" @@ (Core.applicationTypeArgument $ var "app")],
    _Type_either>>: "et" ~>
      rocqTermApp @@ (rocqTermQualid @@ string "sum") @@ list [
        encodeType @@ var "env" @@ (Core.eitherTypeLeft $ var "et"),
        encodeType @@ var "env" @@ (Core.eitherTypeRight $ var "et")],
    _Type_forall>>: "ft" ~>
      inject C._Term C._Term_forallOrFun $
        inject C._ForallOrFun C._ForallOrFun_forall $
          record C._Forall [
            C._Forall_binders>>: inject C._OpenBinders C._OpenBinders_binders (list [
              inject C._Binder C._Binder_type $
                record C._TypeBinders [
                  C._TypeBinders_names>>:
                    list [rocqName @@ (unwrap _Name @@ (Core.forallTypeParameter $ var "ft"))],
                  C._TypeBinders_type>>: rocqTypeTerm @@ (rocqTermQualid @@ string "Type")]]),
            C._Forall_type>>: rocqTypeTerm @@ (encodeType @@ var "env" @@ (Core.forallTypeBody $ var "ft"))],
    _Type_function>>: "ft" ~>
      rocqArrow
        @@ (encodeType @@ var "env" @@ (Core.functionTypeDomain $ var "ft"))
        @@ (encodeType @@ var "env" @@ (Core.functionTypeCodomain $ var "ft")),
    _Type_list>>: "t" ~>
      rocqTermApp @@ (rocqTermQualid @@ string "list") @@ list [encodeType @@ var "env" @@ var "t"],
    _Type_literal>>: "lt" ~> encodeLiteralType @@ var "lt",
    _Type_map>>: "mt" ~>
      rocqTermApp @@ (rocqTermQualid @@ string "list") @@ list [
        rocqTermApp @@ (rocqTermQualid @@ string "prod") @@ list [
          encodeType @@ var "env" @@ (Core.mapTypeKeys $ var "mt"),
          encodeType @@ var "env" @@ (Core.mapTypeValues $ var "mt")]],
    _Type_optional>>: "t" ~>
      rocqTermApp @@ (rocqTermQualid @@ string "option") @@ list [encodeType @@ var "env" @@ var "t"],
    _Type_pair>>: "pt" ~>
      rocqTermApp @@ (rocqTermQualid @@ string "prod") @@ list [
        encodeType @@ var "env" @@ (Core.pairTypeFirst $ var "pt"),
        encodeType @@ var "env" @@ (Core.pairTypeSecond $ var "pt")],
    _Type_record>>: constant (rocqTermQualid @@ string "unit"),
    _Type_set>>: "t" ~>
      rocqTermApp @@ (rocqTermQualid @@ string "list") @@ list [encodeType @@ var "env" @@ var "t"],
    _Type_union>>: constant (rocqTermQualid @@ string "unit"),
    _Type_unit>>: constant (rocqTermQualid @@ string "unit"),
    _Type_variable>>: "n" ~> lets [
      "raw">: unwrap _Name @@ var "n",
      -- Type-variable references are emitted raw when unqualified (Rocq
      -- primitives like `Type`, locally-bound type-param names like `t0`);
      -- only `hydra.<ns>.<x>` / `Build_hydra.<ns>.<x>` references need to
      -- flow through the full qualified-name resolver.
      "headSeg">: Optionals.withDefault (var "raw") (Lists.head (Strings.splitOn (string ".") (var "raw")))] $
      Logic.ifElse (Logic.or
          (Equality.equal (var "headSeg") (string "hydra"))
          (Equality.equal (var "headSeg") (string "Build_hydra")))
        (rocqTermQualid @@ (resolveQualifiedName @@ var "env" @@ var "raw"))
        (rocqTermQualid @@ var "raw"),
    _Type_void>>: constant (rocqTermQualid @@ string "Empty_set"),
    _Type_wrap>>: "wt" ~> encodeType @@ var "env" @@ var "wt"]

-- | Wrap an encoded type body as a Rocq Definition sentence content (typed `: Type`).
encodeTypeDefinition :: TypedTermDefinition (CE.RocqEnvironment -> String -> Type -> C.SentenceContent)
encodeTypeDefinition = define "encodeTypeDefinition" $
  doc "Build a Rocq `Definition name : Type := body.` sentence from a Hydra type" $
  lambdas ["env", "name", "ty"] $
    inject C._SentenceContent C._SentenceContent_definition $
      record C._Definition [
        C._Definition_locality>>: (nothing :: TypedTerm (Maybe C.Locality)),
        C._Definition_name>>: rocqIdent @@ var "name",
        C._Definition_binders>>: list ([] :: [TypedTerm C.Binder]),
        C._Definition_type>>: just (rocqTypeTerm @@ (rocqTermQualid @@ string "Type")),
        C._Definition_body>>: encodeType @@ var "env" @@ var "ty"]

-- | Encode a (name, Type) pair as a Rocq Sentence.
encodeTypeDefinitionPair :: TypedTermDefinition (CE.RocqEnvironment -> (String, Type) -> C.Sentence)
encodeTypeDefinitionPair = define "encodeTypeDefinitionPair" $
  doc "Wrap encodeTypeDefinition in a Rocq Sentence with no leading comment" $
  lambdas ["env", "td"] $
    record C._Sentence [
      C._Sentence_comment>>: (nothing :: TypedTerm (Maybe C.Comment)),
      C._Sentence_content>>: encodeTypeDefinition @@ var "env" @@ Pairs.first (var "td") @@ Pairs.second (var "td")]

-- | Build a Rocq Constructor from a Hydra union FieldType.
encodeUnionConstructor :: TypedTermDefinition (CE.RocqEnvironment -> String -> FieldType -> C.Constructor)
encodeUnionConstructor = define "encodeUnionConstructor" $
  doc "Construct a Rocq Inductive Constructor line `Name_Tag : body -> Name` for a union variant" $
  lambdas ["env", "typeName", "f"] $ lets [
    "ufn">: Core.fieldTypeName $ var "f",
    "uft">: Core.fieldTypeType $ var "f",
    "constrName">: Strings.concat (list [
      var "typeName", string "_",
      Formatting.capitalize @@ (unwrap _Name @@ var "ufn")])] $
    record C._Constructor [
      C._Constructor_name>>: rocqIdent @@ var "constrName",
      C._Constructor_binders>>: list ([] :: [TypedTerm C.Binder]),
      C._Constructor_type>>: just $ rocqTypeTerm @@
        (rocqArrow
          @@ (encodeType @@ var "env" @@ var "uft")
          @@ (rocqTermQualid @@ var "typeName"))]

-- | Translate a union eliminator (Hydra `TermCases`) into a Rocq `fun x_ => match x_ with ... end`.
encodeUnionElim :: TypedTermDefinition (CE.RocqEnvironment -> CaseStatement -> C.Term)
encodeUnionElim = define "encodeUnionElim" $
  doc "Build a Rocq match expression from a Hydra union eliminator. Uses the constructor-count map in the environment to decide whether the match is exhaustive: if so, an explicit default is suppressed; if not and the kernel didn't provide one, inserts `| _ => hydra_unreachable`." $
  lambdas ["env", "cs"] $ lets [
    "csName">: Core.caseStatementTypeName $ var "cs",
    "csCases">: Core.caseStatementCases $ var "cs",
    "csDefault">: Core.caseStatementDefault $ var "cs",
    "csLocalName">: localTypeName @@ (unwrap _Name @@ var "csName"),
    "expectedCount">: Maps.lookup (var "csLocalName" :: TypedTerm String)
      (project CE._RocqEnvironment CE._RocqEnvironment_constructorCounts @@ var "env"),
    "caseCount">: Lists.length $ var "csCases",
    "baseEqs">: Lists.map
      (lambda "c" $ lets [
        "cfn">: Core.caseAlternativeName $ var "c",
        "cft">: Core.caseAlternativeHandler $ var "c",
        "constr">: resolveQualifiedName @@ var "env" @@ (unionConstructorName
          @@ (unwrap _Name @@ var "csName")
          @@ (unwrap _Name @@ var "cfn"))] $
        Logic.ifElse (isUnitLambda @@ var "cft")
          -- Unit-typed variant: wildcard pattern for unused unit arg.
          (record C._Equation [
            C._Equation_pattern>>: list [list [
              inject C._Pattern C._Pattern_pattern $
                inject C._Pattern10 C._Pattern10_qualiid $
                  record C._Pattern10_Qualid [
                    C._Pattern10_Qualid_qualid>>: rocqQualid @@ var "constr",
                    C._Pattern10_Qualid_patterns>>: list [
                      record C._Pattern1 [
                        C._Pattern1_pattern>>:
                          inject C._Pattern0 C._Pattern0_qualid (rocqQualid @@ string "_"),
                        C._Pattern1_scope>>: (nothing :: TypedTerm (Maybe C.ScopeKey))]]]]],
            C._Equation_term>>: encodeTerm @@ var "env" @@ (unitLambdaBody @@ var "cft")])
          -- Normal variant: bind v_ and apply the case body to it.
          (record C._Equation [
            C._Equation_pattern>>: list [list [
              inject C._Pattern C._Pattern_pattern $
                inject C._Pattern10 C._Pattern10_qualiid $
                  record C._Pattern10_Qualid [
                    C._Pattern10_Qualid_qualid>>: rocqQualid @@ var "constr",
                    C._Pattern10_Qualid_patterns>>: list [
                      record C._Pattern1 [
                        C._Pattern1_pattern>>:
                          inject C._Pattern0 C._Pattern0_qualid (rocqQualid @@ string "v_"),
                        C._Pattern1_scope>>: (nothing :: TypedTerm (Maybe C.ScopeKey))]]]]],
            C._Equation_term>>:
              rocqTermApp @@ (encodeTerm @@ var "env" @@ var "cft") @@ list [rocqTermQualid @@ string "v_"]]))
      (var "csCases"),
    "wildcardEq">: lambda "body" $ record C._Equation [
      C._Equation_pattern>>: list [list [
        inject C._Pattern C._Pattern_pattern $
          inject C._Pattern10 C._Pattern10_qualiid $
            record C._Pattern10_Qualid [
              C._Pattern10_Qualid_qualid>>: rocqQualid @@ string "_",
              C._Pattern10_Qualid_patterns>>: list ([] :: [TypedTerm C.Pattern1])]]],
      C._Equation_term>>: var "body"],
    "defaultEqs">: Optionals.match
      (var "csDefault")
      -- No explicit default: if the match is non-exhaustive, synthesize one as
      -- `| _ => hydra_unreachable` (replacing the old addPartialMatchCatchAll pass).
      -- If the match is exhaustive (or we lack the count), emit no default.
      (Logic.ifElse
        (Optionals.match (var "expectedCount") (boolean False) (lambda "n" $ Logic.not $ Ordering.gte (var "caseCount") (var "n")))
        (list [var "wildcardEq" @@ (rocqTermQualid @@ string "hydra_unreachable")])
        (list ([] :: [TypedTerm C.Equation])))
      -- Kernel provided an explicit default: if the non-default cases already cover
      -- every constructor, drop it (replacing the old removeRedundantDefaults pass);
      -- otherwise keep it.
      (lambda "defT" $ Logic.ifElse
        (Optionals.match (var "expectedCount") (boolean False) (lambda "n" $ Ordering.gte (var "caseCount") (var "n")))
        (list ([] :: [TypedTerm C.Equation]))
        (list [var "wildcardEq" @@ (encodeTerm @@ var "env" @@ var "defT")])),
    "allEqs">: Lists.concat2 (var "baseEqs") (var "defaultEqs")] $
    inject C._Term C._Term_forallOrFun $
      inject C._ForallOrFun C._ForallOrFun_fun $
        record C._Fun [
          C._Fun_binders>>: inject C._OpenBinders C._OpenBinders_binders (list [
            inject C._Binder C._Binder_name (rocqName @@ string "x_")]),
          C._Fun_body>>:
            inject C._Term C._Term_term100 $
              inject C._Term100 C._Term100_term10 $
                inject C._Term10 C._Term10_oneTerm $
                  inject C._OneTerm C._OneTerm_term1 $
                    inject C._Term1 C._Term1_term0 $
                      inject C._Term0 C._Term0_match $
                        record C._Match [
                          C._Match_caseItems>>: list [
                            record C._CaseItem [
                              C._CaseItem_term>>:
                                inject C._Term100 C._Term100_term10 $
                                  inject C._Term10 C._Term10_oneTerm $
                                    inject C._OneTerm C._OneTerm_explicit $
                                      record C._QualidAnnotated [
                                        C._QualidAnnotated_qualid>>: rocqQualid @@ string "x_",
                                        C._QualidAnnotated_univAnnot>>: (nothing :: TypedTerm (Maybe C.UnivAnnot))],
                              C._CaseItem_as>>: (nothing :: TypedTerm (Maybe Name)),
                              C._CaseItem_in>>: (nothing :: TypedTerm (Maybe C.Pattern))]],
                          C._Match_return>>: (nothing :: TypedTerm (Maybe C.Term100)),
                          C._Match_pipe>>: true,
                          C._Match_equations>>: var "allEqs"]]

-- | Translate a Hydra wrap eliminator (`TermUnwrap`) into a Rocq identity lambda.
encodeWrapElim :: TypedTermDefinition (Name -> C.Term)
encodeWrapElim = define "encodeWrapElim" $
  doc "A Hydra wrap eliminator is just the identity on the wrapped object in Rocq" $
  lambda "_n" $
    inject C._Term C._Term_forallOrFun $
      inject C._ForallOrFun C._ForallOrFun_fun $
        record C._Fun [
          C._Fun_binders>>: inject C._OpenBinders C._OpenBinders_binders (list [
            inject C._Binder C._Binder_name (rocqName @@ string "w_")]),
          C._Fun_body>>: rocqTermQualid @@ string "w_"]

-- | Escape double quotes in a Rocq string literal by doubling them.
escapeRocqString :: TypedTermDefinition (String -> String)
escapeRocqString = define "escapeRocqString" $
  doc "Escape a string for Rocq string literals: double any embedded quotes" $
  lambda "s" $ Strings.join (string "\"\"") (Strings.splitOn (string "\"") (var "s"))

-- | Walk a Hydra term, collecting the leading lambda binders as Rocq Binders.
extractLambdaBinders :: TypedTermDefinition (CE.RocqEnvironment -> Term -> [C.Binder])
extractLambdaBinders = define "extractLambdaBinders" $
  doc "Collect a chain of leading lambdas as Rocq binders, converting type annotations as well" $
  lambdas ["env", "tm"] $ match _Term (var "tm") (Just $ list ([] :: [TypedTerm C.Binder])) [
    _Term_annotated>>: "at" ~>
      extractLambdaBinders @@ var "env" @@ (Core.annotatedTermBody $ var "at"),
    _Term_lambda>>: "lam" ~> lets [
      "param">: Core.lambdaParameter $ var "lam",
      "mDomain">: Core.lambdaDomain $ var "lam",
      "binder">: Optionals.match (var "mDomain") (inject C._Binder C._Binder_name (rocqName @@ (unwrap _Name @@ var "param"))) (lambda "domTy" $ inject C._Binder C._Binder_type $
          record C._TypeBinders [
            C._TypeBinders_names>>: list [rocqName @@ (unwrap _Name @@ var "param")],
            C._TypeBinders_type>>: rocqTypeTerm @@ (encodeType @@ var "env" @@ var "domTy")])] $
      Lists.cons (var "binder") (extractLambdaBinders @@ var "env" @@ (Core.lambdaBody $ var "lam"))]

-- | Test whether a domain type is the unit type (possibly wrapped in annotations).
isUnitDomain :: TypedTermDefinition (Maybe Type -> Bool)
isUnitDomain = define "isUnitDomain" $
  doc "True if the Maybe Type is the unit type, looking through annotations" $
  lambda "mty" $ Optionals.match (var "mty") (boolean False) (lambda "ty" $ match _Type (var "ty") (Just (boolean False)) [
      _Type_unit>>: constant true,
      _Type_record>>: "fs" ~> Lists.isEmpty (var "fs"),
      _Type_annotated>>: "at" ~>
        isUnitDomain @@ just (Core.annotatedTypeBody $ var "at")])

-- | Test whether a Hydra term is a lambda that ignores its (unit-typed) parameter.
isUnitLambda :: TypedTermDefinition (Term -> Bool)
isUnitLambda = define "isUnitLambda" $
  doc "Detect a lambda over the unit type whose parameter is not referenced in the body" $
  lambda "tm" $ match _Term (var "tm") (Just (boolean False)) [
    _Term_annotated>>: "at" ~>
      isUnitLambda @@ (Core.annotatedTermBody $ var "at"),
    _Term_lambda>>: "lam" ~> lets [
      "unused">: Logic.not $ termReferencesVar
        @@ (Core.lambdaParameter $ var "lam")
        @@ (Core.lambdaBody $ var "lam")] $
      Logic.and
        (isUnitDomain @@ (Core.lambdaDomain $ var "lam"))
        (var "unused")]

-- | Local helper: listAny via Lists.find + Optionals.isGiven, since the DSL list
-- library does not expose an `any` primitive directly.
listAny :: TypedTerm (a -> Bool) -> TypedTerm [a] -> TypedTerm Bool
listAny pred xs = Optionals.isGiven (Lists.find pred xs)

-- | Given a possibly-qualified name (e.g. "hydra.core.model.Term"), return its local
-- part sanitized to avoid Rocq reserved words. Used as the lookup key for the
-- constructor-count map in encodeUnionElim.
localTypeName :: TypedTermDefinition (String -> String)
localTypeName = define "localTypeName" $
  doc "Take the last dot-separated segment of a (possibly) qualified Hydra name and sanitize it" $
  lambda "s" $ lets [
    "parts">: Strings.splitOn (string ".") (var "s"),
    "localPart">: Optionals.withDefault (var "s") (Lists.last $ var "parts")] $
    sanitizeVar @@ var "localPart"

-- | Combine a universe of type and term definitions into a single Rocq Document.
-- The RocqEnvironment is threaded through every encoder so that match expressions
-- can decide whether to emit a default arm and qualified references can be
-- rewritten to their short forms.
moduleToRocq :: TypedTermDefinition (CE.RocqEnvironment -> [(String, Type)] -> [(String, Term)] -> C.Document)
moduleToRocq = define "moduleToRocq" $
  doc "Build a Rocq Document from lists of type definitions and term definitions" $
  lambdas ["env", "typeDefs", "termDefs"] $ lets [
    "typesSentences">: Lists.map (lambda "td" $ encodeTypeDefinitionPair @@ var "env" @@ var "td") (var "typeDefs"),
    "termsSentences">: Lists.map (lambda "ed" $ encodeTermDefinitionPair @@ var "env" @@ var "ed") (var "termDefs")] $
    record C._Document [
      C._Document_sentences>>: Lists.concat $ list [
        list [standardImports],
        var "typesSentences",
        var "termsSentences"]]

-- | Rename a small set of hydra.lib.* identifiers whose stripped form would
-- collide with a Rocq reserved word (e.g., `lists.at` -> `lists.at_`).
renameLibKeyword :: TypedTermDefinition (String -> String)
renameLibKeyword = define "renameLibKeyword" $
  doc "Rewrite a stripped hydra.lib.<mod>.<func> name to avoid Rocq keyword collisions" $
  lambda "s" $
    Logic.ifElse (Equality.equal (var "s") (string "lists.at"))
      (string "lists.at_") $
    Logic.ifElse (Equality.equal (var "s") (string "math.mod"))
      (string "math.mod_") $
    Logic.ifElse (Equality.equal (var "s") (string "optionals.match"))
      (string "optionals.match_")
      (var "s")

-- | Build a Require Import sentence for a list of module names.
requireImportSentence :: TypedTermDefinition ([String] -> C.Sentence)
requireImportSentence = define "requireImportSentence" $
  doc "Emit a Rocq `Require Import m1 m2 ...` sentence with a `Standard library imports` comment" $
  lambda "mods" $
    record C._Sentence [
      C._Sentence_comment>>: just (wrap C._Comment $ string "Standard library imports"),
      C._Sentence_content>>:
        inject C._SentenceContent C._SentenceContent_requireImport $
          record C._RequireImport [
            C._RequireImport_from>>: (nothing :: TypedTerm (Maybe C.Qualid)),
            C._RequireImport_require>>: true,
            C._RequireImport_qualification>>:
              just (inject C._ImportQualification C._ImportQualification_import unit),
            C._RequireImport_modules>>:
              Lists.map (lambda "m" $ rocqQualid @@ var "m") (var "mods")]]

-- | Rewrite a (possibly qualified) Hydra name into the form that should appear
-- in emitted Rocq source. Replaces the former text post-processor
-- `stripHydraQualifications` in `packages/hydra-rocq/.../Hydra/Rocq/Generate.hs`.
--
-- * `hydra.lib.<mod>.<func>` -> `<mod>.<func>` (with keyword rewrites).
-- * `Build_hydra.<ns>.<x>`   -> `Build_<sanitizeVar x>`.
-- * `Build_<ns>.<x>`         -> `<ns>.Build_<x>` for any other namespace.
-- * `hydra.<ns>.<x>`         -> fully qualified `<ns>.<sanitizeVar x>` when
--   `<x>` is in `ambiguousNames` and `<ns>` is not the current module's
--   namespace, or when `<ns>` matches one of the hardcoded
--   collision-prone modules (e.g. `parsers`); otherwise `<sanitizeVar x>`.
-- * Otherwise the input is returned unchanged, after `sanitizeVar`.
resolveQualifiedName :: TypedTermDefinition (CE.RocqEnvironment -> String -> String)
resolveQualifiedName = define "resolveQualifiedName" $
  doc "Resolve a (possibly qualified) Hydra identifier to the form that should appear in Rocq source" $
  lambdas ["env", "s"] $ lets [
    "parts">: Strings.splitOn (string ".") (var "s"),
    "head1">: Optionals.withDefault (var "s") (Lists.head (var "parts")),
    "currentNs">: project CE._RocqEnvironment CE._RocqEnvironment_currentNamespace @@ var "env",
    "ambig">: project CE._RocqEnvironment CE._RocqEnvironment_ambiguousNames @@ var "env"] $
    -- Rocq.<name> : synthetic marker (from `typeToTerm`) for a Rocq-builtin
    -- type constructor referenced in a term position. Emit the tail segment
    -- raw, bypassing sanitizeVar — otherwise `Rocq.list` would collide with a
    -- user-level lambda parameter named `list` and get escaped to `list_`.
    Logic.ifElse (Equality.equal (var "head1") (string "Rocq"))
      (Optionals.withDefault (var "s") (Lists.last (var "parts"))) $
    -- Build_hydra.<ns>.<x> : strip to Build_<sanitized local>.
    Logic.ifElse (Equality.equal (var "head1") (string "Build_hydra"))
      (Strings.concat2 (string "Build_") (sanitizeStripped @@ (Optionals.withDefault (var "s") (Lists.last (var "parts"))))) $
    -- Build_<ns>.<x> for any other namespace: the constructor Rocq defines
    -- is <ns>.Build_<x>, so the prefix goes on the local name, not on the
    -- whole qualified name.
    Logic.ifElse (Logic.and
        (Ordering.gt (Lists.length (var "parts")) (int32 1))
        (Equality.equal
          (Strings.fromList (Lists.take (int32 6) (Strings.toList (var "head1"))))
          (string "Build_")))
      (lets [
        "qparts">: Strings.splitOn (string ".")
          (Strings.fromList (Lists.drop (int32 6) (Strings.toList (var "s"))))] $
        Strings.concat (list [
          Strings.join (string ".") (Optionals.withDefault (list ([] :: [TypedTerm String])) (Lists.init (var "qparts"))),
          string ".Build_",
          Optionals.withDefault (var "s") (Lists.last (var "qparts"))])) $
    Logic.ifElse (Equality.equal (var "head1") (string "hydra"))
      (lets [
        "rest">: Lists.drop (int32 1) (var "parts"),
        "head2">: Optionals.withDefault (string "") (Lists.head (var "rest"))] $
        -- hydra.lib.<mod>.<func> : keep module.function, with keyword rewrites.
        Logic.ifElse (Equality.equal (var "head2") (string "lib"))
          (renameLibKeyword @@ (Strings.join (string ".") (Lists.drop (int32 1) (var "rest")))) $
          -- hydra.<ns>...<x> : compute local name + source namespace.
          lets [
            "localRaw">: Optionals.withDefault (var "s") (Lists.last (var "parts")),
            "localN">: sanitizeStripped @@ var "localRaw",
            "sourceNs">: Strings.join (string ".") (Optionals.withDefault (list ([] :: [TypedTerm String])) (Lists.init (var "parts"))),
            "isCurrent">: Equality.equal (var "sourceNs") (var "currentNs"),
            -- Ambiguity check is against the raw (unsanitised) local name,
            -- since the ambiguous-names set in the environment is populated
            -- from pre-sanitisation Hydra names (`localName td`).
            "isAmbig">: Sets.member (var "localRaw" :: TypedTerm String) (var "ambig"),
            -- Non-lib modules whose function names may collide with other imports
            -- (e.g. `parsers.map` vs `maps.map`). Cross-namespace references to
            -- these are kept in `<mod>.<func>` form.
            "isCollisionProne">: Logic.and
              (Equality.equal (Lists.length (var "parts")) (int32 3))
              (Logic.and
                (Equality.equal (var "head2") (string "parsers"))
                (Logic.not (var "isCurrent")))] $
          Logic.ifElse (Logic.and (var "isAmbig") (Logic.not (var "isCurrent")))
            (Strings.concat (list [var "sourceNs", string ".", var "localN"])) $
          Logic.ifElse (var "isCollisionProne")
            (Strings.concat (list [
              sanitizeStripped @@ var "head2",
              string ".",
              sanitizeStripped @@ var "localRaw"]))
            (var "localN"))
      -- Non-hydra identifiers: apply the WIDE `sanitizeVar`, matching the
      -- pre-refactor DSL encoder's behaviour for local (unqualified) term
      -- variable references (lambda parameters like `at`, `end` etc., which
      -- must become `at_`, `end_` to avoid Rocq keyword conflicts).
      (sanitizeVar @@ var "s")

-- | Sanitize a stripped local reference. Uses a narrower reserved-word set
-- than `sanitizeVar`, matching the old text-stripper's behaviour.
sanitizeStripped :: TypedTermDefinition (String -> String)
sanitizeStripped = define "sanitizeStripped" $
  doc "Append an underscore if a stripped-local-name reference collides with a Rocq reserved word" $
  lambda "s" $ Formatting.escapeWithUnderscore @@ RocqLanguage.rocqStrippedReservedWords @@ var "s"

-- | Sanitize a variable name to avoid Rocq reserved words by appending an underscore.
sanitizeVar :: TypedTermDefinition (String -> String)
sanitizeVar = define "sanitizeVar" $
  doc "Append an underscore if the name collides with a Rocq reserved word" $
  lambda "s" $ Formatting.escapeWithUnderscore @@ RocqLanguage.rocqReservedWords @@ var "s"

-- | The fixed set of imports used at the head of every generated .v file.
standardImports :: TypedTermDefinition C.Sentence
standardImports = define "standardImports" $
  doc "The Rocq stdlib modules plus the hand-written hydra.lib.base axioms" $
  requireImportSentence @@ list [
    string "Stdlib.Strings.String",
    string "Stdlib.Lists.List",
    string "Stdlib.ZArith.ZArith",
    string "Stdlib.QArith.QArith",
    string "hydra.lib.base"]

-- | Strip a chain of leading lambdas from a term, returning the inner body.
stripLambdas :: TypedTermDefinition (Term -> Term)
stripLambdas = define "stripLambdas" $
  doc "Peel off leading lambdas and annotations, returning the first non-lambda body" $
  lambda "tm" $ match _Term (var "tm") (Just (var "tm")) [
    _Term_annotated>>: "at" ~>
      stripLambdas @@ (Core.annotatedTermBody $ var "at"),
    _Term_lambda>>: "lam" ~>
      stripLambdas @@ (Core.lambdaBody $ var "lam")]

-- | Test whether a variable name appears free within a term.
termReferencesVar :: TypedTermDefinition (Name -> Term -> Bool)
termReferencesVar = define "termReferencesVar" $
  doc "Syntactic free-variable check over the shapes encodeTerm walks through" $
  lambdas ["name", "tm"] $ match _Term (var "tm") (Just (boolean False)) [
    _Term_variable>>: "v" ~> Equality.equal (var "v") (var "name"),
    _Term_annotated>>: "at" ~>
      termReferencesVar @@ var "name" @@ (Core.annotatedTermBody $ var "at"),
    _Term_application>>: "app" ~> Logic.or
      (termReferencesVar @@ var "name" @@ (Core.applicationFunction $ var "app"))
      (termReferencesVar @@ var "name" @@ (Core.applicationArgument $ var "app")),
    _Term_lambda>>: "lam" ~>
      termReferencesVar @@ var "name" @@ (Core.lambdaBody $ var "lam"),
    _Term_cases>>: "cs" ~> Logic.or
      (listAny
        (lambda "f" $ termReferencesVar @@ var "name" @@ (Core.caseAlternativeHandler $ var "f"))
        (Core.caseStatementCases $ var "cs"))
      (Optionals.match (Core.caseStatementDefault $ var "cs") (boolean False) (lambda "d" $ termReferencesVar @@ var "name" @@ var "d")),
    _Term_let>>: "lt" ~> Logic.or
      (listAny
        (lambda "b" $ termReferencesVar @@ var "name" @@ (Core.bindingTerm $ var "b"))
        (Core.letBindings $ var "lt"))
      (termReferencesVar @@ var "name" @@ (Core.letBody $ var "lt")),
    _Term_list>>: "xs" ~>
      listAny (lambda "el" $ termReferencesVar @@ var "name" @@ var "el") (var "xs"),
    _Term_optional>>: "mt" ~> Optionals.match (var "mt") (boolean False) (lambda "el" $ termReferencesVar @@ var "name" @@ var "el"),
    _Term_pair>>: "p" ~> Logic.or
      (termReferencesVar @@ var "name" @@ Pairs.first (var "p"))
      (termReferencesVar @@ var "name" @@ Pairs.second (var "p")),
    _Term_record>>: "r" ~>
      listAny
        (lambda "f" $ termReferencesVar @@ var "name" @@ (Core.fieldTerm $ var "f"))
        (Core.recordFields $ var "r"),
    _Term_inject>>: "inj" ~>
      termReferencesVar @@ var "name" @@
        (Core.fieldTerm $ Core.injectionField $ var "inj"),
    _Term_either>>: "e" ~> Eithers.either
      (lambda "l" $ termReferencesVar @@ var "name" @@ var "l")
      (lambda "r" $ termReferencesVar @@ var "name" @@ var "r")
      (var "e"),
    _Term_typeApplication>>: "ta" ~>
      termReferencesVar @@ var "name" @@ (Core.typeApplicationTermBody $ var "ta"),
    _Term_typeLambda>>: "tl" ~>
      termReferencesVar @@ var "name" @@ (Core.typeLambdaBody $ var "tl"),
    _Term_wrap>>: "wt" ~>
      termReferencesVar @@ var "name" @@ (Core.wrappedTermBody $ var "wt")]

-- | Build a union-constructor name by combining a (possibly qualified) type name and a field.
unionConstructorName :: TypedTermDefinition (String -> String -> String)
unionConstructorName = define "unionConstructorName" $
  doc "Combine a type name and field name into a constructor identifier, preserving the namespace prefix" $
  lambdas ["typeName", "fieldName"] $ lets [
    "parts">: Strings.splitOn (string ".") (var "typeName"),
    "localPart">: Optionals.withDefault (var "typeName") (Lists.last $ var "parts"),
    "prefixParts">: Optionals.withDefault (list ([] :: [TypedTerm String])) (Lists.init $ var "parts"),
    "prefix">: Logic.ifElse (Lists.isEmpty $ var "prefixParts")
      (string "")
      (Strings.concat2 (Strings.join (string ".") (var "prefixParts")) (string ".")),
    "sanitized">: sanitizeVar @@ var "localPart"] $
    Strings.concat (list [
      var "prefix",
      var "sanitized",
      string "_",
      Formatting.capitalize @@ var "fieldName"])

-- | Extract the body of a unit-consuming lambda, skipping lambda/annotation wrappers.
unitLambdaBody :: TypedTermDefinition (Term -> Term)
unitLambdaBody = define "unitLambdaBody" $
  doc "Peel the outer unit lambda off a term, returning the body" $
  lambda "tm" $ match _Term (var "tm") (Just (var "tm")) [
    _Term_annotated>>: "at" ~>
      unitLambdaBody @@ (Core.annotatedTermBody $ var "at"),
    _Term_lambda>>: "lam" ~> (Core.lambdaBody $ var "lam")]
