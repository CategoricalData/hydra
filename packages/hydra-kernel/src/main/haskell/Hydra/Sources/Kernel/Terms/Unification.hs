{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Kernel.Terms.Unification where

-- Standard imports for kernel terms modules
import Hydra.Kernel hiding (joinTerms, joinTypes, unifyTermConstraints, unifyTerms, unifyTypeConstraints, unifyTypeConstraintsRigid, unifyTypeLists, unifyTypes, variableOccursInTerm, variableOccursInType)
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
import           Prelude hiding ((++))
import qualified Data.Int                    as I
import qualified Data.List                   as L
import qualified Data.Map                    as M
import qualified Data.Set                    as S
import qualified Data.Maybe                  as Y

import qualified Hydra.Sources.Kernel.Terms.Rewriting as Rewriting
import qualified Hydra.Sources.Kernel.Terms.Print.Core as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Strip as Strip
import qualified Hydra.Sources.Kernel.Terms.Substitution as Substitution
import qualified Hydra.Sources.Kernel.Terms.Variables as Variables


ns :: ModuleName
ns = ModuleName "hydra.core.unification"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([Rewriting.ns, PrintCore.ns, Strip.ns, Substitution.ns, Variables.ns] L.++ kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just ("Utilities for type and term unification."))}
  where
   definitions = [
     toDefinition joinTerms,
     toDefinition joinTypes,
     toDefinition unifyTermConstraints,
     toDefinition unifyTerms,
     toDefinition unifyTypeConstraints,
     toDefinition unifyTypeConstraintsRigid,
     toDefinition unifyTypeLists,
     toDefinition unifyTypes,
     toDefinition variableOccursInTerm,
     toDefinition variableOccursInType]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

joinTerms :: TypedTermDefinition (Term -> Term -> String -> Either TermUnificationError [TermConstraint])
joinTerms = define "joinTerms" $
  doc ("Join two terms of the data fragment, producing a list of term constraints."
    <> " Sets, maps, literals and unit unify only when equal."
    <> " The comment is used to provide context for the constraints.") $
  "left" ~> "right" ~> "comment" ~>
  "sleft" <~ Strip.deannotateTerm @@ var "left" $
  "sright" <~ Strip.deannotateTerm @@ var "right" $
  "joinOne" <~ ("l" ~> "r" ~> Typing.termConstraint (var "l") (var "r") ((string "join terms; ") ++ var "comment")) $
  "cannotUnify" <~ left (Error.termUnificationError (var "sleft") (var "sright")
      ((string "cannot unify ") ++ (PrintCore.term @@ var "sleft") ++ (string " with ") ++ (PrintCore.term @@ var "sright"))) $
  "none" <~ right (list ([] :: [TypedTerm TermConstraint])) $
  "assertEqual" <~ Logic.ifElse
    (Equality.equal (var "sleft") (var "sright"))
    (var "none")
    (var "cannotUnify") $
  "joinList" <~ ("lefts" ~> "rights" ~> Logic.ifElse
    (Equality.equal (Lists.length (var "lefts")) (Lists.length (var "rights")))
    (right (Lists.zipWith (var "joinOne") (var "lefts") (var "rights")))
    (var "cannotUnify")) $
  match _Term (var "sleft") (Just (var "cannotUnify")) [
    _Term_either>>: "l" ~> match _Term (var "sright") (Just (var "cannotUnify")) [
      _Term_either>>: "r" ~> Eithers.either
        ("a" ~> Eithers.either
          ("b" ~> right (list [var "joinOne" @@ var "a" @@ var "b"]))
          (constant (var "cannotUnify"))
          (var "r"))
        ("a" ~> Eithers.either
          (constant (var "cannotUnify"))
          ("b" ~> right (list [var "joinOne" @@ var "a" @@ var "b"]))
          (var "r"))
        (var "l")],
    _Term_inject>>: "l" ~> match _Term (var "sright") (Just (var "cannotUnify")) [
      _Term_inject>>: "r" ~> Logic.ifElse
        (Logic.and
          (Core.equalName_ (Core.injectionTypeName (var "l")) (Core.injectionTypeName (var "r")))
          (Core.equalName_ (Core.fieldName (Core.injectionField (var "l"))) (Core.fieldName (Core.injectionField (var "r")))))
        (right (list [var "joinOne"
          @@ (Core.fieldTerm (Core.injectionField (var "l")))
          @@ (Core.fieldTerm (Core.injectionField (var "r")))]))
        (var "cannotUnify")],
    _Term_list>>: "l" ~> match _Term (var "sright") (Just (var "cannotUnify")) [
      _Term_list>>: "r" ~> var "joinList" @@ var "l" @@ var "r"],
    _Term_literal>>: constant (var "assertEqual"),
    _Term_map>>: constant (var "assertEqual"),
    _Term_optional>>: "l" ~> match _Term (var "sright") (Just (var "cannotUnify")) [
      _Term_optional>>: "r" ~> optCases (var "l")
        (optCases (var "r") (var "none") (constant (var "cannotUnify")))
        ("a" ~> optCases (var "r")
          (var "cannotUnify")
          ("b" ~> right (list [var "joinOne" @@ var "a" @@ var "b"])))],
    _Term_pair>>: "l" ~> match _Term (var "sright") (Just (var "cannotUnify")) [
      _Term_pair>>: "r" ~> right (list [
        var "joinOne" @@ (Pairs.first (var "l")) @@ (Pairs.first (var "r")),
        var "joinOne" @@ (Pairs.second (var "l")) @@ (Pairs.second (var "r"))])],
    _Term_record>>: "l" ~> match _Term (var "sright") (Just (var "cannotUnify")) [
      _Term_record>>: "r" ~> Logic.ifElse
        (Logic.and
          (Core.equalName_ (Core.recordTypeName (var "l")) (Core.recordTypeName (var "r")))
          (Core.equalNameList_
            (Lists.map (reify Core.fieldName) (Core.recordFields (var "l")))
            (Lists.map (reify Core.fieldName) (Core.recordFields (var "r")))))
        (var "joinList"
          @@ (Lists.map (reify Core.fieldTerm) (Core.recordFields (var "l")))
          @@ (Lists.map (reify Core.fieldTerm) (Core.recordFields (var "r"))))
        (var "cannotUnify")],
    _Term_set>>: constant (var "assertEqual"),
    _Term_unit>>: constant (var "assertEqual"),
    _Term_wrap>>: "l" ~> match _Term (var "sright") (Just (var "cannotUnify")) [
      _Term_wrap>>: "r" ~> Logic.ifElse
        (Core.equalName_ (Core.wrappedTermTypeName (var "l")) (Core.wrappedTermTypeName (var "r")))
        (right (list [var "joinOne" @@ (Core.wrappedTermBody (var "l")) @@ (Core.wrappedTermBody (var "r"))]))
        (var "cannotUnify")]]

joinTypes :: TypedTermDefinition (InferenceContext -> Type -> Type -> String -> Either UnificationError [TypeConstraint])
joinTypes = define "joinTypes" $
  doc ("Join two types, producing a list of type constraints."
    <> "The comment is used to provide context for the constraints.") $
  "cx" ~> "left" ~> "right" ~> "comment" ~>
  "sleft" <~ Strip.deannotateType @@ var "left" $
  "sright" <~ Strip.deannotateType @@ var "right" $
  "joinOne" <~ ("l" ~> "r" ~> Typing.typeConstraint (var "l") (var "r") ((string "join types; ") ++ var "comment")) $
  "cannotUnify" <~ left (Error.unificationError (var "sleft") (var "sright")
      ((string "cannot unify ") ++ (PrintCore.type_ @@ var "sleft") ++ (string " with ") ++ (PrintCore.type_ @@ var "sright"))) $
  "assertEqual" <~ Logic.ifElse
    (Equality.equal (var "sleft") (var "sright"))
    (right (list ([] :: [TypedTerm TypeConstraint])))
    (var "cannotUnify") $
  "joinList" <~ ("lefts" ~> "rights" ~> Logic.ifElse
    (Equality.equal (Lists.length (var "lefts")) (Lists.length (var "rights")))
    (right (Lists.zipWith (var "joinOne") (var "lefts") (var "rights")))
    (var "cannotUnify")) $
  "joinRowTypes" <~ ("left" ~> "right" ~> Logic.ifElse
    (Core.equalNameList_
      (Lists.map (reify Core.fieldTypeName) (var "left"))
      (Lists.map (reify Core.fieldTypeName) (var "right")))
    (var "joinList"
      @@ (Lists.map (reify Core.fieldTypeType) (var "left"))
      @@ (Lists.map (reify Core.fieldTypeType) (var "right")))
    (var "cannotUnify")) $
  match _Type (var "sleft") (Just (var "cannotUnify")) [
    _Type_application>>: "l" ~> match _Type (var "sright") (Just (var "cannotUnify")) [
      _Type_application>>: "r" ~> right (list [
        var "joinOne" @@ (Core.applicationTypeFunction (var "l")) @@ (Core.applicationTypeFunction (var "r")),
        var "joinOne" @@ (Core.applicationTypeArgument (var "l")) @@ (Core.applicationTypeArgument (var "r"))])],
    _Type_either>>: "l" ~> match _Type (var "sright") (Just (var "cannotUnify")) [
      _Type_either>>: "r" ~> right (list [
        var "joinOne" @@ (Core.eitherTypeLeft (var "l")) @@ (Core.eitherTypeLeft (var "r")),
        var "joinOne" @@ (Core.eitherTypeRight (var "l")) @@ (Core.eitherTypeRight (var "r"))])],
    _Type_effect>>: "l" ~> match _Type (var "sright") (Just (var "cannotUnify")) [
      _Type_effect>>: "r" ~> right (list [
        var "joinOne" @@ (var "l") @@ (var "r")])],
    _Type_function>>: "l" ~> match _Type (var "sright") (Just (var "cannotUnify")) [
      _Type_function>>: "r" ~> right (list [
        var "joinOne" @@ (Core.functionTypeDomain (var "l")) @@ (Core.functionTypeDomain (var "r")),
        var "joinOne" @@ (Core.functionTypeCodomain (var "l")) @@ (Core.functionTypeCodomain (var "r"))])],
    _Type_list>>: "l" ~> match _Type (var "sright") (Just (var "cannotUnify")) [
      _Type_list>>: "r" ~> right (list [
        var "joinOne" @@ (var "l") @@ (var "r")])],
    _Type_literal>>: constant (var "assertEqual"),
    _Type_map>>: "l" ~> match _Type (var "sright") (Just (var "cannotUnify")) [
      _Type_map>>: "r" ~> right (list [
        var "joinOne" @@ (Core.mapTypeKeys (var "l")) @@ (Core.mapTypeKeys (var "r")),
        var "joinOne" @@ (Core.mapTypeValues (var "l")) @@ (Core.mapTypeValues (var "r"))])],
    _Type_optional>>: "l" ~> match _Type (var "sright") (Just (var "cannotUnify")) [
      _Type_optional>>: "r" ~> right (list [
        var "joinOne" @@ (var "l") @@ (var "r")])],
    _Type_pair>>: "l" ~> match _Type (var "sright") (Just (var "cannotUnify")) [
      _Type_pair>>: "r" ~> right (list [
        var "joinOne" @@ (Core.pairTypeFirst (var "l")) @@ (Core.pairTypeFirst (var "r")),
        var "joinOne" @@ (Core.pairTypeSecond (var "l")) @@ (Core.pairTypeSecond (var "r"))])],
    _Type_record>>: "l" ~> match _Type (var "sright") (Just (var "cannotUnify")) [
      _Type_record>>: "r" ~> var "joinRowTypes" @@ (var "l") @@ (var "r")],
    _Type_set>>: "l" ~> match _Type (var "sright") (Just (var "cannotUnify")) [
      _Type_set>>: "r" ~> right (list [
        var "joinOne" @@ (var "l") @@ (var "r")])],
    _Type_union>>: "l" ~> match _Type (var "sright") (Just (var "cannotUnify")) [
      _Type_union>>: "r" ~> var "joinRowTypes" @@ (var "l") @@ (var "r")],
    _Type_unit>>: constant (match _Type (var "sright") (Just (var "cannotUnify")) [
      _Type_unit>>: constant (right (list ([] :: [TypedTerm TypeConstraint])))]),
    _Type_void>>: constant (match _Type (var "sright") (Just (var "cannotUnify")) [
      _Type_void>>: constant (right (list ([] :: [TypedTerm TypeConstraint])))]),
    _Type_wrap>>: "l" ~> match _Type (var "sright") (Just (var "cannotUnify")) [
      _Type_wrap>>: "r" ~> right (list [
        var "joinOne" @@ (var "l") @@ (var "r")])]]

unifyTermConstraints :: TypedTermDefinition (S.Set Name -> TermSubst -> [TermConstraint] -> Either TermUnificationError TermSubst)
unifyTermConstraints = define "unifyTermConstraints" $
  doc (""
    <> "Robinson-style unification of term constraints over the data fragment.\n"
    <> "Only the names in the nulls set may be bound; every other variable is a reference and unifies only with itself.\n"
    <> "The accumulator substitution is threaded through; each new binding is also applied to it.") $
  "nulls" ~> "acc" ~> "constraints" ~>
  "withConstraint" <~ ("c" ~> "rest" ~>
    "sleft" <~ Strip.deannotateTerm @@ (Typing.termConstraintLeft (var "c")) $
    "sright" <~ Strip.deannotateTerm @@ (Typing.termConstraintRight (var "c")) $
    "comment" <~ Typing.termConstraintComment (var "c") $
    "applyToConstraint" <~ ("s" ~> "k" ~> Typing.termConstraint
      (Substitution.substituteInTerm @@ var "s" @@ (Typing.termConstraintLeft (var "k")))
      (Substitution.substituteInTerm @@ var "s" @@ (Typing.termConstraintRight (var "k")))
      (Typing.termConstraintComment (var "k"))) $
    "bind" <~ ("v" ~> "t" ~>
      Logic.ifElse (variableOccursInTerm @@ var "v" @@ var "t")
        (left (Error.termUnificationError (Core.termVariable (var "v")) (var "t")
          ((string "Variable ") ++ (Core.unName (var "v")) ++ (string " occurs in term ") ++ (PrintCore.term @@ var "t")
            ++ (string " (") ++ var "comment" ++ (string ")"))))
        ("s" <~ Typing.termSubst (Maps.singleton (var "v") (var "t")) $
         "acc2" <~ Typing.termSubst (Maps.insert (var "v" :: TypedTerm Name) (var "t")
           (Maps.map (Substitution.substituteInTerm @@ var "s") (Typing.unTermSubst (var "acc")))) $
         unifyTermConstraints @@ var "nulls" @@ var "acc2"
           @@ (Lists.map (var "applyToConstraint" @@ var "s") (var "rest")))) $
    "asNull" <~ ("t" ~> match _Term (var "t") (Just nothing) [
      _Term_variable>>: "v" ~> Logic.ifElse (Sets.member (var "v" :: TypedTerm Name) (var "nulls"))
        (just (var "v"))
        nothing]) $
    "structural" <~ Eithers.bind (joinTerms @@ var "sleft" @@ var "sright" @@ var "comment")
      ("cs" ~> unifyTermConstraints @@ var "nulls" @@ var "acc" @@ (Lists.concat2 (var "cs") (var "rest"))) $
    Logic.ifElse (Equality.equal (var "sleft") (var "sright"))
      (unifyTermConstraints @@ var "nulls" @@ var "acc" @@ var "rest")
      (Optionals.match (var "asNull" @@ var "sleft")
        (Optionals.match (var "asNull" @@ var "sright")
          (var "structural")
          ("v" ~> var "bind" @@ var "v" @@ var "sleft"))
        ("v" ~> var "bind" @@ var "v" @@ var "sright"))) $
  Optionals.match (Lists.uncons $ var "constraints") (right (var "acc"))
    ("uc" ~> var "withConstraint" @@ (Pairs.first $ var "uc") @@ (Pairs.second $ var "uc"))

unifyTerms :: TypedTermDefinition (S.Set Name -> Term -> Term -> String -> Either TermUnificationError TermSubst)
unifyTerms = define "unifyTerms" $
  doc "Unify two terms of the data fragment, producing a substitution of nulls that makes them equal (or an error). The comment is attached to the generated constraint for diagnostics." $
  "nulls" ~> "l" ~> "r" ~> "comment" ~>
  unifyTermConstraints @@ var "nulls" @@ (Typing.termSubst Maps.empty) @@ list [Typing.termConstraint (var "l") (var "r") (var "comment")]

unifyTypeConstraints :: TypedTermDefinition (InferenceContext -> M.Map Name TypeScheme -> [TypeConstraint] -> Either UnificationError TypeSubst)
unifyTypeConstraints = define "unifyTypeConstraints" $
  doc "Unify type constraints with no rigid type variables; see unifyTypeConstraintsRigid." $
  "cx" ~> "schemaTypes" ~> "constraints" ~>
  unifyTypeConstraintsRigid @@ var "cx" @@ var "schemaTypes" @@ Sets.empty @@ var "constraints"

unifyTypeConstraintsRigid :: TypedTermDefinition (InferenceContext -> M.Map Name TypeScheme -> S.Set Name -> [TypeConstraint] -> Either UnificationError TypeSubst)
unifyTypeConstraintsRigid = define "unifyTypeConstraintsRigid" $
  doc (""
    <> "Robinson's algorithm, following https://www.cs.cornell.edu/courses/cs6110/2017sp/lectures/lec23.pdf\n"
    <> "Specifically this is an implementation of the following rules:\n"
    <> "  * Unify({(x, t)} ∪ E) = {t/x} Unify(E{t/x}) if x ∉ FV(t)\n"
    <> "  * Unify(∅) = I (the identity substitution x ↦ x)\n"
    <> "  * Unify({(x, x)} ∪ E) = Unify(E)\n"
    <> "  * Unify({(f(s1, ..., sn), f(t1, ..., tn))} ∪ E) = Unify({(s1, t1), ..., (sn, tn)} ∪ E))\n"
    <> "Variables in the rigid set (those bound by an enclosing type lambda) are never bound to anything but themselves.") $
  "cx" ~> "schemaTypes" ~> "rigid" ~> "constraints" ~>
  "withConstraint" <~ ("c" ~> "rest" ~>
    "sleft" <~ Strip.deannotateType @@ (Typing.typeConstraintLeft (var "c")) $
    "sright" <~ Strip.deannotateType @@ (Typing.typeConstraintRight (var "c")) $
    "comment" <~ Typing.typeConstraintComment (var "c") $
    "bind" <~ ("v" ~> "t" ~>
      "subst" <~ Substitution.singletonTypeSubst @@ var "v" @@ var "t" $
      "withResult" <~ ("s" ~> Substitution.composeTypeSubst @@ var "subst" @@ var "s") $
      Eithers.map (var "withResult") (unifyTypeConstraintsRigid @@ var "cx" @@ var "schemaTypes" @@ var "rigid" @@ (Substitution.substituteInConstraints @@ var "subst" @@ var "rest"))) $
    "tryBinding" <~ ("v" ~> "t" ~> Logic.ifElse (Sets.member (var "v" :: TypedTerm Name) (var "rigid"))
      (left (Error.unificationError (var "sleft") (var "sright")
          ((string "Cannot bind rigid type variable ") ++ (Core.unName (var "v")) ++ (string " to type ") ++ (PrintCore.type_ @@ var "t")
            ++ (string " (") ++ var "comment" ++ (string ")"))))
      (Logic.ifElse (variableOccursInType @@ var "v" @@ var "t")
      (left (Error.unificationError (var "sleft") (var "sright")
          ((string "Variable ") ++ (Core.unName (var "v")) ++ (string " appears free in type ") ++ (PrintCore.type_ @@ var "t")
            ++ (string " (") ++ var "comment" ++ (string ")"))))
      (var "bind" @@ var "v" @@ var "t"))) $
    -- | A declared schema type name is never a unification VARIABLE -- it must not become a
    -- substitution KEY -- but an OPAQUE schema (record/union/wrap-bodied, e.g. FilePath) and a
    -- TRANSPARENT one (literal-bodied, e.g. 'type Vertex = int32') are handled differently:
    --   * Opaque: unrelated to the other side by construction; unifying it against a mismatched
    --     concrete type is a genuine error (#613's original fix -- unchanged here).
    --   * Transparent: structurally equal to its body, so it legitimately unifies with a matching
    --     concrete type -- but it must do so by unifying its BODY against the other side (a fresh
    --     constraint, expand-then-unify), never by binding the schema NAME itself to that type.
    --     Binding the name would add it as a substitution-map key, and since a TypeSubst is
    --     applied globally across the whole constraint batch, that substitution would later
    --     rewrite every other, unrelated occurrence of the same schema name elsewhere in the
    --     batch into its bare structural body -- silently erasing the nominal reference (#711,
    --     the print.errors unit-vs-nominal drift: hydra.core.errors.EmptyListError, a transparent
    --     alias of unit, was being bound away whenever the synthesized encode/decode modules for
    --     its type were also in the same inference universe).
    "isOpaqueSchemaType" <~ ("ts" ~> match _Type (Strip.deannotateType @@ (Core.typeSchemeBody $ var "ts"))
      (Just false) [
      _Type_record>>: constant true,
      _Type_union>>: constant true,
      _Type_wrap>>: constant true]) $
    "tryBindOrSchema" <~ ("v" ~> "t" ~> Optionals.match (Maps.lookup (var "v" :: TypedTerm Name) (var "schemaTypes"))
      (var "tryBinding" @@ var "v" @@ var "t")
      ("ts" ~> Logic.ifElse (var "isOpaqueSchemaType" @@ var "ts")
        (left (Error.unificationError (var "sleft") (var "sright")
            ((string "Cannot unify schema name ") ++ (Core.unName (var "v")) ++ (string " with type ") ++ (PrintCore.type_ @@ var "t")
              ++ (string " (") ++ var "comment" ++ (string ")"))))
        ("bodyConstraint" <~ Typing.typeConstraint (Strip.deannotateType @@ (Core.typeSchemeBody $ var "ts")) (var "t") (var "comment") $
          unifyTypeConstraintsRigid @@ var "cx" @@ var "schemaTypes" @@ var "rigid" @@ (Lists.cons (var "bodyConstraint") (var "rest"))))) $
    "noVars" <~ (
      "withConstraints" <~ ("constraints2" ~> unifyTypeConstraintsRigid @@ var "cx" @@ var "schemaTypes" @@ var "rigid" @@ (Lists.concat2 (var "constraints2") (var "rest"))) $
      Eithers.bind (joinTypes @@ var "cx" @@ var "sleft" @@ var "sright" @@ var "comment") (var "withConstraints")) $
    match _Type (var "sleft")
      (Just $ match _Type (var "sright")
        (Just (var "noVars")) [
        _Type_variable>>: "name" ~> var "tryBindOrSchema" @@ var "name" @@ var "sleft"]) [
      _Type_variable>>: "name" ~> match _Type (var "sright")
        (Just (var "tryBindOrSchema" @@ var "name" @@ var "sright")) [
        _Type_variable>>: "name2" ~> Logic.ifElse (Core.equalName_ (var "name") (var "name2"))
          (unifyTypeConstraintsRigid @@ var "cx" @@ var "schemaTypes" @@ var "rigid" @@ var "rest")
          (Logic.ifElse (Sets.member (var "name" :: TypedTerm Name) (var "rigid"))
            (Logic.ifElse (Sets.member (var "name2" :: TypedTerm Name) (var "rigid"))
              (var "tryBinding" @@ var "name" @@ var "sright")
              (Logic.ifElse (Optionals.isGiven (Maps.lookup (var "name2" :: TypedTerm Name) (var "schemaTypes")))
                (var "tryBinding" @@ var "name" @@ var "sright")
                (var "bind" @@ var "name2" @@ var "sleft")))
          (Logic.ifElse (Sets.member (var "name2" :: TypedTerm Name) (var "rigid"))
            (Logic.ifElse (Optionals.isGiven (Maps.lookup (var "name" :: TypedTerm Name) (var "schemaTypes")))
              (var "tryBinding" @@ var "name2" @@ var "sleft")
              (var "bind" @@ var "name" @@ var "sright"))
          (Logic.ifElse (Optionals.isGiven (Maps.lookup (var "name" :: TypedTerm Name) (var "schemaTypes")))
            (Logic.ifElse (Optionals.isGiven (Maps.lookup (var "name2" :: TypedTerm Name) (var "schemaTypes")))
              (left (Error.unificationError (var "sleft") (var "sright")
                  ((string "Attempted to unify schema names ") ++ (Core.unName (var "name")) ++ (string " and ") ++ (Core.unName (var "name2"))
                    ++ (string " (") ++ var "comment" ++ (string ")"))))
              (var "bind" @@ var "name2" @@ var "sleft"))
            (var "bind" @@ var "name" @@ var "sright"))))]]) $
  Optionals.match (Lists.uncons $ var "constraints") (right (asTerm Substitution.idTypeSubst)) ("uc" ~> var "withConstraint" @@ (Pairs.first $ var "uc") @@ (Pairs.second $ var "uc"))

unifyTypeLists :: TypedTermDefinition (InferenceContext -> M.Map Name TypeScheme -> [Type] -> [Type] -> String -> Either UnificationError TypeSubst)
unifyTypeLists = define "unifyTypeLists" $
  doc "Unify two lists of types pairwise, producing a single substitution that satisfies every pair. The lists must have the same length; the comment is attached to each generated constraint for diagnostics." $
  "cx" ~> "schemaTypes" ~> "l" ~> "r" ~> "comment" ~>
  "toConstraint" <~ ("l" ~> "r" ~> Typing.typeConstraint (var "l") (var "r") (var "comment")) $
  unifyTypeConstraints @@ var "cx" @@ var "schemaTypes" @@ (Lists.zipWith (var "toConstraint") (var "l") (var "r"))

unifyTypes :: TypedTermDefinition (InferenceContext -> M.Map Name TypeScheme -> Type -> Type -> String -> Either UnificationError TypeSubst)
unifyTypes = define "unifyTypes" $
  doc "Unify two types, producing a substitution that makes them equal (or an error). The comment is attached to the generated constraint for diagnostics." $
  "cx" ~> "schemaTypes" ~> "l" ~> "r" ~> "comment" ~>
  unifyTypeConstraints @@ var "cx" @@ var "schemaTypes" @@ list [Typing.typeConstraint (var "l") (var "r") (var "comment")]

variableOccursInTerm :: TypedTermDefinition (Name -> Term -> Bool)
variableOccursInTerm = define "variableOccursInTerm" $
  doc "Determine whether a variable occurs free within a term." $
  "v" ~> "t" ~> Sets.member (var "v" :: TypedTerm Name) (Variables.freeVariablesInTerm @@ var "t")

variableOccursInType :: TypedTermDefinition (Name -> Type -> Bool)
variableOccursInType = define "variableOccursInType" $
  doc ("Determine whether a type variable appears within a type expression."
    <> "No distinction is made between free and bound type variables.") $
  "var" ~> "typ0" ~>
  "tryType" <~ ("b" ~> "typ" ~> cases _Type (Just (var "b")) [
    _Type_variable>>: "v" ~> Logic.or (var "b") (Core.equalName_ (var "v") (var "var"))]
    @@ var "typ") $
  Rewriting.foldOverType @@ Coders.traversalOrderPre @@ var "tryType" @@ false @@ var "typ0"
