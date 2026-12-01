{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Kernel.Terms.Predicates where

-- Standard imports for kernel terms modules
import Hydra.Kernel hiding (
  isComplexBinding,
  isComplexTerm,
  isComplexVariable,
  isEncodedTerm,
  isEncodedType,
  isEnumRowType,
  isEnumType,
  isNominalType,
  isSerializable,
  isSerializableByName,
  isSerializableType,
  isTrivialTerm,
  isType,
  isUnitTerm,
  isUnitType,
  typeDependencies)
import Hydra.Core.Overlay.Haskell.Libraries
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
import qualified Hydra.Core.Dsl.Lib.Functions as Functions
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
import           Prelude hiding ((++))
import qualified Data.Int                    as I
import qualified Data.List                   as L
import qualified Data.Map                    as M
import qualified Data.Set                    as S
import qualified Data.Maybe                  as Y

import qualified Hydra.Sources.Kernel.Terms.Arity        as Arity
import qualified Hydra.Sources.Kernel.Terms.Reflect      as Reflect
import qualified Hydra.Sources.Kernel.Terms.Rewriting    as Rewriting
import qualified Hydra.Sources.Kernel.Terms.Scoping      as Scoping
import qualified Hydra.Sources.Kernel.Terms.Strip        as Strip

import qualified Hydra.Sources.Kernel.Terms.Dependencies as Dependencies
import qualified Hydra.Sources.Kernel.Terms.Lexical     as Lexical


ns :: ModuleName
ns = ModuleName "hydra.core.predicates"

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModuleName ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([Arity.ns, Dependencies.ns, ModuleName "hydra.core.decode.model", Lexical.ns, Reflect.ns, Rewriting.ns, Scoping.ns, Strip.ns] L.++ kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just ("Type and term classification predicates"))}
  where
    definitions = [
      toDefinition isComplexBinding,
      toDefinition isComplexTerm,
      toDefinition isComplexVariable,
      toDefinition isEncodedTerm,
      toDefinition isEncodedType,
      toDefinition isEnumRowType,
      toDefinition isEnumType,
      toDefinition isNominalType,
      toDefinition isSerializable,
      toDefinition isSerializableByName,
      toDefinition isSerializableType,
      toDefinition isTrivialTerm,
      toDefinition isType,
      toDefinition isUnitTerm,
      toDefinition isUnitType,
      toDefinition typeDependencies]

isComplexBinding :: TypedTermDefinition (Graph -> Binding -> Bool)
isComplexBinding = define "isComplexBinding" $
  doc "Check if a binding needs to be treated as a function" $
  "tc" ~> "b" ~>
  "term" <~ Core.bindingTerm (var "b") $
  "mts" <~ Core.bindingTypeScheme (var "b") $
  -- Bindings without type schemes are complex (e.g., lifted case expressions)
  Optionals.match (var "mts")
    (isComplexTerm @@ var "tc" @@ var "term") $
    "ts" ~>
      -- Check if polymorphic
      "isPolymorphic" <~ Logic.not (Lists.isEmpty (Core.typeSchemeVariables $ var "ts")) $
      -- Check if non-nullary
      "isNonNullary" <~ Ordering.gt (Arity.typeArity @@ (Core.typeSchemeBody $ var "ts")) (int32 0) $
      -- Check if complex term
      "isComplex" <~ isComplexTerm @@ var "tc" @@ var "term" $
      Logic.or (Logic.or (var "isPolymorphic") (var "isNonNullary")) (var "isComplex")

isComplexTerm :: TypedTermDefinition (Graph -> Term -> Bool)
isComplexTerm = define "isComplexTerm" $
  doc "Check if a term needs to be treated as a function rather than a simple value" $
  "tc" ~> "t" ~>
  match _Term (var "t")
    (Just $
      -- Default: check if any subterm is complex
      Lists.foldl
        ("b" ~> "sub" ~> Logic.or (var "b") (isComplexTerm @@ var "tc" @@ var "sub"))
        (boolean False)
        (Rewriting.subterms @@ var "t")) [
    _Term_let>>: constant (boolean True),
    _Term_typeApplication>>: constant (boolean True),
    _Term_typeLambda>>: constant (boolean True),
    _Term_variable>>: "name" ~> isComplexVariable @@ var "tc" @@ var "name"]

isComplexVariable :: TypedTermDefinition (Graph -> Name -> Bool)
isComplexVariable = define "isComplexVariable" $
  doc "Check if a variable is bound to a complex term" $
  "tc" ~> "name" ~>
  -- Check if there's metadata for this variable (indicates complexity)
  "metaLookup" <~ Maps.lookup (var "name") (Graph.graphMetadata $ var "tc") $
  Logic.ifElse
    (Optionals.isGiven (var "metaLookup"))
    (boolean True)
    -- Lambda-bound variables are complex because they might be thunked
    (Logic.ifElse
      (Sets.member (var "name") (Graph.graphLambdaVariables $ var "tc"))
      (boolean True)
      -- Check if the variable is in the graph's bound types
      ("typeLookup" <~ Maps.lookup (var "name") (Graph.graphBoundTypes $ var "tc") $
       Optionals.match
         (var "typeLookup")
         -- Not in graphBoundTypes: fall through to graphPrimitives
         ("primLookup" <~ Maps.lookup (var "name") (Graph.graphPrimitives $ var "tc") $
          Optionals.match
            (var "primLookup")
            -- If not in graph at all, assume mutual recursion (complex)
            (boolean True)
            -- If a primitive, non-nullary iff type arity > 0
            ("prim" ~> Ordering.gt (Arity.typeSchemeArity @@ (Scoping.termSignatureToTypeScheme @@ (Packaging.primitiveDefinitionSignature $ Graph.primitiveDefinition (var "prim")))) (int32 0)))
         -- If in graph, check if the binding itself is non-nullary (a function).
         -- Non-nullary bindings are always complex (they take parameters).
         -- Nullary bindings are assumed non-complex from this check;
         -- their actual complexity will be determined by isComplexBinding
         -- at the reference site.
         ("ts" ~> Ordering.gt (Arity.typeSchemeArity @@ var "ts") (int32 0))))

isEncodedTerm :: TypedTermDefinition (Term -> Bool)
isEncodedTerm = define "isEncodedTerm" $
  doc "Determines whether a given term is an encoded term (meta-level term)" $
  "t" ~> match _Term (Strip.deannotateTerm @@ var "t") (Just false) [
    _Term_application>>: "a" ~>
      isEncodedTerm @@ (Core.applicationFunction (var "a")),
    _Term_inject>>: "i" ~>
      Equality.equal (string (unName _Term)) (Core.unName (Core.injectionTypeName (var "i")))]

isEncodedType :: TypedTermDefinition (Term -> Bool)
isEncodedType = define "isEncodedType" $
  doc "Determines whether a given term is an encoded type" $
  "t" ~> match _Term (Strip.deannotateTerm @@ var "t") (Just false) [
    _Term_application>>: "a" ~>
      isEncodedType @@ (Core.applicationFunction (var "a")),
    _Term_inject>>: "i" ~>
      Equality.equal (string (unName _Type)) (Core.unName (Core.injectionTypeName (var "i")))]

isEnumRowType :: TypedTermDefinition ([FieldType] -> Bool)
isEnumRowType = define "isEnumRowType" $
  doc "Check if a row type represents an enum (all fields are unit-typed)" $
  "rt" ~> Lists.foldl (reify2 Logic.and) true $
    Lists.map ("f" ~> isUnitType @@ (Strip.deannotateType @@ (Core.fieldTypeType (var "f")))) $
      var "rt"

isEnumType :: TypedTermDefinition (Type -> Bool)
isEnumType = define "isEnumType" $
  doc "Check if a type is an enum type" $
  "typ" ~>
  cases _Type (Just false) [
    _Type_union>>: "rt" ~> isEnumRowType @@ var "rt"]
  @@ (Strip.deannotateType @@ var "typ")

-- | Check whether a type is a nominal type definition (record, union, wrap, or forall wrapping one).
--   Type aliases (applications, functions, literal types, etc.) return false.
isNominalType :: TypedTermDefinition (Type -> Bool)
isNominalType = define "isNominalType" $
  doc "Check whether a type is a nominal type definition (record, union, wrap, or forall wrapping one). Type aliases (applications, functions, literal types, etc.) return false." $
  lambda "typ" $
    match _Type (Strip.deannotateType @@ var "typ")
      (Just false) [
      _Type_record>>: lambda "rt" $ true,
      _Type_union>>: lambda "rt" $ true,
      _Type_wrap>>: lambda "wt" $ true,
      _Type_forall>>: lambda "fa" $
        isNominalType @@ Core.forallTypeBody (var "fa")]

isSerializable :: TypedTermDefinition (InferenceContext -> Graph -> Binding -> Either Error Bool)
isSerializable = define "isSerializable" $
  doc "Check if an element is serializable (no function, effect, or void types in dependencies) (Either version)" $
  "cx" ~> "graph" ~> "el" ~>
  "variants" <~ ("typ" ~>
    Lists.map (asTerm Reflect.typeVariant) (Rewriting.foldOverType @@ Coders.traversalOrderPre @@
      ("m" ~> "t" ~> Lists.cons (var "t") (var "m")) @@ list ([] :: [TypedTerm Type]) @@ var "typ")) $
  Eithers.map
    ("deps" ~>
      "allVariants" <~ (Sets.fromList (Lists.concat (Lists.map (var "variants") (Maps.elems (var "deps" :: TypedTerm (M.Map Name Type))))) :: TypedTerm (S.Set TypeVariant)) $
      Logic.not (Logic.or
        (Sets.member Variants.typeVariantEffect (var "allVariants"))
        (Logic.or
          (Sets.member Variants.typeVariantFunction (var "allVariants"))
          (Sets.member Variants.typeVariantVoid (var "allVariants")))))
    (typeDependencies @@ var "cx" @@ var "graph" @@ false @@ (reify Functions.identity) @@ Core.bindingName (var "el"))

isSerializableByName :: TypedTermDefinition (InferenceContext -> Graph -> Name -> Either Error Bool)
isSerializableByName = define "isSerializableByName" $
  doc "Check if a type (by name) is serializable, resolving all type dependencies (no function, effect, or void types) (Either version)" $
  "cx" ~> "graph" ~> "name" ~>
  "variants" <~ ("typ" ~>
    Lists.map (asTerm Reflect.typeVariant) (Rewriting.foldOverType @@ Coders.traversalOrderPre @@
      ("m" ~> "t" ~> Lists.cons (var "t") (var "m")) @@ list ([] :: [TypedTerm Type]) @@ var "typ")) $
  Eithers.map
    ("deps" ~>
      "allVariants" <~ (Sets.fromList (Lists.concat (Lists.map (var "variants") (Maps.elems (var "deps" :: TypedTerm (M.Map Name Type))))) :: TypedTerm (S.Set TypeVariant)) $
      Logic.not (Logic.or
        (Sets.member Variants.typeVariantEffect (var "allVariants"))
        (Logic.or
          (Sets.member Variants.typeVariantFunction (var "allVariants"))
          (Sets.member Variants.typeVariantVoid (var "allVariants")))))
    (typeDependencies @@ var "cx" @@ var "graph" @@ false @@ (reify Functions.identity) @@ var "name")

isSerializableType :: TypedTermDefinition (Type -> Bool)
isSerializableType = define "isSerializableType" $
  doc "Check if a type is serializable (no function, effect, or void types in the type itself)" $
  "typ" ~>
  "allVariants" <~ Sets.fromList (Lists.map (asTerm Reflect.typeVariant)
    (Rewriting.foldOverType @@ Coders.traversalOrderPre @@
      ("m" ~> "t" ~> Lists.cons (var "t") (var "m")) @@ list ([] :: [TypedTerm Type]) @@ var "typ")) $
  Logic.not (Logic.or
    (Sets.member Variants.typeVariantEffect (var "allVariants"))
    (Logic.or
      (Sets.member Variants.typeVariantFunction (var "allVariants"))
      (Sets.member Variants.typeVariantVoid (var "allVariants"))))

isTrivialTerm :: TypedTermDefinition (Term -> Bool)
isTrivialTerm = define "isTrivialTerm" $
  doc "Check if a term is trivially cheap (no thunking needed)" $
  "t" ~>
  match _Term (Strip.deannotateTerm @@ var "t")
    (Just $ boolean False) [
    -- Literals are always trivial
    _Term_literal>>: constant (boolean True),
    -- Plain lambda-bound variables are trivial, but qualified names (element/primitive references
    -- like "hydra.core.lib.maps.empty") are calls, not just references, and are not trivial.
    _Term_variable>>: "nm" ~>
      Equality.equal (Lists.length (Strings.splitOn (string ".") (Core.unName (var "nm")))) (int32 1),
    -- Unit is trivial
    _Term_unit>>: constant (boolean True),
    -- Field projection on a trivial subterm is trivial (e.g. app.function)
    _Term_application>>: "app" ~>
      "fun" <~ Core.applicationFunction (var "app") $
      "arg" <~ Core.applicationArgument (var "app") $
      match _Term (var "fun") (Just $ boolean False) [
        -- record projection: trivial if the subject is trivial
        _Term_project>>: constant (isTrivialTerm @@ var "arg"),
        -- newtype unwrap: trivial if the subject is trivial
        _Term_unwrap>>: constant (isTrivialTerm @@ var "arg")],
    -- Maybe term (just x) where x is trivial; nothing is also trivial
    _Term_optional>>: "opt" ~>
      Optionals.match (var "opt") (boolean True) ("inner" ~> isTrivialTerm @@ var "inner"),
    -- Record construction is trivial if all field terms are trivial
    _Term_record>>: "rec" ~>
      Lists.foldl ("acc" ~> "fld" ~> Logic.and (var "acc") (isTrivialTerm @@ (Core.fieldTerm $ var "fld")))
        (boolean True) (Core.recordFields $ var "rec"),
    -- Wrap (newtype construction) is trivial if the inner term is trivial
    _Term_wrap>>: "wt" ~> isTrivialTerm @@ (Core.wrappedTermBody $ var "wt"),
    -- Type applications/lambdas: check the inner term
    _Term_typeApplication>>: "ta" ~> isTrivialTerm @@ (Core.typeApplicationTermBody $ var "ta"),
    _Term_typeLambda>>: "tl" ~> isTrivialTerm @@ (Core.typeLambdaBody $ var "tl")]

isType :: TypedTermDefinition (Type -> Bool)
isType = define "isType" $
  doc "Check whether a type is a type (always true for non-encoded types)" $
  "t" ~> match _Type (Strip.deannotateType @@ var "t") (Just false) [
    _Type_application>>: "a" ~>
      isType @@ (Core.applicationTypeFunction (var "a")),
    _Type_forall>>: "l" ~>
      isType @@ (Core.forallTypeBody (var "l")),
    _Type_union>>: "rt" ~> false,
    _Type_variable>>: "v" ~> Equality.equal (var "v") (Core.nameLift _Type)]

isUnitTerm :: TypedTermDefinition (Term -> Bool)
isUnitTerm = define "isUnitTerm" $
  doc "Check whether a term is the unit term" $
  "t" ~> match _Term (var "t") (Just false) [_Term_unit>>: constant true]

isUnitType :: TypedTermDefinition (Type -> Bool)
isUnitType = define "isUnitType" $
  doc "Check whether a type is the unit type" $
  "typ" ~> match _Type (var "typ") (Just false) [_Type_unit>>: constant true]

typeDependencies :: TypedTermDefinition (InferenceContext -> Graph -> Bool -> (Type -> Type) -> Name -> Either Error (M.Map Name Type))
typeDependencies = define "typeDependencies" $
  doc "Get all type dependencies for a given type name (Either version)" $
  "cx" ~> "graph" ~> "withSchema" ~> "transform" ~> "name" ~>
  "requireType" <~ ("name" ~>
    "cx1" <~ (var "cx") $
    Eithers.bind (Lexical.requireBinding @@ var "graph" @@ var "name") (
      "el" ~> Eithers.bimap ("_e" ~> Error.errorDecoding $ var "_e") ("_a" ~> var "_a")
          (decoderFor _Type @@ var "graph" @@ Core.bindingTerm (var "el")))) $
  "toPair" <~ ("name" ~>
    Eithers.map ("typ" ~> pair (var "name") (var "transform" @@ var "typ"))
      (var "requireType" @@ var "name")) $
  "deps" <~ ("seeds" ~> "names" ~>
    Logic.ifElse (Sets.isEmpty (var "seeds" :: TypedTerm (S.Set Name)))
      (right (var "names"))
      (Eithers.bind (Eithers.mapList (var "toPair") (Sets.toList (var "seeds" :: TypedTerm (S.Set Name)))) (
        "pairs" ~>
        "newNames" <~ Maps.union (var "names" :: TypedTerm (M.Map Name Type)) (Maps.fromList (var "pairs") :: TypedTerm (M.Map Name Type)) $
        "refs" <~ Lists.foldl (reify2 Sets.union) (Sets.empty :: TypedTerm (S.Set Name)) (Lists.map
          ("pair" ~> Dependencies.typeDependencyNames @@ var "withSchema" @@ Pairs.second (var "pair"))
          (var "pairs")) $
        "visited" <~ (Sets.fromList (Maps.keys (var "names" :: TypedTerm (M.Map Name Type))) :: TypedTerm (S.Set Name)) $
        "newSeeds" <~ (Sets.difference (var "refs") (var "visited") :: TypedTerm (S.Set Name)) $
        var "deps" @@ var "newSeeds" @@ var "newNames"))) $
  var "deps" @@ (Sets.singleton (var "name") :: TypedTerm (S.Set Name)) @@ (Maps.empty :: TypedTerm (M.Map Name Type))
