{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Kernel.Terms.Lexical where

-- Standard imports for kernel terms modules
import Hydra.Kernel hiding (buildGraph, chooseUniqueName, dereferenceSchemaType, dereferenceVariable, elementsToGraph, emptyGraph, emptyInferenceContext, fieldsOf, getField, graphToBindings, graphWithPrimitives, lookupBinding, lookupPrimitive, lookupTerm, matchEnum, matchRecord, matchUnion, matchUnitField, requireBinding, requirePrimitive, requirePrimitiveType, requireTerm, resolveTerm, stripAndDereferenceTerm, stripAndDereferenceTermEither)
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
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Literals     as MetaLiterals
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
import qualified Hydra.Core.Dsl.Util         as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants     as Variants
import qualified Hydra.Core.Dsl.Errors       as Error
import           Hydra.Sources.Kernel.Types.All
import           Prelude hiding ((++))
import qualified Data.Int                    as I
import qualified Data.List                   as L
import qualified Data.Map                    as M
import qualified Data.Set                    as S
import qualified Data.Maybe                  as Y


import qualified Hydra.Sources.Kernel.Terms.Scoping as Scoping
import qualified Hydra.Sources.Kernel.Terms.Print.Core as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Strip as Strip
import qualified Hydra.Sources.Kernel.Terms.Print.Errors as PrintError


ns :: ModuleName
ns = ModuleName "hydra.core.lexical"

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModuleName ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([Strip.ns, PrintCore.ns, PrintError.ns, Scoping.ns] L.++ kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just ("A module for lexical operations over graphs."))}
  where
    definitions = [
      toDefinition buildGraph,
      toDefinition chooseUniqueName,
      toDefinition dereferenceSchemaType,
      toDefinition dereferenceVariable,
      toDefinition elementsToGraph,
      toDefinition emptyGraph,
      toDefinition emptyInferenceContext,
      toDefinition fieldsOf,
      toDefinition getField,
      toDefinition graphToBindings,
      toDefinition graphWithPrimitives,
      toDefinition lookupBinding,
      toDefinition lookupPrimitive,
      toDefinition lookupTerm,
      toDefinition matchEnum,
      toDefinition matchRecord,
      toDefinition matchUnion,
      toDefinition matchUnitField,
      toDefinition requireBinding,
      toDefinition requirePrimitive,
      toDefinition requirePrimitiveType,
      toDefinition requireTerm,
      toDefinition resolveTerm,
      toDefinition stripAndDereferenceTerm,
      toDefinition stripAndDereferenceTermEither]

-- | Build a Graph from element bindings, environment, and primitives.
-- Construction-time shadowing: any bound term or type whose name matches a primitive is removed,
-- so primitives always take priority by construction.
buildGraph :: TypedTermDefinition ([Binding] -> M.Map Name (Maybe Term) -> M.Map Name Primitive -> Graph)
buildGraph = define "buildGraph" $
  doc "Build a Graph from element bindings, environment, and primitives" $
  "elements" ~> "environment" ~> "primitives" ~>
  -- boundTerms: element bindings (name -> term) merged with let-bound vars from environment (Just term)
  "elementTerms" <~ (Maps.fromList (Lists.map ("b" ~>
    pair (Core.bindingName (var "b")) (Core.bindingTerm (var "b"))) (var "elements")) :: TypedTerm (M.Map Name Term)) $
  -- Keep only entries whose value is Just, and strip the Just wrapper.
  "letTerms" <~ (Maps.fromList (Optionals.mapOptional
    ("kv" ~> Optionals.map ("t" ~> pair (Pairs.first $ var "kv") (var "t")) (Pairs.second $ var "kv"))
    (Maps.toList (var "environment" :: TypedTerm (M.Map Name (Maybe Term))))) :: TypedTerm (M.Map Name Term)) $
  "mergedTerms" <~ (Maps.union (var "elementTerms") (var "letTerms") :: TypedTerm (M.Map Name Term)) $
  -- Construction-time filter: any local binding (let-bound or element-bound)
  -- whose name collides with a primitive is dropped from the bindings map.
  -- The effective override order is therefore primitive > local binding for
  -- colliding names, even though the runtime lookup path at reduction would
  -- otherwise consult local bindings first. This is non-standard scoping —
  -- most ML-family languages let a local binding shadow a library symbol of
  -- the same name — and may be revisited. See
  -- https://github.com/CategoricalData/hydra/issues/435 for the discussion of
  -- whether to switch to standard "local binding wins" scoping and resolve the
  -- default-impl vs native-impl decision separately at primitive-registration
  -- time.
  "filteredTerms" <~ (Maps.filterWithKey ("k" ~> "_v" ~>
    Logic.not (Maps.member (var "k" :: TypedTerm Name) (var "primitives"))) (var "mergedTerms") :: TypedTerm (M.Map Name Term)) $
  -- boundTypes: extract bindingType from each element (preserving TypeScheme with constraints)
  "elementTypes" <~ (Maps.fromList (Optionals.givens (Lists.map ("b" ~>
    Optionals.map ("ts" ~> pair (Core.bindingName (var "b")) (var "ts"))
      (Core.bindingTypeScheme (var "b"))) (var "elements"))) :: TypedTerm (M.Map Name TypeScheme)) $
  "filteredTypes" <~ (Maps.filterWithKey ("k" ~> "_v" ~>
    Logic.not (Maps.member (var "k" :: TypedTerm Name) (var "primitives"))) (var "elementTypes") :: TypedTerm (M.Map Name TypeScheme)) $
  Graph.graph
    (var "filteredTerms")
    (var "filteredTypes")
    Maps.empty
    (Sets.fromList (Maps.keys (Maps.filter ("mt" ~> Optionals.isNone (var "mt")) (var "environment"))))
    Maps.empty
    (var "primitives")
    Maps.empty
    Sets.empty

chooseUniqueName :: TypedTermDefinition (S.Set Name -> Name -> Name)
chooseUniqueName = define "chooseUniqueName" $
  doc "Pick a name that does not collide with a reserved set, by appending a numeric suffix to the requested name when necessary" $
  "reserved" ~> "name" ~>
  "tryName" <~ ("index" ~>
    "candidate" <~ Logic.ifElse (Equality.equal (var "index") (int32 1))
      (var "name")
      (Core.name $ (Core.unName (var "name") ++ Literals.printInt32 (var "index"))) $
    Logic.ifElse (Sets.member (var "candidate" :: TypedTerm Name) (var "reserved"))
      (var "tryName" @@ (Math.add (var "index") (int32 1)))
      (var "candidate")) $
  var "tryName" @@ (int32 1)

dereferenceSchemaType :: TypedTermDefinition (Name -> M.Map Name TypeScheme -> Either Error (Maybe TypeScheme))
dereferenceSchemaType = define "dereferenceSchemaType" $
  doc "Resolve a schema type through a chain of zero or more typedefs, failing if the typedefs form a cycle" $
  "name" ~> "types" ~>
  "go" <~ ("visited" ~> "n" ~>
    Logic.ifElse (Sets.member (var "n" :: TypedTerm Name) (var "visited"))
      (left (Error.errorResolution $ Error.resolutionErrorOther $ Error.otherResolutionError (Strings.concat2 (string "cyclic reference through ") (Core.unName (var "n")))))
      (Optionals.match (Maps.lookup (var "n" :: TypedTerm Name) (var "types"))
        (right nothing)
        ("ts" ~>
          "visited'" <~ Sets.insert (var "n" :: TypedTerm Name) (var "visited") $
          "forType" <~ ("t" ~> match _Type (var "t")
            (Just (right (just (Core.typeScheme (list ([] :: [TypedTerm Name])) (var "t") Maps.empty)))) [
            _Type_annotated>>: "at" ~> var "forType" @@ (Core.annotatedTypeBody (var "at")),
            _Type_forall>>: "ft" ~> Eithers.map
              ("mts" ~> Optionals.map
                ("ts1" ~> Core.typeScheme
                  -- Note: no alpha-renaming of type variables
                  (Lists.cons (Core.forallTypeParameter (var "ft")) (Core.typeSchemeVariables (var "ts1")))
                  (Core.typeSchemeBody (var "ts1"))
                  (Core.typeSchemeConstraints (var "ts1")))
                (var "mts"))
              (var "forType" @@ (Core.forallTypeBody (var "ft"))),
            _Type_variable>>: "v" ~> var "go" @@ var "visited'" @@ var "v"]) $
          Eithers.map
            ("mts2" ~> Optionals.map
              ("ts2" ~> Core.typeScheme
                -- Note: no alpha-renaming of type variables
                (Lists.concat2 (Core.typeSchemeVariables (var "ts")) (Core.typeSchemeVariables (var "ts2")))
                (Core.typeSchemeBody (var "ts2"))
                (Core.typeSchemeConstraints (var "ts2")))
              (var "mts2"))
            (var "forType" @@ (Core.typeSchemeBody (var "ts")))))) $
  var "go" @@ (Sets.empty :: TypedTerm (S.Set Name)) @@ var "name"


dereferenceVariable :: TypedTermDefinition (Graph -> Name -> Either Error Binding)
dereferenceVariable = define "dereferenceVariable" $
  doc "Look up a binding by name in a graph, returning Either an error or the binding" $
  "graph" ~> "name" ~>
  Optionals.match (lookupBinding @@ var "graph" @@ var "name") (left (Error.errorResolution $ Error.resolutionErrorNoSuchBinding $ Error.noSuchBindingError (var "name"))) right_

elementsToGraph :: TypedTermDefinition (Graph -> M.Map Name TypeScheme -> [Binding] -> Graph)
elementsToGraph = define "elementsToGraph" $
  doc "Create a graph from a parent graph, schema types, and list of element bindings" $
  "parent" ~> "schemaTypes" ~> "elements" ~>
  "prims" <~ Graph.graphPrimitives (var "parent") $
  "g" <~ (buildGraph @@ var "elements" @@ Maps.empty @@ var "prims") $
  Graph.graphWithSchemaTypes (var "g") (var "schemaTypes")

emptyGraph :: TypedTermDefinition Graph
emptyGraph = define "emptyGraph" $
  doc "An empty graph; no elements, no primitives, no schema." $
  Graph.emptyGraph

emptyInferenceContext :: TypedTermDefinition InferenceContext
emptyInferenceContext = define "emptyInferenceContext" $
  doc "An empty inference context; fresh-variable counter at zero and empty trace." $
  Typing.inferenceContext (MetaLiterals.int32 0) (list ([] :: [TypedTerm SubtermStep]))

fieldsOf :: TypedTermDefinition (Type -> [FieldType])
fieldsOf = define "fieldsOf" $
  doc "Extract the fields of a record or union type" $
  "t" ~>
  "stripped" <~ Strip.deannotateType @@ var "t" $
  match _Type (var "stripped")
    (Just (list ([] :: [TypedTerm FieldType]))) [
    _Type_forall>>: "forallType" ~> fieldsOf @@ (Core.forallTypeBody (var "forallType")),
    _Type_record>>: "rt" ~> var "rt",
    _Type_union>>: "rt" ~> var "rt"]

formatError :: TypedTerm (Error -> String)
formatError = "e" ~> PrintError.error_ @@ var "e"

getField :: TypedTermDefinition (M.Map Name Term -> Name -> (Term -> Either Error b) -> Either Error b)
getField = define "getField" $
  doc "Look up a field by name in a record's field map and decode its value, failing if the field is missing" $
  "m" ~> "fname" ~> "decode" ~>
  Optionals.match (Maps.lookup (var "fname" :: TypedTerm Name) (var "m")) (left (Error.errorResolution $ Error.resolutionErrorNoMatchingField $ Error.noMatchingFieldError (var "fname"))) (var "decode")

graphToBindings :: TypedTermDefinition (Graph -> [Binding])
graphToBindings = define "graphToBindings" $
  doc "Reconstruct a list of Bindings from a Graph's boundTerms and boundTypes" $
  "g" ~>
  Lists.map ("p" ~>
    "name" <~ Pairs.first (var "p") $
    "term" <~ Pairs.second (var "p") $
    Core.binding (var "name") (var "term")
      (Maps.lookup (var "name" :: TypedTerm Name) (Graph.graphBoundTypes (var "g"))))
    (Maps.toList (Graph.graphBoundTerms (var "g")))

graphWithPrimitives :: TypedTermDefinition ([Primitive] -> [Primitive] -> Graph)
graphWithPrimitives = define "graphWithPrimitives" $
  doc "Build a graph with primitives assembled from built-in and user-provided lists. User-provided primitives shadow built-in ones." $
  "builtIn" ~> "userProvided" ~>
  "toMap" <~ ("ps" ~> (Maps.fromList (Lists.map ("p" ~>
    pair (Packaging.primitiveDefinitionName $ Graph.primitiveDefinition (var "p")) (var "p")) (var "ps")) :: TypedTerm (M.Map Name Primitive))) $
  "prims" <~ (Maps.union (var "toMap" @@ var "userProvided") (var "toMap" @@ var "builtIn") :: TypedTerm (M.Map Name Primitive)) $
  buildGraph @@ list ([] :: [TypedTerm Binding]) @@ (Maps.empty :: TypedTerm (M.Map Name (Maybe Term))) @@ var "prims"

lookupBinding :: TypedTermDefinition (Graph -> Name -> Maybe Binding)
lookupBinding = define "lookupBinding" $
  doc "Look up a binding in a graph by name" $
  "graph" ~> "name" ~>
  Optionals.map
    ("term" ~> Core.binding (var "name") (var "term")
      (Maps.lookup (var "name" :: TypedTerm Name) (Graph.graphBoundTypes (var "graph"))))
    (Maps.lookup (var "name" :: TypedTerm Name) (Graph.graphBoundTerms (var "graph")))

lookupPrimitive :: TypedTermDefinition (Graph -> Name -> Maybe Primitive)
lookupPrimitive = define "lookupPrimitive" $
  doc "Look up a primitive function in a graph by name" $
  "graph" ~> "name" ~>
  Maps.lookup (var "name" :: TypedTerm Name) (Graph.graphPrimitives (var "graph"))

lookupTerm :: TypedTermDefinition (Graph -> Name -> Maybe Term)
lookupTerm = define "lookupTerm" $
  doc "Look up a term by name in a graph" $
  "graph" ~> "name" ~>
  Maps.lookup (var "name" :: TypedTerm Name) (Graph.graphBoundTerms (var "graph"))

matchEnum :: TypedTermDefinition (Graph -> Name -> [(Name, b)] -> Term -> Either Error b)
matchEnum = define "matchEnum" $
  doc "Match a term against an enum type, dispatching on the variant name to a value from the supplied list" $
  "graph" ~> "tname" ~> "pairs" ~>
  matchUnion @@ var "graph" @@ var "tname" @@ (Lists.map ("pair" ~>
    matchUnitField @@ (Pairs.first (var "pair")) @@ (Pairs.second (var "pair"))) (var "pairs"))

matchRecord :: TypedTermDefinition (Graph -> (M.Map Name Term -> Either Error b) -> Term -> Either Error b)
matchRecord = define "matchRecord" $
  doc "Match a term against a record type and decode its fields, failing if the term is not a record" $
  "graph" ~> "decode" ~> "term" ~>
  "stripped" <~ Strip.deannotateAndDetypeTerm @@ var "term" $
  match _Term (var "stripped")
    (Just (left (Error.errorResolution $ Error.resolutionErrorUnexpectedShape $ Error.unexpectedShapeError (string "record") (PrintCore.term @@ var "term")))) [
    _Term_record>>: "record" ~> var "decode" @@
      (Maps.fromList (Lists.map
        ("field" ~> pair (Core.fieldName (var "field")) (Core.fieldTerm (var "field")))
        (Core.recordFields (var "record"))) :: TypedTerm (M.Map Name Term))]

-- The `forall b.` (with no constraint) exists only to bring `b` into scope for an in-body
-- `:: TypedTerm (M.Map ... b)` annotation, needed now that the generated `Hydra.Core.Dsl.Lib.Maps`
-- requires the map type to be pinned. See #467.
matchUnion :: forall b. TypedTermDefinition (Graph -> Name -> [(Name, Term -> Either Error b)] -> Term -> Either Error b)
matchUnion = define "matchUnion" $
  doc "Match a term against a union type, dispatching on the injected variant to the appropriate decoder. Variable terms are dereferenced through the graph before matching; a cycle of variable references is an error." $
  "graph" ~> "tname" ~> "pairs" ~> "term" ~>
  "mapping" <~ (Maps.fromList (var "pairs") :: TypedTerm (M.Map Name (Term -> Either Error b))) $
  "go" <~ ("visited" ~> "t" ~>
    "stripped" <~ Strip.deannotateAndDetypeTerm @@ var "t" $
    match _Term (var "stripped")
      (Just (left (Error.errorResolution $ Error.resolutionErrorUnexpectedShape $ Error.unexpectedShapeError (Strings.concat2 (string "injection for type ") (Core.unName (var "tname"))) (PrintCore.term @@ var "stripped")))) [
      _Term_variable>>: "name" ~>
        Logic.ifElse (Sets.member (var "name" :: TypedTerm Name) (var "visited"))
          (left (Error.errorResolution $ Error.resolutionErrorOther $ Error.otherResolutionError (Strings.concat2 (string "cyclic reference through ") (Core.unName (var "name")))))
          ("el" <<~ requireBinding @@ var "graph" @@ var "name" $
           var "go" @@ (Sets.insert (var "name" :: TypedTerm Name) (var "visited")) @@ (Core.bindingTerm (var "el"))),
      _Term_inject>>: "injection" ~>
        "exp" <~ (
          "fname" <~ Core.fieldName (Core.injectionField (var "injection")) $
          "val" <~ Core.fieldTerm (Core.injectionField (var "injection")) $
          Optionals.match (Maps.lookup (var "fname" :: TypedTerm Name) (var "mapping")) (left (Error.errorResolution $ Error.resolutionErrorNoMatchingField $ Error.noMatchingFieldError (var "fname"))) ("f" ~> var "f" @@ var "val")) $
        Logic.ifElse (Core.equalName_ (Core.injectionTypeName (var "injection")) (var "tname"))
          (var "exp")
          (left (Error.errorResolution $ Error.resolutionErrorUnexpectedShape $ Error.unexpectedShapeError (Strings.concat2 (string "injection for type ") (Core.unName (var "tname"))) (PrintCore.term @@ var "t")))]) $
  var "go" @@ (Sets.empty :: TypedTerm (S.Set Name)) @@ var "term"

matchUnitField :: TypedTermDefinition (Name -> y -> (Name, x -> Either Error y))
matchUnitField = define "matchUnitField" $
  doc "Build a (fieldName, decoder) pair for a unit-valued union variant: the decoder ignores its argument and returns a fixed value" $
  "fname" ~> "x" ~> pair (var "fname") ("ignored" ~> right (var "x"))

requireBinding :: TypedTermDefinition (Graph -> Name -> Either Error Binding)
requireBinding = define "requireBinding" $
  doc "Look up a binding in a graph by name, failing with a list of available names if it is not found" $
  "graph" ~> "name" ~>
  "showAll" <~ false $
  "ellipsis" <~ ("strings" ~>
    Logic.ifElse (Logic.and (Ordering.gt (Lists.length (var "strings")) (int32 3)) (Logic.not (var "showAll")))
      (Lists.concat2 (Lists.take (int32 3) (var "strings")) (list [string "..."]))
      (var "strings")) $
  "errMsg" <~ (
    (string "no such element: ") ++ (Core.unName (var "name")) ++
    (string ". Available elements: {") ++
    (Strings.join (string ", ") (var "ellipsis" @@ (Lists.map (reify Core.unName) (Maps.keys (Graph.graphBoundTerms (var "graph")))))) ++
    (string "}")) $
  Optionals.match (lookupBinding @@ var "graph" @@ var "name") (left (Error.errorResolution $ Error.resolutionErrorOther $ Error.otherResolutionError (var "errMsg"))) (reify right)

requirePrimitive :: TypedTermDefinition (Graph -> Name -> Either Error Primitive)
requirePrimitive = define "requirePrimitive" $
  doc "Look up a primitive in a graph by name, failing if it is not registered" $
  "graph" ~> "name" ~>
  Optionals.match (lookupPrimitive @@ var "graph" @@ var "name") (left (Error.errorResolution $ Error.resolutionErrorNoSuchPrimitive $ Error.noSuchPrimitiveError (var "name"))) (reify right)

requirePrimitiveType :: TypedTermDefinition (Graph -> Name -> Either Error TypeScheme)
requirePrimitiveType = define "requirePrimitiveType" $
  doc "Look up a primitive's type scheme in a graph by name, failing if the primitive is not registered" $
  "tx" ~> "name" ~>
  -- Look up the primitive directly and extract its type, avoiding O(p) map reconstruction.
  "mts" <~ Optionals.map ("_p" ~> Scoping.termSignatureToTypeScheme @@ (Packaging.primitiveDefinitionSignature $ Graph.primitiveDefinition (var "_p")))
    (Maps.lookup (var "name" :: TypedTerm Name) (Graph.graphPrimitives $ var "tx")) $
  optCases (var "mts")
    (left (Error.errorResolution $ Error.resolutionErrorNoSuchPrimitive $ Error.noSuchPrimitiveError (var "name")))
    ("ts" ~> right $ var "ts")

requireTerm :: TypedTermDefinition (Graph -> Name -> Either Error Term)
requireTerm = define "requireTerm" $
  doc "Resolve a name to a term in the graph, following variable references, and fail if the name is not bound or the references form a cycle" $
  "graph" ~> "name" ~>
  Eithers.bind (resolveTerm @@ var "graph" @@ var "name")
    ("mt" ~> Optionals.match (var "mt") (left (Error.errorResolution $ Error.resolutionErrorNoSuchBinding $ Error.noSuchBindingError (var "name"))) (reify right))

resolveTerm :: TypedTermDefinition (Graph -> Name -> Either Error (Maybe Term))
resolveTerm = define "resolveTerm" $
  doc "TODO: distinguish between lambda-bound and let-bound variables" $
  "graph" ~> "name" ~>
  "go" <~ ("visited" ~> "n" ~>
    Logic.ifElse (Sets.member (var "n" :: TypedTerm Name) (var "visited"))
      (left (Error.errorResolution $ Error.resolutionErrorOther $ Error.otherResolutionError (Strings.concat2 (string "cyclic reference through ") (Core.unName (var "n")))))
      (Optionals.match (lookupTerm @@ var "graph" @@ var "n")
        (right nothing)
        ("term" ~>
          "stripped" <~ Strip.deannotateTerm @@ var "term" $
          match _Term (var "stripped")
            (Just (right (just (var "term")))) [
            _Term_variable>>: "name'" ~> var "go" @@ (Sets.insert (var "n" :: TypedTerm Name) (var "visited")) @@ var "name'"]))) $
  var "go" @@ (Sets.empty :: TypedTerm (S.Set Name)) @@ var "name"

stripAndDereferenceTerm :: TypedTermDefinition (Graph -> Term -> Either Error Term)
stripAndDereferenceTerm = define "stripAndDereferenceTerm" $
  doc "Strip annotations and type lambdas/applications from a term, then follow variable references through the graph until a non-variable term is reached; a cycle of variable references is an error" $
  "graph" ~> "term" ~>
  "go" <~ ("visited" ~> "t" ~>
    "stripped" <~ Strip.deannotateAndDetypeTerm @@ var "t" $
    match _Term (var "stripped")
      (Just (right (var "stripped"))) [
      _Term_variable>>: "v" ~>
        Logic.ifElse (Sets.member (var "v" :: TypedTerm Name) (var "visited"))
          (left (Error.errorResolution $ Error.resolutionErrorOther $ Error.otherResolutionError (Strings.concat2 (string "cyclic reference through ") (Core.unName (var "v")))))
          (Eithers.bind (requireTerm @@ var "graph" @@ var "v") (
            "t'" ~> var "go" @@ (Sets.insert (var "v" :: TypedTerm Name) (var "visited")) @@ var "t'"))]) $
  var "go" @@ (Sets.empty :: TypedTerm (S.Set Name)) @@ var "term"

stripAndDereferenceTermEither :: TypedTermDefinition (Graph -> Term -> Either Error Term)
stripAndDereferenceTermEither = define "stripAndDereferenceTermEither" $
  doc "Strip annotations and dereference variables, returning Either an error or the resolved term; a cycle of variable references is an error" $
  "graph" ~> "term" ~>
  "go" <~ ("visited" ~> "t" ~>
    "stripped" <~ Strip.deannotateAndDetypeTerm @@ var "t" $
    match _Term (var "stripped")
      (Just (right (var "stripped"))) [
      _Term_variable>>: "v" ~>
        Logic.ifElse (Sets.member (var "v" :: TypedTerm Name) (var "visited"))
          (left (Error.errorResolution $ Error.resolutionErrorOther $ Error.otherResolutionError (Strings.concat2 (string "cyclic reference through ") (Core.unName (var "v")))))
          (Eithers.either
            left_  -- propagate error
            ("binding" ~> var "go" @@ (Sets.insert (var "v" :: TypedTerm Name) (var "visited")) @@ (Core.bindingTerm (var "binding")))
            (dereferenceVariable @@ var "graph" @@ var "v"))]) $
  var "go" @@ (Sets.empty :: TypedTerm (S.Set Name)) @@ var "term"


