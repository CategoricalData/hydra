module Hydra.Sources.Print.Error.Pg where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                   as Phantoms
import qualified Hydra.Sources.Kernel.Types.All            as KernelTypes
import           Prelude hiding ((++))

-- Additional imports
import           Hydra.Pg.Error.Model
import qualified Hydra.Sources.Error.Pg                    as ErrorPg
import qualified Hydra.Pg.Model                            as PG
import qualified Hydra.Sources.Pg.Model                    as PgModelSource


ns :: ModuleName
ns = ModuleName "hydra.pg.print.error"

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> [ModuleName "hydra.core.lib.strings", ModuleName "hydra.pg.error.model", ModuleName "hydra.pg.model"],
            moduleMetadata = descriptionMetadata (Just "String representations of hydra.pg.error.model types")}
  where
    definitions = [
      toDefinition invalidEdgeError,
      toDefinition invalidElementPropertyError,
      toDefinition invalidGraphEdgeError,
      toDefinition invalidGraphError,
      toDefinition invalidGraphVertexError,
      toDefinition invalidPropertyError,
      toDefinition invalidValueError,
      toDefinition invalidVertexError,
      toDefinition noSuchEdgeLabelError,
      toDefinition noSuchVertexLabelError,
      toDefinition wrongVertexLabelError]

invalidEdgeError :: TypedTermDefinition (InvalidEdgeError -> String)
invalidEdgeError = define "invalidEdgeError" $
  doc "Print an invalid edge error as a string" $
  "e" ~>
  match _InvalidEdgeError (var "e") Nothing [
    _InvalidEdgeError_id>>:
      ("v" ~> Strings.concat2 (string "invalid id: ") (invalidValueError @@ var "v")),
    _InvalidEdgeError_inVertexLabel>>:
      ("w" ~> Strings.concat2 (string "wrong in-vertex label: ") (wrongVertexLabelError @@ var "w")),
    _InvalidEdgeError_inVertexNotFound>>:
      ("_" ~> string "in-vertex not found"),
    _InvalidEdgeError_label>>:
      ("l" ~> noSuchEdgeLabelError @@ var "l"),
    _InvalidEdgeError_outVertexLabel>>:
      ("w" ~> Strings.concat2 (string "wrong out-vertex label: ") (wrongVertexLabelError @@ var "w")),
    _InvalidEdgeError_outVertexNotFound>>:
      ("_" ~> string "out-vertex not found"),
    _InvalidEdgeError_property>>:
      ("p" ~> invalidElementPropertyError @@ var "p")]

invalidElementPropertyError :: TypedTermDefinition (InvalidElementPropertyError -> String)
invalidElementPropertyError = define "invalidElementPropertyError" $
  doc "Print an invalid element property error as a string" $
  "e" ~> Strings.concat $ list [
    string "property ",
    unwrap PG._PropertyKey @@ (project _InvalidElementPropertyError _InvalidElementPropertyError_key @@ var "e"),
    string ": ",
    invalidPropertyError @@ (project _InvalidElementPropertyError _InvalidElementPropertyError_error @@ var "e")]

invalidGraphEdgeError :: TypedTermDefinition ((v -> String) -> InvalidGraphEdgeError v -> String)
invalidGraphEdgeError = define "invalidGraphEdgeError" $
  doc "Print an invalid graph edge error as a string, given a value printer" $
  "printValue" ~> "e" ~> Strings.concat $ list [
    string "edge ",
    var "printValue" @@ (project _InvalidGraphEdgeError _InvalidGraphEdgeError_id @@ var "e"),
    string ": ",
    invalidEdgeError @@ (project _InvalidGraphEdgeError _InvalidGraphEdgeError_error @@ var "e")]

invalidGraphError :: TypedTermDefinition ((v -> String) -> InvalidGraphError v -> String)
invalidGraphError = define "invalidGraphError" $
  doc "Print an invalid graph error as a string, given a value printer" $
  "printValue" ~> "e" ~>
  match _InvalidGraphError (var "e") Nothing [
    _InvalidGraphError_edge>>:
      ("ge" ~> invalidGraphEdgeError @@ var "printValue" @@ var "ge"),
    _InvalidGraphError_vertex>>:
      ("gv" ~> invalidGraphVertexError @@ var "printValue" @@ var "gv")]

invalidGraphVertexError :: TypedTermDefinition ((v -> String) -> InvalidGraphVertexError v -> String)
invalidGraphVertexError = define "invalidGraphVertexError" $
  doc "Print an invalid graph vertex error as a string, given a value printer" $
  "printValue" ~> "e" ~> Strings.concat $ list [
    string "vertex ",
    var "printValue" @@ (project _InvalidGraphVertexError _InvalidGraphVertexError_id @@ var "e"),
    string ": ",
    invalidVertexError @@ (project _InvalidGraphVertexError _InvalidGraphVertexError_error @@ var "e")]

invalidPropertyError :: TypedTermDefinition (InvalidPropertyError -> String)
invalidPropertyError = define "invalidPropertyError" $
  doc "Print an invalid property error as a string" $
  "e" ~>
  match _InvalidPropertyError (var "e") Nothing [
    _InvalidPropertyError_invalidValue>>:
      ("v" ~> Strings.concat2 (string "invalid value: ") (invalidValueError @@ var "v")),
    _InvalidPropertyError_missingRequired>>:
      ("k" ~> Strings.concat2 (string "missing required property: ") (unwrap PG._PropertyKey @@ var "k")),
    _InvalidPropertyError_unexpectedKey>>:
      ("k" ~> Strings.concat2 (string "unexpected property key: ") (unwrap PG._PropertyKey @@ var "k"))]

invalidValueError :: TypedTermDefinition (InvalidValueError -> String)
invalidValueError = define "invalidValueError" $
  doc "Print an invalid value error as a string" $
  "e" ~> Strings.concat $ list [
    string "expected ",
    project _InvalidValueError _InvalidValueError_expectedType @@ var "e",
    string ", got ",
    project _InvalidValueError _InvalidValueError_value @@ var "e"]

invalidVertexError :: TypedTermDefinition (InvalidVertexError -> String)
invalidVertexError = define "invalidVertexError" $
  doc "Print an invalid vertex error as a string" $
  "e" ~>
  match _InvalidVertexError (var "e") Nothing [
    _InvalidVertexError_id>>:
      ("v" ~> Strings.concat2 (string "invalid id: ") (invalidValueError @@ var "v")),
    _InvalidVertexError_label>>:
      ("l" ~> noSuchVertexLabelError @@ var "l"),
    _InvalidVertexError_property>>:
      ("p" ~> invalidElementPropertyError @@ var "p")]

noSuchEdgeLabelError :: TypedTermDefinition (NoSuchEdgeLabelError -> String)
noSuchEdgeLabelError = define "noSuchEdgeLabelError" $
  doc "Print a no-such-edge-label error as a string" $
  "e" ~> Strings.concat $ list [
    string "no such edge label: ",
    unwrap PG._EdgeLabel @@ (project _NoSuchEdgeLabelError _NoSuchEdgeLabelError_label @@ var "e")]

noSuchVertexLabelError :: TypedTermDefinition (NoSuchVertexLabelError -> String)
noSuchVertexLabelError = define "noSuchVertexLabelError" $
  doc "Print a no-such-vertex-label error as a string" $
  "e" ~> Strings.concat $ list [
    string "no such vertex label: ",
    unwrap PG._VertexLabel @@ (project _NoSuchVertexLabelError _NoSuchVertexLabelError_label @@ var "e")]

wrongVertexLabelError :: TypedTermDefinition (WrongVertexLabelError -> String)
wrongVertexLabelError = define "wrongVertexLabelError" $
  doc "Print a wrong-vertex-label error as a string" $
  "e" ~> Strings.concat $ list [
    string "expected vertex label ",
    unwrap PG._VertexLabel @@ (project _WrongVertexLabelError _WrongVertexLabelError_expected @@ var "e"),
    string ", got ",
    unwrap PG._VertexLabel @@ (project _WrongVertexLabelError _WrongVertexLabelError_actual @@ var "e")]
