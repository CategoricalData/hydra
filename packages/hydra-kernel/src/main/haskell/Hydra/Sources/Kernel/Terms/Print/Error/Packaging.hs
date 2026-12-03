module Hydra.Sources.Kernel.Terms.Print.Error.Packaging where

-- Standard imports for kernel terms modules
import Hydra.Kernel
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
import qualified Hydra.Core.Dsl.Error.Packaging   as ErrorPackaging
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
import           Hydra.Sources.Kernel.Types.All
import           Prelude hiding ((++))
import qualified Data.Int                    as I
import qualified Data.List                   as L
import qualified Data.Map                    as M
import qualified Data.Set                    as S
import qualified Data.Maybe                  as Y

import qualified Hydra.Sources.Kernel.Terms.Print.Util as PrintUtil
import Hydra.Core.Error.Packaging


ns :: ModuleName
ns = ModuleName "hydra.core.print.error.packaging"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([PrintUtil.ns] L.++ kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just "String representations of hydra.core.error.packaging types")}
  where
   definitions = [
     toDefinition conflictingModuleNameError,
     toDefinition conflictingVariantNameError,
     toDefinition definitionNotInModuleNameError,
     toDefinition definitionsOutOfOrderError,
     toDefinition duplicateDefinitionNameError,
     toDefinition duplicateModuleNameError,
     toDefinition invalidDefinitionNameError,
     toDefinition invalidModuleError,
     toDefinition invalidModuleNameConventionError,
     toDefinition invalidPackageError,
     toDefinition invalidPackageNameError,
     toDefinition missingDocumentationError,
     toDefinition moduleInMultiplePackagesError,
     toDefinition nestedModuleNameError,
     toDefinition parameterNameMismatchError,
     toDefinition undeclaredDependencyError,
     toDefinition unnamedPrimitiveParameterError]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

conflictingModuleNameError :: TypedTermDefinition (ConflictingModuleNameError -> String)
conflictingModuleNameError = define "conflictingModuleNameError" $
  doc "Print a conflicting module name error as a string" $
  "e" ~> Strings.concat $ list [
    string "module names conflict when mapped to target language path: ",
    Packaging.unModuleName $ project _ConflictingModuleNameError _ConflictingModuleNameError_first @@ var "e",
    string " vs ",
    Packaging.unModuleName $ project _ConflictingModuleNameError _ConflictingModuleNameError_second @@ var "e"]

conflictingVariantNameError :: TypedTermDefinition (ConflictingVariantNameError -> String)
conflictingVariantNameError = define "conflictingVariantNameError" $
  doc "Print a conflicting variant name error as a string" $
  "e" ~> Strings.concat $ list [
    string "in module ",
    Packaging.unModuleName $ project _ConflictingVariantNameError _ConflictingVariantNameError_moduleName @@ var "e",
    string ": variant ",
    Core.unName $ project _ConflictingVariantNameError _ConflictingVariantNameError_variantName @@ var "e",
    string " of type ",
    Core.unName $ project _ConflictingVariantNameError _ConflictingVariantNameError_typeName @@ var "e",
    string " produces constructor name ",
    Core.unName $ project _ConflictingVariantNameError _ConflictingVariantNameError_conflictingName @@ var "e",
    string " which conflicts with another type definition"]

definitionNotInModuleNameError :: TypedTermDefinition (DefinitionNotInModuleNameError -> String)
definitionNotInModuleNameError = define "definitionNotInModuleNameError" $
  doc "Print a definition-not-in-module-namespace error as a string" $
  "e" ~> Strings.concat $ list [
    string "definition ",
    Core.unName $ project _DefinitionNotInModuleNameError _DefinitionNotInModuleNameError_name @@ var "e",
    string " is not in module name ",
    Packaging.unModuleName $ project _DefinitionNotInModuleNameError _DefinitionNotInModuleNameError_moduleName @@ var "e"]

definitionsOutOfOrderError :: TypedTermDefinition (DefinitionsOutOfOrderError -> String)
definitionsOutOfOrderError = define "definitionsOutOfOrderError" $
  doc "Print a definitions-out-of-order error as a string" $
  "e" ~> Strings.concat $ list [
    string "in module ",
    Packaging.unModuleName $ project _DefinitionsOutOfOrderError _DefinitionsOutOfOrderError_moduleName @@ var "e",
    string ": definitions out of order: ",
    Core.unName $ project _DefinitionsOutOfOrderError _DefinitionsOutOfOrderError_precedingName @@ var "e",
    string " precedes ",
    Core.unName $ project _DefinitionsOutOfOrderError _DefinitionsOutOfOrderError_followingName @@ var "e"]

duplicateDefinitionNameError :: TypedTermDefinition (DuplicateDefinitionNameError -> String)
duplicateDefinitionNameError = define "duplicateDefinitionNameError" $
  doc "Print a duplicate definition name error as a string" $
  "e" ~> Strings.concat $ list [
    string "in module ",
    Packaging.unModuleName $ project _DuplicateDefinitionNameError _DuplicateDefinitionNameError_moduleName @@ var "e",
    string ": duplicate definition name ",
    Core.unName $ project _DuplicateDefinitionNameError _DuplicateDefinitionNameError_name @@ var "e"]

duplicateModuleNameError :: TypedTermDefinition (DuplicateModuleNameError -> String)
duplicateModuleNameError = define "duplicateModuleNameError" $
  doc "Print a duplicate module name error as a string" $
  "e" ~> Strings.concat $ list [
    string "duplicate module name ",
    Packaging.unModuleName $ project _DuplicateModuleNameError _DuplicateModuleNameError_moduleName @@ var "e"]

invalidDefinitionNameError :: TypedTermDefinition (InvalidDefinitionNameError -> String)
invalidDefinitionNameError = define "invalidDefinitionNameError" $
  doc "Print an invalid definition name error as a string" $
  "e" ~> Strings.concat $ list [
    string "in module ",
    Packaging.unModuleName $ project _InvalidDefinitionNameError _InvalidDefinitionNameError_moduleName @@ var "e",
    string ": definition ",
    Core.unName $ project _InvalidDefinitionNameError _InvalidDefinitionNameError_name @@ var "e",
    string " does not match expected ",
    PrintUtil.caseConvention @@ (project _InvalidDefinitionNameError _InvalidDefinitionNameError_expectedConvention @@ var "e")]

invalidModuleError :: TypedTermDefinition (InvalidModuleError -> String)
invalidModuleError = define "invalidModuleError" $
  doc "Print an invalid module error as a string" $
  "e" ~> Strings.concat2 (string "invalid module: ") $
    match _InvalidModuleError (var "e") Nothing [
      _InvalidModuleError_conflictingVariantName>>: conflictingVariantNameError,
      _InvalidModuleError_definitionNotInModuleName>>: definitionNotInModuleNameError,
      _InvalidModuleError_definitionsOutOfOrder>>: definitionsOutOfOrderError,
      _InvalidModuleError_duplicateDefinitionName>>: duplicateDefinitionNameError,
      _InvalidModuleError_invalidDefinitionName>>: invalidDefinitionNameError,
      _InvalidModuleError_invalidModuleNameConvention>>: invalidModuleNameConventionError,
      _InvalidModuleError_missingDocumentation>>: missingDocumentationError,
      _InvalidModuleError_parameterNameMismatch>>: parameterNameMismatchError,
      _InvalidModuleError_unnamedPrimitiveParameter>>: unnamedPrimitiveParameterError]

invalidModuleNameConventionError :: TypedTermDefinition (InvalidModuleNameConventionError -> String)
invalidModuleNameConventionError = define "invalidModuleNameConventionError" $
  doc "Print an invalid module name convention error as a string" $
  "e" ~> Strings.concat $ list [
    string "module name ",
    Packaging.unModuleName $ project _InvalidModuleNameConventionError _InvalidModuleNameConventionError_moduleName @@ var "e",
    string " does not match the dotted-camelCase naming convention"]

invalidPackageError :: TypedTermDefinition (InvalidPackageError -> String)
invalidPackageError = define "invalidPackageError" $
  doc "Print an invalid package error as a string" $
  "e" ~> Strings.concat2 (string "invalid package: ") $
    match _InvalidPackageError (var "e") Nothing [
      _InvalidPackageError_conflictingModuleName>>: conflictingModuleNameError,
      _InvalidPackageError_duplicateModuleName>>: duplicateModuleNameError,
      _InvalidPackageError_invalidModule>>: invalidModuleError,
      _InvalidPackageError_invalidPackageName>>: invalidPackageNameError,
      _InvalidPackageError_moduleInMultiplePackages>>: moduleInMultiplePackagesError,
      _InvalidPackageError_nestedModuleName>>: nestedModuleNameError,
      _InvalidPackageError_undeclaredDependency>>: undeclaredDependencyError]

invalidPackageNameError :: TypedTermDefinition (InvalidPackageNameError -> String)
invalidPackageNameError = define "invalidPackageNameError" $
  doc "Print an invalid package name error as a string" $
  "e" ~> Strings.concat $ list [
    string "package name ",
    Packaging.unPackageName $ project _InvalidPackageNameError _InvalidPackageNameError_packageName @@ var "e",
    string " does not match the hyphen-separated lowercase naming convention"]

missingDocumentationError :: TypedTermDefinition (MissingDocumentationError -> String)
missingDocumentationError = define "missingDocumentationError" $
  doc "Print a missing documentation error as a string" $
  "e" ~> Strings.concat $ list [
    string "in module ",
    Packaging.unModuleName $ project _MissingDocumentationError _MissingDocumentationError_moduleName @@ var "e",
    string ": definition ",
    Core.unName $ project _MissingDocumentationError _MissingDocumentationError_name @@ var "e",
    string " lacks a description annotation"]

moduleInMultiplePackagesError :: TypedTermDefinition (ModuleInMultiplePackagesError -> String)
moduleInMultiplePackagesError = define "moduleInMultiplePackagesError" $
  doc "Print a module-in-multiple-packages error as a string" $
  "e" ~> Strings.concat $ list [
    string "module name ",
    Packaging.unModuleName $ project _ModuleInMultiplePackagesError _ModuleInMultiplePackagesError_moduleName @@ var "e",
    string " is declared by more than one package: ",
    Packaging.unPackageName $ project _ModuleInMultiplePackagesError _ModuleInMultiplePackagesError_firstPackage @@ var "e",
    string " vs ",
    Packaging.unPackageName $ project _ModuleInMultiplePackagesError _ModuleInMultiplePackagesError_secondPackage @@ var "e"]

nestedModuleNameError :: TypedTermDefinition (NestedModuleNameError -> String)
nestedModuleNameError = define "nestedModuleNameError" $
  doc "Print a nested module name error as a string" $
  "e" ~> Strings.concat $ list [
    string "module name ",
    Packaging.unModuleName $ project _NestedModuleNameError _NestedModuleNameError_outer @@ var "e",
    string " is a strict dotted-prefix of module name ",
    Packaging.unModuleName $ project _NestedModuleNameError _NestedModuleNameError_inner @@ var "e"]

parameterNameMismatchError :: TypedTermDefinition (ParameterNameMismatchError -> String)
parameterNameMismatchError = define "parameterNameMismatchError" $
  doc "Print a parameter name mismatch error as a string" $
  "e" ~> Strings.concat $ list [
    string "in module ",
    Packaging.unModuleName $ project _ParameterNameMismatchError _ParameterNameMismatchError_moduleName @@ var "e",
    string ": the signature of ",
    Core.unName $ project _ParameterNameMismatchError _ParameterNameMismatchError_name @@ var "e",
    string " names parameter ",
    Literals.printInt32 $ project _ParameterNameMismatchError _ParameterNameMismatchError_position @@ var "e",
    string " ",
    Core.unName $ project _ParameterNameMismatchError _ParameterNameMismatchError_signatureName @@ var "e",
    string ", but its lambda binds ",
    Core.unName $ project _ParameterNameMismatchError _ParameterNameMismatchError_binderName @@ var "e"]

undeclaredDependencyError :: TypedTermDefinition (UndeclaredDependencyError -> String)
undeclaredDependencyError = define "undeclaredDependencyError" $
  doc "Print an undeclared dependency error as a string" $
  "e" ~> Strings.concat $ list [
    string "module ",
    Packaging.unModuleName $ project _UndeclaredDependencyError _UndeclaredDependencyError_moduleName @@ var "e",
    string " references ",
    Core.unName $ project _UndeclaredDependencyError _UndeclaredDependencyError_referencedName @@ var "e",
    string ", whose owning module ",
    Packaging.unModuleName $ project _UndeclaredDependencyError _UndeclaredDependencyError_owningModuleName @@ var "e",
    string " is not among its declared dependencies; add it to moduleDependencies"]

unnamedPrimitiveParameterError :: TypedTermDefinition (UnnamedPrimitiveParameterError -> String)
unnamedPrimitiveParameterError = define "unnamedPrimitiveParameterError" $
  doc "Print an unnamed primitive parameter error as a string" $
  "e" ~> Strings.concat $ list [
    string "in module ",
    Packaging.unModuleName $ project _UnnamedPrimitiveParameterError _UnnamedPrimitiveParameterError_moduleName @@ var "e",
    string ": parameter ",
    Literals.printInt32 $ project _UnnamedPrimitiveParameterError _UnnamedPrimitiveParameterError_position @@ var "e",
    string " of primitive ",
    Core.unName $ project _UnnamedPrimitiveParameterError _UnnamedPrimitiveParameterError_name @@ var "e",
    string " has no name; primitive signatures must name every parameter"]
