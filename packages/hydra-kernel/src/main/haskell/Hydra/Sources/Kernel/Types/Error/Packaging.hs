module Hydra.Sources.Kernel.Types.Error.Packaging where

import           Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Dsl.Annotations (doc)
import           Hydra.Core.Overlay.Haskell.Bootstrap
import           Hydra.Core.Overlay.Haskell.Dsl.Types ((>:))
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types as T
import qualified Hydra.Sources.Kernel.Types.Core as Core
import qualified Hydra.Sources.Kernel.Types.Packaging as Packaging
import qualified Hydra.Sources.Kernel.Types.Util as Util


ns :: ModuleName
ns = ModuleName "hydra.core.error.packaging"

define :: String -> Type -> TypeDefinition
define = defineType ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = (DefinitionType <$> definitions),
            moduleDependencies = unqualifiedDep <$> [Core.ns, Packaging.ns, Util.ns],
            moduleMetadata = descriptionMetadata (Just "Error types for module and package validation")}
  where
    definitions = [
      conflictingModuleNameError,
      conflictingVariantNameError,
      definitionNotInModuleNameError,
      definitionsOutOfOrderError,
      duplicateDefinitionNameError,
      duplicateModuleNameError,
      invalidDefinitionNameError,
      invalidModuleError,
      invalidModuleNameConventionError,
      invalidPackageError,
      invalidPackageNameError,
      missingDocumentationError,
      moduleInMultiplePackagesError,
      nestedModuleNameError,
      parameterNameMismatchError,
      undeclaredDependencyError,
      unnamedPrimitiveParameterError]

conflictingModuleNameError :: TypeDefinition
conflictingModuleNameError = define "ConflictingModuleNameError" $
  doc "A module name which, when mapped to a target language's directory or package structure, conflicts with another module's mapped name. For example, hydra.foo.bar and hydra.fooBar might both map to the same directory in a case-insensitive filesystem." $
  T.record [
    "first">:
      doc "The first module name" $
      Packaging.moduleNameDef,
    "second">:
      doc "The second module name that conflicts with the first" $
      Packaging.moduleNameDef]

conflictingVariantNameError :: TypeDefinition
conflictingVariantNameError = define "ConflictingVariantNameError" $
  doc "A union type variant name which, when capitalized and concatenated with its type name, conflicts with another type definition name. For example, a union type Foo with a variant bar produces FooBar, which conflicts with an existing type definition FooBar. This is currently a problem only for the Haskell target." $
  T.record [
    "moduleName">:
      doc "The name of the module containing the conflict" $
      Packaging.moduleNameDef,
    "typeName">:
      doc "The name of the union type" $
      Core.name,
    "variantName">:
      doc "The name of the variant field causing the conflict" $
      Core.name,
    "conflictingName">:
      doc "The name of the other type definition that conflicts with the generated constructor name" $
      Core.name]

definitionNotInModuleNameError :: TypeDefinition
definitionNotInModuleNameError = define "DefinitionNotInModuleNameError" $
  doc "A definition whose name does not have the module's name as a prefix. If the module name is foo.bar, all definition names must have the form foo.bar.quux." $
  T.record [
    "moduleName">:
      doc "The name of the module" $
      Packaging.moduleNameDef,
    "name">:
      doc "The definition name that does not match the module name" $
      Core.name]

definitionsOutOfOrderError :: TypeDefinition
definitionsOutOfOrderError = define "DefinitionsOutOfOrderError" $
  doc "Two consecutive definitions in a module's definitions list that are not in alphabetical order by local name. Hydra requires definitions to appear in lexicographic ASCII order of their local names." $
  T.record [
    "moduleName">:
      doc "The name of the module containing the misordered definitions" $
      Packaging.moduleNameDef,
    "precedingName">:
      doc "The definition that appears first in the list" $
      Core.name,
    "followingName">:
      doc "The definition that appears next, but should sort earlier than precedingName" $
      Core.name]

duplicateDefinitionNameError :: TypeDefinition
duplicateDefinitionNameError = define "DuplicateDefinitionNameError" $
  doc "Two or more definitions in the same module share the same name" $
  T.record [
    "moduleName">:
      doc "The name of the module containing the duplicates" $
      Packaging.moduleNameDef,
    "name">:
      doc "The duplicated definition name" $
      Core.name]

duplicateModuleNameError :: TypeDefinition
duplicateModuleNameError = define "DuplicateModuleNameError" $
  doc "Two or more modules in the same package share the same name" $
  T.record [
    "moduleName">:
      doc "The duplicated module name" $
      Packaging.moduleNameDef]

invalidDefinitionNameError :: TypeDefinition
invalidDefinitionNameError = define "InvalidDefinitionNameError" $
  doc "A definition whose local name does not match the expected naming convention. Term-level definitions must be camelCase; type-level definitions must be PascalCase." $
  T.record [
    "moduleName">:
      doc "The name of the module containing the definition" $
      Packaging.moduleNameDef,
    "name">:
      doc "The definition name that violates the naming convention" $
      Core.name,
    "expectedConvention">:
      doc "The case convention the name should have followed (camel for term-level, pascal for type-level)" $
      Util.caseConvention]

invalidModuleError :: TypeDefinition
invalidModuleError = define "InvalidModuleError" $
  doc "An error indicating that a module is invalid" $
  T.union [
    "conflictingVariantName">:
      doc "A union variant name that conflicts with another type definition when mapped to a target language" $
      conflictingVariantNameError,
    "definitionNotInModuleName">:
      doc "A definition whose name does not have the module's name as a prefix" $
      definitionNotInModuleNameError,
    "definitionsOutOfOrder">:
      doc "Two consecutive definitions in the definitions list that are not in alphabetical order" $
      definitionsOutOfOrderError,
    "duplicateDefinitionName">:
      doc "Two or more definitions in the same module share the same name" $
      duplicateDefinitionNameError,
    "invalidDefinitionName">:
      doc "A definition whose local name does not match the expected naming convention" $
      invalidDefinitionNameError,
    "invalidModuleNameConvention">:
      doc "A module whose name does not match the module-name naming convention" $
      invalidModuleNameConventionError,
    "missingDocumentation">:
      doc "A top-level definition lacking a description annotation" $
      missingDocumentationError,
    "parameterNameMismatch">:
      doc "A term definition whose signature names a parameter differently from the lambda which binds it" $
      parameterNameMismatchError,
    "unnamedPrimitiveParameter">:
      doc "A primitive definition with an unnamed parameter" $
      unnamedPrimitiveParameterError]

invalidModuleNameConventionError :: TypeDefinition
invalidModuleNameConventionError = define "InvalidModuleNameConventionError" $
  doc "A module whose name does not match the dotted-lowercase naming convention. Module names must be dot-separated lowercase segments, each starting with a letter, e.g. hydra.core.model or hydra.core.lib.lists." $
  T.record [
    "moduleName">:
      doc "The module name that violates the convention" $
      Packaging.moduleNameDef]

invalidPackageError :: TypeDefinition
invalidPackageError = define "InvalidPackageError" $
  doc "An error indicating that a package is invalid" $
  T.union [
    "conflictingModuleName">:
      doc "Two module names that conflict when mapped to a target language" $
      conflictingModuleNameError,
    "duplicateModuleName">:
      doc "Two or more modules in the same package share the same name" $
      duplicateModuleNameError,
    "invalidModule">:
      doc "A module within the package is invalid" $
      invalidModuleError,
    "invalidPackageName">:
      doc "A package whose name does not match the package-name naming convention" $
      invalidPackageNameError,
    "moduleInMultiplePackages">:
      doc "A module name declared by more than one package" $
      moduleInMultiplePackagesError,
    "nestedModuleName">:
      doc "A module name that is a strict dotted-prefix of another module name in the same package" $
      nestedModuleNameError,
    "undeclaredDependency">:
      doc "A module references a name owned by another module that is not among its declared dependencies" $
      undeclaredDependencyError]

invalidPackageNameError :: TypeDefinition
invalidPackageNameError = define "InvalidPackageNameError" $
  doc "A package whose name does not match the hyphen-separated lowercase naming convention. Package names must be hyphen-separated lowercase segments, each starting with a letter, e.g. hydra-kernel or hydra-python." $
  T.record [
    "packageName">:
      doc "The package name that violates the convention" $
      Packaging.packageName]

missingDocumentationError :: TypeDefinition
missingDocumentationError = define "MissingDocumentationError" $
  doc "A top-level definition whose term (or type, for type definitions) lacks a description annotation. Every definition in a Hydra module is expected to be wrapped in a doc \"...\" annotation at its top level." $
  T.record [
    "moduleName">:
      doc "The name of the module containing the undocumented definition" $
      Packaging.moduleNameDef,
    "name">:
      doc "The name of the undocumented definition" $
      Core.name]

moduleInMultiplePackagesError :: TypeDefinition
moduleInMultiplePackagesError = define "ModuleInMultiplePackagesError" $
  doc "A module name declared by more than one package. Module-to-package routing requires each package's declared module set to partition the module universe; a namespace declared by two packages would otherwise be routed to one of them arbitrarily, with the other declaration silently ignored." $
  T.record [
    "moduleName">:
      doc "The module name declared by more than one package" $
      Packaging.moduleNameDef,
    "firstPackage">:
      doc "The name of the first package declaring the module" $
      Packaging.packageName,
    "secondPackage">:
      doc "The name of the second package declaring the module" $
      Packaging.packageName]

nestedModuleNameError :: TypeDefinition
nestedModuleNameError = define "NestedModuleNameError" $
  doc "A module name which is a strict dotted-prefix of another module name in the same package, e.g. hydra.core.codegen and hydra.core.codegen.docs. When two such namespaces coexist, a definition name that is prefix-valid for both modules cannot be unambiguously assigned to one." $
  T.record [
    "outer">:
      doc "The shorter namespace, a strict dotted-prefix of the inner namespace" $
      Packaging.moduleNameDef,
    "inner">:
      doc "The longer namespace, which has the outer namespace as a strict dotted-prefix" $
      Packaging.moduleNameDef]

parameterNameMismatchError :: TypeDefinition
parameterNameMismatchError = define "ParameterNameMismatchError" $
  doc "A term definition whose signature gives a parameter a name different from that of the lambda which binds the parameter in the definition's body. The lambda governs scope, so the signature's name is only documentation, and a mismatch is likely an error." $
  T.record [
    "moduleName">:
      doc "The name of the module containing the definition" $
      Packaging.moduleNameDef,
    "name">:
      doc "The name of the term definition" $
      Core.name,
    "position">:
      doc "The zero-based position of the parameter in the signature" $
      T.int32,
    "signatureName">:
      doc "The name the signature gives the parameter" $
      Core.name,
    "binderName">:
      doc "The name bound by the corresponding lambda" $
      Core.name]

undeclaredDependencyError :: TypeDefinition
undeclaredDependencyError = define "UndeclaredDependencyError" $
  doc "A module references a name owned by another module which is not among its declared moduleDependencies. Like a missing import: the reference may still resolve today via another module's transitive dependencies, but the declared dependency list no longer reflects what the module actually uses, and inference-time resolution is not guaranteed." $
  T.record [
    "moduleName">:
      doc "The name of the module containing the undeclared reference" $
      Packaging.moduleNameDef,
    "referencedName">:
      doc "The free name referenced by the module's definitions" $
      Core.name,
    "owningModuleName">:
      doc "The name of the module that actually defines the referenced name" $
      Packaging.moduleNameDef]

unnamedPrimitiveParameterError :: TypeDefinition
unnamedPrimitiveParameterError = define "UnnamedPrimitiveParameterError" $
  doc "A primitive definition whose signature leaves a parameter unnamed. A primitive has no lambda to name its parameters, so its signature must name every one of them." $
  T.record [
    "moduleName">:
      doc "The name of the module containing the primitive definition" $
      Packaging.moduleNameDef,
    "name">:
      doc "The name of the primitive" $
      Core.name,
    "position">:
      doc "The zero-based position of the unnamed parameter in the signature" $
      T.int32]
