{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Kernel.Terms.Validate.Packaging where

-- Standard imports for kernel terms modules
import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Error.Packaging (
  InvalidModuleError, InvalidPackageError,
  _InvalidModuleError,
  _InvalidModuleError_conflictingVariantName,
  _InvalidModuleError_definitionNotInModuleName,
  _InvalidModuleError_definitionsOutOfOrder,
  _InvalidModuleError_duplicateDefinitionName,
  _InvalidModuleError_invalidDefinitionName,
  _InvalidModuleError_invalidModuleNameConvention,
  _InvalidModuleError_missingDocumentation,
  _InvalidModuleError_parameterNameMismatch,
  _InvalidModuleError_unnamedPrimitiveParameter,
  _InvalidPackageError,
  _InvalidPackageError_conflictingModuleName,
  _InvalidPackageError_duplicateModuleName,
  _InvalidPackageError_invalidPackageName,
  _InvalidPackageError_moduleInMultiplePackages,
  _InvalidPackageError_nestedModuleName,
  _InvalidPackageError_undeclaredDependency)
import Hydra.Core.Packaging (Package)
import qualified Hydra.Core.Dsl.Error.Packaging       as ErrorPackaging
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core             as Core
import qualified Hydra.Core.Dsl.Lib.Equality     as Equality
import qualified Hydra.Core.Dsl.Lib.Ordering as Ordering
import qualified Hydra.Core.Dsl.Lib.Lists        as Lists
import qualified Hydra.Core.Dsl.Lib.Literals     as Literals
import qualified Hydra.Core.Dsl.Lib.Logic        as Logic
import qualified Hydra.Core.Dsl.Lib.Maps         as Maps
import qualified Hydra.Core.Dsl.Lib.Math         as Math
import qualified Hydra.Core.Dsl.Lib.Optionals       as Optionals
import qualified Hydra.Core.Dsl.Lib.Pairs        as Pairs
import qualified Hydra.Core.Dsl.Lib.Regex        as Regex
import qualified Hydra.Core.Dsl.Lib.Sets         as Sets
import qualified Hydra.Core.Dsl.Lib.Strings      as Strings
import qualified Hydra.Core.Dsl.Packaging                as Packaging
import qualified Hydra.Core.Dsl.Packaging             as Packaging
import qualified Hydra.Core.Dsl.Typing                as Typing
import qualified Hydra.Core.Dsl.Util                  as Util
import qualified Hydra.Core.Dsl.Validation            as Validation
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms         as Phantoms
import           Hydra.Sources.Kernel.Types.All
import qualified Hydra.Sources.Kernel.Terms.Annotations as KernelAnnotations
import qualified Hydra.Sources.Kernel.Terms.Constants  as Constants
import qualified Hydra.Sources.Kernel.Terms.Analysis as Analysis
import qualified Hydra.Sources.Kernel.Terms.Dependencies as Dependencies
import qualified Hydra.Sources.Kernel.Terms.Formatting as Formatting
import qualified Hydra.Sources.Kernel.Terms.Names      as Names
import qualified Hydra.Sources.Kernel.Terms.Strip      as Strip
import qualified Hydra.Sources.Kernel.Terms.Variables  as Variables
import qualified Data.List                       as L
import           Prelude hiding ((++))
import qualified Data.List                       as L
import qualified Data.Map                        as M
import qualified Data.Set                        as S


ns :: ModuleName
ns = ModuleName "hydra.core.validate.packaging"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> ([KernelAnnotations.ns, Constants.ns, Dependencies.ns, Formatting.ns, Names.ns, Strip.ns, Variables.ns] L.++ kernelTypesModuleNames),
            moduleMetadata = descriptionMetadata (Just "Validation functions for modules and packages")}
  where
    definitions = [
      toDefinition appendFindingModule,
      toDefinition appendFindingPackage,
      toDefinition checkConflictingModuleNames,
      toDefinition checkConflictingVariantNames,
      toDefinition checkDefinitionDocumentation,
      toDefinition checkDefinitionModuleNames,
      toDefinition checkDefinitionNameConvention,
      toDefinition checkDefinitionOrdering,
      toDefinition checkDuplicateDefinitionNames,
      toDefinition checkDuplicateModuleNames,
      toDefinition checkModuleNameConvention,
      toDefinition checkModulePartition,
      toDefinition checkNestedModuleNames,
      toDefinition checkPackageNameConvention,
      toDefinition checkParameterNameMismatch,
      toDefinition checkPrimitiveParameterNames,
      toDefinition checkUndeclaredDependencies,
      toDefinition definitionName,
      toDefinition enabledPackaging,
      toDefinition kernelDefaultPackagingProfile,
      toDefinition kernelModule,
      toDefinition kernelPackage,
      toDefinition kernelPackagingProfileWithDocWarnings,
      toDefinition kernelUniverseUndeclaredDependencies,
      toDefinition module',
      toDefinition package,
      toDefinition undeclaredDependencyOwners]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

-- ============================================================================
-- Profile helpers (host-side)
-- ============================================================================

-- | Classify a rule-tagged 'Maybe (Name, InvalidModuleError)' finding against
-- the active profile and append the payload (without its rule tag) to the
-- appropriate list in the accumulator. Findings whose rule appears in
-- 'errorRules' go to the errors list; findings whose rule appears in
-- 'warningRules' go to the warnings list. Each list respects its bound
-- ('maxErrors' / 'maxWarnings'); attempting to append past a bound is a
-- silent drop. A 'Nothing' input leaves the accumulator unchanged.
appendFindingModule :: TypedTermDefinition (
  ValidationProfile
  -> ValidationResult InvalidModuleError
  -> Maybe (Name, InvalidModuleError)
  -> ValidationResult InvalidModuleError)
appendFindingModule = define "appendFindingModule" $
  doc "Append a rule-tagged InvalidModuleError finding to a ValidationResult, classifying as error or warning per the profile and respecting maxErrors/maxWarnings bounds." $
  "p" ~> "acc" ~> "finding" ~>
  Optionals.match (var "finding")
    (var "acc")
    ("rp" ~>
      "ruleName" <~ Pairs.first (var "rp") $
      "payload" <~ Pairs.second (var "rp") $
      "errs" <~ Validation.validationResultErrors (var "acc") $
      "wrns" <~ Validation.validationResultWarnings (var "acc") $
      Logic.ifElse (Sets.member (var "ruleName") (Validation.validationProfileErrorRules $ var "p"))
        (Logic.ifElse (Ordering.lt (Lists.length $ var "errs") (Validation.validationProfileMaxErrors $ var "p"))
          (Validation.validationResult
            (Lists.concat2 (var "errs") (Lists.singleton $ var "payload"))
            (var "wrns"))
          (var "acc"))
        (Logic.ifElse (Sets.member (var "ruleName") (Validation.validationProfileWarningRules $ var "p"))
          (Logic.ifElse (Ordering.lt (Lists.length $ var "wrns") (Validation.validationProfileMaxWarnings $ var "p"))
            (Validation.validationResult
              (var "errs")
              (Lists.concat2 (var "wrns") (Lists.singleton $ var "payload")))
            (var "acc"))
          (var "acc")))

-- | Package-side counterpart of 'appendFindingModule'.
appendFindingPackage :: TypedTermDefinition (
  ValidationProfile
  -> ValidationResult InvalidPackageError
  -> Maybe (Name, InvalidPackageError)
  -> ValidationResult InvalidPackageError)
appendFindingPackage = define "appendFindingPackage" $
  doc "Append a rule-tagged InvalidPackageError finding to a ValidationResult, classifying as error or warning per the profile and respecting maxErrors/maxWarnings bounds." $
  "p" ~> "acc" ~> "finding" ~>
  Optionals.match (var "finding")
    (var "acc")
    ("rp" ~>
      "ruleName" <~ Pairs.first (var "rp") $
      "payload" <~ Pairs.second (var "rp") $
      "errs" <~ Validation.validationResultErrors (var "acc") $
      "wrns" <~ Validation.validationResultWarnings (var "acc") $
      Logic.ifElse (Sets.member (var "ruleName") (Validation.validationProfileErrorRules $ var "p"))
        (Logic.ifElse (Ordering.lt (Lists.length $ var "errs") (Validation.validationProfileMaxErrors $ var "p"))
          (Validation.validationResult
            (Lists.concat2 (var "errs") (Lists.singleton $ var "payload"))
            (var "wrns"))
          (var "acc"))
        (Logic.ifElse (Sets.member (var "ruleName") (Validation.validationProfileWarningRules $ var "p"))
          (Logic.ifElse (Ordering.lt (Lists.length $ var "wrns") (Validation.validationProfileMaxWarnings $ var "p"))
            (Validation.validationResult
              (var "errs")
              (Lists.concat2 (var "wrns") (Lists.singleton $ var "payload")))
            (var "acc"))
          (var "acc")))

-- | Check for module names that would conflict when mapped to a target language's
-- directory structure. Two namespaces conflict if they are identical when lowercased,
-- e.g. hydra.fooBar and hydra.foobar, or hydra.Foo.Bar and hydra.foo.bar.
-- Fails on the first conflict found.
checkConflictingModuleNames :: TypedTermDefinition (Package -> Maybe InvalidPackageError)
checkConflictingModuleNames = define "checkConflictingModuleNames" $
  doc "Check for module names that conflict when mapped to target language paths" $
  "pkg" ~>
  -- Build a map from lowercased namespace strings to original namespaces.
  -- If a lowercased version is already in the map, that's a conflict.
  "result" <~ Lists.foldl
    ("acc" ~> "mod" ~>
      "seen" <~ Pairs.first (var "acc") $
      "err" <~ Pairs.second (var "acc") $
      Optionals.match (var "err")
        ("ns" <~ Packaging.moduleName (var "mod") $
          "key" <~ Strings.toLower (Packaging.unModuleName $ var "ns") $
          "existing" <~ Maps.lookup (var "key" :: TypedTerm String) (var "seen") $
          Optionals.match (var "existing")
            -- No conflict: add to map
            (pair (Maps.insert (var "key" :: TypedTerm String) (var "ns") (var "seen")) nothing)
            -- Conflict found
            ("first" ~>
              pair (var "seen") (just $
                ErrorPackaging.invalidPackageErrorConflictingModuleName $
                  ErrorPackaging.conflictingModuleNameError (var "first") (var "ns"))))
        (constant $ var "acc"))
    (pair (Maps.empty :: TypedTerm (M.Map String Name)) nothing)
    (Packaging.packageModules $ var "pkg") $
  Pairs.second (var "result")

-- | Check for union variant names that conflict with type definition names.
-- For each union type, the capitalized type local name concatenated with
-- the capitalized variant field name must not collide with any other type
-- definition's local name in the same module. Looks through the type's
-- outermost annotation layer (via 'Strip.deannotateType') before matching
-- '_Type_union' -- the same blind spot 'checkDefinitionDocumentation' had:
-- a DSL-authored, documented union's body is 'TypeAnnotated' (the
-- description lives on the body itself, not in EntityMetadata, until a
-- print/parse round trip promotes it -- see 'checkDefinitionDocumentation'),
-- so without stripping, every documented union in a module silently skips
-- this check, masking real conflicts that only the '.hydra' parse path
-- (where the description IS in EntityMetadata, leaving a bare union body)
-- would otherwise expose (#711/#837); the four conflicts it exposed were resolved by renaming
-- the unrelated types, so there are no exemptions.
checkConflictingVariantNames :: TypedTermDefinition (Module -> Maybe InvalidModuleError)
checkConflictingVariantNames = define "checkConflictingVariantNames" $
  doc "Check for union variant names that, when mapped to constructor names, conflict with other type definitions" $
  "mod" ~>
  "ns" <~ Packaging.moduleName (var "mod") $
  "defs" <~ Packaging.moduleDefinitions (var "mod") $
  -- Collect all definition local names into a set
  "defNames" <~ Lists.foldl
    ("acc" ~> "def" ~>
      Sets.insert (Names.localNameOf @@ (definitionName @@ var "def")) (var "acc"))
    (Sets.empty :: TypedTerm (S.Set String))
    (var "defs") $
  -- For each type definition that is a union, check each field
  Lists.foldl
    ("acc" ~> "def" ~>
      Optionals.match (var "acc")
        (match _Definition (var "def") (Just nothing) [
          _Definition_type>>: "td" ~>
            "typeName" <~ Packaging.typeDefinitionName (var "td") $
            "localTypeName" <~ (Names.localNameOf @@ var "typeName") $
            "typ" <~ (Strip.deannotateType @@ (Core.typeSchemeBody $ Packaging.typeDefinitionBody (var "td"))) $
            match _Type (var "typ") (Just nothing) [
              _Type_union>>: "fields" ~>
                -- Check each field of the union
                Lists.foldl
                  ("innerAcc" ~> "field" ~>
                    Optionals.match (var "innerAcc")
                      ("fieldName" <~ Core.fieldTypeName (var "field") $
                        "localFieldName" <~ (Names.localNameOf @@ var "fieldName") $
                        "constructorName" <~ Strings.concat2
                          (Formatting.capitalize @@ var "localTypeName")
                          (Formatting.capitalize @@ var "localFieldName") $
                        Logic.ifElse
                            (Sets.member (var "constructorName") (var "defNames" :: TypedTerm (S.Set String)))
                          (just $ ErrorPackaging.invalidModuleErrorConflictingVariantName $
                            ErrorPackaging.conflictingVariantNameError
                              (var "ns")
                              (var "typeName")
                              (var "fieldName")
                              (Core.name $ var "constructorName"))
                          nothing)
                      (constant $ var "innerAcc"))
                  nothing
                  (var "fields")]])
        (constant $ var "acc"))
    nothing
    (var "defs")

-- | Check that every definition (term, type, or primitive) carries a non-empty
-- description, in EITHER of the two conventions a definition's description can be
-- found in: its own EntityMetadata (the #711 doc-comment convention: a definition's
-- leading '##' description, as reconstructed by 'Parse.Packaging.parseModuleWith'
-- from '.hydra' text), or a 'description' key on the term's (or type's) own outermost
-- annotation map (the raw DSL-authoring convention: 'doc'/'setTermDescription'/
-- 'setTypeDescription' attach the description directly to the body, merged with any
-- other annotation key already present via 'setTermAnnotation'/'setTypeAnnotation';
-- promotion to EntityMetadata happens only during a print/parse round trip, not at
-- DSL-definition time -- so a module built straight from DSL source never has
-- EntityMetadata populated this way). The presence check uses
-- 'getTermAnnotation'/'hasTypeDescription' (plain annotation-map lookups), NOT the
-- printer's 'peelTermDescriptionAnnotation'/'peelDescriptionAnnotation' -- those peel
-- helpers only recognize a SOLE description entry and return nothing when another
-- annotation key (e.g. a bounded-collection's 'minLength') shares the same merged map,
-- which would wrongly report a definition like a described 'nonemptyList' type as
-- undocumented. Checking only one convention would wrongly fail whichever path doesn't
-- use it. A definition with neither is reported as missing documentation. Fails on the
-- first undocumented definition found.
checkDefinitionDocumentation :: TypedTermDefinition (Module -> Maybe InvalidModuleError)
checkDefinitionDocumentation = define "checkDefinitionDocumentation" $
  doc "Check that every top-level definition has a description, via EntityMetadata or an annotation" $
  "mod" ~>
  "ns" <~ Packaging.moduleName (var "mod") $
  "hasDescriptionMeta" <~ ("mem" ~> Optionals.match (var "mem") false ("em" ~> Logic.not (Equality.equal
      (Optionals.withDefault (string "") (Packaging.entityMetadataDescription $ var "em"))
      (string "")))) $
  Lists.foldl
    ("acc" ~> "def" ~>
      Optionals.match (var "acc")
        ("name" <~ (definitionName @@ var "def") $
          "documented" <~ match _Definition (var "def") (Just false) [
            _Definition_term>>: "td" ~>
              Logic.or
                (var "hasDescriptionMeta" @@ (Packaging.termDefinitionMetadata $ var "td"))
                (Optionals.isGiven $ KernelAnnotations.getTermAnnotation @@ Constants.keyDescription @@ (Packaging.termDefinitionBody $ var "td")),
            _Definition_type>>: "td" ~>
              Logic.or
                (var "hasDescriptionMeta" @@ (Packaging.typeDefinitionMetadata $ var "td"))
                (KernelAnnotations.hasTypeDescription @@ (Core.typeSchemeBody $ Packaging.typeDefinitionBody $ var "td")),
            _Definition_primitive>>: "pd" ~>
              var "hasDescriptionMeta" @@ (Packaging.primitiveDefinitionMetadata $ var "pd")] $
          Logic.ifElse (var "documented")
            nothing
            (just $ ErrorPackaging.invalidModuleErrorMissingDocumentation $
              ErrorPackaging.missingDocumentationError (var "ns") (var "name")))
        (constant $ var "acc"))
    nothing
    (Packaging.moduleDefinitions $ var "mod")

-- | Check that all definition names in a module have the module's name as a prefix.
-- For a module named foo.bar, every definition name must have the form foo.bar.xyz.
-- Fails on the first definition that violates this constraint.
checkDefinitionModuleNames :: TypedTermDefinition (Module -> Maybe InvalidModuleError)
checkDefinitionModuleNames = define "checkDefinitionModuleNames" $
  doc "Check that all definition names in a module have the module's name as a prefix" $
  "mod" ~>
  "ns" <~ Packaging.moduleName (var "mod") $
  "prefix" <~ (Strings.concat2 (Packaging.unModuleName $ var "ns") (string ".")) $
  "prefixLen" <~ Strings.length (var "prefix") $
  Lists.foldl
    ("acc" ~> "def" ~>
      Optionals.match (var "acc")
        -- No error yet: check this definition
        ("name" <~ (definitionName @@ var "def") $
          "nameStr" <~ Core.unName (var "name") $
          "namePrefix" <~ Lists.take (var "prefixLen") (Strings.toList $ var "nameStr") $
          Logic.ifElse (Equality.equal (Strings.fromList $ var "namePrefix") (var "prefix"))
            nothing
            (just $ ErrorPackaging.invalidModuleErrorDefinitionNotInModuleName $
              ErrorPackaging.definitionNotInModuleNameError (var "ns") (var "name")))
        -- Already have an error: stop
        (constant $ var "acc"))
    nothing
    (Packaging.moduleDefinitions $ var "mod")

-- | Check that every term-level definition's local name matches the camelCase regex
-- and every type-level definition's local name matches the PascalCase regex.
-- Fails on the first definition whose name violates the convention.
checkDefinitionNameConvention :: TypedTermDefinition (Module -> Maybe InvalidModuleError)
checkDefinitionNameConvention = define "checkDefinitionNameConvention" $
  doc "Check that term definitions have camelCase local names and type definitions have PascalCase local names" $
  "mod" ~>
  "ns" <~ Packaging.moduleName (var "mod") $
  Lists.foldl
    ("acc" ~> "def" ~>
      Optionals.match (var "acc")
        ("name" <~ (definitionName @@ var "def") $
          "local" <~ (Names.localNameOf @@ var "name") $
          "expected" <~ match _Definition (var "def") (Just Util.caseConventionCamel) [
            _Definition_term>>: constant Util.caseConventionCamel,
            _Definition_type>>: constant Util.caseConventionPascal,
            _Definition_primitive>>: constant Util.caseConventionCamel] $
          "pattern" <~ match _Definition (var "def") (Just (Phantoms.asTerm Constants.regexCamelCase)) [
            _Definition_term>>: constant (Phantoms.asTerm Constants.regexCamelCase),
            _Definition_type>>: constant (Phantoms.asTerm Constants.regexPascalCase),
            _Definition_primitive>>: constant (Phantoms.asTerm Constants.regexCamelCase)] $
          Logic.ifElse (Regex.matches (var "pattern") (var "local"))
            nothing
            (just $ ErrorPackaging.invalidModuleErrorInvalidDefinitionName $
              ErrorPackaging.invalidDefinitionNameError (var "ns") (var "name") (var "expected")))
        (constant $ var "acc"))
    nothing
    (Packaging.moduleDefinitions $ var "mod")

-- | Check that the module's definitions list is sorted in ascending lexicographic
-- order by local name. The check is a pairwise walk over consecutive entries; if any
-- entry's local name is less than or equal to its predecessor's, an error is reported
-- naming both the preceding and following definitions. The check inspects the order
-- of the definitions list itself, not the order of declarations in the source file.
-- Fails on the first out-of-order pair found.
--
-- This check is appropriate only for hand-written Source modules. Generator-derived
-- modules (e.g. 'hydra.core.dsl.*', 'hydra.core.encode.*', 'hydra.core.decode.*') deliberately use
-- a semantic grouping by source type and would always fail this check; do not run
-- it against them.
checkDefinitionOrdering :: TypedTermDefinition (Module -> Maybe InvalidModuleError)
checkDefinitionOrdering = define "checkDefinitionOrdering" $
  doc "Check that a module's definitions list is sorted in ascending lexicographic order by local name" $
  "mod" ~>
  "ns" <~ Packaging.moduleName (var "mod") $
  -- Fold through definitions tracking the previous name and any error.
  -- Accumulator is (Maybe Name, Maybe InvalidModuleError).
  "result" <~ Lists.foldl
    ("acc" ~> "def" ~>
      "prev" <~ Pairs.first (var "acc") $
      "err" <~ Pairs.second (var "acc") $
      Optionals.match (var "err")
        ("currName" <~ (definitionName @@ var "def") $
          "currLocal" <~ (Names.localNameOf @@ var "currName") $
          Optionals.match (var "prev")
            -- First entry: no comparison needed
            (pair (just $ var "currName") nothing)
            -- Subsequent entries: compare local names
            ("prevName" ~>
              "prevLocal" <~ (Names.localNameOf @@ var "prevName") $
              Logic.ifElse (Ordering.lt (var "prevLocal") (var "currLocal"))
                (pair (just $ var "currName") nothing)
                (pair (just $ var "currName") (just $
                  ErrorPackaging.invalidModuleErrorDefinitionsOutOfOrder $
                    ErrorPackaging.definitionsOutOfOrderError
                      (var "ns")
                      (var "prevName")
                      (var "currName")))))
        (constant $ var "acc"))
    (pair nothing nothing)
    (Packaging.moduleDefinitions $ var "mod") $
  Pairs.second (var "result")

-- | Check for duplicate definition names in a module.
-- Fails on the first duplicate found.
checkDuplicateDefinitionNames :: TypedTermDefinition (Module -> Maybe InvalidModuleError)
checkDuplicateDefinitionNames = define "checkDuplicateDefinitionNames" $
  doc "Check for duplicate definition names in a module" $
  "mod" ~>
  "ns" <~ Packaging.moduleName (var "mod") $
  -- Fold through definitions tracking seen names in a set.
  -- Accumulator is (Set Name, Maybe InvalidModuleError).
  "result" <~ Lists.foldl
    ("acc" ~> "def" ~>
      "seen" <~ Pairs.first (var "acc") $
      "err" <~ Pairs.second (var "acc") $
      Optionals.match (var "err")
        -- No error yet: check this definition
        ("name" <~ (definitionName @@ var "def") $
          Logic.ifElse (Sets.member (var "name") (var "seen" :: TypedTerm (S.Set Name)))
            (pair (var "seen") (just $
              ErrorPackaging.invalidModuleErrorDuplicateDefinitionName $
                ErrorPackaging.duplicateDefinitionNameError (var "ns") (var "name")))
            (pair (Sets.insert (var "name") (var "seen" :: TypedTerm (S.Set Name))) nothing))
        -- Already have an error: stop
        (constant $ var "acc"))
    (pair (Sets.empty :: TypedTerm (S.Set Name)) nothing)
    (Packaging.moduleDefinitions $ var "mod") $
  Pairs.second (var "result")

-- | Check for duplicate module names in a package.
-- Fails on the first duplicate found.
checkDuplicateModuleNames :: TypedTermDefinition (Package -> Maybe InvalidPackageError)
checkDuplicateModuleNames = define "checkDuplicateModuleNames" $
  doc "Check for duplicate module names in a package" $
  "pkg" ~>
  "result" <~ Lists.foldl
    ("acc" ~> "mod" ~>
      "seen" <~ Pairs.first (var "acc") $
      "err" <~ Pairs.second (var "acc") $
      Optionals.match (var "err")
        ("ns" <~ Packaging.moduleName (var "mod") $
          Logic.ifElse (Sets.member (var "ns") (var "seen" :: TypedTerm (S.Set ModuleName)))
            (pair (var "seen") (just $
              ErrorPackaging.invalidPackageErrorDuplicateModuleName $
                ErrorPackaging.duplicateModuleNameError (var "ns")))
            (pair (Sets.insert (var "ns") (var "seen" :: TypedTerm (S.Set ModuleName))) nothing))
        (constant $ var "acc"))
    (pair (Sets.empty :: TypedTerm (S.Set ModuleName)) nothing)
    (Packaging.packageModules $ var "pkg") $
  Pairs.second (var "result")

-- | Check that no module name is declared by more than one package.
-- Module-to-package routing (see 'Hydra.Build.Routing.buildRoutingMap')
-- requires each package's declared module set to partition the module
-- universe; if two packages declare the same namespace, the routing map
-- silently keeps one winner and the other declaration is never diagnosed.
--
-- Input: one (package name, declared module names) pair per package -- the
-- same shape 'buildRoutingMap' flattens into its declaredPairs. A seen-map
-- fold over the flattened (module, package) pairs: the first package seen
-- for a namespace is recorded as its owner; a later package declaring the
-- same namespace produces a 'moduleInMultiplePackages' finding. Two or more
-- modules of the same name *within* one package are 'checkDuplicateModuleNames'
-- concern, not this check's -- a repeat from the same package that already
-- owns the namespace is not reported here.
--
-- This is a universe-level check (like 'kernelUniverseUndeclaredDependencies'),
-- not scoped to a single 'Package', so it is not part of 'kernelPackagingRuleNames'
-- / the per-package profile orchestrator. Callers should call it directly,
-- e.g. alongside 'kernelUniverseUndeclaredDependencies' at a pipeline's
-- validation entry point. Accumulates every violation found, rather than
-- stopping at the first.
checkModulePartition :: TypedTermDefinition ([(String, [ModuleName])] -> [InvalidPackageError])
checkModulePartition = define "checkModulePartition" $
  doc "Check that no module name is declared by more than one package, across the whole universe of packages." $
  "pkgs" ~>
  "declaredPairs" <~ (Lists.concat (Lists.map
    ("p" ~> Lists.map ("m" ~> pair (var "m") (Pairs.first $ var "p")) (Pairs.second $ var "p"))
    (var "pkgs")) :: TypedTerm [(ModuleName, String)]) $
  "result" <~ Lists.foldl
    ("acc" ~> "pair_" ~>
      "seen" <~ Pairs.first (var "acc") $
      "findings" <~ Pairs.second (var "acc") $
      "ns" <~ Pairs.first (var "pair_") $
      "pkg" <~ Pairs.second (var "pair_") $
      "existing" <~ Maps.lookup (var "ns" :: TypedTerm ModuleName) (var "seen") $
      Optionals.match (var "existing")
        -- Not seen yet: record this package as the namespace's owner.
        (pair (Maps.insert (var "ns" :: TypedTerm ModuleName) (var "pkg") (var "seen")) (var "findings"))
        ("firstPkg" ~>
          Logic.ifElse (Equality.equal (var "firstPkg" :: TypedTerm String) (var "pkg"))
            -- Same package repeating a namespace: not this check's concern.
            (var "acc")
            -- A different package declares the same namespace: finding.
            (pair (var "seen")
              (Lists.concat2 (var "findings") (Lists.singleton $
                ErrorPackaging.invalidPackageErrorModuleInMultiplePackages $
                  ErrorPackaging.moduleInMultiplePackagesError (var "ns")
                    (Packaging.packageName2 $ (var "firstPkg" :: TypedTerm String))
                    (Packaging.packageName2 $ (var "pkg" :: TypedTerm String)))))))
    (pair (Maps.empty :: TypedTerm (M.Map ModuleName String)) (list ([] :: [TypedTerm InvalidPackageError])))
    (var "declaredPairs") $
  Pairs.second (var "result")

-- | Check that the module's namespace matches the dotted-lowercase namespace regex
-- (dot-separated lowercase segments, each starting with a letter).
checkModuleNameConvention :: TypedTermDefinition (Module -> Maybe InvalidModuleError)
checkModuleNameConvention = define "checkModuleNameConvention" $
  doc "Check that the module's namespace matches the dotted-lowercase naming convention" $
  "mod" ~>
  "ns" <~ Packaging.moduleName (var "mod") $
  Logic.ifElse (Regex.matches (Phantoms.asTerm Constants.regexNamespace) (Packaging.unModuleName $ var "ns"))
    nothing
    (just $ ErrorPackaging.invalidModuleErrorInvalidModuleNameConvention $
      ErrorPackaging.invalidModuleNameConventionError (var "ns"))

-- | Check for module names that nest: no module name may be a strict
-- dotted-prefix of another module name in the same package, e.g.
-- hydra.core.codegen and hydra.core.codegen.docs must not coexist. A dotted prefix means
-- the shorter namespace followed by "." is a literal prefix of the longer one
-- -- hydra.foo is NOT a dotted prefix of hydra.foobar, only of hydra.foo.bar.
-- When both exist, a definition like hydra.core.codegen.docs.foo is prefix-valid
-- for both modules, so checkDefinitionModuleNames cannot unambiguously assign
-- ownership. Fails on the first nesting pair found (namespaces compared in
-- package module-list order).
checkNestedModuleNames :: TypedTermDefinition (Package -> Maybe InvalidPackageError)
checkNestedModuleNames = define "checkNestedModuleNames" $
  doc "Check for module names that are a strict dotted-prefix of another module name in the same package" $
  "pkg" ~>
  -- isDottedPrefixOf a b: true iff a followed by "." is a literal prefix of b.
  "isDottedPrefixOf" <~ ("a" ~> "b" ~>
    "prefix" <~ Strings.concat2 (var "a" :: TypedTerm String) (string ".") $
    "prefixLen" <~ Strings.length (var "prefix") $
    Logic.and
      (Ordering.lte (var "prefixLen") (Strings.length (var "b" :: TypedTerm String)))
      (Equality.equal
        (Strings.fromList $ Lists.take (var "prefixLen") (Strings.toList $ var "b"))
        (var "prefix"))) $
  -- For a candidate namespace against the list of namespaces seen so far,
  -- find the first that nests with it in either direction.
  "findNesting" <~ ("candidate" ~> "seen" ~>
    Lists.foldl
      ("acc" ~> "other" ~>
        Optionals.match (var "acc")
          (Logic.ifElse (var "isDottedPrefixOf" @@ var "other" @@ var "candidate")
            (just $ pair (var "other" :: TypedTerm String) (var "candidate" :: TypedTerm String))
            (Logic.ifElse (var "isDottedPrefixOf" @@ var "candidate" @@ var "other")
              (just $ pair (var "candidate" :: TypedTerm String) (var "other" :: TypedTerm String))
              nothing))
          (constant $ var "acc"))
      nothing
      (var "seen" :: TypedTerm [String])) $
  "result" <~ Lists.foldl
    ("acc" ~> "mod" ~>
      "seen" <~ Pairs.first (var "acc") $
      "err" <~ Pairs.second (var "acc") $
      Optionals.match (var "err")
        ("nsStr" <~ Packaging.unModuleName (Packaging.moduleName $ var "mod") $
          "nesting" <~ (var "findNesting" @@ var "nsStr" @@ var "seen") $
          Optionals.match (var "nesting")
            (pair (Lists.concat2 (var "seen" :: TypedTerm [String]) (Lists.singleton $ var "nsStr")) nothing)
            ("op" ~>
              pair (var "seen") (just $
                ErrorPackaging.invalidPackageErrorNestedModuleName $
                  ErrorPackaging.nestedModuleNameError
                    (Packaging.moduleName2 $ Pairs.first (var "op"))
                    (Packaging.moduleName2 $ Pairs.second (var "op")))))
        (constant $ var "acc"))
    (pair (list ([] :: [TypedTerm String])) nothing)
    (Packaging.packageModules $ var "pkg") $
  Pairs.second (var "result")

-- | Check that the package's name matches the hyphen-separated lowercase package-name regex
-- (hyphen-separated lowercase segments, each starting with a letter).
checkPackageNameConvention :: TypedTermDefinition (Package -> Maybe InvalidPackageError)
checkPackageNameConvention = define "checkPackageNameConvention" $
  doc "Check that the package's name matches the hyphen-separated lowercase naming convention" $
  "pkg" ~>
  "pname" <~ Packaging.packageName (var "pkg") $
  Logic.ifElse (Regex.matches (Phantoms.asTerm Constants.regexPackageName) (Packaging.unPackageName $ var "pname"))
    nothing
    (just $ ErrorPackaging.invalidPackageErrorInvalidPackageName $
      ErrorPackaging.invalidPackageNameError (var "pname"))


-- | Check that a term definition's signature names each parameter as the lambda binding it does
-- (#857). The lambda governs scope, so a signature name is documentation only; a name which
-- differs from the binder's is reported. Unnamed signature parameters, and parameters beyond the
-- body's leading lambdas, are not checked. Neither is a name synthesized as arg<i> for position i,
-- which term signatures carry until every published host reads unnamed parameters. Fails on the
-- first mismatch found.
-- TODO(#857): drop the arg<i> exemption once 0.18.2 is published and term signatures are synthesized
-- unnamed (Scoping.typeSchemeToTermSignature, Parse.Core.termSignature).
checkParameterNameMismatch :: TypedTermDefinition (Module -> Maybe InvalidModuleError)
checkParameterNameMismatch = define "checkParameterNameMismatch" $
  doc "Check that each named parameter in a term definition's signature matches the name bound by the corresponding lambda" $
  "mod" ~>
  "ns" <~ Packaging.moduleName (var "mod") $
  -- The names bound by a term's leading lambdas, looking through annotations and type abstraction.
  "binders" <~ ("t" ~> match _Term (Strip.deannotateAndDetypeTerm @@ var "t") (Just $ list ([] :: [TypedTerm Name])) [
    _Term_lambda>>: "l" ~> Lists.cons (Core.lambdaParameter $ var "l") (var "binders" @@ (Core.lambdaBody $ var "l"))]) $
  Lists.foldl
    ("acc" ~> "def" ~>
      Optionals.match (var "acc")
        (match _Definition (var "def") (Just nothing) [
          _Definition_term>>: "td" ~>
            Optionals.bind (Packaging.termDefinitionSignature $ var "td") ("sig" ~>
              "params" <~ Typing.termSignatureParameters (var "sig") $
              "positions" <~ Lists.zip (Math.range (int32 0) (Lists.length $ var "params"))
                (Lists.zip (var "params") (var "binders" @@ (Packaging.termDefinitionBody $ var "td"))) $
              "mismatches" <~ Optionals.givens (Lists.map
                ("ipb" ~>
                  "pb" <~ Pairs.second (var "ipb") $
                  "binder" <~ Pairs.second (var "pb") $
                  Optionals.bind (Typing.parameterName $ Pairs.first $ var "pb") ("n" ~>
                    Logic.ifElse (Logic.or (Equality.equal (var "n") (var "binder"))
                        (Equality.equal (var "n")
                          (Core.name $ Strings.concat2 (string "arg") (Literals.printInt32 $ Pairs.first $ var "ipb"))))
                      nothing
                      (just $ ErrorPackaging.invalidModuleErrorParameterNameMismatch $
                        ErrorPackaging.parameterNameMismatchError (var "ns") (Packaging.termDefinitionName $ var "td")
                          (Pairs.first $ var "ipb") (var "n") (var "binder"))))
                (var "positions")) $
              Lists.head (var "mismatches"))])
        (constant $ var "acc"))
    nothing
    (Packaging.moduleDefinitions $ var "mod")

-- | Check that every primitive definition names all of its parameters (#857). A primitive has no
-- lambda to bind its parameters, so its signature is the only place their names can come from.
-- Fails on the first unnamed parameter found.
checkPrimitiveParameterNames :: TypedTermDefinition (Module -> Maybe InvalidModuleError)
checkPrimitiveParameterNames = define "checkPrimitiveParameterNames" $
  doc "Check that every primitive definition's signature names all of its parameters" $
  "mod" ~>
  "ns" <~ Packaging.moduleName (var "mod") $
  Lists.foldl
    ("acc" ~> "def" ~>
      Optionals.match (var "acc")
        (match _Definition (var "def") (Just nothing) [
          _Definition_primitive>>: "pd" ~>
            "params" <~ Typing.termSignatureParameters (Packaging.primitiveDefinitionSignature $ var "pd") $
            "unnamed" <~ Lists.filter ("ip" ~> Optionals.isNone (Typing.parameterName $ Pairs.second $ var "ip"))
              (Lists.zip (Math.range (int32 0) (Lists.length $ var "params")) (var "params")) $
            Optionals.map
              ("ip" ~> ErrorPackaging.invalidModuleErrorUnnamedPrimitiveParameter $
                ErrorPackaging.unnamedPrimitiveParameterError (var "ns") (Packaging.primitiveDefinitionName $ var "pd")
                  (Pairs.first $ var "ip"))
              (Lists.head (var "unnamed"))])
        (constant $ var "acc"))
    nothing
    (Packaging.moduleDefinitions $ var "mod")

-- | Build a map from every name defined anywhere in the given universe to
-- the name of the module that defines it. A name should be defined in at
-- most one module; if two modules define the same name, this map picks one
-- arbitrarily (checkDuplicateDefinitionNames / checkDuplicateModuleNames
-- catch that condition separately -- it is not this check's concern).
--
-- Callers checking multiple modules against the same universe (e.g.
-- 'kernelUniverseUndeclaredDependencies') should build this ONCE and reuse
-- it across calls to 'checkUndeclaredDependencies' -- rebuilding it per
-- module makes the whole pass quadratic in the size of the universe.
undeclaredDependencyOwners :: TypedTermDefinition ([Module] -> M.Map Name ModuleName)
undeclaredDependencyOwners = define "undeclaredDependencyOwners" $
  doc "Build a map from every name defined in the universe to its owning module" $
  "universe" ~>
  (Maps.fromList (Lists.concat (Lists.map
    ("m" ~> Lists.map
      ("def" ~> pair (definitionName @@ var "def") (Packaging.moduleName $ var "m"))
      (Packaging.moduleDefinitions $ var "m"))
    (var "universe")))
    :: TypedTerm (M.Map Name ModuleName))

-- | Check a single module's definitions for free names whose owning module
-- is not among the module's declared moduleDependencies. Takes a
-- pre-computed owner map (see 'undeclaredDependencyOwners') covering the
-- whole universe of modules (not just one package), because the owning
-- module of a referenced name may live in a different package (the
-- motivating case: a symbol moved to a module in another package, and the
-- referencing module's hand-maintained dependency list was not updated to
-- match).
--
-- One-hop: a module must directly declare the dependency that owns any name
-- it references, even if that name is also transitively reachable via some
-- other declared dependency. This is stricter than transitive resolution,
-- and is the only mode that would have caught the motivating incident
-- structurally (see #574): transitive resolution would silently accept a
-- dependency list that no longer names the true owner, as long as some
-- other declared dependency happens to re-expose the name.
--
-- Primitives are excluded via the given primitive-name set (not via
-- termDependencyNames' withPrims flag, which is dead code -- see #574).
-- Accumulates every violation found across the module's definitions, rather
-- than stopping at the first, since a single module can have multiple
-- independent undeclared references.
checkUndeclaredDependencies :: TypedTermDefinition (
  M.Map Name ModuleName -> S.Set Name -> Module -> [InvalidPackageError])
checkUndeclaredDependencies = define "checkUndeclaredDependencies" $
  doc "Check a module's definitions for free names whose owning module is not among its declared dependencies" $
  "owners" ~> "primNames" ~> "mod" ~>
  "ns" <~ Packaging.moduleName (var "mod") $
  -- The set of module names this module may reference without a finding:
  -- itself, plus every directly-declared dependency (one-hop only).
  "visible" <~ (Sets.insert (var "ns")
    (Sets.fromList (Lists.map
      ("dep" ~> Packaging.moduleDependencyModule (var "dep"))
      (Packaging.moduleDependencies $ var "mod")))
    :: TypedTerm (S.Set ModuleName)) $
  -- Names referenced by a single definition: the one shared rule (Analysis.definitionReferencedNames),
  -- also used to derive declared dependencies and the textual-syntax imports (#837).
  -- Eta-expanded: the Python coder mishandles point-free function-valued let-bindings
  "referencedNames" <~ ("d" ~> (Analysis.definitionReferencedNames @@ var "d" :: TypedTerm (S.Set Name))) $
  -- For a referenced name: Just the finding if it has a known owner (unowned
  -- names -- e.g. a typo -- are out of scope for this check) which is
  -- neither this module itself nor a declared dependency, and the name is
  -- not a primitive; Nothing otherwise.
  "findingForRef" <~ ("refName" ~>
    Logic.ifElse (Sets.member (var "refName" :: TypedTerm Name) (var "primNames"))
      nothing
      (Optionals.bind (Maps.lookup (var "refName" :: TypedTerm Name) (var "owners"))
        ("owner" ~>
          Logic.ifElse (Sets.member (var "owner" :: TypedTerm ModuleName) (var "visible"))
            nothing
            (just $ ErrorPackaging.invalidPackageErrorUndeclaredDependency $
              ErrorPackaging.undeclaredDependencyError (var "ns") (var "refName") (var "owner"))))) $
  "findingsForDef" <~ ("def" ~>
    Optionals.mapOptional (var "findingForRef")
      (Sets.toList ((var "referencedNames" @@ var "def") :: TypedTerm (S.Set Name)))) $
  Lists.concat (Lists.map (var "findingsForDef") (Packaging.moduleDefinitions $ var "mod"))

-- ============================================================================
-- ValidationProfile-aware orchestrators
-- ============================================================================

-- | Extract the name from a Definition (term or type)
definitionName :: TypedTermDefinition (Definition -> Name)
definitionName = define "definitionName" $
  doc "Extract the name from a definition" $
  "def" ~>
  match _Definition (var "def") Nothing [
    _Definition_term>>: "td" ~> Packaging.termDefinitionName (var "td"),
    _Definition_type>>: "td" ~> Packaging.typeDefinitionName (var "td"),
    _Definition_primitive>>: "pd" ~> Packaging.primitiveDefinitionName (var "pd")]

-- | An empty ValidationResult (no errors, no warnings) parameterized by 'e'.
-- Used as the initial accumulator. Defined locally to avoid a cross-module
-- term dependency on hydra.core.validate.model.
emptyResult :: TypedTerm (ValidationResult e)
emptyResult = Validation.validationResult
  (list ([] :: [TypedTerm e]))
  (list ([] :: [TypedTerm e]))

-- ============================================================================
-- Profile-aware helpers (DSL definitions)
-- ============================================================================

-- | Test whether a rule is active in a profile (in either errorRules or
-- warningRules). Rules that are inactive are skipped entirely. Local
-- counterpart of 'enabled' in Validate/Core.hs; named 'enabledPackaging'
-- to avoid name clash if both modules are imported into the same scope
-- through 'Hydra.Validate.Packaging' / 'Hydra.Validate.Core'.
enabledPackaging :: TypedTermDefinition (ValidationProfile -> Name -> Bool)
enabledPackaging = define "enabledPackaging" $
  doc "True iff the given rule name appears in the profile's errorRules or warningRules." $
  "p" ~> "ruleName" ~>
  Logic.or
    (Sets.member (var "ruleName") (Validation.validationProfileErrorRules $ var "p"))
    (Sets.member (var "ruleName") (Validation.validationProfileWarningRules $ var "p"))

-- | The default validation profile for hydra.core.validate.packaging — i.e. the
-- kernel-strict packaging profile. Every per-module and per-package check
-- shipped by this module is classified as an error; no warnings;
-- 'maxErrors = 1' preserves the legacy 'first error wins' behaviour;
-- 'maxWarnings = 20' is a deliberately small starting cap.
--
-- Callers who want a less strict profile (e.g. non-kernel modules where
-- naming-convention or alphabetical-ordering violations should not block)
-- should construct their own profile by removing rules from this one.
kernelDefaultPackagingProfile :: TypedTermDefinition ValidationProfile
kernelDefaultPackagingProfile = define "kernelDefaultPackagingProfile" $
  doc "The default validation profile for module/package validation. Every kernel-shipped check classified as an error, except the warning-only rules in kernelPackagingWarningRuleNames; maxErrors=1, maxWarnings=20." $
  Validation.validationProfile
    (Sets.fromList $ list $ nameLift <$> kernelPackagingRuleNames)
    (Sets.fromList $ list $ nameLift <$> kernelPackagingWarningRuleNames)
    (int32 1)
    (int32 20)

-- | Validate a module against the kernel-default packaging profile,
-- returning the first error found or 'Nothing' if valid. Equivalent to
-- 'module'' applied to 'kernelDefaultPackagingProfile' with an empty
-- accumulator, then head-extracted; provided as a named entry point for
-- the common case of validating a kernel module under the strict
-- kernel-shipped rule set.
--
-- Intended for hand-written Source modules only (the ones that contribute
-- to 'Sources.kernelModules'). Do not apply to generator-derived modules
-- such as the 'hydra.core.dsl.*', 'hydra.core.encode.*', or 'hydra.core.decode.*'
-- families: their 'definitions' lists follow a semantic grouping which
-- would fail 'checkDefinitionOrdering'. Callers wanting custom rule
-- sets, multi-error accumulation, or warnings should use 'module'' with
-- an explicit 'ValidationProfile'.
kernelModule :: TypedTermDefinition (Module -> Maybe InvalidModuleError)
kernelModule = define "kernelModule" $
  doc "Validate a kernel module against all kernel-default packaging rules; returns the first error found or nothing if valid. Convenience wrapper around 'module'' with 'kernelDefaultPackagingProfile'." $
  "mod" ~>
  Lists.head $ Validation.validationResultErrors $
    module' @@ kernelDefaultPackagingProfile @@ emptyResult @@ var "mod"

-- | Validate a package against the kernel-default packaging profile.
-- See 'kernelModule' for the rationale and applicability constraints.
kernelPackage :: TypedTermDefinition (Package -> Maybe InvalidPackageError)
kernelPackage = define "kernelPackage" $
  doc "Validate a kernel package against all kernel-default packaging rules; returns the first error found or nothing if valid. Convenience wrapper around 'package' with 'kernelDefaultPackagingProfile'." $
  "pkg" ~>
  Lists.head $ Validation.validationResultErrors $
    package @@ kernelDefaultPackagingProfile @@ emptyResult @@ var "pkg"

-- | The subset of 'kernelPackagingRuleNames' downgraded from error to
-- warning by 'kernelPackagingProfileWithDocWarnings' (#575). Single source
-- of truth for that profile's warning set, so its construction (a filter
-- over 'kernelPackagingRuleNames') and its warning-set membership can never
-- drift apart.
--
-- Started as documentation-completeness only; re-enabling comprehensive
-- validation kept surfacing pre-existing definition-ordering and
-- naming-convention violations scattered across many hand-written DSL
-- source files (not concentrated in one or two files each -- every fix
-- revealed another violation in a DIFFERENT module of the same package),
-- so those two rules were folded in alongside documentation rather than
-- continuing an open-ended per-finding remediation chase. All three are
-- pre-existing content-quality gaps, not correctness bugs: they don't
-- affect generated code semantics, only conventions this check is now the
-- first thing to actually enforce.
kernelPackagingWarningRuleNamesForNonKernel :: [Name]
kernelPackagingWarningRuleNamesForNonKernel =
  [ qualifiedRule _InvalidModuleError _InvalidModuleError_missingDocumentation
  , qualifiedRule _InvalidModuleError _InvalidModuleError_definitionsOutOfOrder
  , qualifiedRule _InvalidModuleError _InvalidModuleError_invalidDefinitionName
  ]

-- | Same rule set as 'kernelDefaultPackagingProfile', but with the rules in
-- 'kernelPackagingWarningRuleNamesForNonKernel' downgraded from error to
-- warning (#575). This is a REMEDIATION-PERIOD profile for packages OTHER
-- than the kernel: at the time this profile was introduced, re-enabling
-- comprehensive validation surfaced large, pre-existing backlogs of
-- documentation-completeness, definition-ordering, and naming-convention
-- violations across several hand-written DSL source files outside
-- hydra-kernel, accumulated while the check was disabled. Per policy,
-- hydra-kernel is held to the full 'kernelDefaultPackagingProfile' (every
-- rule stays a hard gate there) from the start; every other package uses
-- this profile until its own backlog is remediated, at which point its
-- call site should move to 'kernelDefaultPackagingProfile' too --
-- expanding the fully-fatal set package by package rather than blocking
-- the whole fleet on the full backlog at once. 'maxWarnings' is set far
-- above the size of any single package's known backlog so accumulation is
-- not truncated and the true count remains visible.
kernelPackagingProfileWithDocWarnings :: TypedTermDefinition ValidationProfile
kernelPackagingProfileWithDocWarnings = define "kernelPackagingProfileWithDocWarnings" $
  doc "Non-kernel packaging profile (#575): identical to kernelDefaultPackagingProfile except the rules in kernelPackagingWarningRuleNamesForNonKernel (documentation, ordering, naming convention) are warnings, not errors, so each package's pre-existing backlog does not block sync until that package is promoted to the fully-fatal profile." $
  Validation.validationProfile
    (Sets.fromList $ list $ nameLift <$> L.filter (`L.notElem` kernelPackagingWarningRuleNamesForNonKernel) kernelPackagingRuleNames)
    (Sets.fromList $ list $ nameLift <$> (kernelPackagingWarningRuleNamesForNonKernel L.++ kernelPackagingWarningRuleNames))
    (int32 1)
    (int32 10000)

-- | Run 'checkUndeclaredDependencies' over every module in the given
-- universe, returning every finding across every module. Unlike 'module''
-- and 'package', this check is not scoped to a single 'Package' -- the
-- owning module of a cross-package reference may live outside the package
-- under test (see #574; the motivating incident was exactly this case) --
-- so it takes the whole universe of modules directly rather than being
-- wired through the per-'Package' 'ValidationProfile' orchestrator.
--
-- Not currently part of 'kernelPackagingRuleNames' / 'kernelDefaultPackagingProfile'
-- for the same reason: those assume single-'Package' scope throughout.
-- Callers wanting this check should call it directly, e.g. alongside
-- 'kernelModule'/'kernelPackage' at a pipeline's validation entry point.
kernelUniverseUndeclaredDependencies :: TypedTermDefinition (
  [Module] -> S.Set Name -> [InvalidPackageError])
kernelUniverseUndeclaredDependencies = define "kernelUniverseUndeclaredDependencies" $
  doc "Check every module in the given universe for undeclared cross-module dependencies, returning every finding." $
  "universe" ~> "primNames" ~>
  -- Build the owner map ONCE for the whole universe; checkUndeclaredDependencies
  -- takes it pre-built rather than rebuilding it per module, which would make
  -- this pass quadratic in the size of the universe (see #574 perf follow-up).
  "owners" <~ (undeclaredDependencyOwners @@ var "universe") $
  Lists.concat (Lists.map
    ("mod" ~> checkUndeclaredDependencies @@ var "owners" @@ var "primNames" @@ var "mod")
    (var "universe"))

-- | The full set of rule names classified as errors in
-- 'kernelDefaultPackagingProfile'. Single source of truth: any rule
-- wired into 'module'' or 'package' must appear here.
--
-- Note: the 'InvalidPackageError.invalidModule' variant is deliberately
-- excluded. It is not a per-rule check; it is the wrapper used by
-- 'package' to lift module-level findings into package-level findings.
-- That lift is unconditional: module errors are always promoted, governed
-- only by the same profile via the per-module rules. Including
-- 'invalidModule' in a profile would have no effect on validator
-- behaviour and would be misleading to callers.
-- | Rules which every kernel profile classifies as warnings, never errors (#857). A mismatch
-- between a signature's parameter name and the lambda binding it is suspicious but harmless,
-- since the lambda governs scope.
kernelPackagingWarningRuleNames :: [Name]
kernelPackagingWarningRuleNames =
  [ qualifiedRule _InvalidModuleError _InvalidModuleError_parameterNameMismatch ]

kernelPackagingRuleNames :: [Name]
kernelPackagingRuleNames = L.concat
  [ fmap (qualifiedRule _InvalidModuleError)
      [ _InvalidModuleError_conflictingVariantName
      , _InvalidModuleError_definitionNotInModuleName
      , _InvalidModuleError_definitionsOutOfOrder
      , _InvalidModuleError_duplicateDefinitionName
      , _InvalidModuleError_invalidDefinitionName
      , _InvalidModuleError_invalidModuleNameConvention
      , _InvalidModuleError_missingDocumentation
      , _InvalidModuleError_unnamedPrimitiveParameter]
  , fmap (qualifiedRule _InvalidPackageError)
      [ _InvalidPackageError_conflictingModuleName
      , _InvalidPackageError_duplicateModuleName
      , _InvalidPackageError_invalidPackageName
      , _InvalidPackageError_nestedModuleName]]

-- | Validate a module against the given ValidationProfile, threading a
-- 'ValidationResult InvalidModuleError' accumulator. Each per-rule check
-- is wrapped with 'guardedModuleRule', so checks whose rule is absent
-- from both 'errorRules' and 'warningRules' are skipped entirely.
-- Findings are classified into errors vs warnings per the profile and
-- bounded by 'maxErrors' / 'maxWarnings'. Errors hard-stop the rule
-- sequence once the cap is reached; warnings continue accumulating up to
-- 'maxWarnings' but never cause termination.
module' :: TypedTermDefinition (
  ValidationProfile
  -> ValidationResult InvalidModuleError
  -> Module
  -> ValidationResult InvalidModuleError)
module' = define "module" $
  doc "Validate a module against the given ValidationProfile, accumulating findings into a ValidationResult. Errors hard-stop the rule sequence once maxErrors is reached." $
  "p" ~> "acc0" ~> "mod" ~>
  -- Each rule check is run in turn; appendFindingModule classifies the
  -- finding (if any) and re-checks the cap. The cap is also re-checked
  -- explicitly between rules via 'foldl' over a list of guarded checks
  -- so we don't waste work running a rule whose finding would be dropped.
  Lists.foldl
    ("acc" ~> "guarded" ~>
      Logic.ifElse
        (Ordering.gte
          (Lists.length $ Validation.validationResultErrors $ var "acc")
          (Validation.validationProfileMaxErrors $ var "p"))
        (var "acc")
        (appendFindingModule @@ var "p" @@ var "acc" @@ var "guarded"))
    (var "acc0")
    (list [
      guardedModuleRule (var "p") _InvalidModuleError _InvalidModuleError_conflictingVariantName
        (checkConflictingVariantNames @@ var "mod"),
      guardedModuleRule (var "p") _InvalidModuleError _InvalidModuleError_missingDocumentation
        (checkDefinitionDocumentation @@ var "mod"),
      guardedModuleRule (var "p") _InvalidModuleError _InvalidModuleError_invalidDefinitionName
        (checkDefinitionNameConvention @@ var "mod"),
      guardedModuleRule (var "p") _InvalidModuleError _InvalidModuleError_definitionNotInModuleName
        (checkDefinitionModuleNames @@ var "mod"),
      guardedModuleRule (var "p") _InvalidModuleError _InvalidModuleError_definitionsOutOfOrder
        (checkDefinitionOrdering @@ var "mod"),
      guardedModuleRule (var "p") _InvalidModuleError _InvalidModuleError_duplicateDefinitionName
        (checkDuplicateDefinitionNames @@ var "mod"),
      guardedModuleRule (var "p") _InvalidModuleError _InvalidModuleError_invalidModuleNameConvention
        (checkModuleNameConvention @@ var "mod"),
      guardedModuleRule (var "p") _InvalidModuleError _InvalidModuleError_unnamedPrimitiveParameter
        (checkPrimitiveParameterNames @@ var "mod"),
      guardedModuleRule (var "p") _InvalidModuleError _InvalidModuleError_parameterNameMismatch
        (checkParameterNameMismatch @@ var "mod")])

-- | Validate a package against the given ValidationProfile, threading a
-- 'ValidationResult InvalidPackageError' accumulator. Runs the
-- package-level rules first, then walks the package's modules, lifting
-- each module-level error/warning into an InvalidPackageError via
-- 'invalidModule'. Hard-stops once the errors list reaches 'maxErrors'.
package :: TypedTermDefinition (
  ValidationProfile
  -> ValidationResult InvalidPackageError
  -> Package
  -> ValidationResult InvalidPackageError)
package = define "package" $
  doc "Validate a package against the given ValidationProfile, accumulating findings into a ValidationResult. Errors hard-stop traversal once maxErrors is reached." $
  "p" ~> "acc0" ~> "pkg" ~>
  -- First: run the package-level rules sequentially through appendFindingPackage.
  "accPkg" <~ Lists.foldl
    ("acc" ~> "guarded" ~>
      Logic.ifElse
        (Ordering.gte
          (Lists.length $ Validation.validationResultErrors $ var "acc")
          (Validation.validationProfileMaxErrors $ var "p"))
        (var "acc")
        (appendFindingPackage @@ var "p" @@ var "acc" @@ var "guarded"))
    (var "acc0")
    (list [
      guardedPackageRule (var "p") _InvalidPackageError _InvalidPackageError_conflictingModuleName
        (checkConflictingModuleNames @@ var "pkg"),
      guardedPackageRule (var "p") _InvalidPackageError _InvalidPackageError_duplicateModuleName
        (checkDuplicateModuleNames @@ var "pkg"),
      guardedPackageRule (var "p") _InvalidPackageError _InvalidPackageError_invalidPackageName
        (checkPackageNameConvention @@ var "pkg"),
      guardedPackageRule (var "p") _InvalidPackageError _InvalidPackageError_nestedModuleName
        (checkNestedModuleNames @@ var "pkg")]) $
  -- Second: walk each module, lifting module-level findings into
  -- package-level findings via invalidModule. Each step produces a fresh
  -- ValidationResult InvalidModuleError starting from emptyResult,
  -- whose contents we then re-append to the running package-level
  -- accumulator. 'invalidModule' is the InvalidPackageError wrapper.
  Lists.foldl
    ("acc" ~> "mod" ~>
      Logic.ifElse
        (Ordering.gte
          (Lists.length $ Validation.validationResultErrors $ var "acc")
          (Validation.validationProfileMaxErrors $ var "p"))
        (var "acc")
        ("mr" <~ (module' @@ var "p" @@ emptyResult @@ var "mod") $
          -- Lift module-level errors (and warnings) into package-level
          -- findings. The resulting list is appended in order to 'acc'
          -- subject to the profile bounds.
          "liftedErrs" <~ Lists.map
            ("e" ~> ErrorPackaging.invalidPackageErrorInvalidModule (var "e"))
            (Validation.validationResultErrors $ var "mr") $
          "liftedWrns" <~ Lists.map
            ("w" ~> ErrorPackaging.invalidPackageErrorInvalidModule (var "w"))
            (Validation.validationResultWarnings $ var "mr") $
          -- Concat lists and re-bound to maxErrors / maxWarnings via Lists.take.
          "newErrs" <~ Lists.take
            (Validation.validationProfileMaxErrors $ var "p")
            (Lists.concat2 (Validation.validationResultErrors $ var "acc") (var "liftedErrs")) $
          "newWrns" <~ Lists.take
            (Validation.validationProfileMaxWarnings $ var "p")
            (Lists.concat2 (Validation.validationResultWarnings $ var "acc") (var "liftedWrns")) $
          Validation.validationResult (var "newErrs") (var "newWrns")))
    (var "accPkg")
    (Packaging.packageModules $ var "pkg")

-- ============================================================================
-- Convenience entry points (kernel-strict)
-- ============================================================================

-- | Compose a fully qualified rule identifier from a union-type qualified
-- name and a variant local name, joined with '.'. Mirrors the
-- 'qualifiedRule' helper in Validate/Core.hs. Used at profile-construction
-- time to derive rule IDs like
-- 'hydra.core.error.packaging.InvalidModuleError.duplicateDefinitionName' from
-- the generated _InvalidModuleError and _InvalidModuleError_duplicateDefinitionName
-- constants.
qualifiedRule :: Name -> Name -> Name
qualifiedRule (Name u) (Name v) = Name (L.concat [u, ".", v])

-- | Wrap a leaf-shaped 'Maybe InvalidModuleError' finding with the rule that
-- produced it, gated by the active profile. If the rule's qualified name is
-- not in either errorRules or warningRules, the inner finding expression is
-- never evaluated. When the rule is enabled and the inner finding is Just,
-- returns 'Just (ruleName, payload)'; otherwise 'Nothing'.
guardedModuleRule
  :: TypedTerm ValidationProfile
  -> Name -- ^ Union-type qualified name (e.g. _InvalidModuleError).
  -> Name -- ^ Variant local name (e.g. _InvalidModuleError_duplicateDefinitionName).
  -> TypedTerm (Maybe InvalidModuleError) -- ^ The leaf-shaped finding term.
  -> TypedTerm (Maybe (Name, InvalidModuleError))
guardedModuleRule profile unionName variantName findingExpr =
  Logic.ifElse (enabledPackaging @@ profile @@ ruleNameTerm)
    (Optionals.map ("f" ~> pair ruleNameTerm (var "f")) findingExpr)
    nothing
  where
    ruleNameTerm = nameLift (qualifiedRule unionName variantName)

-- | Package-side counterpart of 'guardedModuleRule'.
guardedPackageRule
  :: TypedTerm ValidationProfile
  -> Name
  -> Name
  -> TypedTerm (Maybe InvalidPackageError)
  -> TypedTerm (Maybe (Name, InvalidPackageError))
guardedPackageRule profile unionName variantName findingExpr =
  Logic.ifElse (enabledPackaging @@ profile @@ ruleNameTerm)
    (Optionals.map ("f" ~> pair ruleNameTerm (var "f")) findingExpr)
    nothing
  where
    ruleNameTerm = nameLift (qualifiedRule unionName variantName)
