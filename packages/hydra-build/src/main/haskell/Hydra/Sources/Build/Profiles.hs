module Hydra.Sources.Build.Profiles where

-- Standard imports for kernel terms modules
import Hydra.Kernel hiding (
  filterModuleNames, moduleNameMatches, moduleNameMatchesAny, partitionScannedModules, selectFamilyModules,
  typeDefiningModuleNames)
import qualified Hydra.Core.Overlay.Haskell.Bootstrap         as Bootstrap
import qualified Hydra.Core.Dsl.Lib.Equality as Equality
import qualified Hydra.Core.Dsl.Lib.Lists    as Lists
import qualified Hydra.Core.Dsl.Lib.Logic    as Logic
import qualified Hydra.Core.Dsl.Lib.Math     as Math
import qualified Hydra.Core.Dsl.Lib.Optionals   as Optionals
import qualified Hydra.Core.Dsl.Lib.Ordering as Ordering
import qualified Hydra.Core.Dsl.Lib.Sets     as Sets
import qualified Hydra.Core.Dsl.Lib.Strings  as Strings
import qualified Hydra.Core.Dsl.Packaging       as Packaging
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms     as Phantoms
import qualified Hydra.Core.Dsl.Errors       as Error
import           Hydra.Sources.Kernel.Types.All
import           Prelude hiding ((++))
import qualified Data.List                   as L

import qualified Hydra.Sources.Build.Format as Format
import qualified Hydra.Sources.Build.Modules as Modules


-- | Evaluation of package generation profiles (#851).
--
-- A package descriptor (packages/<pkg>/package.json, typed as hydra.build.format.PackageDescriptor) declares the
-- package's source modules ("modules") and, per family of derived modules, which main modules get one
-- ("generation"). This module is the translingual evaluator every host and driver shares, so that the module
-- lists in manifest.json, the Haskell exec drivers, and the native Java/Python/Scala drivers cannot drift apart.
-- bin/lib/generation_profile.py is its Python mirror, used by the toolchain-free CI guard.
--
-- The format records are accessed through Name literals rather than generated accessors (as in
-- hydra.build.registry), so this authoring source does not import generated code.
ns :: ModuleName
ns = ModuleName "hydra.build.profiles"

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModuleName ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [
              ModuleName "hydra.build.format", ModuleName "hydra.build.modules", ModuleName "hydra.core.errors",
              ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists",
              ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.math",
              ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.ordering",
              ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.lib.strings",
              ModuleName "hydra.core.packaging"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just ("Evaluation of package generation profiles:"
              L.++ " which source modules are main or test modules, and which main modules get each family of derived modules."
              L.++ " See https://github.com/CategoricalData/hydra/issues/851"))}
  where
   definitions = [
     toDefinition filterModuleNames,
     toDefinition moduleNameMatches,
     toDefinition moduleNameMatchesAny,
     toDefinition partitionScannedModules,
     toDefinition selectFamilyModules,
     toDefinition typeDefiningModuleNames]

familySelectionName :: Name
familySelectionName = Name "hydra.build.format.FamilySelection"

moduleFilterName :: Name
moduleFilterName = Name "hydra.build.format.ModuleFilter"

moduleScanName :: Name
moduleScanName = Name "hydra.build.format.ModuleScan"

moduleSelectorName :: Name
moduleSelectorName = Name "hydra.build.format.ModuleSelector"

-- | An optional list of patterns, defaulting to the empty list.
patternsOrEmpty :: TypedTerm (Maybe [String]) -> TypedTerm [String]
patternsOrEmpty = Optionals.withDefault (list ([] :: [TypedTerm String]))

-- | The module names which match some include pattern of a ModuleFilter and no exclude pattern, in input order.
filterModuleNames :: TypedTermDefinition (Term -> [ModuleName] -> [ModuleName])
filterModuleNames = define "filterModuleNames" $
  doc "The module names which match some include pattern of a module filter and no exclude pattern, in input order" $
  "flt" ~> "names" ~>
  "include" <~ patternsOrEmpty (project moduleFilterName (Name "include") @@ var "flt") $
  "exclude" <~ patternsOrEmpty (project moduleFilterName (Name "exclude") @@ var "flt") $
  Lists.filter
    ("n" ~> Logic.and
      (moduleNameMatchesAny @@ var "include" @@ var "n")
      (Logic.not $ moduleNameMatchesAny @@ var "exclude" @@ var "n"))
    (var "names")

-- | Whether a module-name pattern matches a module name. A pattern is either an exact module name, or
-- "prefix.*", which matches every module whose name begins with "prefix.".
moduleNameMatches :: TypedTermDefinition (String -> ModuleName -> Bool)
moduleNameMatches = define "moduleNameMatches" $
  doc "Whether a module-name pattern (an exact name, or \"prefix.*\") matches a module name" $
  "pat" ~> "mn" ~>
  "name" <~ Packaging.unModuleName (var "mn") $
  "patChars" <~ Strings.toList (var "pat") $
  "patLen" <~ Lists.length (var "patChars") $
  "isPrefixPattern" <~ Logic.and
    (Ordering.gte (var "patLen") (int32 2))
    (Equality.equal (Strings.fromList $ Lists.drop (Math.sub (var "patLen") (int32 2)) (var "patChars")) (string ".*")) $
  -- the prefix keeps its trailing ".", so "a.b.*" matches "a.b.c" but not "a.bc"
  "prefix" <~ Strings.fromList (Lists.take (Math.sub (var "patLen") (int32 1)) (var "patChars")) $
  Logic.ifElse (var "isPrefixPattern")
    (Equality.equal
      (Strings.fromList $ Lists.take (Strings.length $ var "prefix") (Strings.toList $ var "name"))
      (var "prefix"))
    (Equality.equal (var "pat") (var "name"))

-- | Whether any of a list of module-name patterns matches a module name.
moduleNameMatchesAny :: TypedTermDefinition ([String] -> ModuleName -> Bool)
moduleNameMatchesAny = define "moduleNameMatchesAny" $
  doc "Whether any of a list of module-name patterns matches a module name" $
  "pats" ~> "mn" ~>
  Logic.not $ Lists.isEmpty $ Lists.filter ("p" ~> moduleNameMatches @@ var "p" @@ var "mn") (var "pats")

-- | Partition the module names found by scanning a package's .hydra source tree into (main, test) modules, per
-- a ModuleScan: the test modules are those passing its test filter (none if the filter is absent). Both lists
-- are sorted.
partitionScannedModules :: TypedTermDefinition (Term -> [ModuleName] -> ([ModuleName], [ModuleName]))
partitionScannedModules = define "partitionScannedModules" $
  doc "Partition scanned module names into sorted (main, test) lists per a module scan's test filter" $
  "scan" ~> "names" ~>
  "sorted" <~ Lists.sort (Lists.distinct $ var "names") $
  "test" <~ Optionals.match (project moduleScanName (Name "test") @@ var "scan")
    (list ([] :: [TypedTerm ModuleName]))
    ("flt" ~> filterModuleNames @@ var "flt" @@ var "sorted") $
  "testSet" <~ Sets.fromList (var "test") $
  pair
    (Lists.filter ("n" ~> Logic.not $ Sets.member (var "n") (var "testSet")) (var "sorted"))
    (var "test")

-- | The main modules selected by one family's FamilySelection: sorted(distinct((base ∪ included) − excluded)),
-- where base is no module for "none", the type-defining modules for "types", and every main module for "all".
-- Fails if an include pattern matches no main module, which is almost always a stale or misspelled entry.
selectFamilyModules :: TypedTermDefinition (Term -> [ModuleName] -> [ModuleName] -> Either Error [ModuleName])
selectFamilyModules = define "selectFamilyModules" $
  doc ("The main modules selected by a family selection, given the package's main modules and its type-defining"
    L.++ " modules; fails if an include pattern matches no main module") $
  "sel" ~> "main" ~> "typeMods" ~>
  "include" <~ patternsOrEmpty (project familySelectionName (Name "include") @@ var "sel") $
  "exclude" <~ patternsOrEmpty (project familySelectionName (Name "exclude") @@ var "sel") $
  "typeSet" <~ Sets.fromList (var "typeMods") $
  "base" <~ match moduleSelectorName (project familySelectionName (Name "select") @@ var "sel") Nothing [
    Name "none" >>: "_" ~> list ([] :: [TypedTerm ModuleName]),
    Name "types" >>: "_" ~> Lists.filter ("n" ~> Sets.member (var "n") (var "typeSet")) (var "main"),
    Name "all" >>: "_" ~> var "main"] $
  "unmatched" <~ Lists.filter
    ("p" ~> Lists.isEmpty $ Lists.filter ("n" ~> moduleNameMatches @@ var "p" @@ var "n") (var "main"))
    (var "include") $
  "included" <~ Lists.filter ("n" ~> moduleNameMatchesAny @@ var "include" @@ var "n") (var "main") $
  Optionals.match (Lists.head $ var "unmatched")
    (right $ Lists.sort $ Lists.distinct $ Lists.filter
      ("n" ~> Logic.not $ moduleNameMatchesAny @@ var "exclude" @@ var "n")
      (Lists.concat2 (var "base") (var "included")))
    ("p" ~> left $ Error.errorOther $ Error.otherError $ Strings.concat $ list [
      string "generation profile: include pattern ",
      var "p",
      string " matches no main module of the package"])

-- | The names of the modules containing at least one type definition, in input order.
typeDefiningModuleNames :: TypedTermDefinition ([Module] -> [ModuleName])
typeDefiningModuleNames = define "typeDefiningModuleNames" $
  doc "The names of the modules containing at least one type definition, in input order" $
  "mods" ~> Lists.map ("m" ~> Packaging.moduleName $ var "m") (Modules.filterTypeModules @@ var "mods")
