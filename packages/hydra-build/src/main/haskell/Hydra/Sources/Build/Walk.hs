module Hydra.Sources.Build.Walk where

-- Standard imports for kernel terms modules
import Hydra.Kernel
import qualified Hydra.Core.Dsl.Paths        as Paths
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


-- | Pure directory-traversal decision helpers (#416, #666 enumeration cluster).
--
-- The build drivers enumerate directories in several places — check-oil-and-water
-- globs @heads/**/package.yaml@, digest discovery finds packages with digests,
-- orphan reconciliation walks generated trees. #666 ratified that recursive
-- traversal is composed (not a new primitive) and, following every other #416
-- promotion, the pure DECISION is promoted while the effect stays native: a
-- host-native walker performs the @listDirectory@\/@status@ recursion and passes
-- the flat relative paths it observed into these pure helpers, which decide
-- ordering and which paths match. This keeps the family effect-free and
-- translingual (no DSL term module composes effects) and honors #666's
-- "compose, don't add a primitive": the composition lives in the native driver
-- calling these promoted pure helpers.
--
-- Determinism — the whole point of the exercise, since @listDirectory@ is
-- unordered — lives entirely in the pure part ('sortPaths'). Paths are
-- forward-slash-separated relative strings, as the drivers already normalize.
-- The two glob shapes the drivers actually use are covered as pure filters:
-- @**/<name>@ (base-name match, 'filterByBaseName') and @*.<ext>@ (extension
-- match, 'filterByExtension').
ns :: ModuleName
ns = ModuleName "hydra.build.walk"

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModuleName ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [
              ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists",
              ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.optionals",
              ModuleName "hydra.core.lib.ordering", ModuleName "hydra.core.lib.strings"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Pure directory-traversal decision helpers: deterministic ordering and basename matching over observed paths")}
  where
   definitions = [
     toDefinition baseName,
     toDefinition extensionOf,
     toDefinition filterByBaseName,
     toDefinition filterByExtension,
     toDefinition matchesBaseName,
     toDefinition matchesExtension,
     toDefinition sortPaths]

-- | The final @/@-separated segment of a path: e.g. @"heads/java/package.yaml"@
-- yields @"package.yaml"@; a path with no @/@ yields itself. Empty input yields
-- empty.
baseName :: TypedTermDefinition (String -> String)
baseName = define "baseName" $
  doc "The final /-separated segment of a path (its file name)" $
  "path" ~>
  Optionals.match
    (Lists.last (Strings.splitOn (string "/") (var "path")))
    (var "path")
    ("seg" ~> var "seg")

-- | The extension of a path: the segment of its file name after the final @.@, or
-- the empty string if the file name has no @.@. E.g. @"heads/java/Foo.java"@ yields
-- @"java"@; @"heads/java/README"@ yields @""@. A leading-dot name like @".gitignore"@
-- (single dot part after the split of @".gitignore"@ into @["", "gitignore"]@) yields
-- @"gitignore"@ — dotfiles are pre-filtered by the driver, so this edge case is not
-- exercised in practice.
extensionOf :: TypedTermDefinition (String -> String)
extensionOf = define "extensionOf" $
  doc "The extension of a path (after the final . in its file name), or empty if none" $
  "path" ~>
  "dotParts" <~ Strings.splitOn (string ".") (baseName @@ var "path") $
  Logic.ifElse (Ordering.gt (Lists.length (var "dotParts")) (int32 1))
    (Optionals.match (Lists.last (var "dotParts")) (string "") ("ext" ~> var "ext"))
    (string "")

-- | The paths whose base name equals the given file name, ordered deterministically
-- (via 'sortPaths'). This is the pure core of a @**/<name>@ glob — e.g.
-- @filterByBaseName "package.yaml" observed@ selects every @heads/**/package.yaml@
-- the native walker found, in a stable order. The native driver does the walking;
-- this decides which paths count and in what order.
filterByBaseName :: TypedTermDefinition (String -> [String] -> [String])
filterByBaseName = define "filterByBaseName" $
  doc "Paths whose file name equals the given name, sorted deterministically" $
  "name" ~> "paths" ~>
  sortPaths @@ (Lists.filter ("path" ~> matchesBaseName @@ var "name" @@ var "path") (var "paths"))

-- | The paths whose extension equals the given extension, ordered deterministically
-- (via 'sortPaths'). This is the pure core of a @*.<ext>@ glob — e.g.
-- @filterByExtension "yaml" observed@ selects every @*.yaml@ the native walker found,
-- in a stable order. The extension is given without the leading @.@.
filterByExtension :: TypedTermDefinition (String -> [String] -> [String])
filterByExtension = define "filterByExtension" $
  doc "Paths whose extension equals the given extension, sorted deterministically" $
  "ext" ~> "paths" ~>
  sortPaths @@ (Lists.filter ("path" ~> matchesExtension @@ var "ext" @@ var "path") (var "paths"))

-- | Whether a path's base name (final @/@-segment) equals the given file name.
-- Segment-wise, so @"package.yaml"@ matches @"heads/java/package.yaml"@ but not
-- @"heads/java/my-package.yaml"@.
matchesBaseName :: TypedTermDefinition (String -> String -> Bool)
matchesBaseName = define "matchesBaseName" $
  doc "Whether a path's file name equals the given name" $
  "name" ~> "path" ~>
  Equality.equal (baseName @@ var "path") (var "name")

-- | Whether a path's extension (the part of its file name after the final @.@)
-- equals the given extension. The extension is given without the leading @.@, so
-- @"yaml"@ matches @"heads/java/build.yaml"@ but not @"heads/java/build.yamlx"@.
matchesExtension :: TypedTermDefinition (String -> String -> Bool)
matchesExtension = define "matchesExtension" $
  doc "Whether a path's extension equals the given extension" $
  "ext" ~> "path" ~>
  Equality.equal (extensionOf @@ var "path") (var "ext")

-- | Sort a list of paths into a deterministic (ascending) order. This is where
-- the determinism lives — @listDirectory@ makes no ordering guarantee, so any
-- observed-path list must be sorted before it feeds a digest or a stable output.
sortPaths :: TypedTermDefinition ([String] -> [String])
sortPaths = define "sortPaths" $
  doc "Sort a list of paths into a deterministic ascending order" $
  "paths" ~> Lists.sort (var "paths")
