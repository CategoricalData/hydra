{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Haskell.Utils where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                   as Phantoms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Annotations                     as Annotations
import qualified Hydra.Core.Overlay.Haskell.Bootstrap                       as Bootstrap
import qualified Hydra.Core.Overlay.Haskell.Dsl.LiteralTypes                    as LiteralTypes
import qualified Hydra.Core.Overlay.Haskell.Dsl.Literals                        as Literals
import qualified Hydra.Core.Dsl.Paths                  as Paths
import qualified Hydra.Core.Dsl.Ast                        as Ast
import qualified Hydra.Core.Overlay.Haskell.Dsl.Base                       as MetaBase
import qualified Hydra.Core.Dsl.Coders                     as Coders
import qualified Hydra.Core.Dsl.Util                    as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core                       as Core
import qualified Hydra.Core.Dsl.Errors                     as Error
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Graph                      as Graph
import qualified Hydra.Core.Dsl.Json.Model                       as Json
import qualified Hydra.Core.Dsl.Lib.Chars                  as Chars
import qualified Hydra.Core.Dsl.Lib.Eithers                as Eithers
import qualified Hydra.Core.Dsl.Lib.Equality               as Equality
import qualified Hydra.Core.Dsl.Lib.Ordering as Ordering
import qualified Hydra.Core.Dsl.Lib.Lists                  as Lists
import qualified Hydra.Core.Dsl.Lib.Literals               as Literals
import qualified Hydra.Core.Dsl.Lib.Logic                  as Logic
import qualified Hydra.Core.Dsl.Lib.Maps                   as Maps
import qualified Hydra.Core.Dsl.Lib.Math                   as Math
import qualified Hydra.Core.Dsl.Lib.Optionals                 as Optionals
import qualified Hydra.Core.Dsl.Lib.Pairs                  as Pairs
import qualified Hydra.Core.Dsl.Lib.Sets                   as Sets
import qualified Hydra.Core.Dsl.Packaging                     as Packaging
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms                      as MetaTerms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                    as Testing
import qualified Hydra.Core.Dsl.Topology                   as Topology
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types                      as MetaTypes
import qualified Hydra.Core.Dsl.Typing                     as Typing
import qualified Hydra.Core.Dsl.Util                       as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants                   as Variants
import qualified Hydra.Core.Overlay.Haskell.Dsl.Prims                           as Prims
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Tabular                         as Tabular
import qualified Hydra.Core.Overlay.Haskell.Dsl.Terms                           as Terms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Tests                           as Tests
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types                           as Types
import qualified Hydra.Sources.Kernel.Terms.Adapt           as Adapt
import qualified Hydra.Sources.Kernel.Terms.All            as KernelTerms
import qualified Hydra.Sources.Kernel.Terms.Annotations    as Annotations
import qualified Hydra.Sources.Kernel.Terms.Arity          as Arity
import qualified Hydra.Sources.Kernel.Terms.Checking       as Checking
import qualified Hydra.Sources.Kernel.Terms.Constants      as Constants
import qualified Hydra.Sources.Kernel.Terms.Extract.Core   as ExtractCore
import qualified Hydra.Sources.Kernel.Terms.Extract.Util   as ExtractUtil
import qualified Hydra.Sources.Kernel.Terms.Formatting     as Formatting
import qualified Hydra.Sources.Kernel.Terms.Inference      as Inference
import qualified Hydra.Sources.Kernel.Terms.Languages      as Languages
import qualified Hydra.Sources.Kernel.Terms.Lexical        as Lexical
import qualified Hydra.Sources.Kernel.Terms.Literals       as Literals
import qualified Hydra.Sources.Kernel.Terms.Names          as Names
import qualified Hydra.Sources.Kernel.Terms.Reduction      as Reduction
import qualified Hydra.Sources.Kernel.Terms.Reflect        as Reflect
import qualified Hydra.Sources.Kernel.Terms.Strip          as Strip
import qualified Hydra.Sources.Kernel.Terms.Analysis       as Analysis
import qualified Hydra.Sources.Kernel.Terms.Serialization  as Serialization
import qualified Hydra.Sources.Kernel.Terms.Print.Paths as PrintPaths
import qualified Hydra.Sources.Kernel.Terms.Print.Core      as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Print.Graph     as PrintGraph
import qualified Hydra.Sources.Kernel.Terms.Print.Variants      as PrintVariants
import qualified Hydra.Sources.Kernel.Terms.Print.Typing    as PrintTyping
import qualified Hydra.Sources.Kernel.Terms.Sorting        as Sorting
import qualified Hydra.Sources.Kernel.Terms.Substitution   as Substitution
import qualified Hydra.Sources.Kernel.Terms.Templates      as Templates
import qualified Hydra.Sources.Kernel.Terms.Unification    as Unification
import qualified Hydra.Sources.Kernel.Types.All            as KernelTypes
import           Prelude hiding ((++))
import qualified Data.Int                                  as I
import qualified Data.List                                 as L
import qualified Data.Map                                  as M
import qualified Data.Set                                  as S
import qualified Data.Maybe                                as Y

-- Additional imports
import qualified Hydra.Haskell.Syntax as H
import qualified Hydra.Sources.Haskell.Syntax as HaskellSyntax
import qualified Hydra.Sources.Haskell.Language as HaskellLanguage
import qualified Hydra.Sources.Kernel.Terms.Formatting as Formatting


type HaskellNamespaces = ModuleNames H.ModuleName

ns :: ModuleName
ns = ModuleName "hydra.haskell.utils"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.analysis", ModuleName "hydra.core.formatting", ModuleName "hydra.core.graph", ModuleName "hydra.core.lib.eithers", ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.math", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.ordering", ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.model", ModuleName "hydra.core.names", ModuleName "hydra.core.packaging", ModuleName "hydra.core.strip", ModuleName "hydra.core.util", ModuleName "hydra.haskell.language", ModuleName "hydra.haskell.syntax"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Utilities for working with Haskell syntax trees")}
  where
    definitions = [
      toDefinition applicationPattern,
      toDefinition elementReference,
      toDefinition hsapp,
      toDefinition hslambda,
      toDefinition hslit,
      toDefinition hsvar,
      toDefinition namespacesForModule,
      toDefinition newtypeAccessorName,
      toDefinition rawName,
      toDefinition recordFieldReference,
      toDefinition sanitizeHaskellName,
      toDefinition simpleName,
      toDefinition simpleValueBinding,
      toDefinition toTypeApplication,
      toDefinition typeNameForRecord,
      toDefinition unionFieldReference,
      toDefinition unpackForallType]

applicationPattern :: TypedTermDefinition (H.Name -> [H.Pattern] -> H.Pattern)
applicationPattern = haskellUtilsDefinition "applicationPattern" $
  doc "Create an application pattern from a name and argument patterns" $
  "name" ~> "args" ~>
  inject H._Pattern H._Pattern_application $
    record H._ApplicationPattern [
      H._ApplicationPattern_name>>: var "name",
      H._ApplicationPattern_args>>: var "args"]

elementReference :: TypedTermDefinition (HaskellNamespaces -> Name -> H.Name)
elementReference = haskellUtilsDefinition "elementReference" $
  doc "Generate a Haskell name reference for a Hydra element" $
  "namespaces" ~> "name" ~> lets [
    "namespacePair">: Util.moduleNamesFocus $ var "namespaces",
    "gname">: Pairs.first $ var "namespacePair",
    "gmod">: unwrap H._ModuleName @@ (Pairs.second $ var "namespacePair"),
    "namespacesMap">: Util.moduleNamesMapping $ var "namespaces",
    "qname">: Names.qualifyName @@ var "name",
    "local">: Util.qualifiedNameLocal $ var "qname",
    "escLocal">: sanitizeHaskellName @@ var "local",
    "mns">: Util.qualifiedNameModuleName $ var "qname"] $
    Optionals.match (Util.qualifiedNameModuleName $ var "qname")
      (simpleName @@ var "local") $
      "ns" ~>
        Optionals.match (Maps.lookup (var "ns") (var "namespacesMap" :: TypedTerm (M.Map ModuleName H.ModuleName)))
          (simpleName @@ var "local") $
          "mn" ~> lets [
            "aliasStr">: unwrap H._ModuleName @@ var "mn"] $
            Logic.ifElse (Equality.equal (var "ns") (var "gname"))
              (simpleName @@ var "escLocal")
              (rawName @@ (Strings.concat $ list [
                var "aliasStr",
                string ".",
                sanitizeHaskellName @@ var "local"]))

haskellUtilsDefinition :: String -> TypedTerm a -> TypedTermDefinition a
haskellUtilsDefinition = definitionInModule module_

hsapp :: TypedTermDefinition (H.Expression -> H.Expression -> H.Expression)
hsapp = haskellUtilsDefinition "hsapp" $
  doc "Create a Haskell function application expression" $
  "l" ~> "r" ~>
    inject H._Expression H._Expression_application $
      record H._ApplicationExpression [
        H._ApplicationExpression_function>>: var "l",
        H._ApplicationExpression_argument>>: var "r"]

hslambda :: TypedTermDefinition (H.Name -> H.Expression -> H.Expression)
hslambda = haskellUtilsDefinition "hslambda" $
  doc "Create a Haskell lambda expression" $
  "name" ~> "rhs" ~>
    inject H._Expression H._Expression_lambda $
      record H._LambdaExpression [
        H._LambdaExpression_bindings>>: list [inject H._Pattern H._Pattern_name $ var "name"],
        H._LambdaExpression_inner>>: var "rhs"]

hslit :: TypedTermDefinition (H.Literal -> H.Expression)
hslit = haskellUtilsDefinition "hslit" $
  doc "Create a Haskell literal expression" $
  "lit" ~>
    inject H._Expression H._Expression_literal $ var "lit"

hsvar :: TypedTermDefinition (String -> H.Expression)
hsvar = haskellUtilsDefinition "hsvar" $
  doc "Create a Haskell variable expression from a string" $
  "s" ~>
    inject H._Expression H._Expression_variable $ (rawName @@ var "s")

namespacesForModule :: TypedTermDefinition (Module -> InferenceContext -> Graph -> Either Error HaskellNamespaces)
namespacesForModule = haskellUtilsDefinition "namespacesForModule" $
  doc ("Compute the Haskell module namespaces for a Hydra module. The alias-collision rule below"
    <> " (shortest original module name wins the shortest alias) is the canonical algorithm"
    <> " documented in docs/specification/syntax.md, \"Printer alias choice\" -- the textual"
    <> " syntax's own printer reuses it unchanged, skipping only the PascalCase-join step this"
    <> " Haskell-specific encoding needs on top.") $
  "mod" ~> "cx" ~> "g" ~>
    -- Collect dependency namespaces by walking the module's term/type
    -- contents (the primary source) AND from its declared
    -- moduleDependencies (the secondary source, filtered to namespaces
    -- that actually exist in the graph). The declared deps catch cases
    -- where a term carries reified data whose namespace is referenced
    -- only through the record-typeName / type-variable structure that
    -- termDependencyNames may skip (e.g., the lowered PrimitiveDefinition
    -- modules whose bindings are term-encoded records referencing
    -- hydra.core.packaging). We filter against the graph's existing
    -- namespaces so that synthesized sources' phantom deps (e.g.,
    -- hydra.core.decode.graph in hydra.core.decode.coders) don't produce import
    -- lines for nonexistent modules.
    "termNss" <<~ Analysis.moduleDependencyModuleNames @@ var "cx" @@ var "g" @@ true @@ true @@ true @@ true @@ var "mod" $
    "knownNss" <~ (Sets.fromList (Optionals.givens
      (Lists.map (asTerm Names.moduleNameOf) (Lists.concat2
        (Maps.keys (Graph.graphSchemaTypes (var "g")))
        (Maps.keys (Graph.graphBoundTerms (var "g")))))) :: TypedTerm (S.Set ModuleName)) $
    "rawDeclaredNss" <~ (Sets.fromList (Lists.map
      ("dep" ~> Packaging.moduleDependencyModule (var "dep"))
      (Packaging.moduleDependencies (var "mod"))) :: TypedTerm (S.Set ModuleName)) $
    "declaredNss" <~ (Sets.fromList (Lists.filter
      ("ns" ~> Sets.member (var "ns") (var "knownNss" :: TypedTerm (S.Set ModuleName)))
      (Sets.toList (var "rawDeclaredNss" :: TypedTerm (S.Set ModuleName)))) :: TypedTerm (S.Set ModuleName)) $
    "ownNs" <~ (Packaging.moduleName $ var "mod") $
    "nss" <~ (Sets.delete (var "ownNs") (Sets.union (var "termNss") (var "declaredNss")) :: TypedTerm (S.Set ModuleName)) $
    "ns" <~ var "ownNs" $
    "segmentsOf" <~ ("namespace" ~>
      Strings.splitOn (string ".") (unwrap _ModuleName @@ var "namespace")) $
    -- Build an alias by taking the last `n` segments of `segs`, capitalizing each,
    -- and concatenating. E.g. ["hydra","encode","core"] with n=2 becomes "EncodeCore".
    "aliasFromSuffix" <~ ("segs" ~> "n" ~> lets [
      "dropCount">: Math.sub (Lists.length $ var "segs") (var "n"),
      "suffix">: Lists.drop (var "dropCount") (var "segs"),
      "capitalizedSuffix">: Lists.map (asTerm Formatting.capitalize) (var "suffix")] $
      wrap H._ModuleName $ Strings.concat $ var "capitalizedSuffix") $
    "toModuleName" <~ ("namespace" ~>
      var "aliasFromSuffix" @@ (var "segmentsOf" @@ var "namespace") @@ (int32 1)) $
    "focusPair" <~ pair (var "ns") (var "toModuleName" @@ var "ns") $
    "nssAsList" <~ (Sets.toList (var "nss" :: TypedTerm (S.Set ModuleName))) $
    "segsMap" <~ ((Maps.fromList $ Lists.map
      ("nm" ~> pair (var "nm") (var "segmentsOf" @@ var "nm"))
      (var "nssAsList")) :: TypedTerm (M.Map ModuleName [String])) $
    -- Maximum number of segments across all dependency namespaces; used as an
    -- upper bound on how many disambiguation passes are needed. At least 1 so
    -- the fold runs at least once even for single-namespace inputs.
    "maxSegs" <~ Lists.foldl
      ("a" ~> "b" ~> Logic.ifElse (Ordering.gt (var "a") (var "b")) (var "a") (var "b"))
      (int32 1)
      (Lists.map ("nm" ~> Lists.length (var "segmentsOf" @@ var "nm")) (var "nssAsList")) $
    -- Disambiguation state: Map ModuleName Int, where the Int is the number of
    -- trailing segments currently used to form the alias. Every namespace starts
    -- at 1 (just the last segment, matching the legacy behavior).
    "initialState" <~ ((Maps.fromList $ Lists.map
      ("nm" ~> pair (var "nm") (int32 1))
      (var "nssAsList")) :: TypedTerm (M.Map ModuleName Int)) $
    "segsFor" <~ ("nm" ~> Optionals.withDefault (list ([] :: [TypedTerm String])) (Maps.lookup (var "nm") (var "segsMap" :: TypedTerm (M.Map ModuleName [String])))) $
    "takenFor" <~ ("state" ~> "nm" ~> Optionals.withDefault (int32 1) (Maps.lookup (var "nm") (var "state" :: TypedTerm (M.Map ModuleName Int)))) $
    -- One pass of the fixed point: within each collision group (namespaces
    -- currently sharing an alias), only namespaces with *more* segments than
    -- the shortest in the group grow. This realizes the "shortest module
    -- name gets the shortest alias" rule from issue #322: e.g. for
    -- {hydra.core.model, hydra.core.extract.model}, hydra.core.model stays `Core` and
    -- hydra.core.extract.model grows to `ExtractCore`.
    "growStep" <~ ("state" ~> "_ign" ~> lets [
      -- Parallel lists of (nm, segs, n, aliasStr, segCount) per namespace.
      "aliasEntries">: Lists.map
        ("nm" ~> lets [
          "segs">: var "segsFor" @@ var "nm",
          "n">: var "takenFor" @@ var "state" @@ var "nm",
          "segCount">: Lists.length $ var "segs",
          "aliasStr">: unwrap H._ModuleName @@ (var "aliasFromSuffix" @@ var "segs" @@ var "n")] $
          pair (var "nm") (pair (var "n") (pair (var "segCount") (var "aliasStr"))))
        (var "nssAsList"),
      -- Map alias-string -> number of namespaces producing that alias.
      "aliasCounts">: (Lists.foldl
        ("m" ~> "e" ~> lets [
          "k">: Pairs.second $ Pairs.second $ Pairs.second $ var "e"] $
          Maps.insert (var "k")
            (Math.add (int32 1) (Optionals.withDefault (int32 0) (Maps.lookup (var "k") (var "m" :: TypedTerm (M.Map String Int)))))
            (var "m" :: TypedTerm (M.Map String Int)))
        (Maps.empty :: TypedTerm (M.Map String Int))
        (var "aliasEntries") :: TypedTerm (M.Map String Int)),
      -- Map alias-string -> smallest total segment count among colliding namespaces.
      -- Used to identify the "winner" (shortest name) in each collision group.
      "aliasMinSegs">: (Lists.foldl
        ("m" ~> "e" ~> lets [
          "segCount">: Pairs.first $ Pairs.second $ Pairs.second $ var "e",
          "k">: Pairs.second $ Pairs.second $ Pairs.second $ var "e",
          "existing">: Maps.lookup (var "k") (var "m" :: TypedTerm (M.Map String Int))] $
          Maps.insert (var "k")
            (Optionals.match (var "existing")
              (var "segCount") $
              "prev" ~> Logic.ifElse (Ordering.lt (var "segCount") (var "prev")) (var "segCount") (var "prev"))
            (var "m" :: TypedTerm (M.Map String Int)))
        (Maps.empty :: TypedTerm (M.Map String Int))
        (var "aliasEntries") :: TypedTerm (M.Map String Int))] $
      -- Map alias-string -> number of colliding namespaces tied at the minimum
      -- segment count. If >1, every tied-minimum member must grow too (no one
      -- can unambiguously claim the shortest alias).
      lets [
        "aliasMinSegsCount">: (Lists.foldl
          ("m" ~> "e" ~> lets [
            "segCount">: Pairs.first $ Pairs.second $ Pairs.second $ var "e",
            "k">: Pairs.second $ Pairs.second $ Pairs.second $ var "e",
            "minSegs">: Optionals.withDefault (var "segCount") (Maps.lookup (var "k") (var "aliasMinSegs" :: TypedTerm (M.Map String Int)))] $
            Logic.ifElse (Equality.equal (var "segCount") (var "minSegs"))
              (Maps.insert (var "k")
                (Math.add (int32 1) (Optionals.withDefault (int32 0) (Maps.lookup (var "k") (var "m" :: TypedTerm (M.Map String Int)))))
                (var "m" :: TypedTerm (M.Map String Int)))
              (var "m" :: TypedTerm (M.Map String Int)))
          (Maps.empty :: TypedTerm (M.Map String Int))
          (var "aliasEntries") :: TypedTerm (M.Map String Int))] $
      (Maps.fromList $ Lists.map
        ("e" ~> lets [
          "nm">: Pairs.first $ var "e",
          "n">: Pairs.first $ Pairs.second $ var "e",
          "segCount">: Pairs.first $ Pairs.second $ Pairs.second $ var "e",
          "aliasStr">: Pairs.second $ Pairs.second $ Pairs.second $ var "e",
          "count">: Optionals.withDefault (int32 0) (Maps.lookup (var "aliasStr") (var "aliasCounts" :: TypedTerm (M.Map String Int))),
          "minSegs">: Optionals.withDefault (var "segCount") (Maps.lookup (var "aliasStr") (var "aliasMinSegs" :: TypedTerm (M.Map String Int))),
          "minSegsCount">: Optionals.withDefault (int32 0) (Maps.lookup (var "aliasStr") (var "aliasMinSegsCount" :: TypedTerm (M.Map String Int))),
          -- A namespace grows iff (1) its alias currently collides, (2) it
          -- still has room to grow, and (3) it is strictly longer than the
          -- shortest in its group OR the shortest position is tied (in which
          -- case no single winner exists and every tied-minimum must grow).
          "canGrow">: Logic.and
            (Ordering.gt (var "count") (int32 1))
            (Logic.and
              (Ordering.gt (var "segCount") (var "n"))
              (Logic.or
                (Ordering.gt (var "segCount") (var "minSegs"))
                (Ordering.gt (var "minSegsCount") (int32 1)))),
          "newN">: Logic.ifElse (var "canGrow") (Math.add (var "n") (int32 1)) (var "n")] $
          pair (var "nm") (var "newN"))
        (var "aliasEntries") :: TypedTerm (M.Map ModuleName Int))) $
    "finalState" <~ (Lists.foldl (var "growStep") (var "initialState") (Lists.replicate (var "maxSegs") unit)) $
    "resultMap" <~ ((Maps.fromList $ Lists.map
      ("nm" ~> pair (var "nm")
        (var "aliasFromSuffix" @@ (var "segsFor" @@ var "nm") @@ (var "takenFor" @@ var "finalState" @@ var "nm"))) $
      (var "nssAsList")) :: TypedTerm (M.Map ModuleName H.ModuleName)) $
    right $ Util.moduleNames (var "focusPair") (var "resultMap")

newtypeAccessorName :: TypedTermDefinition (Name -> String)
newtypeAccessorName = haskellUtilsDefinition "newtypeAccessorName" $
  doc "Generate an accessor name for a newtype wrapper (e.g., 'unFoo' for Foo)" $
  "name" ~>
    Strings.concat2 (string "un") (Names.localNameOf @@ var "name")

rawName :: TypedTermDefinition (String -> H.Name)
rawName = haskellUtilsDefinition "rawName" $
  doc "Create a raw Haskell name from a string without sanitization" $
  "n" ~>
    inject H._Name H._Name_normal $
      record H._QualifiedName [
        H._QualifiedName_qualifiers>>: list ([] :: [TypedTerm H.NamePart]),
        H._QualifiedName_unqualified>>: wrap H._NamePart $ var "n"]

recordFieldReference :: TypedTermDefinition (HaskellNamespaces -> Name -> Name -> H.Name)
recordFieldReference = haskellUtilsDefinition "recordFieldReference" $
  doc "Generate a Haskell name for a record field accessor" $
  "namespaces" ~> "sname" ~> "fname" ~> lets [
    "fnameStr">: unwrap _Name @@ var "fname",
    "qname">: Names.qualifyName @@ var "sname",
    "ns">: Util.qualifiedNameModuleName $ var "qname",
    "typeNameStr">: typeNameForRecord @@ var "sname",
    "decapitalized">: Formatting.decapitalize @@ var "typeNameStr",
    "capitalized">: Formatting.capitalize @@ var "fnameStr",
    "nm">: Strings.concat2 (var "decapitalized") (var "capitalized"),
    "qualName">: record _QualifiedName [
      _QualifiedName_moduleName>>: var "ns",
      _QualifiedName_local>>: var "nm"],
    "unqualName">: Names.unqualifyName @@ var "qualName"] $
    elementReference @@ var "namespaces" @@ var "unqualName"

sanitizeHaskellName :: TypedTermDefinition (String -> String)
sanitizeHaskellName = haskellUtilsDefinition "sanitizeHaskellName" $
  doc "Sanitize a string to be a valid Haskell identifier, escaping reserved words" $
  Formatting.sanitizeWithUnderscores @@ (HaskellLanguage.reservedWords)

simpleName :: TypedTermDefinition (String -> H.Name)
simpleName = haskellUtilsDefinition "simpleName" $
  doc "Create a sanitized Haskell name from a string" $
  compose (rawName) (sanitizeHaskellName)

simpleValueBinding :: TypedTermDefinition (H.Name -> H.Expression -> Maybe H.LocalBindings -> H.ValueBinding)
simpleValueBinding = haskellUtilsDefinition "simpleValueBinding" $
  doc "Create a simple value binding (e.g., 'foo = expr' or 'foo = expr where ...')" $
  "hname" ~> "rhs" ~> "bindings" ~> lets [
    "pat">: inject H._Pattern H._Pattern_application $
      record H._ApplicationPattern [
        H._ApplicationPattern_name>>: var "hname",
        H._ApplicationPattern_args>>: list ([] :: [TypedTerm H.Pattern])],
    "rightHandSide">: wrap H._RightHandSide $ var "rhs"] $
    inject H._ValueBinding H._ValueBinding_simple $
      record H._SimpleValueBinding [
        H._SimpleValueBinding_pattern>>: var "pat",
        H._SimpleValueBinding_rhs>>: var "rightHandSide",
        H._SimpleValueBinding_localBindings>>: var "bindings",
        H._SimpleValueBinding_comments>>: nothing]

toTypeApplication :: TypedTermDefinition ([H.Type] -> H.Type)
toTypeApplication = haskellUtilsDefinition "toTypeApplication" $
  doc "Convert a list of types into a nested type application" $
  "types" ~> lets [
    "dummyType">: inject H._Type H._Type_variable $ inject H._Name H._Name_normal $
      record H._QualifiedName [
        H._QualifiedName_qualifiers>>: list ([] :: [TypedTerm H.NamePart]),
        H._QualifiedName_unqualified>>: wrap H._NamePart $ string ""],
    "app">: "l" ~>
      Optionals.withDefault (var "dummyType")
        (Optionals.map
          ("p" ~> Logic.ifElse (Lists.isEmpty (Pairs.second (var "p")))
            (Pairs.first (var "p"))
            (inject H._Type H._Type_application $ record H._ApplicationType [
              H._ApplicationType_context>>: var "app" @@ (Pairs.second (var "p")),
              H._ApplicationType_argument>>: Pairs.first (var "p")]))
          (Lists.uncons (var "l")))] $
    var "app" @@ (Lists.reverse $ var "types")

typeNameForRecord :: TypedTermDefinition (Name -> String)
typeNameForRecord = haskellUtilsDefinition "typeNameForRecord" $
  doc "Extract the local type name from a fully qualified record type name" $
  "sname" ~> lets [
    "snameStr">: Core.unName $ var "sname",
    "parts">: Strings.splitOn (string ".") (var "snameStr")] $
    Optionals.withDefault (var "snameStr") (Lists.last (var "parts"))

unionFieldReference :: TypedTermDefinition (S.Set Name -> HaskellNamespaces -> Name -> Name -> H.Name)
unionFieldReference = haskellUtilsDefinition "unionFieldReference" $
  doc "Generate a Haskell name for a union variant constructor, with disambiguation" $
  "boundNames" ~> "namespaces" ~> "sname" ~> "fname" ~> lets [
    "fnameStr">: unwrap _Name @@ var "fname",
    "qname">: Names.qualifyName @@ var "sname",
    "ns">: Util.qualifiedNameModuleName $ var "qname",
    "typeNameStr">: typeNameForRecord @@ var "sname",
    "capitalizedTypeName">: Formatting.capitalize @@ var "typeNameStr",
    "capitalizedFieldName">: Formatting.capitalize @@ var "fnameStr",
    "deconflict">: "name" ~> lets [
      "tname">: Names.unqualifyName @@ record _QualifiedName [
        _QualifiedName_moduleName>>: var "ns",
        _QualifiedName_local>>: var "name"]] $
      Logic.ifElse (Sets.member (var "tname") (var "boundNames" :: TypedTerm (S.Set Name)))
        (var "deconflict" @@ Strings.concat2 (var "name") (string "_"))
        (var "name"),
    "nm">: var "deconflict" @@ Strings.concat2 (var "capitalizedTypeName") (var "capitalizedFieldName"),
    "qualName">: record _QualifiedName [
      _QualifiedName_moduleName>>: var "ns",
      _QualifiedName_local>>: var "nm"],
    "unqualName">: Names.unqualifyName @@ var "qualName"] $
    elementReference @@ var "namespaces" @@ var "unqualName"

unpackForallType :: TypedTermDefinition (Type -> ([Name], Type))
unpackForallType = haskellUtilsDefinition "unpackForallType" $
  doc "Unpack nested forall types into a list of type variables and the inner type" $
  "t" ~> match _Type (Strip.deannotateType @@ var "t")
    (Just $ pair (list ([] :: [TypedTerm Name])) (var "t")) [
    _Type_forall>>: "fat" ~> lets [
      "v">: Core.forallTypeParameter $ var "fat",
      "tbody">: Core.forallTypeBody $ var "fat",
      "recursiveResult">: unpackForallType @@ var "tbody",
      "vars">: Pairs.first $ var "recursiveResult",
      "finalType">: Pairs.second $ var "recursiveResult"] $
      pair (Lists.cons (var "v") (var "vars")) (var "finalType")]
