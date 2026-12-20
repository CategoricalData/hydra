{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Kernel.Terms.Print.Packaging where

-- Standard imports for kernel terms modules (slightly modified for conflict avoidance)
import Hydra.Kernel hiding (literalType)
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
import qualified Hydra.Core.Dsl.Lib.Ordering    as Ordering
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
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms     as Phantoms hiding (
  binding, field, fields, fieldType, floatType, floatValue, injection, integerType,
  integerValue, lambda, literal, literalType, project, term, type_, typeScheme)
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

import qualified Hydra.Sources.Kernel.Terms.Analysis as Analysis
import qualified Hydra.Sources.Kernel.Terms.Parse.Packaging as ParsePackaging
import qualified Hydra.Sources.Kernel.Terms.Print.Core as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Names as Names
import qualified Hydra.Sources.Kernel.Terms.Positions as Positions
import qualified Hydra.Sources.Kernel.Terms.Rewriting as Rewriting
import qualified Hydra.Sources.Kernel.Terms.Serialization as Serialization
import qualified Hydra.Sources.Kernel.Terms.Strip as Strip


-- NOTE: this module is a work-in-progress skeleton for #710. All syntax-design questions were
-- settled 2026-10-11 (see claude-hydra-messages/outbox/draft-syntax-extension-497-and-710.md,
-- now a pure historical record with zero open items) and doc-comment printing (EntityMetadata ->
-- '##' comments) is fully implemented below. The one remaining TODO is per-dependency 'as'-alias
-- printing (see importDecl's own comment) -- not a design gap, but blocked on PrintCore itself
-- gaining a minimal-name-choosing environment parameter (not yet implemented upstream in #497).
-- Builds against feature_497_print_parse_syntax's current (W4, post-printer-rewrite) Print/Core.hs
-- (now landed on origin/main, see branch plan 2026-10-09 entry); NOT YET build-verified in this
-- worktree due to stack-slot queue contention (see branch plan 2026-10-11 entries).

ns :: ModuleName
ns = ModuleName "hydra.core.print.packaging"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([Analysis.ns, ParsePackaging.ns, Positions.ns, PrintCore.ns, Names.ns, Rewriting.ns, Serialization.ns, Strip.ns] L.++ kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just "String representations of hydra.core.packaging types")}
  where
   definitions = [
     toDefinition aliasFromSuffix,
     toDefinition definition,
     toDefinition docCommentLinesOf,
     toDefinition entityMetadataDoc,
     toDefinition entityReferenceDoc,
     toDefinition growAliasesStep,
     toDefinition importDecl,
     toDefinition moduleAliases,
     toDefinition moduleAliasesWith,
     toDefinition module',
     toDefinition moduleDefinitionWith,
     toDefinition moduleDefinitionWithTypes,
     toDefinition moduleNameString,
     toDefinition omitNoneFieldsInDefinition,
     toDefinition omitNoneFieldsInTerm,
     toDefinition primitiveDefinitionDoc,
     toDefinition primitiveSignatureDocLines,
     toDefinition reformatModule,
     toDefinition termDefinition,
     toDefinition typeDefinition,
     toDefinition withDefinitionDoc]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_
-- | Print a module as a string, given the declared-name universe and a type env (every type
-- definition across the universe), leaving out record fields whose value is 'none' wherever the
-- record type is known (#877), as the JSON format does. 'moduleDefinitionWith' is the full form,
-- which prints every field. The parse-side counterpart is 'Parse.Packaging.parseModuleWithTypes',
-- which fills those fields back in, so the compact form round-trips.
moduleDefinitionWithTypes :: TypedTermDefinition (M.Map ModuleName (S.Set Name) -> M.Map Name Type -> Module -> String)
moduleDefinitionWithTypes = define "moduleDefinitionWithTypes" $
  doc "Print a module as a string, leaving out none-valued fields of known record types (#877)" $
  "universe" ~> "typeEnv" ~> "mod" ~>
  "ownTypes" <~ Maps.fromList (Optionals.givens (Lists.map
    ("def" ~> match _Definition (var "def") (Just nothing) [
      _Definition_type>>: "td" ~> just (pair
        (Packaging.typeDefinitionName $ var "td")
        (Core.typeSchemeBody $ Packaging.typeDefinitionBody $ var "td"))])
    (Packaging.moduleDefinitions $ var "mod"))) $
  "env" <~ Maps.union (var "ownTypes" :: TypedTerm (M.Map Name Type)) (var "typeEnv" :: TypedTerm (M.Map Name Type)) $
  moduleDefinitionWith @@ var "universe" @@ (Packaging.module_
    (Packaging.moduleName $ var "mod") (Packaging.moduleMetadata $ var "mod") (Packaging.moduleDependencies $ var "mod")
    (Lists.map (omitNoneFieldsInDefinition @@ var "env") (Packaging.moduleDefinitions $ var "mod")))


-- | Show a module name as a dotted string, e.g. "hydra.example.geometry".
moduleNameString :: TypedTermDefinition (ModuleName -> String)
moduleNameString = define "moduleNameString" $
  doc "Print a module name as a string" $
  "n" ~> Packaging.unModuleName (var "n")

-- | Split a (possibly multi-line, '\n'-separated) doc-comment string into its '## '-prefixed
-- lines, one per embedded line -- the inverse of 'docCommentLinesToMetadata's own
-- 'Strings.join "\n"' (#711): a description or comment that itself contains a newline (a
-- multi-line DSL-authored 'doc' string, e.g. unifyTypeConstraints's Robinson's-algorithm note)
-- must print as ONE '##' line per source line, not as a single '## ' line with a raw embedded
-- newline -- the latter produces a bare (non-'##') continuation line that the parser's
-- 'docCommentLines' cannot recognize as part of the comment block, breaking the round-trip.
docCommentLinesOf :: TypedTermDefinition (String -> [String])
docCommentLinesOf = define "docCommentLinesOf" $
  doc "Split a (possibly multi-line) string into '## '-prefixed doc-comment lines, one per embedded newline; an empty line prints as a bare '##'" $
  "s" ~> Lists.map
    ("ln" ~> Logic.ifElse (Strings.isEmpty $ var "ln") (string "##") (Strings.concat2 (string "## ") (var "ln")))
    (Strings.splitOn (string "\n") (var "s"))

-- | Show an EntityMetadata as a block of '##' doc-comment lines, per the §6.6 algorithm settled
-- 2026-10-11 (draft-syntax-md-section6-modules.md). Printing is the easy direction of that
-- algorithm -- no fixpoint/section-splitting is needed, since printing starts from the
-- already-split description/comments/seeAlso/lifecycle/provisions fields and just needs to emit
-- them in a fixed, parseable order: the description (blank '##' lines as its paragraph breaks),
-- then a blank-line-separated block of '@key' lines: each comment as a '@comment' line plus plain
-- continuation lines (#878), then seeAlso*, lifecycle, provisions*, in that order -- order among
-- @key lines themselves is not semantically significant per the parsing algorithm, but a FIXED
-- print order keeps output deterministic/diffable).
--
-- Returns the empty string for a totally-empty EntityMetadata (no description, no comments, no
-- seeAlso, no lifecycle, no provisions) -- callers must handle whether/how to separate this
-- (empty) block from the following declaration themselves; see 'definitionDoc' usage in
-- typeDefinition/termDefinition/primitiveDefinition below.
entityMetadataDoc :: TypedTermDefinition (EntityMetadata -> String)
entityMetadataDoc = define "entityMetadataDoc" $
  doc "Print an EntityMetadata as a block of '##' doc-comment lines" $
  "em" ~>
  "descLine" <~ Optionals.match (Packaging.entityMetadataDescription $ var "em")
    (list ([] :: [TypedTerm String]))
    ("d" ~> docCommentLinesOf @@ var "d") $
  -- Each comment prints as a '@comment <first line>' key line, followed by its remaining lines as
  -- plain continuation lines (#878), the inverse of the parser's 'commentsOfKeyLines'.
  "commentLines" <~ Lists.concat (Lists.map
    ("c" ~>
      "cls" <~ Strings.splitOn (string "\n") (var "c") $
      Lists.cons
        (Strings.concat2 (string "## @comment ") (Optionals.withDefault (string "") (Lists.head (var "cls" :: TypedTerm [String]))))
        (Lists.map
          ("ln" ~> Logic.ifElse (Strings.isEmpty $ var "ln") (string "##") (Strings.concat2 (string "## ") (var "ln")))
          (Lists.drop (int32 1) (var "cls" :: TypedTerm [String]))))
    (Packaging.entityMetadataComments $ var "em")) $
  "seeAlsoLines" <~ Lists.map
    ("ref" ~> Strings.concat $ list [string "## @seeAlso ", entityReferenceDoc @@ var "ref"])
    (Packaging.entityMetadataSeeAlso $ var "em") $
  "lifecycleLines" <~ Optionals.match (Packaging.entityMetadataLifecycle $ var "em")
    (list ([] :: [TypedTerm String]))
    ("lc" ~>
      "avail" <~ Optionals.match (Packaging.lifecycleInfoAvailableSince $ var "lc")
        (list ([] :: [TypedTerm String]))
        ("v" ~> list [Strings.concat2 (string "## @availableSince ") (Packaging.unVersion $ var "v")]) $
      "depr" <~ Optionals.match (Packaging.lifecycleInfoDeprecatedSince $ var "lc")
        (list ([] :: [TypedTerm String]))
        ("v" ~> list [Strings.concat2 (string "## @deprecatedSince ") (Packaging.unVersion $ var "v")]) $
      Lists.concat2 (var "avail") (var "depr")) $
  "provisionLines" <~ Lists.map
    ("p" ~> lets [
      "localName">: Names.localNameOf @@ (Packaging.provisionName $ var "p"),
      "tag">: match _ProvisionKind (Packaging.provisionKind $ var "p") Nothing [
        _ProvisionKind_requirement>>: constant $ string "@requirement",
        _ProvisionKind_recommendation>>: constant $ string "@recommendation"]] $
      Strings.concat $ list [string "## ", var "tag", string " ", var "localName", string ": ", Packaging.provisionStatement $ var "p"])
    (Packaging.entityMetadataProvisions $ var "em") $
  "keyLines" <~ Lists.concat (list [var "commentLines", var "seeAlsoLines", var "lifecycleLines", var "provisionLines"]) $
  "sections" <~ Lists.filter ("s" ~> Logic.not (Lists.isEmpty (var "s"))) (list [
    var "descLine",
    var "keyLines"]) $
  Strings.join (string "\n##\n") (Lists.map ("s" ~> Strings.join (string "\n") (var "s")) (var "sections"))

-- | Show an EntityReference per #710's §6.6 tag-keyword convention (settled 2026-10-11, reusing
-- Parse/Docs.hs's existing {@tag rhs} doc-string annotation tags). Used only as @seeAlso's
-- payload printer here; termExpr/typeExpr already hold pre-rendered Hydra textual syntax
-- (EntityReference models them as String, not Term/Type), so they're printed as-is.
entityReferenceDoc :: TypedTermDefinition (EntityReference -> String)
entityReferenceDoc = define "entityReferenceDoc" $
  doc "Print an EntityReference using the type/term/primitive/module/package/term-expr/type-expr tags" $
  "ref" ~> match _EntityReference (var "ref") Nothing [
    _EntityReference_definition>>: "defRef" ~> match _DefinitionReference (var "defRef") Nothing [
      _DefinitionReference_type>>: "n" ~> Strings.concat2 (string "type ") (Core.unName $ var "n"),
      _DefinitionReference_term>>: "n" ~> Strings.concat2 (string "term ") (Core.unName $ var "n"),
      _DefinitionReference_primitive>>: "n" ~> Strings.concat2 (string "primitive ") (Core.unName $ var "n")],
    _EntityReference_module>>: "mn" ~> Strings.concat2 (string "module ") (Packaging.unModuleName $ var "mn"),
    _EntityReference_package>>: "pn" ~> Strings.concat2 (string "package ") (Packaging.unPackageName $ var "pn"),
    _EntityReference_termExpr>>: "t" ~> Strings.concat2 (string "term-expr ") (var "t"),
    _EntityReference_typeExpr>>: "t" ~> Strings.concat2 (string "type-expr ") (var "t")]

-- | Build a candidate alias from the last `n` dotted segments of a module's full name, e.g.
-- ["hydra","core","model"] with n=1 gives "model", with n=2 gives "core.model". Multi-segment
-- dotted aliases are valid textual-syntax aliases (syntax.md §6.3), so unlike the Haskell coder's
-- own 'namespacesForModule' (which PascalCase-joins the suffix into one Haskell identifier), this
-- keeps the suffix dotted as-is -- no host-specific join step needed.
aliasFromSuffix :: TypedTermDefinition ([String] -> Int -> String)
aliasFromSuffix = define "aliasFromSuffix" $
  doc "Build a candidate alias from the last n dotted segments of a module's full name" $
  "segs" ~> "n" ~>
  "dropCount" <~ Math.sub (Lists.length $ var "segs") (var "n") $
  Strings.join (string ".") (Lists.drop (var "dropCount") (var "segs"))

-- | One growth round of the alias-collision fixed point (syntax.md §6.4's "shortest module name
-- wins the shortest alias" rule): within each group of dependency modules whose current candidate
-- alias collides, every member strictly longer than the group's shortest member grows by one
-- trailing segment; the shortest member (if it alone is shortest) keeps its current alias. Ported
-- from Hydra.Sources.Haskell.Utils.namespacesForModule's 'growStep', dropping only the
-- PascalCase-join step that Haskell-specific encoding needs on top.
growAliasesStep :: TypedTermDefinition (M.Map ModuleName [String] -> M.Map ModuleName Int -> () -> M.Map ModuleName Int)
growAliasesStep = define "growAliasesStep" $
  doc "One growth round of the alias-collision fixed point: colliding non-shortest members grow" $
  "segsMap" ~> "state" ~> "_ign" ~>
  "nss" <~ Maps.keys (var "segsMap" :: TypedTerm (M.Map ModuleName [String])) $
  "segsFor" <~ ("nm" ~> Optionals.withDefault (list ([] :: [TypedTerm String])) (Maps.lookup (var "nm") (var "segsMap" :: TypedTerm (M.Map ModuleName [String])))) $
  "takenFor" <~ ("nm" ~> Optionals.withDefault (int32 1) (Maps.lookup (var "nm") (var "state" :: TypedTerm (M.Map ModuleName Int)))) $
  "entries" <~ Lists.map
    ("nm" ~> lets [
      "segs">: var "segsFor" @@ var "nm",
      "n">: var "takenFor" @@ var "nm",
      "segCount">: Lists.length $ var "segs",
      "aliasStr">: aliasFromSuffix @@ var "segs" @@ var "n"] $
      pair (var "nm") (pair (var "n") (pair (var "segCount") (var "aliasStr"))))
    (var "nss") $
  "aliasKey" <~ ("e" ~> Pairs.second $ Pairs.second $ Pairs.second $ var "e") $
  "segCountOf" <~ ("e" ~> Pairs.first $ Pairs.second $ Pairs.second $ var "e") $
  "aliasCounts" <~ Lists.foldl
    ("m" ~> "e" ~> Maps.insert (var "aliasKey" @@ var "e")
      (Math.add (int32 1) (Optionals.withDefault (int32 0) (Maps.lookup (var "aliasKey" @@ var "e") (var "m" :: TypedTerm (M.Map String Int)))))
      (var "m" :: TypedTerm (M.Map String Int)))
    (Maps.empty :: TypedTerm (M.Map String Int))
    (var "entries") $
  "aliasMinSegs" <~ Lists.foldl
    ("m" ~> "e" ~>
      "k" <~ var "aliasKey" @@ var "e" $
      "segCount" <~ var "segCountOf" @@ var "e" $
      Maps.insert (var "k")
        (Optionals.match (Maps.lookup (var "k") (var "m" :: TypedTerm (M.Map String Int)))
          (var "segCount")
          ("prev" ~> Logic.ifElse (Ordering.lt (var "segCount") (var "prev")) (var "segCount") (var "prev")))
        (var "m" :: TypedTerm (M.Map String Int)))
    (Maps.empty :: TypedTerm (M.Map String Int))
    (var "entries") $
  "aliasMinSegsCount" <~ Lists.foldl
    ("m" ~> "e" ~>
      "k" <~ var "aliasKey" @@ var "e" $
      "segCount" <~ var "segCountOf" @@ var "e" $
      "minSegs" <~ Optionals.withDefault (var "segCount") (Maps.lookup (var "k") (var "aliasMinSegs" :: TypedTerm (M.Map String Int))) $
      Logic.ifElse (Equality.equal (var "segCount") (var "minSegs"))
        (Maps.insert (var "k")
          (Math.add (int32 1) (Optionals.withDefault (int32 0) (Maps.lookup (var "k") (var "m" :: TypedTerm (M.Map String Int)))))
          (var "m" :: TypedTerm (M.Map String Int)))
        (var "m" :: TypedTerm (M.Map String Int)))
    (Maps.empty :: TypedTerm (M.Map String Int))
    (var "entries") $
  Maps.fromList (Lists.map
    ("e" ~>
      "nm" <~ Pairs.first (var "e") $
      "n" <~ Pairs.first (Pairs.second (var "e")) $
      "segCount" <~ var "segCountOf" @@ var "e" $
      "aliasStr" <~ var "aliasKey" @@ var "e" $
      "count" <~ Optionals.withDefault (int32 0) (Maps.lookup (var "aliasStr") (var "aliasCounts" :: TypedTerm (M.Map String Int))) $
      "minSegs" <~ Optionals.withDefault (var "segCount") (Maps.lookup (var "aliasStr") (var "aliasMinSegs" :: TypedTerm (M.Map String Int))) $
      "minSegsCount" <~ Optionals.withDefault (int32 0) (Maps.lookup (var "aliasStr") (var "aliasMinSegsCount" :: TypedTerm (M.Map String Int))) $
      "canGrow" <~ Logic.and
        (Ordering.gt (var "count") (int32 1))
        (Logic.and
          (Ordering.gt (var "segCount") (var "n"))
          (Logic.or
            (Ordering.gt (var "segCount") (var "minSegs"))
            (Ordering.gt (var "minSegsCount") (int32 1)))) $
      pair (var "nm") (Logic.ifElse (var "canGrow") (Math.add (var "n") (int32 1)) (var "n")))
    (var "entries"))

-- | Compute the printing alias for every module referenced by the given module's definitions,
-- given the FULL declared-name set of every module in scope (the printed module's own universe).
-- Per Josh's 2026-10-31 Decision Desk ruling (card '711-bare-import-roundtrip', folding #805 into
-- #711's scope): the required round-trip contract is 'module -> print -> parse == original
-- module' (structural identity on the module, not just textual stability of repeated prints). A
-- single-file parser has no access to a bare (unaliased) import's own declared names, so without
-- a universe it can NEVER re-qualify a bare cross-module body reference back to the module that
-- declared it. 'Parse.Packaging.parseModuleWith' closes that gap by taking the same universe this
-- function does, so bareness decided HERE is exactly what that parser can resolve THERE.
--
-- Per Josh's readability request #5 (2026-11-09, via staging): "only use namespace prefixes when
-- there are conflicts." A dependency module's local names print bare when doing so is PROVABLY
-- safe for the round-trip -- never merely plausible. A local name referenced from dependency
-- module 'd' is bare-safe iff ALL of:
--   (a) 'd' is present in the universe (its full declared-name set is known to the caller);
--   (b) that local name is a member of 'd''s declared set;
--   (c) no OTHER module in the universe (including the printed module's own definitions) ALSO
--       declares that same local name -- otherwise the parser, resolving the bare name against
--       every import's full definitions, would find >1 owner and hard-error (ambiguous), breaking
--       the round trip even though the PRINTED module itself never referenced the colliding name;
--   (d) that local name is never used as a lambda/let/forall binder anywhere in the printed
--       module ('Analysis.allBinderNamesInDefinitions') -- otherwise a bare reference inside that
--       binder's scope would resolve to the LOCAL binding on reparse instead of the import, a
--       silent round-trip-breaking shadow. This is a MODULE-WIDE (not site-local) approximation:
--       it forbids bareness for a name that shadows ANYWHERE in the module, even where no actual
--       conflict exists at a given reference site. Strictly safe (never wrong), just more
--       conservative than an exact per-reference-site scope check would be -- deliberately chosen
--       (2026-11-11, staging/Josh "option 2") over threading site-local binder scope through every
--       one of 'Print/Core.hs's dozen-plus mutually-recursive print functions, which would be a
--       rewrite comparable in size to the held line-layout work.
-- Per-reference ambiguity (#906): a dependency module is assigned the "" alias (printed bare, with
-- no alias on its import line) when none of the local names the printed module references from it
-- fails (a)-(d). Otherwise it gets an alias (the shortest unique dotted suffix, as before), but
-- only the failing names, collected in the second component of the result, are printed with that
-- prefix: 'PrintCore.printNameAliased' prints every other name from the module bare, and the
-- reader resolves it because exactly one import declares it. A name's local part is the unit of
-- ambiguity, so one failing name prefixes every reference to that name, from any module.
--
-- With an empty universe (no module's declared-name set is known), condition (a) fails for every
-- dependency, so every dependency stays aliased -- 'moduleAliases' (the context-free wrapper,
-- below) is therefore IDENTICAL to this function's pre-#5 behavior, by construction, not by
-- coincidence: nothing without a universe ever prints a bare cross-module name.
--
-- The printed module's OWN namespace ('ownNs') is unconditionally mapped to the empty-string
-- alias regardless of the universe, exactly as before (#711/#803) -- that entry is excluded from
-- import-line generation by 'module'''s own filtering (a module never imports itself) and from
-- the per-name bareness check above the same way (a self-reference is Hydra.Kernel-term printing,
-- not an import), so it doesn't interact with conditions (a)-(d) at all.
moduleAliasesWith :: TypedTermDefinition (M.Map ModuleName (S.Set Name) -> Module -> PrintCore.PrintAliases)
moduleAliasesWith = define "moduleAliasesWith" $
  doc "Compute the printing alias for every module referenced by the given module's definitions, given the full declared-name universe of modules in scope (#5/#711); the printed module's own namespace is always mapped to the empty alias for self-reference shortening (#711/#803)" $
  "universe" ~> "mod" ~>
  "ownNs" <~ Packaging.moduleName (var "mod") $
  "defs" <~ (Packaging.moduleDefinitions $ var "mod") $
  -- Per-module counted referenced local names, excluding self-references to the printed module.
  "namesByModRaw" <~ (Analysis.definitionDependencyNamesByModule @@ var "defs") $
  "namesByMod" <~ Maps.delete (var "ownNs") (var "namesByModRaw" :: TypedTerm (M.Map ModuleName (M.Map String Int))) $
  "nssAsList" <~ Lists.sortBy ("nm" ~> Packaging.unModuleName $ var "nm") (Maps.keys (var "namesByMod" :: TypedTerm (M.Map ModuleName (M.Map String Int)))) $
  -- The printed module's own declared local names (condition (c)'s "no OTHER module" set always
  -- includes the printed module itself -- a bare reference that happens to equal one of the
  -- module's own definitions would resolve to the wrong thing on reparse, per 'parseModuleWith's
  -- own resolution order: local binder, then OWN definitions, THEN imports).
  "ownLocalNames" <~ Sets.fromList (Lists.map
    ("def" ~> Names.localNameOf @@ (match _Definition (var "def") Nothing [
      _Definition_type>>: "td" ~> Packaging.typeDefinitionName (var "td"),
      _Definition_term>>: "td" ~> Packaging.termDefinitionName (var "td"),
      _Definition_primitive>>: "pd" ~> Packaging.primitiveDefinitionName (var "pd")]))
    (var "defs")) $
  -- The collision scope is 'nssAsList' (every ACTUALLY-REFERENCED module) alone -- NOT
  -- 'moduleDependencies' (the module's DECLARED dependency list), and NOT a union of the two.
  -- This has to be exactly the set of modules that will get a printed import line (see
  -- 'moduleDefinitionWith's 'usedDeps', itself sourced from 'aliases'' keys, which trace back to
  -- this same 'nssAsList'), because that is exactly what 'parseModuleWith' will see on reparse --
  -- anything else is invisible to the parser and so cannot be a real collision risk for THIS
  -- printed text. Using 'moduleDependencies' (even unioned with 'nssAsList') breaks
  -- round-trip IDEMPOTENCE: the kernel's blanket per-module convention declares every kernel
  -- TYPES module regardless of use, so an in-memory 'Module's 'moduleDependencies' is typically a
  -- superset of what it actually references; printing from the ORIGINAL module could then see a
  -- collision (and alias a dependency) that the REPARSED module -- whose 'moduleDependencies' is
  -- reconstructed from the text's own import lines, i.e. exactly 'nssAsList' -- no longer sees,
  -- making a second print differ from the first (confirmed via 14 real kernel modules, e.g.
  -- 'hydra.core.adapt' aliasing 'graph' on the first print but printing it bare on reparse). A
  -- declared-but-unreferenced dependency can never appear in a printed import line (per
  -- 'usedDeps'), so it can never reach a reader of the text either -- it poses no actual collision
  -- risk to resolve, by construction. (This narrows the 2026-11-11 staging counterexample test,
  -- which relies on a hand-built fixture's EXPLICIT 'moduleDependencies' including an unreferenced
  -- 'foo' -- flagged to staging as a deliberate, bare-module-shaped exception, not a silent
  -- regression: real kernel modules' blanket convention makes this case moot in practice, since
  -- the gap it worked around (lib modules referenced but not blanket-declared) is the opposite
  -- direction from "declared but never referenced".)
  "declaredImportNames" <~ var "nssAsList" $
  -- Every LOCAL name (bare, '.'-stripped) declared by every OTHER DECLARED import (excluding 'd'
  -- itself), unioned with the printed module's own names -- condition (c)'s full "is this local
  -- name claimed by anyone else" check for a given dependency 'd'. Compares by bare local-name
  -- STRING throughout (not fully-qualified 'Name's): 'universe's values are fully-qualified, so
  -- each is stripped via 'Names.localNameOf' before joining the set. Deliberately scoped to
  -- 'declaredImportNames' (this module's real, DECLARED imports), NOT every module the universe
  -- happens to contain: 'parseModuleWith' only ever resolves a bare name against the printed
  -- module's own definitions and its DECLARED imports (never against an unrelated, unimported
  -- module), so an unimported module sharing a common local name (e.g. some other module also
  -- defining 'map' or 'first') poses no actual collision risk and must not force needless
  -- qualification (staging, 2026-11-11).
  "otherLocalNamesExcluding" <~ ("d" ~>
    Sets.unions (Lists.cons (var "ownLocalNames" :: TypedTerm (S.Set String)) (Lists.map
      ("other" ~> Sets.map (asTerm Names.localNameOf) (Optionals.withDefault (Sets.empty :: TypedTerm (S.Set Name)) (Maps.lookup (var "other") (var "universe" :: TypedTerm (M.Map ModuleName (S.Set Name))))))
      (Lists.filter ("nm" ~> Logic.not (Equality.equal (var "nm") (var "d"))) (var "declaredImportNames"))))) $
  "allBinderLocalNames" <~ Sets.map (asTerm Names.localNameOf) (Analysis.allBinderNamesInDefinitions @@ var "defs") $
  -- A dependency module 'd' may print fully bare iff EVERY local name actually referenced from it
  -- is (a) present in 'd''s own declared set per the universe, (b)/(c) claimed by no other module
  -- in scope (including the printed module's own definitions), and (d) never used as a binder
  -- anywhere in the printed module. Compared by bare local-name string throughout.
  "unsafeLocalsOf" <~ ("d" ~>
    "referencedLocalNames" <~ Maps.keys (Optionals.withDefault (Maps.empty :: TypedTerm (M.Map String Int)) (Maps.lookup (var "d") (var "namesByMod" :: TypedTerm (M.Map ModuleName (M.Map String Int))))) $
    Optionals.match (Maps.lookup (var "d") (var "universe" :: TypedTerm (M.Map ModuleName (S.Set Name))))
      (var "referencedLocalNames")
      ("declaredNames" ~>
        "declaredLocalNames" <~ Sets.map (asTerm Names.localNameOf) (var "declaredNames" :: TypedTerm (S.Set Name)) $
        "otherLocalNames" <~ var "otherLocalNamesExcluding" @@ var "d" $
        "isUnsafe" <~ ("local" ~>
          Logic.not (Logic.and
            (Sets.member (var "local" :: TypedTerm String) (var "declaredLocalNames" :: TypedTerm (S.Set String)))
            (Logic.and
              (Logic.not (Sets.member (var "local" :: TypedTerm String) (var "otherLocalNames" :: TypedTerm (S.Set String))))
              (Logic.not (Sets.member (var "local" :: TypedTerm String) (var "allBinderLocalNames" :: TypedTerm (S.Set String))))))) $
        Lists.filter (var "isUnsafe") (var "referencedLocalNames"))) $
  "isSafeBare" <~ ("d" ~> Lists.isEmpty (var "unsafeLocalsOf" @@ var "d")) $
  "needsPrefix" <~ Sets.fromList (Lists.concat (Lists.map (var "unsafeLocalsOf") (var "nssAsList"))) $
  "bareList" <~ Lists.filter (var "isSafeBare") (var "nssAsList") $
  "aliasedList" <~ Lists.filter ("nm" ~> Logic.not (var "isSafeBare" @@ var "nm")) (var "nssAsList") $
  "segmentsOf" <~ ("nm" ~> Strings.splitOn (string ".") (Packaging.unModuleName $ var "nm")) $
  "segsMap" <~ Maps.fromList (Lists.map ("nm" ~> pair (var "nm") (var "segmentsOf" @@ var "nm")) (var "aliasedList")) $
  "maxSegs" <~ Lists.foldl
    ("a" ~> "b" ~> Logic.ifElse (Ordering.gt (var "a") (var "b")) (var "a") (var "b"))
    (int32 1)
    (Lists.map ("nm" ~> Lists.length (var "segmentsOf" @@ var "nm")) (var "aliasedList")) $
  "initialState" <~ Maps.fromList (Lists.map ("nm" ~> pair (var "nm") (int32 1)) (var "aliasedList")) $
  "finalState" <~ Lists.foldl (growAliasesStep @@ (var "segsMap" :: TypedTerm (M.Map ModuleName [String]))) (var "initialState") (Lists.replicate (var "maxSegs") unit) $
  -- Assemble the per-OTHER-module result: bare-safe modules -> "", aliased modules -> their grown
  -- dotted alias. Then insert the printed module's OWN namespace, mapped to the empty alias
  -- too, so 'PrintCore.printNameAliased's existing "empty alias -> bare local name" branch
  -- (#803) also covers same-module self-references (e.g. 'Block', not
  -- 'hydra.core.markdown.Block') -- this entry is deliberately excluded from import-line
  -- generation; 'module'' filters it back out of 'usedDeps' (a module never imports itself).
  "bareAliases" <~ Maps.fromList (Lists.map ("nm" ~> pair (var "nm") (string "")) (var "bareList")) $
  "aliasedAliases" <~ Maps.fromList (Lists.map
    ("nm" ~> pair (var "nm")
      (aliasFromSuffix @@ (Optionals.withDefault (list ([] :: [TypedTerm String])) (Maps.lookup (var "nm") (var "segsMap" :: TypedTerm (M.Map ModuleName [String]))))
                       @@ (Optionals.withDefault (int32 1) (Maps.lookup (var "nm") (var "finalState" :: TypedTerm (M.Map ModuleName Int))))))
    (var "aliasedList")) $
  "otherAliases" <~ Maps.union (var "bareAliases" :: TypedTerm (M.Map ModuleName String)) (var "aliasedAliases" :: TypedTerm (M.Map ModuleName String)) $
  pair (Maps.insert (var "ownNs") (string "") (var "otherAliases" :: TypedTerm (M.Map ModuleName String))) (var "needsPrefix" :: TypedTerm (S.Set String))

-- | Context-free wrapper over 'moduleAliasesWith': no module's declared-name set is known, so
-- every dependency fails condition (a) and stays aliased, exactly reproducing this function's
-- pre-#5 (2026-11-09) behavior -- every real dependency always receives a real alias, only the
-- printed module's own self-reference prints bare. Used by every caller that prints a single
-- module with no access to its imports' real content (most of the kernel's own print-from-DSL
-- conversion harnesses, standalone tests, the lexicon generator): see 'moduleAliasesWith's own doc
-- comment for the full design.
moduleAliases :: TypedTermDefinition (Module -> PrintCore.PrintAliases)
moduleAliases = define "moduleAliases" $
  doc "Compute the printing alias for every module referenced by the given module's definitions, plus the module's own namespace (mapped to the empty alias, for self-reference shortening, #711); context-free, so every real dependency stays aliased" $
  "mod" ~> moduleAliasesWith @@ (Maps.empty :: TypedTerm (M.Map ModuleName (S.Set Name))) @@ var "mod"

-- | Show a module dependency as an import declaration, given the printer's computed alias for
-- that dependency (per 'moduleAliases'). The alias map's value for this module decides the form:
--   * "<alias>" -> 'import <module> as <alias>' (every real cross-module dependency, always
--                                                aliased since 2026-10-31 -- see 'moduleAliases')
--   * ""        -> 'import <module>'            (bare/unqualified; never produced for an actual
--                                                dependency, only for the printed module's own
--                                                namespace, which 'module'' excludes from import
--                                                generation entirely -- so this branch is dead in
--                                                practice for a true dependency)
--   * absent    -> 'import <module>'            (bare; a true dependency is always a key, so this
--                                                is a defensive fallback, not an expected state)
-- ModuleDependency carries no alias field, so a module authored with an explicit 'as' does not
-- round-trip its chosen alias through the AST; the printed alias is always the one 'moduleAliases'
-- computes. The 'from <package>' disambiguation form IS written whenever ModuleDependency.package
-- is present (that field exists on the model, so no analogous gap there).
importDecl :: TypedTermDefinition (PrintCore.PrintAliases -> ModuleDependency -> String)
importDecl = define "importDecl" $
  doc "Print a module dependency as an import declaration, using the given alias map" $
  "aliases" ~> "d" ~>
  "depMod" <~ (Packaging.moduleDependencyModule $ var "d") $
  "modNameStr" <~ (moduleNameString @@ var "depMod") $
  -- An empty-string alias (#804) marks a module imported BARE (unqualified): print a plain
  -- 'import <module>' with no 'as' clause. A non-empty alias prints 'import <module> as <alias>'.
  -- A module absent from the map (should not occur for a true dependency) also prints bare.
  "aliasSuffix" <~ Optionals.match (Maps.lookup (var "depMod") (Pairs.first (var "aliases" :: TypedTerm PrintCore.PrintAliases)))
    (string "")
    ("alias" ~> Logic.ifElse (Strings.isEmpty $ var "alias")
      (string "")
      (Strings.concat $ list [string " as ", var "alias"])) $
  "pkgSuffix" <~ Optionals.match (Packaging.moduleDependencyPackage $ var "d")
    (string "")
    ("pkg" ~> Strings.concat $ list [string " from ", Packaging.unPackageName (var "pkg")]) $
  Strings.concat $ list [string "import ", var "modNameStr", var "aliasSuffix", var "pkgSuffix"]

-- | Prepend a definition's doc-comment block (if its metadata is non-empty) to the given
-- already-printed declaration string, separated by a newline. Shared by all three definition
-- printers below.
withDefinitionDoc :: TypedTermDefinition (Maybe EntityMetadata -> String -> String)
withDefinitionDoc = define "withDefinitionDoc" $
  doc "Prepend a definition's '##' doc-comment block to its printed declaration, if present" $
  "mmeta" ~> "declStr" ~>
  Optionals.match (var "mmeta")
    (var "declStr")
    ("meta" ~>
      "docBlock" <~ (entityMetadataDoc @@ var "meta") $
      Logic.ifElse (Strings.isEmpty $ var "docBlock")
        (var "declStr")
        (Strings.concat $ list [var "docBlock", string "\n", var "declStr"]))

-- | Prepend a definition's doc-comment block to its printed declaration, with the description
-- peeled off its body (if any) as the block's description (#878): one block, printed in
-- 'entityMetadataDoc's order, so the description comes before the comments and '@key' lines
-- rather than after them. A body description and a metadata description, which a parsed module
-- never has together, are joined as two paragraphs. Inlined at its use sites rather than defined,
-- since new kernel definitions are authored in .hydra only.
withDescribedDefinitionDoc :: TypedTerm (Maybe String -> Maybe EntityMetadata -> String -> String)
withDescribedDefinitionDoc = "wddDesc" ~> "wddMeta" ~> "wddDecl" ~>
  "wddMerged" <~ Optionals.match (var "wddDesc")
    (var "wddMeta")
    ("wddD" ~> just $ Optionals.match (var "wddMeta")
      (Packaging.entityMetadata (just $ var "wddD") (list ([] :: [TypedTerm String])) (list ([] :: [TypedTerm EntityReference])) nothing (list ([] :: [TypedTerm Provision])))
      ("wddEm" ~> Packaging.entityMetadata
        (just $ Optionals.match (Packaging.entityMetadataDescription $ var "wddEm")
          (var "wddD")
          ("wddDesc2" ~> Strings.concat $ list [var "wddD", string "\n\n", var "wddDesc2"]))
        (Packaging.entityMetadataComments $ var "wddEm")
        (Packaging.entityMetadataSeeAlso $ var "wddEm")
        (Packaging.entityMetadataLifecycle $ var "wddEm")
        (Packaging.entityMetadataProvisions $ var "wddEm"))) $
  withDefinitionDoc @@ var "wddMerged" @@ var "wddDecl"

-- | Show a type definition: 'type Name = <type>', with its doc-comment block (if any) prepended.
-- The import-alias map (#803) is threaded into the body printer so nominal references in the
-- type are shortened via the module's own 'import ... as <alias>' lines.
--
-- A type definition's own description never lives in 'typeDefinitionMetadata' -- the DSL's
-- 'defineType'/'datatype' helper (Overlay.Haskell.Bootstrap) always sets that field to Nothing;
-- every description, definition-level or field-level, is instead carried as a '@{description=
-- ...}' annotation on the TYPE itself (the DSL's 'doc' wraps the body the same way at both
-- levels). So the whole-definition description is peeled off the type scheme's BODY here (via
-- 'PrintCore.peelDescriptionAnnotation', the same helper 'fieldTypeExpr' uses for fields) and
-- printed as a leading '##' comment, instead of letting it ride through as a trailing
-- '@{description=...}' suffix after the printed type (#711 readability pass).
typeDefinition :: TypedTermDefinition (PrintCore.PrintAliases -> TypeDefinition -> String)
typeDefinition = define "typeDefinition" $
  doc "Print a type definition as a string, shortening nominal references via the given import-alias map (#803)" $
  "aliases" ~> "td" ~>
  "localName" <~ (Names.localNameOf @@ (Packaging.typeDefinitionName $ var "td")) $
  "scheme" <~ (Packaging.typeDefinitionBody $ var "td") $
  "body" <~ Core.typeSchemeBody (var "scheme") $
  "peeled" <~ PrintCore.peelDescriptionAnnotation @@ var "body" $
  "mdesc" <~ Pairs.first (var "peeled") $
  "descFreeBody" <~ Pairs.second (var "peeled") $
  -- #857 R8: a leading Type.forall chain prints as declared parameters, 'type Pair a b = T', which the parser reads
  -- back as the same chain. Only when the scheme itself has no variables, so that the two never interleave.
  -- Parameters are gathered before the comment is peeled: the parser nests a comment written after the parameters
  -- inside the chain, so this order keeps 'type Pair a b =\n  # ...\n  T' a round-trip identity.
  "gatherParams" <~ ("prev" ~> "t" ~>
    match _Type (var "t")
      (Just $ pair (Lists.reverse $ var "prev") (var "t")) [
        _Type_forall>>: "ft" ~>
          var "gatherParams" @@ (Lists.cons (Core.forallTypeParameter $ var "ft") (var "prev")) @@ (Core.forallTypeBody $ var "ft")]) $
  "paramsAndBody" <~ Logic.ifElse (Lists.isEmpty $ Core.typeSchemeVariables $ var "scheme")
    (var "gatherParams" @@ (list ([] :: [TypedTerm Name])) @@ var "descFreeBody")
    (pair (list ([] :: [TypedTerm Name])) (var "descFreeBody")) $
  -- Peel a '#' body comment (#842), if present, off the description-free body. Unlike
  -- 'peelDescriptionAnnotation', a type-level comment forces BLOCK form -- 'type Age =\n  #
  -- ...\n  int32' -- since a comment can never share a line with the code it precedes, the same
  -- rule 'termExprAtPrecBudget's comment handling applies to term bodies.
  "cmtPeeled" <~ PrintCore.peelTypeCommentForDefinition @@ (Pairs.second $ var "paramsAndBody") $
  "mcmt" <~ Pairs.first (var "cmtPeeled") $
  "cmtFreeBody" <~ Pairs.second (var "cmtPeeled") $
  "unwrappedScheme" <~ Core.typeScheme (Core.typeSchemeVariables $ var "scheme")
    (var "cmtFreeBody") (Core.typeSchemeConstraints $ var "scheme") $
  "typeStr" <~ (PrintCore.typeSchemeAliased @@ var "aliases" @@ var "unwrappedScheme") $
  "paramsStr" <~ Strings.concat (Lists.map ("v" ~> Strings.concat2 (string " ") (PrintCore.printBinderName @@ var "v"))
    (Pairs.first $ var "paramsAndBody")) $
  "headStr" <~ (Strings.concat $ list [string "type ", PrintCore.printName @@ (Core.name $ var "localName"), var "paramsStr", string " ="]) $
  "declStr" <~ Optionals.match (var "mcmt")
    (Strings.concat $ list [var "headStr", string " ", var "typeStr"])
    ("c" ~> Strings.concat $ list [
      var "headStr", string "\n",
      Serialization.customIndent @@ Serialization.doubleSpace @@
        (Strings.concat $ list [Strings.join (string "\n") (PrintCore.commentLinesOf @@ var "c"), string "\n", var "typeStr"])]) $
  withDescribedDefinitionDoc @@ var "mdesc" @@ (Packaging.typeDefinitionMetadata $ var "td") @@ var "declStr"

-- | Show a term definition: 'term name [: <typeScheme>] = <term>', with its doc-comment block
-- (if any) prepended. Signature is printed only when present -- conventionally omitted per #710
-- design (left for inference).
--
-- A term definition's own description never lives in 'termDefinitionMetadata' -- the DSL's
-- 'doc' helper always wraps the BODY term in a trailing '@{description=...}' annotation, the
-- same way it wraps a type's body (#711 second readability pass). So the whole-definition
-- description is peeled off the body here (via 'PrintCore.peelTermDescriptionAnnotation') and
-- printed as a leading '##' comment, instead of letting it ride through as a trailing
-- '@{description=...}' suffix after the printed term. Unlike the type-level peel, the term-level
-- one keeps any OTHER annotation keys inline in a (possibly still-present) trailing '@{...}'.
-- | Show a term definition as a string, shortening nominal references via the given import-alias
-- map (#803). Heuristic #1 (#711 line-layout pass): if the body does not fit inline after
-- 'term name =', break right after '=' and print the body on the next line, indented one level,
-- via 'PrintCore.termExprAtPrecBudget' at a full 'Serialization.maxLineWidth' budget (a fresh
-- line resets the available width) -- otherwise keep the whole declaration on one line, with the
-- body printed at a budget reduced by the declaration head's own width.
termDefinition :: TypedTermDefinition (PrintCore.PrintAliases -> TermDefinition -> String)
termDefinition = define "termDefinition" $
  doc "Print a term definition as a string, shortening nominal references via the given import-alias map (#803)" $
  "aliases" ~> "td" ~>
  "localName" <~ (Names.localNameOf @@ (Packaging.termDefinitionName $ var "td")) $
  -- sigStr carries its own leading/trailing spacing (or is empty) so no separate literal space
  -- is needed around it below.
  "sigStr" <~ Optionals.match (Packaging.termDefinitionSignature $ var "td")
    (string " ")
    ("sig" ~> Strings.concat $ list [string " : ", PrintCore.termSignatureAliased @@ var "aliases" @@ var "sig", string " "]) $
  "peeled" <~ PrintCore.peelTermDescriptionAnnotation @@ (Packaging.termDefinitionBody $ var "td") $
  "mdesc" <~ Pairs.first (var "peeled") $
  "body" <~ Pairs.second (var "peeled") $
  "headStr" <~ (Strings.concat $ list [string "term ", PrintCore.printName @@ (Core.name $ var "localName"), var "sigStr", string "="]) $
  "inlineBudget" <~ Math.sub (asTerm Serialization.maxLineWidth) (Math.add (Strings.length $ var "headStr") (int32 1)) $
  "inlineBodyExpr" <~ PrintCore.termExprAtPrecBudget @@ var "inlineBudget" @@ var "aliases" @@ int32 0 @@ var "body" $
  -- A binder-chain (let/lambda) body ALWAYS uses the inline head form ('headStr body'), never
  -- the block form (#842) -- a let/lambda's own prefix ('let x := v in '/'λx.') always glues
  -- onto whatever precedes it (here, 'headStr'), the same way it glues onto an enclosing lambda's
  -- '.' or a case field's '='; its own internal layout (inline vs. multi-line chain, and now a
  -- comment's own forced break on the innermost body) is independent of the OUTER
  -- 'inlineBodyExpr' length measurement, which only matters for determining whether 'headStr'
  -- itself gets its own line -- a let/lambda prefix never does. Without this override, a
  -- comment's forced-break length penalty (10000, 'Serialization.expressionLength') would make
  -- 'inlineBodyExpr' always measure as "too long", routing to block form and breaking 'headStr'
  -- onto its own line too (e.g. 'term double =\n  λx.\n    # ...' instead of the correct
  -- 'term double = λx.\n  # ...'). A BARE (non-binder-chain) comment-carrying body (e.g. a plain
  -- string literal) is NOT covered by this override: it still routes through the ordinary length
  -- check, which already (correctly) picks block form for that shape
  -- ('term greeting =\n  # ...\n  "Hello"').
  --
  -- EXCEPTION (#842): a 'let' whose chain's FINAL body carries a leading comment withholds this
  -- override -- unlike a lambda's '.', a let's own 'let ... in ' prefix must NOT stay glued to
  -- 'headStr' in this one case; the fixture-specified layout breaks right after '=' so 'let'
  -- lines up under it ('term compute =\n  let x := 1 in\n    # ...\n    x', not 'term compute =
  -- let x := 1 in\n  # ...\n  x'). Falling through to the ordinary length check here is safe and
  -- correct: the comment's forced-break length penalty already routes this shape to block form.
  --
  -- A 'cases(...)' body is ALSO always glued to 'headStr' when one of its alternatives carries a
  -- leading comment (#842) -- but for the OPPOSITE reason from let/lambda: 'cases(...){...}' is
  -- already a self-indenting bracketed construct (per 'PrintCore.isBracketedTerm'), so unlike a
  -- let/lambda prefix, gluing it to 'headStr' is correct regardless of the comment; the comment's
  -- forced-break length penalty would otherwise make the ordinary length check wrongly measure
  -- it as "too long" and break 'headStr' onto its own line too.
  "declStr" <~ Logic.ifElse (Logic.or
      (Logic.or
        (Logic.and (PrintCore.isBinderChainTerm @@ var "body") (Logic.not (PrintCore.letHasCommentedFinalBody @@ var "body")))
        (Logic.and (PrintCore.isBracketedTerm @@ var "body") (PrintCore.casesHasCommentedField @@ var "body")))
      (Ordering.lte (Serialization.expressionLength @@ var "inlineBodyExpr") (var "inlineBudget")))
    (Strings.concat $ list [var "headStr", string " ", Serialization.printExpr @@ var "inlineBodyExpr"])
    ("blockBodyExpr" <~ PrintCore.termExprAtPrecBudget @@ Serialization.maxLineWidth @@ var "aliases" @@ int32 0 @@ var "body" $
     Strings.concat $ list [
       var "headStr",
       string "\n",
       Serialization.customIndent @@ Serialization.doubleSpace @@ (Serialization.printExpr @@ var "blockBodyExpr")]) $
  withDescribedDefinitionDoc @@ var "mdesc" @@ (Packaging.termDefinitionMetadata $ var "td") @@ var "declStr"

-- | Leave out none-valued fields in a definition's term-bearing bodies, per the type env (#877).
omitNoneFieldsInDefinition :: TypedTermDefinition (M.Map Name Type -> Definition -> Definition)
omitNoneFieldsInDefinition = define "omitNoneFieldsInDefinition" $
  doc "Leave out none-valued fields of known record types in a definition's term bodies (#877)" $
  "env" ~> "def" ~>
  "omit" <~ (omitNoneFieldsInTerm @@ (var "env" :: TypedTerm (M.Map Name Type))) $
  match _Definition (var "def") Nothing [
    _Definition_type>>: constant $ var "def",
    _Definition_term>>: "td" ~> Packaging.definitionTerm (Packaging.termDefinition
      (Packaging.termDefinitionName $ var "td") (Packaging.termDefinitionMetadata $ var "td")
      (Packaging.termDefinitionSignature $ var "td")
      (var "omit" @@ (Packaging.termDefinitionBody $ var "td"))),
    _Definition_primitive>>: "pd" ~> Packaging.definitionPrimitive (Packaging.primitiveDefinition
      (Packaging.primitiveDefinitionName $ var "pd") (Packaging.primitiveDefinitionMetadata $ var "pd")
      (Packaging.primitiveDefinitionSignature $ var "pd")
      (Packaging.primitiveDefinitionIsPure $ var "pd") (Packaging.primitiveDefinitionIsTotal $ var "pd")
      (Optionals.map (var "omit") (Packaging.primitiveDefinitionDefaultImplementation $ var "pd")))]

-- | Leave out a record term's fields whose value is a bare 'none', per the type env (#877). A field
-- is left out only if the record's type is a record type in the env and the field's type is
-- 'optional<T>' for a T that is not itself optional (as in the JSON format). A 'none' carrying an
-- annotation is kept, as are empty lists, sets and maps.
omitNoneFieldsInTerm :: TypedTermDefinition (M.Map Name Type -> Term -> Term)
omitNoneFieldsInTerm = define "omitNoneFieldsInTerm" $
  doc "Leave out a record term's none-valued simple optional fields, per the type env (#877)" $
  "env" ~> "t0" ~>
  "isSimpleOptional" <~ ("typ" ~> match _Type (Strip.deannotateType @@ var "typ") (Just false) [
    _Type_optional>>: "inner" ~> match _Type (Strip.deannotateType @@ var "inner") (Just true) [
      _Type_optional>>: constant false]]) $
  "isBareNone" <~ ("t" ~> match _Term (var "t") (Just false) [
    _Term_optional>>: "m" ~> Optionals.isNone (var "m")]) $
  "rewrite" <~ ("recurse" ~> "term" ~>
    match _Term (var "term")
      (Just $ var "recurse" @@ var "term") [
      _Term_record>>: "r" ~>
        "tname" <~ Core.recordTypeName (var "r") $
        Optionals.match (Maps.lookup (var "tname") (var "env" :: TypedTerm (M.Map Name Type)))
          (var "recurse" @@ var "term")
          ("ty" ~> match _Type (Strip.deannotateType @@ (Strip.deannotateTypeParameters @@ var "ty"))
            (Just $ var "recurse" @@ var "term") [
            _Type_record>>: "fts" ~>
              "omittable" <~ Sets.fromList (Lists.map ("ft" ~> Core.fieldTypeName $ var "ft")
                (Lists.filter ("ft" ~> var "isSimpleOptional" @@ (Core.fieldTypeType $ var "ft")) (var "fts"))) $
              "kept" <~ Lists.filter
                ("f" ~> Logic.not (Logic.and
                  (Sets.member (Core.fieldName $ var "f") (var "omittable" :: TypedTerm (S.Set Name)))
                  (var "isBareNone" @@ (Core.fieldTerm $ var "f"))))
                (Core.recordFields $ var "r") $
              var "recurse" @@ (Core.termRecord (Core.record (var "tname") (var "kept")))])]) $
  Rewriting.rewriteTerm @@ var "rewrite" @@ var "t0"


-- | Show a primitive definition: '[impure] [partial] primitive name : <typeScheme> [= <term>]',
-- with its doc-comment block (if any) prepended. isPure/isTotal surface as prefix keywords
-- (impure before partial), omitted when both true -- the common case, matching the Haskell
-- DSL's own default (see Phantoms.hs's primitiveInModule, which hardcodes True True).
-- defaultImplementation reuses plain term syntax after '=', exactly like a term definition's
-- body.
-- NOTE: Haskell binding named primitiveDefinitionDoc, not primitiveDefinition, to avoid an
-- ambiguous-occurrence clash with Primitive.primitiveDefinition (a field of the unrelated
-- hydra.core.graph.Primitive record, also in scope via the broad Hydra.Kernel import). The DSL
-- term name registered below ("primitiveDefinition") is unaffected -- only the Haskell-level
-- identifier changed.
-- | Print the given signature's parameter/result descriptions as '@param'/'@return' doc-comment
-- lines (#837 card 87) -- option A: the signature itself carries only NAMES and TYPES
-- (primitiveSignatureAliased), while any human-readable descriptions move into the leading '##'
-- doc-comment block, one '@param <name>: <description>' line per DESCRIBED parameter (an
-- undescribed parameter contributes no line) and at most one '@return <description>' line (only
-- when the result itself has a description). Returns one string per line, no '##' prefix (the
-- caller joins/prefixes); empty when nothing has a description.
primitiveSignatureDocLines :: TypedTermDefinition (TermSignature -> [String])
primitiveSignatureDocLines = define "primitiveSignatureDocLines" $
  doc "Render a primitive signature's parameter/result descriptions as '@param'/'@return' lines, sans '##' prefix (#837)" $
  "sig" ~>
  -- Only a named parameter can carry an '@param' line, since the line refers to it by name.
  "paramLines" <~ Optionals.givens (Lists.map
    ("p" ~> Optionals.bind (Typing.parameterName $ var "p") ("n" ~> Optionals.map
      ("d" ~> Strings.concat $ list [string "@param ", Core.unName (var "n"), string ": ", var "d"])
      (Typing.parameterDescription $ var "p")))
    (Typing.termSignatureParameters $ var "sig")) $
  "returnLine" <~ Optionals.map
    ("d" ~> Strings.concat $ list [string "@return ", var "d"])
    (Typing.resultDescription $ Typing.termSignatureResult $ var "sig") $
  Lists.concat2 (var "paramLines") (Optionals.toList $ var "returnLine")

primitiveDefinitionDoc :: TypedTermDefinition (PrintCore.PrintAliases -> PrimitiveDefinition -> String)
primitiveDefinitionDoc = define "primitiveDefinition" $
  doc "Print a primitive definition as a string, shortening nominal references via the given import-alias map (#803)" $
  "aliases" ~> "pd" ~>
  "localName" <~ (Names.localNameOf @@ (Packaging.primitiveDefinitionName $ var "pd")) $
  "impureStr" <~ Logic.ifElse (Packaging.primitiveDefinitionIsPure $ var "pd")
    (string "")
    (string "impure ") $
  "partialStr" <~ Logic.ifElse (Packaging.primitiveDefinitionIsTotal $ var "pd")
    (string "")
    (string "partial ") $
  "sig" <~ Packaging.primitiveDefinitionSignature (var "pd") $
  "sigStr" <~ (PrintCore.primitiveSignatureAliased @@ var "aliases" @@ var "sig") $
  "implStr" <~ Optionals.match (Packaging.primitiveDefinitionDefaultImplementation $ var "pd")
    (string "")
    ("impl" ~> Strings.concat $ list [string " = ", PrintCore.termAliased @@ var "aliases" @@ var "impl"]) $
  "declStr" <~ Strings.concat (list [
      var "impureStr", var "partialStr",
      string "primitive ", PrintCore.printName @@ (Core.name $ var "localName"), string " ", var "sigStr", var "implStr"]) $
  "baseDoc" <~ Optionals.match (Packaging.primitiveDefinitionMetadata $ var "pd")
    (string "")
    ("meta" ~> entityMetadataDoc @@ var "meta") $
  "sigDocLines" <~ Lists.map (asTerm ("l" ~> Strings.concat2 (string "## ") (var "l"))) (primitiveSignatureDocLines @@ var "sig") $
  "sigDoc" <~ Strings.join (string "\n") (var "sigDocLines" :: TypedTerm [String]) $
  -- The '@param'/'@return' block joins the metadata-derived doc block as one more '##'-separated
  -- section (entityMetadataDoc's own join convention), placed LAST -- after description/comments/
  -- seeAlso/lifecycle/provisions -- so a reader sees prose first, then the mechanical parameter
  -- breakdown.
  "fullDoc" <~ Logic.ifElse (Strings.isEmpty $ var "sigDoc")
    (var "baseDoc")
    (Logic.ifElse (Strings.isEmpty $ var "baseDoc")
      (var "sigDoc")
      (Strings.concat $ list [var "baseDoc", string "\n##\n", var "sigDoc"])) $
  Logic.ifElse (Strings.isEmpty $ var "fullDoc")
    (var "declStr")
    (Strings.concat $ list [var "fullDoc", string "\n", var "declStr"])

-- | Show a definition (type, term, or primitive) by dispatching to the matching printer, threading
-- the import-alias map (#803) into the body/signature printers.
definition :: TypedTermDefinition (PrintCore.PrintAliases -> Definition -> String)
definition = define "definition" $
  doc "Print a definition as a string, shortening nominal references via the given import-alias map (#803)" $
  "aliases" ~> "def" ~> match _Definition (var "def") Nothing [
    _Definition_primitive>>: "pd" ~> primitiveDefinitionDoc @@ var "aliases" @@ var "pd",
    _Definition_term>>: "td" ~> termDefinition @@ var "aliases" @@ var "td",
    _Definition_type>>: "tyd" ~> typeDefinition @@ var "aliases" @@ var "tyd"]

-- | Show an entire module: header, imports, then definitions in the order given (#710: the
-- grammar imposes no ordering requirement; this printer preserves 'Module.definitions' list
-- order as given rather than re-sorting), given the full declared-name universe of modules in
-- scope ('moduleAliasesWith', #5/#711).
--
-- Import-line aliasing: computed per syntax.md §6.4's settled algorithm plus #5's bareness gate
-- (see 'moduleAliasesWith'), so every printed import line carries an 'as <alias>' clause chosen
-- by the asymmetric shortest-wins collision rule UNLESS the universe proves that dependency can
-- print fully bare. The SAME alias map is threaded into definition BODIES too (#803):
-- 'definition' -> 'typeDefinition'/'termDefinition'/'primitiveDefinitionDoc' ->
-- 'PrintCore.{typeSchemeAliased,termAliased,termSignatureAliased}', so every nominal reference in
-- a term/type body is shortened (or left bare) via that same alias map. This makes the printed
-- 'import ... as <alias>' lines load-bearing (the body uses the alias) rather than advertising a
-- shortening the body never took. The alias forms round-trip: 'Parse/Packaging.hs's
-- 'parseModuleWith' resolves each bare reference back to its declaring module using the same
-- universe this function was given; 'expandAliasesInDefinition' re-expands each ALIASED first
-- segment back to its full module name using the same import table. Callers with no module
-- context (tests, the lexicon generator, the JSON coder, standalone spec examples) keep the fully-
-- dotted output because they call 'PrintCore.{term,type_,typeScheme,termSignature}', whose
-- empty-alias-map delegation reproduces the pre-#803 behaviour exactly.
--
-- Module-level doc-comment printing: per §6.2's grammar (module ::= moduleDoc? moduleHeader
-- importDecl* definition*), the doc block precedes the header.
moduleDefinitionWith :: TypedTermDefinition (M.Map ModuleName (S.Set Name) -> Module -> String)
moduleDefinitionWith = define "moduleDefinitionWith" $
  doc "Print a module as a string, given the full declared-name universe of modules in scope (#5/#711)" $
  "universe" ~> "mod" ~>
  "headerStr" <~ (withDefinitionDoc @@ (Packaging.moduleMetadata $ var "mod") @@
    (Strings.concat (list [string "module ", moduleNameString @@ (Packaging.moduleName $ var "mod")]))) $
  "aliases" <~ (moduleAliasesWith @@ (var "universe" :: TypedTerm (M.Map ModuleName (S.Set Name))) @@ var "mod") $
  -- Print exactly one import per module actually referenced by this module's definitions (per
  -- 'aliases'' key set) -- not filtered from the declared 'moduleDependencies', and not limited to
  -- it either. 'moduleDependencies' may be broader than real usage (e.g. the kernel DSL's blanket
  -- per-module convention of depending on every kernel type module) AND narrower (e.g. a Lib
  -- module's default implementation calling another Lib module's primitive, which the blanket
  -- convention never declares) -- so real usage ('aliases'' keys) is the sole source of which
  -- imports to print; 'moduleDependencies' is consulted only to recover a declared 'package' for
  -- dependencies that do happen to list one (#711).
  --
  -- A bare-safe dependency (alias "") STILL gets an import line -- just without an 'as' clause
  -- ('importDecl' already handles this: an empty alias prints 'import <module>' bare). Per
  -- staging's 2026-11-11 ruling: dropping the import line entirely would mean the printed text no
  -- longer states its own dependencies, undermining '.hydra' becoming the build's source of truth
  -- (the ingestion work this is a building block for) -- the loader needs the import list from
  -- the TEXT to know what to load and in what order, the LSP needs it to show readers the
  -- dependency list, and 'parseModuleWith' needs it to recover its OWN resolution scope (see that
  -- function's doc comment) rather than requiring an out-of-band "what did the original module
  -- import" context that only exists while a non-textual source of truth (the Haskell DSL) is
  -- still around.
  "declaredByModule" <~ Maps.fromList (Lists.map ("d" ~> pair (Packaging.moduleDependencyModule $ var "d") (var "d")) (Packaging.moduleDependencies $ var "mod")) $
  -- 'aliases'' keys include the module's own namespace (added by 'moduleAliasesWith' for
  -- self-reference shortening) -- excluded here, since a module never imports itself.
  "ownNs" <~ Packaging.moduleName (var "mod") $
  "usedDeps" <~ Lists.map
    ("nm" ~> Maps.findWithDefault (Packaging.moduleDependency (var "nm") nothing) (var "nm") (var "declaredByModule" :: TypedTerm (M.Map ModuleName ModuleDependency)))
    (Lists.filter ("nm" ~> Logic.not (Equality.equal (var "nm") (var "ownNs")))
      (Maps.keys (Pairs.first (var "aliases" :: TypedTerm PrintCore.PrintAliases)))) $
  "importStrs" <~ Lists.map (importDecl @@ (var "aliases" :: TypedTerm PrintCore.PrintAliases)) (var "usedDeps") $
  "defStrs" <~ Lists.map (definition @@ (var "aliases" :: TypedTerm PrintCore.PrintAliases)) (Packaging.moduleDefinitions $ var "mod") $
  "sections" <~ Logic.ifElse (Lists.isEmpty $ var "importStrs")
    (var "defStrs")
    (Lists.cons (Strings.join (string "\n") (var "importStrs")) (var "defStrs")) $
  -- #857 R11: every printed module opens with the syntax-version marker, an ordinary '#' comment.
  Strings.concat2 (string "# hydra-syntax: 2\n")
    (Strings.join (string "\n\n") (Lists.cons (var "headerStr") (var "sections")))

-- | Context-free wrapper over 'moduleDefinitionWith': no module's declared-name set is known, so
-- (per 'moduleAliases') every dependency stays aliased and gets a printed import line, exactly
-- reproducing this function's pre-#5 (2026-11-09) behavior.
module' :: TypedTermDefinition (Module -> String)
module' = define "moduleDefinition" $
  doc "Print a module as a string; context-free, so every real dependency stays aliased with a printed import line" $
  "mod" ~> moduleDefinitionWith @@ (Maps.empty :: TypedTerm (M.Map ModuleName (S.Set Name))) @@ var "mod"

-- | Parse comment-aware, print as usual: the ONE supported way to re-print a '.hydra' file that
-- may already contain '#' comments without losing them (#842). Unlike every other parse/print
-- pair in this module, this does NOT call 'Positions.stripComments' anywhere in its path --
-- 'Parse/Packaging.hs's 'parseModuleRaw' keeps every captured comment, and plain 'module''
-- re-emits each one as a nested, leading '# ...' line (via 'PrintCore.termExprAtPrecBudget's/
-- 'typeDefinition''s own 'comment'-annotation handling, #842) exactly as it does every other
-- annotation -- there is no separate comment-aware printer to call. The round-trip bar for this
-- feature (#842) is specifically through THIS function, never through plain
-- 'ParsePackaging.parseModule'/'module'' on its own (which strips comments during PARSING, before
-- 'module'' ever sees one).
reformatModule :: TypedTermDefinition (String -> Either String String)
reformatModule = define "reformatModule" $
  doc "Parse a '.hydra' file comment-aware and re-print it, preserving any '#' comments (#842)" $
  "input" ~>
  Eithers.map (asTerm module') (ParsePackaging.parseModuleRaw @@ var "input")
