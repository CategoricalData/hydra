{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Haskell.Coder where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
import Hydra.Core.File (_FileExtension)
import Hydra.Core.Overlay.Haskell.Libraries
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
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Graph                      as Graph
import qualified Hydra.Core.Dsl.Json.Model                       as Json
import qualified Hydra.Core.Dsl.Lib.Chars                  as Chars
import qualified Hydra.Core.Dsl.Lib.Eithers                as Eithers
import qualified Hydra.Core.Dsl.Lib.Equality               as Equality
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
import qualified Hydra.Core.Dsl.Errors                     as Error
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
import qualified Hydra.Sources.Kernel.Terms.Dependencies   as Dependencies
import qualified Hydra.Sources.Kernel.Terms.Rewriting      as Rewriting
import qualified Hydra.Sources.Kernel.Terms.Analysis       as Analysis
import qualified Hydra.Sources.Kernel.Terms.Predicates     as Predicates
import qualified Hydra.Sources.Kernel.Terms.Resolution     as Resolution
import qualified Hydra.Sources.Kernel.Terms.Scoping        as Scoping
import qualified Hydra.Sources.Kernel.Terms.Strip          as Strip
import qualified Hydra.Sources.Kernel.Terms.Variables      as Variables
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
import qualified Hydra.Haskell.Environment as HE
import qualified Hydra.Haskell.Syntax as H
import qualified Hydra.Sources.Haskell.Environment as HaskellEnvironment
import qualified Hydra.Sources.Haskell.Language as HaskellLanguage
import qualified Hydra.Sources.Haskell.Syntax as HaskellSyntax
import qualified Hydra.Sources.Haskell.Serde as HaskellSerde
import qualified Hydra.Sources.Haskell.Utils as HaskellUtilsSource
import qualified Hydra.Sources.Kernel.Terms.Print.Errors as PrintError


module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.adapt", ModuleName "hydra.core.analysis", ModuleName "hydra.core.annotations", ModuleName "hydra.core.coders", ModuleName "hydra.core.constants", ModuleName "hydra.core.dependencies", ModuleName "hydra.core.encode.model", ModuleName "hydra.core.errors", ModuleName "hydra.core.file", ModuleName "hydra.core.formatting", ModuleName "hydra.core.graph", ModuleName "hydra.core.lexical", ModuleName "hydra.core.lib.eithers", ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.math", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.pairs", ModuleName "hydra.core.lib.sets", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.model", ModuleName "hydra.core.names", ModuleName "hydra.core.packaging", ModuleName "hydra.core.predicates", ModuleName "hydra.core.print.model", ModuleName "hydra.core.resolution", ModuleName "hydra.core.rewriting", ModuleName "hydra.core.scoping", ModuleName "hydra.core.serialization", ModuleName "hydra.core.strip", ModuleName "hydra.core.util", ModuleName "hydra.core.variables", ModuleName "hydra.haskell.environment", ModuleName "hydra.haskell.language", ModuleName "hydra.haskell.serde", ModuleName "hydra.haskell.syntax", ModuleName "hydra.haskell.utils"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Functions for encoding Hydra modules as Haskell modules")}
  where
    ns = ModuleName "hydra.haskell.coder"
    definitions = [
      toDefinition adaptTypeToHaskellAndEncode,
      toDefinition constantForFieldName,
      toDefinition constantForTypeName,
      toDefinition constructModule,
      toDefinition emptyMetadata,
      toDefinition encodeCaseExpression,
      toDefinition encodeLambdaTerm,
      toDefinition encodeLiteral,
      toDefinition encodeProjection,
      toDefinition encodeStandaloneCases,
      toDefinition encodeTerm,
      toDefinition encodeType,
      toDefinition encodeTypeWithClassAssertions,
      toDefinition encodeUnwrap,
      toDefinition extendMetaForTerm,
      toDefinition extendMetaForType,
      toDefinition findOrdVariables,
      toDefinition gatherMetadata,
      toDefinition getImplicitTypeClasses,
      toDefinition includeTypeDefinitions,
      toDefinition keyHaskellVar,
      toDefinition moduleToHaskell,
      toDefinition moduleToHaskellModule,
      toDefinition nameDecls,
      toDefinition setMetaUsesByteString,
      toDefinition setMetaUsesInt,
      toDefinition setMetaUsesMap,
      toDefinition setMetaUsesSet,
      toDefinition setMetaUsesVoid,
      toDefinition toDataDeclaration,
--      toDefinition toTypeDeclarations,
      toDefinition toTypeDeclarationsFrom,
      toDefinition typeDecl,
      toDefinition typeSchemeConstraintsToClassMap,
      toDefinition useCoreImport]

adaptTypeToHaskellAndEncode :: TypedTermDefinition (HaskellNamespaces -> Type -> InferenceContext -> Graph -> Either Error H.Type)
adaptTypeToHaskellAndEncode = haskellCoderDefinition "adaptTypeToHaskellAndEncode" $
  doc "Adapt a Hydra type to Haskell's type system and encode it" $
  "namespaces" ~> "typ" ~> "cx" ~> "g" ~>
  "enc" <~ ("t" ~> encodeType @@ var "namespaces" @@ var "t" @@ var "cx" @@ var "g") $
  match _Type (Strip.deannotateType @@ var "typ")
    (Just (
      "adaptedType" <<~ Adapt.adaptTypeForLanguage @@ HaskellLanguage.haskellLanguage @@ var "typ" $
      var "enc" @@ var "adaptedType")) [
    _Type_variable>>: constant (var "enc" @@ var "typ")]

constantForFieldName :: TypedTermDefinition (Name -> Name -> String)
constantForFieldName = haskellCoderDefinition "constantForFieldName" $
  doc "Generate a constant name for a field (e.g., '_TypeName_fieldName')" $
  "tname" ~> "fname" ~>
    Strings.concat $ list [
      string "_",
      Names.localNameOf @@ var "tname",
      string "_",
      Core.unName $ var "fname"]

constantForTypeName :: TypedTermDefinition (Name -> String)
constantForTypeName = haskellCoderDefinition "constantForTypeName" $
  doc "Generate a constant name for a type (e.g., '_TypeName')" $
  "tname" ~>
    Strings.concat2 (string "_") (Names.localNameOf @@ var "tname")

constructModule :: TypedTermDefinition (S.Set String -> HaskellNamespaces -> Module -> [Definition] -> InferenceContext -> Graph -> Either Error H.Module)
constructModule = haskellCoderDefinition "constructModule" $
  doc "Construct a Haskell module from a Hydra module and its definitions" $
  "overlaySubs" ~> "namespaces" ~> "mod" ~> "defs" ~> "cx" ~> "g" ~> lets [
  -- Convert a ModuleName to its dot-separated namespace string. The
  -- unwrapped name is used as-is for the current module's own declaration
  -- (see `hRaw` below) so that lowered `hydra.lib.<sub>` modules emit
  -- with the canonical module name. For *referenced* namespaces, native
  -- runtime libraries live at "hydra.<host>.lib.<sub>", but kernel JSON
  -- references them as the canonical "hydra.core.lib.<sub>" (four segments
  -- exactly, post-#729 package-rooted grammar). When we see a referenced namespace matching that shape AND
  -- its sub is present in 'overlaySubs' (the caller-supplied, on-disk
  -- overlay-existence signal -- see #630), rewrite the middle so generated
  -- Haskell imports the host-native module. Subs with no overlay (e.g.
  -- hydra.core.lib.defaults) are left pointing at the canonical kernel module.
  -- This existence check happens at emission time; #630 retired the
  -- driver-level post-generation text pass that used to narrow an
  -- unconditional shape-only redirect back down after the fact (#568).
  "hRaw">: "namespace" ~> unwrap _ModuleName @@ var "namespace",
  "h">: "namespace" ~>
    "raw" <~ (unwrap _ModuleName @@ var "namespace") $
    "parts" <~ Strings.splitOn (string ".") (var "raw") $
    "sub" <~ Strings.join (string ".") (Lists.drop (int32 3) (var "parts")) $
    Logic.ifElse
      (Logic.and
        (Logic.and
          (Equality.equal (Lists.length (var "parts")) (int32 4))
          (Equality.equal
            (Lists.take (int32 3) (var "parts"))
            (list [string "hydra", string "core", string "lib"])))
        (Sets.member (var "sub") (var "overlaySubs" :: TypedTerm (S.Set String))))
      (Strings.concat2 (string "hydra.core.overlay.haskell.lib.") (var "sub"))
      (var "raw"),
  "createDeclarations">: "def" ~>
    match _Definition (var "def") Nothing [
      _Definition_type>>: "type" ~> lets [
        "name">: Packaging.typeDefinitionName $ var "type",
        "typ">: Core.typeSchemeBody $ Packaging.typeDefinitionBody $ var "type"] $
        toTypeDeclarationsFrom @@ var "namespaces" @@ var "name" @@ var "typ" @@ var "cx" @@ var "g",
      _Definition_term>>: "term" ~>
        "d" <<~ toDataDeclaration @@ var "namespaces" @@ var "term" @@ var "cx" @@ var "g" $
        right $ list [var "d"]],
    "importName">: "name" ~>
      wrap H._ModuleName $ Strings.join (string ".") (Lists.map (asTerm Formatting.capitalize) (Strings.splitOn (string ".") (var "name"))),
    "imports">: Lists.concat2 (var "domainImports") (var "standardImports"),
    "domainImports">: lets [
      "toImport">: "pair" ~> lets [
        "namespace">: Pairs.first $ var "pair",
        "alias">: Pairs.second $ var "pair",
        "name">: var "h" @@ var "namespace"] $
        record H._Import [
          H._Import_qualified>>: true,
          H._Import_module>>: var "importName" @@ var "name",
          H._Import_as>>: just $ var "alias",
          H._Import_spec>>: nothing]] $
      Lists.map (var "toImport") (Maps.toList $ Util.moduleNamesMapping $ var "namespaces"),
    "meta">: gatherMetadata @@ var "defs",
    "condImport">: "flag" ~> "triple" ~>
      Logic.ifElse (var "flag")
        (list [var "triple"])
        (list ([] :: [TypedTerm ((String, Maybe String), [String])])),
    "standardImports">: lets [
      "toImport">: "triple" ~> lets [
        "name">: Pairs.first $ Pairs.first $ var "triple",
        "malias">: Pairs.second $ Pairs.first $ var "triple",
        "hidden">: Pairs.second $ var "triple",
        "spec">: Logic.ifElse (Lists.isEmpty $ var "hidden")
          nothing
          (just $ inject H._ImportSpec H._ImportSpec_hiding $ Lists.map ("n" ~> record H._NamedImportExport [
            H._NamedImportExport_modifier>>: nothing,
            H._NamedImportExport_name>>: HaskellUtilsSource.simpleName @@ var "n",
            H._NamedImportExport_subspec>>: nothing]) (var "hidden"))] $
        record H._Import [
          H._Import_qualified>>: Optionals.isGiven $ var "malias",
          H._Import_module>>: wrap H._ModuleName $ var "name",
          H._Import_as>>: Optionals.map (reify $ wrap H._ModuleName) (var "malias"),
          H._Import_spec>>: var "spec"]] $
      Lists.map (var "toImport") $ Lists.concat $ list [
        -- Prelude is always imported (hides names that conflict with Hydra)
        list [
          pair (pair (string "Prelude") nothing) (list $ string <$> [
            "Enum", "Ordering", "decodeFloat", "encodeFloat", "fail", "lines", "map", "pure", "sum", "unlines"])],
        -- Data.Scientific and Data.Void are always imported (modules that don't use them
        -- produce an unused-import warning). Void is unconditional rather than gated on
        -- HaskellModuleMetadata.usesVoid because the synthesized Hydra.Core.Dsl.Lib.* wrapper
        -- modules (Dsls.hs's dslModule) reference Void in phantom-typed signatures without
        -- flowing through gatherMetadata's usesVoid detection.
        list [
          pair (pair (string "Data.Scientific") (just $ string "Sci")) (list ([] :: [TypedTerm String])),
          pair (pair (string "Data.Void") (nothing :: TypedTerm (Maybe String))) (list ([] :: [TypedTerm String]))],
        -- Conditional standard imports based on metadata
        var "condImport"
          @@ (project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesByteString @@ var "meta")
          @@ pair (pair (string "Data.ByteString") (just $ string "B")) (list ([] :: [TypedTerm String])),
        var "condImport"
          @@ (project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesInt @@ var "meta")
          @@ pair (pair (string "Data.Int") (just $ string "I")) (list ([] :: [TypedTerm String])),
        var "condImport"
          @@ (project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesMap @@ var "meta")
          @@ pair (pair (string "Data.Map") (just $ string "M")) (list ([] :: [TypedTerm String])),
        var "condImport"
          @@ (project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesSet @@ var "meta")
          @@ pair (pair (string "Data.Set") (just $ string "S")) (list ([] :: [TypedTerm String])),
        -- Conditionally add Hydra.Core.Overlay.Haskell.Lib.Literals import (the native runtime
        -- for hydra.core.lib.literals) if binary or decimal literals are present.
        Logic.ifElse (Logic.or
            (Analysis.moduleContainsBinaryLiterals @@ var "mod")
            (Analysis.moduleContainsDecimalLiterals @@ var "mod"))
          (list [pair (pair (string "Hydra.Core.Overlay.Haskell.Lib.Literals") (just $ string "Literals")) (list ([] :: [TypedTerm String]))])
          (list ([] :: [TypedTerm ((String, Maybe String), [String])]))]] $
    "declLists" <<~ Eithers.mapList (var "createDeclarations") (var "defs") $ lets [
    "decls">: Lists.concat $ var "declLists",
    "mc">: (Optionals.bind (Packaging.moduleMetadata (var "mod")) ("em" ~> Packaging.entityMetadataDescription (var "em")))] $
    right $ record H._Module [
      H._Module_head>>: just $ record H._ModuleHead [
        H._ModuleHead_comments>>: var "mc",
        H._ModuleHead_name>>: var "importName" @@ (var "hRaw" @@ (Packaging.moduleName $ var "mod")),
        H._ModuleHead_exports>>: list ([] :: [TypedTerm H.Export])],
      H._Module_imports>>: var "imports",
      H._Module_declarations>>: var "decls"]

emptyMetadata :: TypedTermDefinition HE.HaskellModuleMetadata
emptyMetadata = haskellCoderDefinition "emptyMetadata" $
  doc "Create an initial empty metadata record with all flags set to false" $
  record HE._HaskellModuleMetadata [
    HE._HaskellModuleMetadata_usesByteString>>: false,
    HE._HaskellModuleMetadata_usesInt>>: false,
    HE._HaskellModuleMetadata_usesMap>>: false,
    HE._HaskellModuleMetadata_usesSet>>: false,
    HE._HaskellModuleMetadata_usesVoid>>: false]

encodeCaseExpression :: TypedTermDefinition (Int -> HaskellNamespaces -> CaseStatement -> H.Expression -> InferenceContext -> Graph -> Either Error H.Expression)
encodeCaseExpression = haskellCoderDefinition "encodeCaseExpression" $
  doc "Encode a Hydra case statement as a Haskell case expression with a given scrutinee" $
  "depth" ~> "namespaces" ~> "stmt" ~> "scrutinee" ~> "cx" ~> "g" ~> lets [
    "dn">: Core.caseStatementTypeName $ var "stmt",
    "def">: Core.caseStatementDefault $ var "stmt",
    "fields">: Core.caseStatementCases $ var "stmt",
    "toAlt">: "fieldMap" ~> "field" ~> lets [
      "fn">: Core.caseAlternativeName $ var "field",
      "fun'">: Core.caseAlternativeHandler $ var "field",
      "v0">: Strings.concat2 (string "v") (Literals.printInt32 $ var "depth"),
      "raw">: MetaTerms.apply (var "fun'") (Core.termVariable $ Core.name $ var "v0"),
      "rhsTerm">: Dependencies.simplifyTerm @@ var "raw",
      "v1">: Logic.ifElse (Variables.isFreeVariableInTerm @@ (wrap _Name $ var "v0") @@ var "rhsTerm")
        (asTerm Constants.ignoredVariable)
        (var "v0"),
      "hname">: HaskellUtilsSource.unionFieldReference @@ (Sets.union (Sets.fromList (Maps.keys (Graph.graphBoundTerms $ var "g"))) (Sets.fromList (Maps.keys (Graph.graphSchemaTypes $ var "g")))) @@ var "namespaces" @@ var "dn" @@ var "fn"] $
          "args" <<~ (Optionals.match (Maps.lookup (var "fn") (var "fieldMap" :: TypedTerm (M.Map Name FieldType)))
              (left (Error.errorResolution $ Error.resolutionErrorNoMatchingField $ Error.noMatchingFieldError (var "fn"))) $
              "fieldType" ~> lets [
                "ft">: Core.fieldTypeType $ var "fieldType",
                "noArgs">: list ([] :: [TypedTerm H.Pattern]),
                "singleArg">: list [inject H._Pattern H._Pattern_name $ HaskellUtilsSource.rawName @@ var "v1"]] $
                match _Type (Strip.deannotateType @@ var "ft")
                  (Just $ right $ var "singleArg") [
                  _Type_unit>>: constant $ right $ var "noArgs"]) $ lets [
          "lhs">: HaskellUtilsSource.applicationPattern @@ var "hname" @@ var "args"] $
          "rhs" <<~ Eithers.map (reify $ wrap H._CaseRhs) (encodeTerm @@ (Math.add (var "depth") (int32 1)) @@ var "namespaces" @@ var "rhsTerm" @@ var "cx" @@ var "g") $
          right $ record H._Alternative [
            H._Alternative_pattern>>: var "lhs",
            H._Alternative_rhs>>: var "rhs",
            H._Alternative_binds>>: nothing]] $
    "rt" <<~ Resolution.requireUnionType @@ var "cx" @@ var "g" @@ var "dn" $ lets [
    "toFieldMapEntry">: "f" ~>
      pair (Core.fieldTypeName $ var "f") (var "f"),
    "fieldMap">: ((Maps.fromList $ Lists.map (var "toFieldMapEntry") (var "rt")) :: TypedTerm (M.Map Name FieldType))] $
    "ecases" <<~ Eithers.mapList (var "toAlt" @@ var "fieldMap") (var "fields") $
    "dcases" <<~ (Optionals.match (var "def")
      (right $ list ([] :: [TypedTerm H.CaseRhs])) $
      "d" ~>
        "cs" <<~ Eithers.map (reify $ wrap H._CaseRhs) (encodeTerm @@ var "depth" @@ var "namespaces" @@ var "d" @@ var "cx" @@ var "g") $ lets [
        "lhs">: inject H._Pattern H._Pattern_name $ HaskellUtilsSource.rawName @@ (Constants.ignoredVariable),
        "alt">: record H._Alternative [
          H._Alternative_pattern>>: var "lhs",
          H._Alternative_rhs>>: var "cs",
          H._Alternative_binds>>: nothing]] $
        right $ list [var "alt"]) $
    right $ inject H._Expression H._Expression_case $ record H._CaseExpression [
      H._CaseExpression_case>>: var "scrutinee",
      H._CaseExpression_alternatives>>: Lists.concat2 (var "ecases") (var "dcases")]

encodeLambdaTerm :: TypedTermDefinition (Int -> HaskellNamespaces -> Lambda -> InferenceContext -> Graph -> Either Error H.Expression)
encodeLambdaTerm = haskellCoderDefinition "encodeLambdaTerm" $
  doc "Encode a Hydra lambda as a Haskell expression" $
  "depth" ~> "namespaces" ~> "lam" ~> "cx" ~> "g" ~> lets [
    "v">: Core.lambdaParameter $ var "lam",
    "body">: Core.lambdaBody $ var "lam"] $
    "hbody" <<~ encodeTerm @@ var "depth" @@ var "namespaces" @@ var "body" @@ var "cx" @@ var "g" $
      right $ HaskellUtilsSource.hslambda @@ (HaskellUtilsSource.elementReference @@ var "namespaces" @@ var "v") @@ var "hbody"

encodeLiteral :: TypedTermDefinition (Literal -> InferenceContext -> Either Error H.Expression)
encodeLiteral = haskellCoderDefinition "encodeLiteral" $
  doc "Encode a Hydra literal as a Haskell expression" $
  "l" ~> "cx" ~>
    match _Literal (var "l")
      (Just $ left (Error.errorExtraction $ Error.extractionErrorUnexpectedShape $ Error.unexpectedShapeError (string "supported literal") (PrintCore.literal @@ var "l"))) [
      _Literal_binary>>: "bs" ~>
        right $ HaskellUtilsSource.hsapp
          @@ (HaskellUtilsSource.hsvar @@ string "Literals.base64ToBinary")
          @@ (HaskellUtilsSource.hslit @@ (inject H._Literal H._Literal_string
              $ Literals.binaryToBase64 $ var "bs")),
      _Literal_boolean>>: "b" ~>
        right $ HaskellUtilsSource.hsvar @@ Logic.ifElse (var "b") (string "True") (string "False"),
      _Literal_decimal>>: "d" ~>
        right $ HaskellUtilsSource.hsapp
          @@ (HaskellUtilsSource.hsvar @@ string "Literals.stringToDecimal")
          @@ (HaskellUtilsSource.hslit @@ (inject H._Literal H._Literal_string
              $ Literals.printDecimal $ var "d")),
      _Literal_float>>: "fv" ~>
        match _FloatValue (var "fv") Nothing [
          _FloatValue_float32>>: "f" ~>
            right $ HaskellUtilsSource.hslit @@ (inject H._Literal H._Literal_float $ var "f"),
          _FloatValue_float64>>: "f" ~>
            right $ HaskellUtilsSource.hslit @@ (inject H._Literal H._Literal_double $ var "f")],
      _Literal_integer>>: "iv" ~>
        match _IntegerValue (var "iv") Nothing [
          _IntegerValue_bigint>>: "i" ~>
            right $ HaskellUtilsSource.hslit @@ (inject H._Literal H._Literal_integer $ var "i"),
          _IntegerValue_int8>>: "i" ~>
            right $ HaskellUtilsSource.hslit @@ (inject H._Literal H._Literal_integer $ Literals.int8ToBigint $ var "i"),
          _IntegerValue_int16>>: "i" ~>
            right $ HaskellUtilsSource.hslit @@ (inject H._Literal H._Literal_integer $ Literals.int16ToBigint $ var "i"),
          _IntegerValue_int32>>: "i" ~>
            right $ HaskellUtilsSource.hslit @@ (inject H._Literal H._Literal_int $ var "i"),
          _IntegerValue_int64>>: "i" ~>
            right $ HaskellUtilsSource.hslit @@ (inject H._Literal H._Literal_integer $ Literals.int64ToBigint $ var "i"),
          _IntegerValue_uint8>>: "i" ~>
            right $ HaskellUtilsSource.hslit @@ (inject H._Literal H._Literal_integer $ Literals.uint8ToBigint $ var "i"),
          _IntegerValue_uint16>>: "i" ~>
            right $ HaskellUtilsSource.hslit @@ (inject H._Literal H._Literal_integer $ Literals.uint16ToBigint $ var "i"),
          _IntegerValue_uint32>>: "i" ~>
            right $ HaskellUtilsSource.hslit @@ (inject H._Literal H._Literal_integer $ Literals.uint32ToBigint $ var "i"),
          _IntegerValue_uint64>>: "i" ~>
            right $ HaskellUtilsSource.hslit @@ (inject H._Literal H._Literal_integer $ Literals.uint64ToBigint $ var "i")],
      _Literal_string>>: "s" ~>
        right $ HaskellUtilsSource.hslit @@ (inject H._Literal H._Literal_string $ var "s")]

encodeProjection :: TypedTermDefinition (HaskellNamespaces -> Projection -> Either Error H.Expression)
encodeProjection = haskellCoderDefinition "encodeProjection" $
  doc "Encode a record projection as a Haskell expression" $
  "namespaces" ~> "proj" ~> lets [
    "dn">: Core.projectionTypeName $ var "proj",
    "fname">: Core.projectionFieldName $ var "proj"] $
    right $ inject H._Expression H._Expression_variable $ HaskellUtilsSource.recordFieldReference @@ var "namespaces" @@ var "dn" @@ var "fname"

encodeStandaloneCases :: TypedTermDefinition (Int -> HaskellNamespaces -> CaseStatement -> InferenceContext -> Graph -> Either Error H.Expression)
encodeStandaloneCases = haskellCoderDefinition "encodeStandaloneCases" $
  doc "Encode a standalone (un-applied) case statement as a Haskell lambda over a case expression" $
  "depth" ~> "namespaces" ~> "stmt" ~> "cx" ~> "g" ~>
  -- When used standalone (not applied to an argument), wrap in a lambda
  Eithers.map (HaskellUtilsSource.hslambda @@ (HaskellUtilsSource.rawName @@ string "x"))
    (encodeCaseExpression @@ var "depth" @@ var "namespaces" @@ var "stmt" @@ (HaskellUtilsSource.hsvar @@ string "x") @@ var "cx" @@ var "g")

encodeTerm :: TypedTermDefinition (Int -> HaskellNamespaces -> Term -> InferenceContext -> Graph -> Either Error H.Expression)
encodeTerm = haskellCoderDefinition "encodeTerm" $
  doc "Encode a Hydra term as a Haskell expression" $
  "depth" ~> "namespaces" ~> "term" ~> "cx" ~> "g" ~> lets [
    "encode">: "t" ~> encodeTerm @@ var "depth" @@ var "namespaces" @@ var "t" @@ var "cx" @@ var "g"] $
    "nonemptyMap" <~ ("m" ~> lets [
      "lhs">: HaskellUtilsSource.hsvar @@ string "M.fromList",
      "encodePair">: "pair" ~> lets [
        "k">: Pairs.first $ var "pair",
        "v">: Pairs.second $ var "pair"] $
        "hk" <<~ var "encode" @@ var "k" $
        "hv" <<~ var "encode" @@ var "v" $
        right $ inject H._Expression H._Expression_tuple $ list [var "hk", var "hv"]] $
      "rhs" <<~ Eithers.map
        (reify $ inject H._Expression H._Expression_list)
        (Eithers.mapList (var "encodePair") $ Maps.toList (var "m" :: TypedTerm (M.Map Term Term))) $
      right $ HaskellUtilsSource.hsapp @@ var "lhs" @@ var "rhs") $
    "nonemptySet" <~ ("s" ~> lets [
      "lhs">: HaskellUtilsSource.hsvar @@ string "S.fromList" ] $
      "rhs" <<~ encodeTerm @@ var "depth" @@ var "namespaces" @@ (inject _Term _Term_list $ Sets.toList $ (var "s" :: TypedTerm (S.Set Term))) @@ var "cx" @@ var "g" $
      right $ HaskellUtilsSource.hsapp @@ var "lhs" @@ var "rhs") $
    match _Term (Strip.deannotateTerm @@ var "term")
      (Just $ left (Error.errorExtraction $ Error.extractionErrorUnexpectedShape $ Error.unexpectedShapeError (string "supported term") (PrintCore.term @@ var "term"))) [
      _Term_application>>: "app" ~> lets [
        "fun">: Core.applicationFunction $ var "app",
        "arg">: Core.applicationArgument $ var "app",
        "deannotatedFun">: Strip.deannotateTerm @@ (var "fun")] $
        -- When the function is a union elimination, encode as a direct case expression
        -- instead of (\x -> case x of ...) arg
        match _Term (var "deannotatedFun")
          (Just $
            "hfun" <<~ var "encode" @@ var "fun" $
              "harg" <<~ var "encode" @@ var "arg" $
                right $ HaskellUtilsSource.hsapp @@ var "hfun" @@ var "harg") [
          _Term_cases>>: "stmt" ~>
            "harg" <<~ var "encode" @@ var "arg" $
              encodeCaseExpression @@ var "depth" @@ var "namespaces" @@ var "stmt" @@ var "harg" @@ var "cx" @@ var "g"],
      _Term_cases>>: "stmt" ~>
        encodeStandaloneCases @@ var "depth" @@ var "namespaces" @@ var "stmt" @@ var "cx" @@ var "g",
      _Term_either>>: "e" ~> Eithers.either
          ("l" ~>
            "hl" <<~ var "encode" @@ var "l" $
              right $ HaskellUtilsSource.hsapp @@ (HaskellUtilsSource.hsvar @@ string "Left") @@ var "hl")
          ("r" ~>
            "hr" <<~ var "encode" @@ var "r" $
              right $ HaskellUtilsSource.hsapp @@ (HaskellUtilsSource.hsvar @@ string "Right") @@ var "hr")
          (var "e"),
      _Term_lambda>>: "lam" ~>
        encodeLambdaTerm @@ var "depth" @@ var "namespaces" @@ var "lam" @@ var "cx" @@ var "g",
      _Term_project>>: "proj" ~>
        encodeProjection @@ var "namespaces" @@ var "proj",
      _Term_unwrap>>: "name" ~>
        encodeUnwrap @@ var "namespaces" @@ var "name",
      _Term_let>>: "letTerm" ~> lets [
        "collectBindings">: "lt" ~>
          "bs" <~ Core.letBindings (var "lt") $
          "body" <~ Core.letBody (var "lt") $
          match _Term (Strip.deannotateTerm @@ var "body")
            (Just $ pair (var "bs") (var "body")) [
            _Term_let>>: "innerLt" ~>
              "innerResult" <~ var "collectBindings" @@ var "innerLt" $
              pair (Lists.concat2 (var "bs") (Pairs.first $ var "innerResult")) (Pairs.second $ var "innerResult")],
        "collected">: var "collectBindings" @@ var "letTerm",
        "allBindings">: Pairs.first $ var "collected",
        "finalBody">: Pairs.second $ var "collected",
        "encodeBinding">: "binding" ~> lets [
          "name">: Core.bindingName $ var "binding",
          "term'">: Core.bindingTerm $ var "binding",
          "hname">: HaskellUtilsSource.simpleName @@ (Core.unName $ var "name")] $
          "hexpr" <<~ var "encode" @@ var "term'" $
          right $ inject H._LocalBinding H._LocalBinding_value $ HaskellUtilsSource.simpleValueBinding @@ var "hname" @@ var "hexpr" @@ nothing] $
        "hbindings" <<~ Eithers.mapList (var "encodeBinding") (var "allBindings") $
        "hinner" <<~ var "encode" @@ var "finalBody" $
        right $ inject H._Expression H._Expression_let $ record H._LetExpression [
          H._LetExpression_bindings>>: var "hbindings",
          H._LetExpression_inner>>: var "hinner"],
      _Term_list>>: "els" ~>
        "helems" <<~ Eithers.mapList (var "encode") (var "els") $
          right $ inject H._Expression H._Expression_list $ var "helems",
      _Term_literal>>: "v" ~>
        encodeLiteral @@ var "v" @@ var "cx",
      _Term_map>>: "m" ~> Logic.ifElse (Maps.isEmpty $ (var "m" :: TypedTerm (M.Map Term Term)))
        (right $ HaskellUtilsSource.hsvar @@ string "M.empty")
        (var "nonemptyMap" @@ var "m"),
      _Term_optional>>: "m" ~>
        Optionals.match (var "m")
          (right $ HaskellUtilsSource.hsvar @@ string "Nothing") $
          "t" ~>
            "ht" <<~ var "encode" @@ var "t" $
              right $ HaskellUtilsSource.hsapp @@ (HaskellUtilsSource.hsvar @@ string "Just") @@ var "ht",
      _Term_pair>>: "p" ~>
        "f" <<~ var "encode" @@ Pairs.first (var "p") $
        "s" <<~ var "encode" @@ Pairs.second (var "p") $
        right $ inject H._Expression H._Expression_tuple $ list [var "f", var "s"],
      _Term_record>>: "record" ~> lets [
        "sname">: Core.recordTypeName $ var "record",
        "fields">: Core.recordFields $ var "record",
        "toFieldUpdate">: "field" ~> lets [
          "fn">: Core.fieldName $ var "field",
          "ft">: Core.fieldTerm $ var "field",
          "fieldRef">: HaskellUtilsSource.recordFieldReference @@ var "namespaces" @@ var "sname" @@ var "fn"] $
          "hft" <<~ var "encode" @@ var "ft" $
          right $ record H._FieldUpdate [
            H._FieldUpdate_name>>: var "fieldRef",
            H._FieldUpdate_value>>: var "hft"],
          "typeName">: HaskellUtilsSource.elementReference @@ var "namespaces" @@ var "sname"] $
          "updates" <<~ Eithers.mapList (var "toFieldUpdate") (var "fields") $
          right $ inject H._Expression H._Expression_constructRecord $ record H._RecordExpression [
            H._RecordExpression_name>>: var "typeName",
            H._RecordExpression_fields>>: var "updates"],
      _Term_set>>: "s" ~> Logic.ifElse (Sets.isEmpty $ (var "s" :: TypedTerm (S.Set Term)))
        (right $ HaskellUtilsSource.hsvar @@ string "S.empty")
        (var "nonemptySet" @@ var "s"),
      _Term_typeLambda>>: "abs" ~> lets [
        "term1">: Core.typeLambdaBody $ var "abs"] $
        var "encode" @@ var "term1",
      _Term_typeApplication>>: "typed" ~> lets [
        "term1">: Core.typeApplicationTermBody $ var "typed"] $
        var "encode" @@ var "term1",
      _Term_inject>>: "injection" ~> lets [
        "sname">: Core.injectionTypeName $ var "injection",
        "field">: Core.injectionField $ var "injection",
        "fn">: Core.fieldName $ var "field",
        "ft">: Core.fieldTerm $ var "field",
        "lhs">: inject H._Expression H._Expression_variable $ HaskellUtilsSource.unionFieldReference @@ (Sets.union (Sets.fromList (Maps.keys (Graph.graphBoundTerms $ var "g"))) (Sets.fromList (Maps.keys (Graph.graphSchemaTypes $ var "g")))) @@ var "namespaces" @@ var "sname" @@ var "fn",
        "dflt">: Eithers.map (HaskellUtilsSource.hsapp @@ var "lhs") (var "encode" @@ var "ft")] $
        "ftyp" <<~ Resolution.requireUnionField_ @@ var "cx" @@ var "g" @@ var "sname" @@ var "fn" $
        match _Type (Strip.deannotateType @@ var "ftyp")
          (Just $ var "dflt") [
          _Type_unit>>: constant $ right $ var "lhs"],
      _Term_unit>>: constant $ right $ inject H._Expression H._Expression_tuple $ list ([] :: [TypedTerm H.Expression]),
      _Term_variable>>: "name" ~>
        right $ inject H._Expression H._Expression_variable $ HaskellUtilsSource.elementReference @@ var "namespaces" @@ var "name",
      _Term_wrap>>: "wrapped" ~> lets [
        "tname">: Core.wrappedTermTypeName $ var "wrapped",
        "term'">: Core.wrappedTermBody $ var "wrapped",
        "lhs">: inject H._Expression H._Expression_variable $ HaskellUtilsSource.elementReference @@ var "namespaces" @@ var "tname"] $
        "rhs" <<~ var "encode" @@ var "term'" $
        right $ HaskellUtilsSource.hsapp @@ var "lhs" @@ var "rhs"]

encodeType :: TypedTermDefinition (HaskellNamespaces -> Type -> InferenceContext -> Graph -> Either Error H.Type)
encodeType = haskellCoderDefinition "encodeType" $
  doc "Encode a Hydra type as a Haskell type" $
  "namespaces" ~>
  "typ" ~> "cx" ~> "g" ~> lets [
  "encode">: "t" ~> encodeType @@ var "namespaces" @@ var "t" @@ var "cx" @@ var "g",
  "ref">: "name" ~>
    right $ inject H._Type H._Type_variable $ HaskellUtilsSource.elementReference @@ var "namespaces" @@ var "name",
  "unitTuple">: inject H._Type H._Type_tuple $ list ([] :: [TypedTerm H.Type])] $
  match _Type (Strip.deannotateType @@ var "typ")
    (Just $ left (Error.errorExtraction $ Error.extractionErrorUnexpectedShape $ Error.unexpectedShapeError (string "supported type") (PrintCore.type_ @@ var "typ"))) [
    _Type_application>>: "app" ~> lets [
      "lhs">: Core.applicationTypeFunction $ var "app",
      "rhs">: Core.applicationTypeArgument $ var "app"] $
      "hlhs" <<~ var "encode" @@ var "lhs" $
        "hrhs" <<~ var "encode" @@ var "rhs" $
          right $ HaskellUtilsSource.toTypeApplication @@ list [var "hlhs", var "hrhs"],
    _Type_either>>: "eitherType" ~> lets [
      "left'">: Core.eitherTypeLeft $ var "eitherType",
      "right'">: Core.eitherTypeRight $ var "eitherType"] $
      "hleft" <<~ var "encode" @@ var "left'" $
      "hright" <<~ var "encode" @@ var "right'" $
      right $ HaskellUtilsSource.toTypeApplication @@ list [
          inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ string "Either",
          var "hleft",
          var "hright"],
    _Type_effect>>: "et" ~>
      "het" <<~ var "encode" @@ var "et" $
        right $ HaskellUtilsSource.toTypeApplication @@ list [
          inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ string "IO",
          var "het"],
    _Type_function>>: "funType" ~> lets [
      "dom">: Core.functionTypeDomain $ var "funType",
      "cod">: Core.functionTypeCodomain $ var "funType"] $
      "hdom" <<~ var "encode" @@ var "dom" $
        "hcod" <<~ var "encode" @@ var "cod" $
          right $ inject H._Type H._Type_function $ record H._FunctionType [
            H._FunctionType_domain>>: var "hdom",
            H._FunctionType_codomain>>: var "hcod"],
    _Type_forall>>: "forallType" ~> lets [
      "v">: Core.forallTypeParameter $ var "forallType",
      "body">: Core.forallTypeBody $ var "forallType"] $
      var "encode" @@ var "body",
    _Type_list>>: "lt" ~>
      "hlt" <<~ var "encode" @@ var "lt" $
        right $ inject H._Type H._Type_list $ var "hlt",
    _Type_literal>>: "lt" ~>
      match _LiteralType (var "lt")
        (Just $ left (Error.errorExtraction $ Error.extractionErrorUnexpectedShape $ Error.unexpectedShapeError (string "supported literal type") (PrintCore.literalType @@ var "lt"))) [
        _LiteralType_binary>>: constant $
          right $ inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ string "B.ByteString",
        _LiteralType_boolean>>: constant $
          right $ inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ string "Bool",
        _LiteralType_decimal>>: constant $
          right $ inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ string "Sci.Scientific",
        _LiteralType_float>>: "ft" ~>
          match _FloatType (var "ft") Nothing [
            _FloatType_float32>>: constant $
              right $ inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ string "Float",
            _FloatType_float64>>: constant $
              right $ inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ string "Double"],
        _LiteralType_integer>>: "it" ~>
          match _IntegerType (var "it")
            (Just $ left (Error.errorExtraction $ Error.extractionErrorUnexpectedShape $ Error.unexpectedShapeError (string "supported integer type") (PrintCore.integerType @@ var "it"))) [
            _IntegerType_bigint>>: constant $
              right $ inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ string "Integer",
            _IntegerType_int8>>: constant $
              right $ inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ string "I.Int8",
            _IntegerType_int16>>: constant $
              right $ inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ string "I.Int16",
            _IntegerType_int32>>: constant $
              right $ inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ string "Int",
            _IntegerType_int64>>: constant $
              right $ inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ string "I.Int64"],
        _LiteralType_string>>: constant $
          right $ inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ string "String"],
    _Type_map>>: "mapType" ~> lets [
      "kt">: Core.mapTypeKeys $ var "mapType",
      "vt">: Core.mapTypeValues $ var "mapType"] $
      "hkt" <<~ var "encode" @@ var "kt" $
      "hvt" <<~ var "encode" @@ var "vt" $
      right $ HaskellUtilsSource.toTypeApplication @@ list [
          inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ string "M.Map",
          var "hkt",
          var "hvt"],
    _Type_optional>>: "ot" ~>
      "hot" <<~ var "encode" @@ var "ot" $
      right $ HaskellUtilsSource.toTypeApplication @@ list [
          inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ string "Maybe",
          var "hot"],
    _Type_pair>>: "pt" ~>
      "f" <<~ var "encode" @@ (Core.pairTypeFirst $ var "pt") $
      "s" <<~ var "encode" @@ (Core.pairTypeSecond $ var "pt") $
        right $ inject H._Type H._Type_tuple $ list [var "f", var "s"],
    _Type_record>>: constant (var "ref" @@ Core.name (string "placeholder")),
    _Type_set>>: "st" ~>
      "hst" <<~ var "encode" @@ var "st" $
      right $ HaskellUtilsSource.toTypeApplication @@ list [
          inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ string "S.Set",
          var "hst"],
    _Type_union>>: constant (var "ref" @@ Core.name (string "placeholder")),
    _Type_unit>>: constant $ right $ var "unitTuple",
    _Type_variable>>: "v1" ~> var "ref" @@ var "v1",
    _Type_void>>: constant $
      right $ inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ string "Void",
    _Type_wrap>>: constant (var "ref" @@ Core.name (string "placeholder"))]

encodeTypeWithClassAssertions :: TypedTermDefinition (HaskellNamespaces -> M.Map Name (S.Set Name) -> Type -> InferenceContext -> Graph -> Either Error H.Type)
encodeTypeWithClassAssertions = haskellCoderDefinition "encodeTypeWithClassAssertions" $
  doc "Encode a Hydra type as a Haskell type with typeclass assertions" $
  "namespaces" ~> "explicitClasses" ~> "typ" ~> "cx" ~> "g" ~> lets [
    "classes">: Maps.union (var "explicitClasses") (getImplicitTypeClasses @@ var "typ"),
    "implicitClasses">: getImplicitTypeClasses @@ var "typ",
    "encodeAssertion">: "pair" ~> lets [
      "name">: Pairs.first $ var "pair",
      "cls">: Pairs.second $ var "pair",
      "classLocal">: Core.unName $ var "cls",
      "hname">: HaskellUtilsSource.rawName @@
        (Logic.ifElse (Equality.equal (var "classLocal") (string "equality")) (string "Eq")
          (Logic.ifElse (Equality.equal (var "classLocal") (string "ordering")) (string "Ord")
            (Formatting.capitalize @@ var "classLocal"))),
      "htype">: inject H._Type H._Type_variable $ HaskellUtilsSource.rawName @@ (Core.unName $ var "name")] $
      inject H._Constraint H._Constraint_class $ record H._ClassConstraint [
        H._ClassConstraint_name>>: var "hname",
        H._ClassConstraint_types>>: list [var "htype"]],
    "assertPairs">: Lists.concat $ Lists.map (var "toPairs") (Maps.toList $ (var "classes" :: TypedTerm (M.Map Name (S.Set Name)))),
    "toPairs">: "mapEntry" ~> lets [
      "name">: Pairs.first $ var "mapEntry",
      "clsSet">: Pairs.second $ var "mapEntry",
      "toPair">: "c" ~>
        pair (var "name") (var "c")] $
      Lists.map (var "toPair") (Sets.toList $ (var "clsSet" :: TypedTerm (S.Set Name)))] $
      "htyp" <<~ adaptTypeToHaskellAndEncode @@ var "namespaces" @@ var "typ" @@ var "cx" @@ var "g" $
      Logic.ifElse (Lists.isEmpty $ var "assertPairs")
        (right $ var "htyp") (lets [
          "encoded">: Lists.map (var "encodeAssertion") (var "assertPairs"),
          "hassert">: Logic.ifElse (Equality.equal (Lists.length $ var "encoded") (int32 1))
            (Optionals.withDefault (inject H._Constraint H._Constraint_tuple $ var "encoded") (Lists.head $ var "encoded"))
            (inject H._Constraint H._Constraint_tuple $ var "encoded")] $
          right $ inject H._Type H._Type_ctx $ record H._ConstrainedType [
            H._ConstrainedType_ctx>>: var "hassert",
            H._ConstrainedType_type>>: var "htyp"])

encodeUnwrap :: TypedTermDefinition (HaskellNamespaces -> Name -> Either Error H.Expression)
encodeUnwrap = haskellCoderDefinition "encodeUnwrap" $
  doc "Encode an unwrap term as a Haskell expression" $
  "namespaces" ~> "name" ~>
  right $ inject H._Expression H._Expression_variable $ HaskellUtilsSource.elementReference @@ var "namespaces" @@
    (Names.qname @@ (Optionals.withDefault (wrap _ModuleName $ string "") (Names.moduleNameOf @@ var "name")) @@ (HaskellUtilsSource.newtypeAccessorName @@ var "name"))

extendMetaForTerm :: TypedTermDefinition (HE.HaskellModuleMetadata -> Term -> HE.HaskellModuleMetadata)
extendMetaForTerm = haskellCoderDefinition "extendMetaForTerm" $
  doc "Extend metadata by analyzing a term for standard import usage (bottom-up step function)" $
  "meta" ~> "term" ~>
    match _Term (var "term") (Just $ var "meta") [
      _Term_map>>: constant $
        setMetaUsesMap @@ true @@ var "meta",
      _Term_set>>: constant $
        setMetaUsesSet @@ true @@ var "meta"]

extendMetaForType :: TypedTermDefinition (HE.HaskellModuleMetadata -> Type -> HE.HaskellModuleMetadata)
extendMetaForType = haskellCoderDefinition "extendMetaForType" $
  doc "Extend metadata by analyzing a type for standard import usage (bottom-up step function)" $
  "meta" ~> "typ" ~>
    match _Type (Strip.deannotateType @@ var "typ") (Just $ var "meta") [
      _Type_literal>>: "lt" ~>
        match _LiteralType (var "lt") (Just $ var "meta") [
          _LiteralType_binary>>: constant $
            setMetaUsesByteString @@ true @@ var "meta",
          _LiteralType_integer>>: "it" ~>
            match _IntegerType (var "it") (Just $ var "meta") [
              _IntegerType_int8>>: constant $ setMetaUsesInt @@ true @@ var "meta",
              _IntegerType_int16>>: constant $ setMetaUsesInt @@ true @@ var "meta",
              _IntegerType_int64>>: constant $ setMetaUsesInt @@ true @@ var "meta"]],
      _Type_map>>: constant $
        setMetaUsesMap @@ true @@ var "meta",
      _Type_set>>: constant $
        setMetaUsesSet @@ true @@ var "meta",
      _Type_void>>: constant $
        setMetaUsesVoid @@ true @@ var "meta"]

findOrdVariables :: TypedTermDefinition (Type -> S.Set Name)
findOrdVariables = haskellCoderDefinition "findOrdVariables" $
  doc "Find type variables that require an Ord constraint (used in maps or sets)" $
  "typ" ~> lets [
    "fold">: "names" ~> "typ'" ~>
      match _Type (var "typ'")
        (Just $ var "names") [
        _Type_map>>: "mapType" ~> lets [
          "kt">: Core.mapTypeKeys $ var "mapType"] $
          var "tryType" @@ var "names" @@ var "kt",
        _Type_set>>: "et" ~>
          var "tryType" @@ var "names" @@ var "et"],
    "isTypeVariable">: "v" ~>
      Optionals.isNone $ Names.moduleNameOf @@ var "v",
    "tryType">: "names" ~> "t" ~>
      match _Type (Strip.deannotateType @@ var "t")
        (Just $ var "names") [
        _Type_variable>>: "v" ~>
          Logic.ifElse (var "isTypeVariable" @@ var "v")
            (Sets.insert (var "v") (var "names" :: TypedTerm (S.Set Name)))
            (var "names")]] $
    Rewriting.foldOverType @@ Coders.traversalOrderPre @@ var "fold" @@ (Sets.empty :: TypedTerm (S.Set Name)) @@ var "typ"

formatError :: TypedTerm (Error -> String)
formatError = "e" ~> PrintError.error_ @@ var "e"

gatherMetadata :: TypedTermDefinition ([Definition] -> HE.HaskellModuleMetadata)
gatherMetadata = haskellCoderDefinition "gatherMetadata" $
  doc "Gather metadata from definitions by bottom-up traversal of all terms and types" $
  "defs" ~>
    "addDef" <~ ("meta" ~> "def" ~>
      match _Definition (var "def") Nothing [
        _Definition_term>>: "termDef" ~>
          "term" <~ Packaging.termDefinitionBody (var "termDef") $
          "metaWithTerm" <~ (Rewriting.foldOverTerm @@ Coders.traversalOrderPre
            @@ ("m" ~> "t" ~> extendMetaForTerm @@ var "m" @@ var "t") @@ var "meta" @@ var "term") $
          Optionals.match (Optionals.map (asTerm Scoping.termSignatureToTypeScheme) $ Packaging.termDefinitionSignature $ var "termDef") (var "metaWithTerm") ("ts" ~>
              Rewriting.foldOverType @@ Coders.traversalOrderPre
                @@ ("m" ~> "t" ~> extendMetaForType @@ var "m" @@ var "t") @@ var "metaWithTerm" @@ (Core.typeSchemeBody $ var "ts")),
        _Definition_type>>: "typeDef" ~>
          "typ" <~ (Core.typeSchemeBody $ Packaging.typeDefinitionBody (var "typeDef")) $
          Rewriting.foldOverType @@ Coders.traversalOrderPre
            @@ ("m" ~> "t" ~> extendMetaForType @@ var "m" @@ var "t") @@ var "meta" @@ var "typ"]) $
    Lists.foldl (var "addDef") (asTerm emptyMetadata) (var "defs")

getImplicitTypeClasses :: TypedTermDefinition (Type -> M.Map Name (S.Set Name))
getImplicitTypeClasses = haskellCoderDefinition "getImplicitTypeClasses" $
  doc "Get implicit typeclass constraints for type variables that need Ord" $
  "typ" ~> lets [
    "toPair">: "name" ~>
      pair (var "name") (Sets.fromList $ list [Core.name (string "ordering")])] $
    ((Maps.fromList $ Lists.map (var "toPair") (Sets.toList $ findOrdVariables @@ var "typ")) :: TypedTerm (M.Map Name (S.Set Name)))

haskellCoderDefinition :: String -> TypedTerm a -> TypedTermDefinition a
haskellCoderDefinition = definitionInModule module_

-- TODO: make these settings configurable
includeTypeDefinitions :: TypedTermDefinition Bool
includeTypeDefinitions = haskellCoderDefinition "includeTypeDefinitions" $
  doc "Whether to include type definitions in generated Haskell modules" $
  false
keyHaskellVar :: TypedTermDefinition Name
keyHaskellVar = haskellCoderDefinition "keyHaskellVar" $
  doc "The key used to track Haskell variable depth in annotations" $
  wrap _Name $ string "haskellVar"

-- | Lift Either String to Either Error
liftStringError :: TypedTerm InferenceContext -> TypedTerm (Either String a) -> TypedTerm (Either Error a)
liftStringError _cx = Eithers.bimap ("_s" ~> Error.errorExtraction (Error.extractionErrorUnexpectedShape $ Error.unexpectedShapeError (string "valid input") (var "_s"))) ("_x" ~> var "_x")

type HaskellNamespaces = ModuleNames H.ModuleName

moduleToHaskell :: TypedTermDefinition (S.Set String -> Module -> [Definition] -> InferenceContext -> Graph -> Prelude.Either Error (M.Map String String))
moduleToHaskell = haskellCoderDefinition "moduleToHaskell" $
  doc "Convert a Hydra module to Haskell source code as a filepath-to-content map" $
  "overlaySubs" ~> "mod" ~> "defs" ~> "cx" ~> "g" ~>
  "hsmod" <<~ moduleToHaskellModule @@ var "overlaySubs" @@ var "mod" @@ var "defs" @@ var "cx" @@ var "g" $ lets [
  "s">: Serialization.printExpr @@ (Serialization.parenthesize @@ (HaskellSerde.moduleToExpr @@ var "hsmod")),
  "filepath">: Names.moduleNameToFilePath @@ Util.caseConventionPascal @@ (wrap _FileExtension $ string "hs") @@ (Packaging.moduleName $ var "mod")] $
  right $ (Maps.singleton (var "filepath") (var "s") :: TypedTerm (M.Map String String))

moduleToHaskellModule :: TypedTermDefinition (S.Set String -> Module -> [Definition] -> InferenceContext -> Graph -> Prelude.Either Error H.Module)
moduleToHaskellModule = haskellCoderDefinition "moduleToHaskellModule" $
  doc "Convert a Hydra module and definitions to a Haskell module AST" $
  "overlaySubs" ~> "mod" ~> "defs" ~> "cx" ~> "g" ~>
    "namespaces" <<~ HaskellUtilsSource.namespacesForModule @@ var "mod" @@ var "cx" @@ var "g" $
      constructModule @@ var "overlaySubs" @@ var "namespaces" @@ var "mod" @@ var "defs" @@ var "cx" @@ var "g"

nameDecls :: TypedTermDefinition (HaskellNamespaces -> Name -> Type -> [H.Declaration])
nameDecls = haskellCoderDefinition "nameDecls" $
  doc "Generate Haskell declarations for type and field name constants" $
  "namespaces" ~> "name" ~> "typ" ~> lets [
    "nm">: Core.unName $ var "name",
    "toDecl">: "n" ~> "pair" ~> lets [
      "k">: Pairs.first $ var "pair",
      "v">: Pairs.second $ var "pair"] $
      inject H._Declaration H._Declaration_valueBinding $ inject H._ValueBinding H._ValueBinding_simple $ record H._SimpleValueBinding [
        H._SimpleValueBinding_pattern>>: HaskellUtilsSource.applicationPattern @@ (HaskellUtilsSource.simpleName @@ var "k") @@ list ([] :: [TypedTerm H.Pattern]),
        H._SimpleValueBinding_rhs>>: wrap H._RightHandSide $ inject H._Expression H._Expression_application $ record H._ApplicationExpression [
          H._ApplicationExpression_function>>: inject H._Expression H._Expression_variable $ HaskellUtilsSource.elementReference @@ var "namespaces" @@ var "n",
          H._ApplicationExpression_argument>>: inject H._Expression H._Expression_literal $ inject H._Literal H._Literal_string $ var "v"],
        H._SimpleValueBinding_localBindings>>: nothing,
        H._SimpleValueBinding_comments>>: nothing],
    "nameDecl">: pair (constantForTypeName @@ var "name") (var "nm"),
    "fieldDecls">: Lists.map (var "toConstant") (Lexical.fieldsOf @@ var "typ"),
    "toConstant">: "fieldType" ~> lets [
      "fname">: Core.fieldTypeName $ var "fieldType"] $
      pair (constantForFieldName @@ var "name" @@ var "fname") (Core.unName $ var "fname")] $
    Logic.ifElse (asTerm useCoreImport)
      (Lists.cons (var "toDecl" @@ Core.nameLift _Name @@ var "nameDecl") (Lists.map (var "toDecl" @@ Core.nameLift _Name) (var "fieldDecls")))
      (list ([] :: [TypedTerm H.Declaration]))

setMetaUsesByteString :: TypedTermDefinition (Bool -> HE.HaskellModuleMetadata -> HE.HaskellModuleMetadata)
setMetaUsesByteString = haskellCoderDefinition "setMetaUsesByteString" $
  doc "Set the usesByteString flag in Haskell module metadata" $
  "b" ~> "m" ~>
    record HE._HaskellModuleMetadata [
      HE._HaskellModuleMetadata_usesByteString>>: var "b",
      HE._HaskellModuleMetadata_usesInt>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesInt @@ var "m",
      HE._HaskellModuleMetadata_usesMap>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesMap @@ var "m",
      HE._HaskellModuleMetadata_usesSet>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesSet @@ var "m",
      HE._HaskellModuleMetadata_usesVoid>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesVoid @@ var "m"]

setMetaUsesInt :: TypedTermDefinition (Bool -> HE.HaskellModuleMetadata -> HE.HaskellModuleMetadata)
setMetaUsesInt = haskellCoderDefinition "setMetaUsesInt" $
  doc "Set the usesInt flag in Haskell module metadata" $
  "b" ~> "m" ~>
    record HE._HaskellModuleMetadata [
      HE._HaskellModuleMetadata_usesByteString>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesByteString @@ var "m",
      HE._HaskellModuleMetadata_usesInt>>: var "b",
      HE._HaskellModuleMetadata_usesMap>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesMap @@ var "m",
      HE._HaskellModuleMetadata_usesSet>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesSet @@ var "m",
      HE._HaskellModuleMetadata_usesVoid>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesVoid @@ var "m"]

setMetaUsesMap :: TypedTermDefinition (Bool -> HE.HaskellModuleMetadata -> HE.HaskellModuleMetadata)
setMetaUsesMap = haskellCoderDefinition "setMetaUsesMap" $
  doc "Set the usesMap flag in Haskell module metadata" $
  "b" ~> "m" ~>
    record HE._HaskellModuleMetadata [
      HE._HaskellModuleMetadata_usesByteString>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesByteString @@ var "m",
      HE._HaskellModuleMetadata_usesInt>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesInt @@ var "m",
      HE._HaskellModuleMetadata_usesMap>>: var "b",
      HE._HaskellModuleMetadata_usesSet>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesSet @@ var "m",
      HE._HaskellModuleMetadata_usesVoid>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesVoid @@ var "m"]

setMetaUsesSet :: TypedTermDefinition (Bool -> HE.HaskellModuleMetadata -> HE.HaskellModuleMetadata)
setMetaUsesSet = haskellCoderDefinition "setMetaUsesSet" $
  doc "Set the usesSet flag in Haskell module metadata" $
  "b" ~> "m" ~>
    record HE._HaskellModuleMetadata [
      HE._HaskellModuleMetadata_usesByteString>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesByteString @@ var "m",
      HE._HaskellModuleMetadata_usesInt>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesInt @@ var "m",
      HE._HaskellModuleMetadata_usesMap>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesMap @@ var "m",
      HE._HaskellModuleMetadata_usesSet>>: var "b",
      HE._HaskellModuleMetadata_usesVoid>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesVoid @@ var "m"]

setMetaUsesVoid :: TypedTermDefinition (Bool -> HE.HaskellModuleMetadata -> HE.HaskellModuleMetadata)
setMetaUsesVoid = haskellCoderDefinition "setMetaUsesVoid" $
  doc "Set the usesVoid flag in Haskell module metadata" $
  "b" ~> "m" ~>
    record HE._HaskellModuleMetadata [
      HE._HaskellModuleMetadata_usesByteString>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesByteString @@ var "m",
      HE._HaskellModuleMetadata_usesInt>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesInt @@ var "m",
      HE._HaskellModuleMetadata_usesMap>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesMap @@ var "m",
      HE._HaskellModuleMetadata_usesSet>>:
        project HE._HaskellModuleMetadata HE._HaskellModuleMetadata_usesSet @@ var "m",
      HE._HaskellModuleMetadata_usesVoid>>: var "b"]

toDataDeclaration :: TypedTermDefinition (HaskellNamespaces -> TermDefinition -> InferenceContext -> Graph -> Either Error H.Declaration)
toDataDeclaration = haskellCoderDefinition "toDataDeclaration" $
  doc "Convert a Hydra term definition to a Haskell declaration with comments" $
  "namespaces" ~> "def" ~> "cx" ~> "g" ~> lets [
    "name">: Packaging.termDefinitionName $ var "def",
    "term">: Packaging.termDefinitionBody $ var "def",
    "typ">: Optionals.map (asTerm Scoping.termSignatureToTypeScheme) $ Packaging.termDefinitionSignature $ var "def",
    "hname">: HaskellUtilsSource.simpleName @@ (Names.localNameOf @@ var "name"),
    "rewriteValueBinding">: "vb" ~>
      match H._ValueBinding (var "vb") Nothing [
        H._ValueBinding_simple>>: "simple" ~> lets [
          "pattern'">: project H._SimpleValueBinding H._SimpleValueBinding_pattern @@ var "simple",
          "rhs">: project H._SimpleValueBinding H._SimpleValueBinding_rhs @@ var "simple",
          "bindings">: project H._SimpleValueBinding H._SimpleValueBinding_localBindings @@ var "simple"] $
          match H._Pattern (var "pattern'")
            (Just $ var "vb") [
            H._Pattern_application>>: "appPat" ~> lets [
              "name'">: project H._ApplicationPattern H._ApplicationPattern_name @@ var "appPat",
              "args">: project H._ApplicationPattern H._ApplicationPattern_args @@ var "appPat",
              "rhsExpr">: unwrap H._RightHandSide @@ var "rhs"] $
              match H._Expression (var "rhsExpr")
                (Just $ var "vb") [
                H._Expression_lambda>>: "lambda'" ~> lets [
                  "vars">: project H._LambdaExpression H._LambdaExpression_bindings @@ var "lambda'",
                  "body">: project H._LambdaExpression H._LambdaExpression_inner @@ var "lambda'",
                  "newPattern">: HaskellUtilsSource.applicationPattern @@ var "name'" @@ (Lists.concat2 (var "args") (var "vars")),
                  "newRhs">: wrap H._RightHandSide $ var "body"] $
                  var "rewriteValueBinding" @@ (inject H._ValueBinding H._ValueBinding_simple $ record H._SimpleValueBinding [
                    H._SimpleValueBinding_pattern>>: var "newPattern",
                    H._SimpleValueBinding_rhs>>: var "newRhs",
                    H._SimpleValueBinding_localBindings>>: var "bindings",
                    H._SimpleValueBinding_comments>>: nothing])]]],
    "toDecl">: "comments" ~> "hname'" ~> "term'" ~> "bindings" ~>
      match _Term (Strip.deannotateTerm @@ var "term'")
        (Just $
          "hterm" <<~ encodeTerm @@ int32 0 @@ var "namespaces" @@ var "term'" @@ var "cx" @@ var "g" $ lets [
         "vb">: HaskellUtilsSource.simpleValueBinding @@ var "hname'" @@ var "hterm" @@ var "bindings",
         -- Extract constraints from the TypeScheme and convert to class assertions
         "schemeConstraints">: optCases (var "typ") (Maps.empty :: TypedTerm (M.Map Name TypeVariableConstraints)) ("ts" ~> Core.typeSchemeConstraints (var "ts")),
         "schemeClasses">: typeSchemeConstraintsToClassMap @@ var "schemeConstraints"] $
         "explicitClasses" <<~ Annotations.getTypeClasses @@ var "cx" @@ var "g" @@ (Strip.removeTypesFromTerm @@ var "term") $
         -- Combine constraints from TypeScheme with any explicit annotations
         "combinedClasses" <~ Maps.union (var "schemeClasses" :: TypedTerm (M.Map Name (S.Set Name))) (var "explicitClasses") $
         "schemeType" <~ optCases (var "typ") Core.typeUnit ("ts" ~> Core.typeSchemeBody (var "ts")) $
         "htype" <<~ encodeTypeWithClassAssertions @@ var "namespaces" @@ var "combinedClasses" @@ var "schemeType" @@ var "cx" @@ var "g" $ lets [
         "decl">: inject H._Declaration H._Declaration_typedBinding $ record H._TypedBinding [
           H._TypedBinding_typeSignature>>: record H._TypeSignature [
             H._TypeSignature_name>>: var "hname'",
             H._TypeSignature_type>>: var "htype"],
           H._TypedBinding_valueBinding>>: var "rewriteValueBinding" @@ var "vb",
           H._TypedBinding_comments>>: var "comments"]] $
          right $ var "decl") [
        _Term_let>>: "letTerm" ~> lets [
          -- For let terms, encode each binding's term directly
          "lbindings">: Core.letBindings $ var "letTerm",
          "env">: Core.letBody $ var "letTerm",
          "toTermDefinition">: "hname''" ~> "hterm'" ~>
            inject H._LocalBinding H._LocalBinding_value $ HaskellUtilsSource.simpleValueBinding @@ var "hname''" @@ var "hterm'" @@ nothing,
          "hnames">: Lists.map ("binding" ~> HaskellUtilsSource.simpleName @@ (Core.unName $ Core.bindingName $ var "binding")) (var "lbindings"),
          "terms">: Lists.map (reify $ Core.bindingTerm) (var "lbindings")] $
          "hterms" <<~ Eithers.mapList ("t" ~> encodeTerm @@ int32 0 @@ var "namespaces" @@ var "t" @@ var "cx" @@ var "g") (var "terms") $ lets [
          "hbindings">: Lists.zipWith (var "toTermDefinition") (var "hnames") (var "hterms"),
          -- Merge new bindings with any previously accumulated bindings from outer lets
          "prevBindings">: Optionals.match (var "bindings") (list ([] :: [TypedTerm H.LocalBinding])) ("lb" ~> unwrap H._LocalBindings @@ var "lb"),
          "allBindings">: Lists.concat2 (var "prevBindings") (var "hbindings")] $
          var "toDecl" @@ var "comments" @@ var "hname'" @@ var "env" @@ (just $ wrap H._LocalBindings $ var "allBindings")]] $
    "comments" <<~ Annotations.getTermDescription @@ var "cx" @@ var "g" @@ var "term" $
    var "toDecl" @@ var "comments" @@ var "hname" @@ var "term" @@ nothing

-- | Simplified version of toTypeDeclarations that works with Name and Type directly
-- This is used with the new Definition-based API
toTypeDeclarationsFrom :: TypedTermDefinition (HaskellNamespaces -> Name -> Type -> InferenceContext -> Graph -> Either Error [H.Declaration])
toTypeDeclarationsFrom = haskellCoderDefinition "toTypeDeclarationsFrom" $
  doc "Convert a Hydra type definition to Haskell declarations" $
  "namespaces" ~> "elementName" ~> "typ" ~> "cx" ~> "g" ~> lets [
    "lname">: Names.localNameOf @@ var "elementName",
    "hname">: HaskellUtilsSource.simpleName @@ var "lname",
    "declHead">: "name" ~> "vars'" ~>
      Optionals.withDefault
        (inject H._DeclarationHead H._DeclarationHead_simple $ var "name")
        (Optionals.map
          ("p" ~> lets [
            "h">: Pairs.first $ var "p",
            "rest">: Pairs.second $ var "p",
            "hvar">: wrap H._Variable $ HaskellUtilsSource.simpleName @@ (Core.unName $ var "h")] $
            inject H._DeclarationHead H._DeclarationHead_application $ record H._ApplicationDeclarationHead [
              H._ApplicationDeclarationHead_function>>: var "declHead" @@ var "name" @@ var "rest",
              H._ApplicationDeclarationHead_operand>>: var "hvar"])
          (Lists.uncons $ var "vars'")),
    "newtypeCons">: "tname" ~> "typ'" ~> lets [
      "hname0">: HaskellUtilsSource.simpleName @@ (HaskellUtilsSource.newtypeAccessorName @@ var "tname")] $
      "htype" <<~ adaptTypeToHaskellAndEncode @@ var "namespaces" @@ var "typ'" @@ var "cx" @@ var "g" $ lets [
      "hfield">: record H._Field [
        H._Field_name>>: var "hname0",
        H._Field_type>>: var "htype",
        H._Field_comments>>: nothing],
      "constructorName">: HaskellUtilsSource.simpleName @@ (Names.localNameOf @@ var "tname")] $
      right $ inject H._Constructor H._Constructor_record $ record H._RecordConstructor [
        H._RecordConstructor_name>>: var "constructorName",
        H._RecordConstructor_fields>>: list [var "hfield"],
        H._RecordConstructor_comments>>: nothing],
    "recordCons">: "lname'" ~> "fields" ~> lets [
      "toField">: "fieldType" ~> lets [
        "fname">: Core.fieldTypeName $ var "fieldType",
        "ftype">: Core.fieldTypeType $ var "fieldType",
        "hname'">: HaskellUtilsSource.simpleName @@ Strings.concat2
          (Formatting.decapitalize @@ var "lname'")
          (Formatting.capitalize @@ (Core.unName $ var "fname"))] $
        "htype" <<~ adaptTypeToHaskellAndEncode @@ var "namespaces" @@ var "ftype" @@ var "cx" @@ var "g" $
        "comments" <<~ Annotations.getTypeDescription @@ var "cx" @@ var "g" @@ var "ftype" $
        right $ record H._Field [
          H._Field_name>>: var "hname'",
          H._Field_type>>: var "htype",
          H._Field_comments>>: var "comments"]] $
      "hFields" <<~ Eithers.mapList (var "toField") (var "fields") $
      right $ inject H._Constructor H._Constructor_record $ record H._RecordConstructor [
        H._RecordConstructor_name>>: HaskellUtilsSource.simpleName @@ var "lname'",
        H._RecordConstructor_fields>>: var "hFields",
        H._RecordConstructor_comments>>: nothing],
    "unionCons">: "boundNames'" ~> "lname'" ~> "fieldType" ~> lets [
      "fname">: Core.fieldTypeName $ var "fieldType",
      "ftype">: Core.fieldTypeType $ var "fieldType",
      "deconflict">: "name" ~> lets [
        "tname">: Names.unqualifyName @@ record _QualifiedName [
          _QualifiedName_moduleName>>: just $ Pairs.first $ Util.moduleNamesFocus $ var "namespaces",
          _QualifiedName_local>>: var "name"]] $
        Logic.ifElse (Sets.member (var "tname") (var "boundNames'" :: TypedTerm (S.Set Name)))
          (var "deconflict" @@ Strings.concat2 (var "name") (string "_"))
          (var "name")] $
      "comments" <<~ Annotations.getTypeDescription @@ var "cx" @@ var "g" @@ var "ftype" $ lets [
      "nm">: var "deconflict" @@ Strings.concat2 (Formatting.capitalize @@ var "lname'") (Formatting.capitalize @@ (Core.unName $ var "fname"))] $
      "typeList" <<~ (Logic.ifElse (Equality.equal (Strip.deannotateType @@ var "ftype") MetaTypes.unit)
        (right $ list ([] :: [TypedTerm H.CaseRhs])) $
        "htype" <<~ adaptTypeToHaskellAndEncode @@ var "namespaces" @@ var "ftype" @@ var "cx" @@ var "g" $
          right $ list [var "htype"]) $
      right $ inject H._Constructor H._Constructor_ordinary $ record H._PositionalConstructor [
        H._PositionalConstructor_name>>: HaskellUtilsSource.simpleName @@ var "nm",
        H._PositionalConstructor_fields>>: var "typeList",
        H._PositionalConstructor_comments>>: var "comments"]] $
      "isSer" <<~ Predicates.isSerializableByName @@ var "cx" @@ var "g" @@ var "elementName" $ lets [
      "deriv">: wrap H._DerivingClause $ Logic.ifElse (var "isSer")
        (Lists.map (asTerm HaskellUtilsSource.rawName) (list [string "Eq", string "Ord", string "Read", string "Show"]))
        (list ([] :: [TypedTerm H.Name])),
      "unpackResult">: HaskellUtilsSource.unpackForallType @@ var "typ",
      "vars">: Pairs.first $ var "unpackResult",
      "t'">: Pairs.second $ var "unpackResult",
      "hd">: var "declHead" @@ var "hname" @@ (Lists.reverse $ var "vars")] $
      "comments" <<~ Annotations.getTypeDescription @@ var "cx" @@ var "g" @@ var "typ" $
      "decl" <<~ (match _Type (Strip.deannotateType @@ var "t'")
        (Just $ "htype" <<~ (adaptTypeToHaskellAndEncode @@ var "namespaces" @@ var "typ" @@ var "cx" @@ var "g") $
          right $ inject H._Declaration H._Declaration_type $ record H._TypeSynonymDeclaration [
            H._TypeSynonymDeclaration_name>>: var "hd",
            H._TypeSynonymDeclaration_type>>: var "htype",
            H._TypeSynonymDeclaration_comments>>: var "comments"]) [
        _Type_record>>: "rt" ~>
          "cons" <<~ (var "recordCons" @@ var "lname" @@ var "rt") $
          right $ inject H._Declaration H._Declaration_data $ record H._DataDeclaration [
            H._DataDeclaration_keyword>>: injectUnit H._DataKeyword H._DataKeyword_data,
            H._DataDeclaration_context>>: list ([] :: [TypedTerm H.Constraint]),
            H._DataDeclaration_head>>: var "hd",
            H._DataDeclaration_constructors>>: list [var "cons"],
            H._DataDeclaration_deriving>>: list [var "deriv"],
            H._DataDeclaration_comments>>: var "comments"],
        _Type_union>>: "rt" ~>
          "cons" <<~ Eithers.mapList (var "unionCons" @@ (Sets.fromList (Maps.keys (Graph.graphBoundTerms $ var "g"))) @@ var "lname") (var "rt") $
          right $ inject H._Declaration H._Declaration_data $ record H._DataDeclaration [
            H._DataDeclaration_keyword>>: injectUnit H._DataKeyword H._DataKeyword_data,
            H._DataDeclaration_context>>: list ([] :: [TypedTerm H.Constraint]),
            H._DataDeclaration_head>>: var "hd",
            H._DataDeclaration_constructors>>: var "cons",
            H._DataDeclaration_deriving>>: list [var "deriv"],
            H._DataDeclaration_comments>>: var "comments"],
        _Type_wrap>>: "wrapped" ~>
          "cons" <<~ var "newtypeCons" @@ var "elementName" @@ var "wrapped" $
            right $ inject H._Declaration H._Declaration_data $ record H._DataDeclaration [
              H._DataDeclaration_keyword>>: injectUnit H._DataKeyword H._DataKeyword_newtype,
              H._DataDeclaration_context>>: list ([] :: [TypedTerm H.Constraint]),
              H._DataDeclaration_head>>: var "hd",
              H._DataDeclaration_constructors>>: list [var "cons"],
              H._DataDeclaration_deriving>>: list [var "deriv"],
              H._DataDeclaration_comments>>: var "comments"]]) $
      "tdecls" <<~ (Logic.ifElse (asTerm includeTypeDefinitions)
        ("decl'" <<~ typeDecl @@ var "namespaces" @@ var "elementName" @@ var "typ" @@ var "cx" @@ var "g" $
          right $ list [var "decl'"])
        (right $ list ([] :: [TypedTerm H.Declaration]))) $ lets [
      "nameDecls'">: nameDecls @@ var "namespaces" @@ var "elementName" @@ var "typ"] $
      right $ Lists.concat $ list [list [var "decl"], var "nameDecls'", var "tdecls"]

typeDecl :: TypedTermDefinition (HaskellNamespaces -> Name -> Type -> InferenceContext -> Graph -> Either Error H.Declaration)
typeDecl = haskellCoderDefinition "typeDecl" $
  doc "Generate a Haskell declaration for a type definition constant" $
  "namespaces" ~> "name" ~> "typ" ~> "cx" ~> "g" ~> lets [
    "typeName">: "ns" ~> "name'" ~>
      Names.qname @@ var "ns" @@ (var "typeNameLocal" @@ var "name'"),
    "typeNameLocal">: "name'" ~>
      Strings.concat $ list [string "_", Names.localNameOf @@ var "name'", string "_type_"],
    "rawTerm">: encoderFor _Type @@ var "typ",
    "rewrite">: "recurse" ~> "term" ~> lets [
      "variantResult">: match _Term (Strip.deannotateTerm @@ var "term")
        (Just nothing) [
        _Term_inject>>: "inj" ~> Logic.ifElse (Equality.equal (Core.injectionTypeName $ var "inj") (Core.nameLift _Type))
          (just $ Core.injectionField $ var "inj")
          nothing],
      "decodeString">: "term" ~> (match _Term (Strip.deannotateTerm @@ var "term")
        (Just nothing) [
        _Term_literal>>: "lit" ~> match _Literal (var "lit")
          (Just nothing) [
          _Literal_string>>: "s" ~> just (var "s")]]),
      "decodeName">: "term" ~> (match _Term (Strip.deannotateTerm @@ var "term")
        (Just nothing) [
        _Term_wrap>>: "wt" ~> Logic.ifElse (Equality.equal (Core.wrappedTermTypeName $ var "wt") (Core.nameLift _Name))
          (Optionals.map (reify Core.name) $ var "decodeString" @@ (Core.wrappedTermBody $ var "wt"))
          nothing]),
      "forType">: "field" ~> lets [
        "fname">: Core.fieldName $ var "field",
        "fterm">: Core.fieldTerm $ var "field"] $
        Logic.ifElse (Equality.equal (var "fname") $ Core.nameLift _Type_record)
          nothing
          (Logic.ifElse (Equality.equal (var "fname") $ Core.nameLift _Type_variable)
            (Optionals.bind (var "decodeName" @@ var "fterm") (var "forVariableType"))
            nothing),
      "forVariableType">: "vname" ~> lets [
        "qname">: Names.qualifyName @@ var "vname",
        "mns">: Util.qualifiedNameModuleName $ var "qname",
        "local">: Util.qualifiedNameLocal $ var "qname"] $
        Optionals.map ("ns" ~> Core.termVariable $ Names.qname @@ var "ns" @@ (Strings.concat $ list [string "_", var "local", string "_type_"])) (var "mns")] $
      Optionals.withDefault (var "recurse" @@ var "term") (Optionals.bind (var "variantResult") (var "forType")),
    "finalTerm">: Rewriting.rewriteTerm @@ var "rewrite" @@ var "rawTerm"] $
    "expr" <<~ encodeTerm @@ int32 0 @@ var "namespaces" @@ var "finalTerm" @@ var "cx" @@ var "g" $ lets [
    "rhs">: wrap H._RightHandSide $ var "expr",
    "hname">: HaskellUtilsSource.simpleName @@ (var "typeNameLocal" @@ var "name"),
    "pat">: HaskellUtilsSource.applicationPattern @@ var "hname" @@ list ([] :: [TypedTerm H.Pattern]),
    "decl">: inject H._Declaration H._Declaration_valueBinding $ inject H._ValueBinding H._ValueBinding_simple $ record H._SimpleValueBinding [
      H._SimpleValueBinding_pattern>>: var "pat",
      H._SimpleValueBinding_rhs>>: var "rhs",
      H._SimpleValueBinding_localBindings>>: nothing,
      H._SimpleValueBinding_comments>>: nothing]] $
    right $ var "decl"

-- | Extract TypeScheme class constraints into the Map format used by encodeTypeWithClassAssertions.
-- TypeScheme constraints are a Map Name TypeVariableConstraints, where TypeVariableConstraints
-- has a 'classes' field of type Set TypeClassConstraint. Each TypeClassConstraint.simple
-- carries the name of a built-in type class binding under hydra.core.classes.
typeSchemeConstraintsToClassMap :: TypedTermDefinition (M.Map Name TypeVariableConstraints -> M.Map Name (S.Set Name))
typeSchemeConstraintsToClassMap = haskellCoderDefinition "typeSchemeConstraintsToClassMap" $
  doc "Project type scheme constraints to a map of type variables to typeclass names" $
  "constraints" ~> lets [
    "constraintToName">: "tcc" ~> cases _TypeClassConstraint Nothing [
      _TypeClassConstraint_simple>>: "className" ~> just (var "className")] @@ (var "tcc")] $
    Maps.map
      ("meta" ~> ((Sets.fromList $
        Optionals.givens $ Lists.map (var "constraintToName") $ Sets.toList $ Core.typeVariableConstraintsClasses (var "meta")) :: TypedTerm (S.Set Name)))
      (var "constraints" :: TypedTerm (M.Map Name TypeVariableConstraints))

useCoreImport :: TypedTermDefinition Bool
useCoreImport = haskellCoderDefinition "useCoreImport" $
  doc "Whether to use the Hydra core import in generated modules" $
  true
