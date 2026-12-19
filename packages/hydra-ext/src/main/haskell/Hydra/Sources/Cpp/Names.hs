{-# LANGUAGE ScopedTypeVariables #-}

-- | C++ naming utilities: encoding Hydra names as C++ names.
-- Provides functions for converting Hydra names to C++ naming conventions.

module Hydra.Sources.Cpp.Names where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                   as Phantoms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Annotations                     as Annotations
import qualified Hydra.Core.Overlay.Haskell.Bootstrap                       as Bootstrap
import qualified Hydra.Core.Overlay.Haskell.Dsl.LiteralTypes                    as LiteralTypes
import qualified Hydra.Core.Overlay.Haskell.Dsl.Literals                        as Literals
import qualified Hydra.Core.Dsl.Paths                      as Paths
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
import qualified Hydra.Sources.Kernel.Terms.Serialization  as Serialization
import qualified Hydra.Sources.Kernel.Terms.Print.Paths as PrintPaths
import qualified Hydra.Sources.Kernel.Terms.Print.Core      as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Print.Graph     as PrintGraph
import qualified Hydra.Sources.Kernel.Terms.Print.Variants  as PrintVariants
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
import qualified Hydra.Ext.Cpp.Syntax as Cpp
import qualified Hydra.Sources.Cpp.Syntax as CppSyntax
import qualified Hydra.Sources.Cpp.Utils as CppUtils
import qualified Hydra.Sources.Cpp.Environment as CppEnvironment
import qualified Hydra.Sources.Cpp.Language as CppLanguage


ns :: ModuleName
ns = ModuleName "hydra.ext.cpp.names"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [
              ModuleName "hydra.core.formatting", ModuleName "hydra.core.lib.equality",
              ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.maps",
              ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.pairs",
              ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.model", ModuleName "hydra.core.names",
              ModuleName "hydra.core.packaging", ModuleName "hydra.core.util",
              ModuleName "hydra.ext.cpp.environment", ModuleName "hydra.ext.cpp.language",
              ModuleName "hydra.ext.cpp.syntax", ModuleName "hydra.ext.cpp.utils"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "C++ naming utilities: encoding Hydra names as C++ names")}
  where
    definitions = [
      toDefinition className,
      toDefinition createTypeReference,
      toDefinition encodeEnumValue,
      toDefinition encodeFieldName,
      toDefinition encodeName,
      toDefinition encodeNameQualified,
      toDefinition encodeNamespace,
      toDefinition encodeTypeVariable,
      toDefinition fwdHeaderName,
      toDefinition namespaceDecl,
      toDefinition partialVisitorName,
      toDefinition sanitizeCppName,
      toDefinition termVariableReference,
      toDefinition typeVariableReference,
      toDefinition variableReference,
      toDefinition variantName,
      toDefinition visitorName]

-- | Get the C++ class name from a Hydra Name
className :: TypedTermDefinition (Name -> String)
className = def "className" $
  doc "Get the C++ class name from a Hydra Name" $
  lambda "name" $
    sanitizeCppName @@ (Names.localNameOf @@ var "name")

cppLanguageNs :: ModuleName
cppLanguageNs = ModuleName "hydra.ext.cpp.language"

-- | Create a type reference, optionally wrapped in shared_ptr
createTypeReference :: TypedTermDefinition (Bool -> CppUtils.CppEnvironment -> Name -> Cpp.TypeExpression)
createTypeReference = def "createTypeReference" $
  doc "Create a type reference, optionally wrapped in shared_ptr" $
  lambdas ["isPointer", "env", "name"] $ lets [
    "baseType">:
      inject Cpp._TypeExpression Cpp._TypeExpression_basic $
        inject Cpp._BasicType Cpp._BasicType_named $
          encodeName @@ true @@ Util.caseConventionPascal @@ var "env" @@ var "name"] $
    Logic.ifElse (var "isPointer")
      (CppUtils.toConstType @@ var "baseType")
      (var "baseType")

def :: String -> TypedTerm a -> TypedTermDefinition a
def = definitionInModule module_

-- | Encode an enum value with appropriate naming convention
encodeEnumValue :: TypedTermDefinition (CppUtils.CppEnvironment -> Name -> String)
encodeEnumValue = def "encodeEnumValue" $
  doc "Encode an enum value with appropriate naming convention" $
  encodeName @@ false @@ Util.caseConventionUpperSnake

-- | Encode a field name with appropriate naming convention
encodeFieldName :: TypedTermDefinition (CppUtils.CppEnvironment -> Name -> String)
encodeFieldName = def "encodeFieldName" $
  doc "Encode a field name with appropriate naming convention" $
  lambdas ["env", "fname"] $
    encodeName @@ false @@ Util.caseConventionLowerSnake @@ var "env" @@ var "fname"

-- | Encode a name with specified convention
encodeName :: TypedTermDefinition (Bool -> CaseConvention -> CppUtils.CppEnvironment -> Name -> String)
encodeName = def "encodeName" $
  doc "Encode a name with specified convention" $
  lambdas ["isQualified", "conv", "env", "name"] $ lets [
    "focusNs">: Pairs.first $
      Util.moduleNamesFocus
        (project CppUtils._CppEnvironment CppUtils._CppEnvironment_namespaces @@ var "env"),
    "boundVars">: Pairs.second $
      project CppUtils._CppEnvironment CppUtils._CppEnvironment_boundTypeVariables @@ var "env",
    "qualName">: Names.qualifyName @@ var "name",
    "mns">: Util.qualifiedNameModuleName $ var "qualName",
    "local">: Util.qualifiedNameLocal $ var "qualName",
    "cppLocal">: sanitizeCppName @@ (Formatting.convertCase @@ Util.caseConventionCamel @@ var "conv" @@ var "local"),
    "cppNs">: lambda "nsVal" $ Strings.join (string "::")
      (Lists.map (Formatting.convertCase @@ Util.caseConventionCamel @@ Util.caseConventionLowerSnake)
        (Strings.splitOn (string ".") (Packaging.unModuleName $ var "nsVal")))] $
    Logic.ifElse (var "isQualified")
      (Optionals.match (Maps.lookup (var "name") (var "boundVars" :: TypedTerm (M.Map Name String))) (Optionals.match (var "mns") (var "cppLocal") (lambda "nsVal" $ Strings.concat2 (var "cppNs" @@ var "nsVal") (Strings.concat2 (string "::") (var "cppLocal")))) (lambda "n" $ var "n"))
      (var "cppLocal")

-- | Encode a qualified name with namespace
encodeNameQualified :: TypedTermDefinition (CppUtils.CppEnvironment -> Name -> String)
encodeNameQualified = def "encodeNameQualified" $
  doc "Encode a qualified name with namespace" $
  lambdas ["env", "name"] $ lets [
    "boundVars">: Pairs.second $
      project CppUtils._CppEnvironment CppUtils._CppEnvironment_boundTypeVariables @@ var "env",
    "focusNs">: Pairs.first $
      Util.moduleNamesFocus
        (project CppUtils._CppEnvironment CppUtils._CppEnvironment_namespaces @@ var "env"),
    "qualName">: Names.qualifyName @@ var "name",
    "mns">: Util.qualifiedNameModuleName $ var "qualName",
    "local">: Util.qualifiedNameLocal $ var "qualName"] $
    Optionals.match (Maps.lookup (var "name") (var "boundVars" :: TypedTerm (M.Map Name String))) (Logic.ifElse (Equality.equal (var "mns") (just $ var "focusNs"))
        (sanitizeCppName @@ var "local")
        (Strings.join (string "::")
          (Lists.map (asTerm sanitizeCppName)
            (Strings.splitOn (string ".") (Core.unName $ var "name"))))) (lambda "n" $ var "n")

-- | Encode a namespace as a C++ namespace string
encodeNamespace :: TypedTermDefinition (ModuleName -> String)
encodeNamespace = def "encodeNamespace" $
  doc "Encode a namespace as a C++ namespace string" $
  lambda "nsVal" $
    Strings.join (string "::")
      (Lists.map (Formatting.convertCase @@ Util.caseConventionCamel @@ Util.caseConventionLowerSnake)
        (Strings.splitOn (string ".") (Packaging.unModuleName $ var "nsVal")))

-- | Encode a type variable name
encodeTypeVariable :: TypedTermDefinition (Name -> String)
encodeTypeVariable = def "encodeTypeVariable" $
  doc "Encode a type variable name" $
  lambda "name" $
    Formatting.capitalize @@ (Core.unName $ var "name")

-- | Get the forward header name for a namespace
fwdHeaderName :: TypedTermDefinition (ModuleName -> Name)
fwdHeaderName = def "fwdHeaderName" $
  doc "Get the forward header name for a namespace" $
  lambda "nsVal" $
    Names.unqualifyName @@
      (Util.qualifiedName (just $ var "nsVal") (string "Fwd"))

-- | Create a namespace declaration wrapping inner declarations
namespaceDecl :: TypedTermDefinition (ModuleName -> [Cpp.Declaration] -> Cpp.Declaration)
namespaceDecl = def "namespaceDecl" $
  doc "Create a namespace declaration wrapping inner declarations" $
  lambdas ["nsVal", "decls"] $
    inject Cpp._Declaration Cpp._Declaration_namespace $
      record Cpp._NamespaceDeclaration [
        Cpp._NamespaceDeclaration_name>>: encodeNamespace @@ var "nsVal",
        Cpp._NamespaceDeclaration_declarations>>: var "decls"]

-- | Get the partial visitor name for a type
partialVisitorName :: TypedTermDefinition (Name -> String)
partialVisitorName = def "partialVisitorName" $
  doc "Get the partial visitor name for a type" $
  lambda "name" $
    sanitizeCppName @@ (Strings.concat2 (Names.localNameOf @@ var "name") (string "PartialVisitor"))

-- | Sanitize a name to be valid in C++
sanitizeCppName :: TypedTermDefinition (String -> String)
sanitizeCppName = def "sanitizeCppName" $
  doc "Sanitize a name to be valid in C++" $
  Formatting.sanitizeWithUnderscores @@ CppLanguage.cppReservedWords

-- | Create a reference to a term variable
termVariableReference :: TypedTermDefinition (CppUtils.CppEnvironment -> Name -> Cpp.Expression)
termVariableReference = def "termVariableReference" $
  doc "Create a reference to a term variable" $
  variableReference @@ Util.caseConventionLowerSnake

-- | Create a reference to a type variable
typeVariableReference :: TypedTermDefinition (CppUtils.CppEnvironment -> Name -> Cpp.TypeExpression)
typeVariableReference = def "typeVariableReference" $
  doc "Create a reference to a type variable" $
  lambdas ["env", "name"] $
    inject Cpp._TypeExpression Cpp._TypeExpression_basic $
      inject Cpp._BasicType Cpp._BasicType_named $
        encodeName @@ true @@ Util.caseConventionPascal @@ var "env" @@ var "name"

-- | Create a variable reference expression
variableReference :: TypedTermDefinition (CaseConvention -> CppUtils.CppEnvironment -> Name -> Cpp.Expression)
variableReference = def "variableReference" $
  doc "Create a variable reference expression" $
  lambdas ["conv", "env", "name"] $
    CppUtils.createIdentifierExpr @@ (encodeName @@ true @@ var "conv" @@ var "env" @@ var "name")

-- | Get the variant name by combining type name and field name
variantName :: TypedTermDefinition (Name -> Name -> String)
variantName = def "variantName" $
  doc "Get the variant name by combining type name and field name" $
  lambdas ["tname", "fname"] $
    sanitizeCppName @@
      (Strings.concat2 (Names.localNameOf @@ var "tname") (Formatting.capitalize @@ (Core.unName $ var "fname")))

-- | Get the visitor name for a type
visitorName :: TypedTermDefinition (Name -> String)
visitorName = def "visitorName" $
  doc "Get the visitor name for a type" $
  lambda "name" $
    sanitizeCppName @@ (Strings.concat2 (Names.localNameOf @@ var "name") (string "Visitor"))
