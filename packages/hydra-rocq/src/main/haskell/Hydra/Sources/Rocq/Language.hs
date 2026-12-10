{-# LANGUAGE FlexibleContexts #-}

-- | Language constraints for Rocq code generation.

module Hydra.Sources.Rocq.Language where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
import           Hydra.Core.File (_FileExtension)
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Overlay.Haskell.Libraries
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                   as Phantoms
import qualified Hydra.Core.Dsl.Lib.Lists                  as Lists
import qualified Hydra.Core.Dsl.Lib.Sets                   as Sets
import qualified Hydra.Core.Dsl.Coders                          as Coders
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core                       as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants                   as Variants
import qualified Hydra.Core.Dsl.Util                              as Util
import qualified Hydra.Sources.Kernel.Terms.Constants       as Constants
import qualified Hydra.Sources.Kernel.Terms.Formatting     as Formatting
import qualified Hydra.Sources.Kernel.Types.All            as KernelTypes
import qualified Hydra.Sources.Rocq.Syntax              as RocqSyntax
import           Prelude hiding ((++))
import qualified Data.List                                 as DL
import qualified Data.Map                                  as M
import qualified Data.Set                                  as S
import qualified Data.Maybe                                as Y

import Hydra.Core.Ast


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.rocq.language"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> ([Constants.ns, Formatting.ns] DL.++ (RocqSyntax.ns:KernelTypes.kernelTypesModuleNames)),
            moduleMetadata = descriptionMetadata (Just "Language constraints for Rocq code generation")}
  where
    definitions = [
      toDefinition rocqLanguage,
      toDefinition rocqReservedWords,
      toDefinition rocqStrippedReservedWords]

-- | Language constraints for Rocq.
-- Rocq's type system (CIC) is a strict superset of System F, so it supports all Hydra features.
rocqLanguage :: TypedTermDefinition Language
rocqLanguage = define "rocqLanguage" $
  doc "Language constraints for Rocq; Rocq's type system (CIC) is a strict superset of System F, so it supports all Hydra features" $
  lets [
    "literalVariants">: Sets.fromList $ list [
      Variants.literalVariantBoolean,
      Variants.literalVariantFloat,
      Variants.literalVariantInteger,
      Variants.literalVariantString],
    "floatTypes">: Sets.fromList $ list [
      Core.floatTypeFloat64],
    "integerTypes">: Sets.fromList $ list [
      Core.integerTypeBigint],
    "termVariants">: Sets.fromList $ list [
      Variants.termVariantApplication,
      Variants.termVariantEither,

      Variants.termVariantCases,

      Variants.termVariantLambda,

      Variants.termVariantProject,

      Variants.termVariantUnwrap,

      Variants.termVariantTypeApplication,

      Variants.termVariantTypeLambda,
      Variants.termVariantLet,
      Variants.termVariantList,
      Variants.termVariantLiteral,
      Variants.termVariantMap,
      Variants.termVariantOptional,
      Variants.termVariantPair,
      Variants.termVariantRecord,
      Variants.termVariantSet,
      Variants.termVariantInject,
      Variants.termVariantUnit,
      Variants.termVariantVariable,
      Variants.termVariantWrap],
    "typeVariants">: Sets.fromList $ list [
      Variants.typeVariantAnnotated,
      Variants.typeVariantApplication,
      Variants.typeVariantEither,
      Variants.typeVariantForall,
      Variants.typeVariantFunction,
      Variants.typeVariantList,
      Variants.typeVariantLiteral,
      Variants.typeVariantMap,
      Variants.typeVariantOptional,
      Variants.typeVariantPair,
      Variants.typeVariantRecord,
      Variants.typeVariantSet,
      Variants.typeVariantUnion,
      Variants.typeVariantUnit,
      Variants.typeVariantVariable,
      Variants.typeVariantVoid,
      Variants.typeVariantWrap],
    "typePredicate">: constant true] $
    Coders.language
      (Coders.languageName2 $ string "hydra.rocq")
      (Coders.languageConstraints2
        (var "literalVariants")
        (var "floatTypes")
        (var "integerTypes")
        (var "termVariants")
        (var "typeVariants")
        (var "typePredicate"))
      (Sets.fromList $ list [
        Coders.languageFeaturePartialApplication,
        Coders.languageFeatureNestedCaseStatements,
        Coders.languageFeatureNestedPolymorphicLetBindings])
      (Coders.caseConventions
        Util.caseConventionUpperSnake Util.caseConventionPascal Util.caseConventionPascal
        Util.caseConventionCamel Util.caseConventionPascal Util.caseConventionPascal
        Util.caseConventionCamel Util.caseConventionCamel Util.caseConventionPascal
        Util.caseConventionCamel)
      (wrap _FileExtension (string "v"))

-- | Reserved words that must be renamed when used as Rocq variable or binding names.
-- This set is kept narrower than the full Rocq lexicon: it includes only the tokens
-- that actually clash with Rocq variable-name usage (Gallina and vernacular keywords)
-- plus a few stdlib names that appear as Hydra-generated lambda parameter names.
rocqReservedWords :: TypedTermDefinition (S.Set String)
rocqReservedWords = define "rocqReservedWords" $
  doc "Reserved words that must be renamed when used as Rocq variable or binding names" $
  Sets.fromList $ list $ fmap string reservedWords
  where
    reservedWords = [
      -- Gallina and vernacular keywords
      "as", "at", "cofix", "do", "else", "end", "exists", "exists2",
      "fix", "for", "forall", "fun", "if", "IF", "in", "let", "match",
      "mod", "open", "Prop", "return", "Set", "then", "Type", "using",
      "where", "with",
      "Axiom", "Class", "Coercion", "Context", "Definition", "Fixpoint",
      "Hypothesis", "Inductive", "Instance", "Lemma", "Module", "Notation",
      "Proof", "Qed", "Record", "Require", "Import", "Section", "End",
      "Theorem", "Example", "Variable", "Variables",
      -- Rocq keywords (Print Keywords; reference manual, Lexical conventions)
      -- and vernacular command words not listed above
      "by", "is", "of", "CoFixpoint", "SProp",
      "Parameter", "Parameters", "Conjecture", "Hypotheses", "Variant",
      -- Rocq stdlib names that appear as Hydra-generated lambda parameter names
      "cons", "pair", "nil",
      -- Rocq stdlib type constructors that can be shadowed by local let bindings,
      -- causing cryptic "Non-functional construction" errors when subsequent
      -- code tries to use the type.
      "list", "option", "prod", "sum", "unit", "bool", "nat", "string",
      -- Names that collide with Hydra kernel function names after namespace
      -- stripping (e.g., hydra.core.print.model.term, hydra.core.print.model.type).
      "term", "literal", "graph", "element"]

-- | Reserved words that must be renamed when they appear as a stripped-local
-- form of a cross-module Hydra reference. This set is used only by
-- `resolveQualifiedName` when it converts a `hydra.<ns>.<x>` reference to its
-- short form. It is strictly narrower than `rocqReservedWords` — in particular
-- it does *not* include `term`, `literal`, `element`, whose cross-module
-- disambiguation is handled by the ambiguous-names mechanism, not by
-- underscore-escaping. It is narrower at the lambda-parameter side too, but
-- that set is tracked separately via `rocqReservedWords`.
rocqStrippedReservedWords :: TypedTermDefinition (S.Set String)
rocqStrippedReservedWords = define "rocqStrippedReservedWords" $
  doc "Reserved words that must be renamed when they appear as a stripped-local form of a cross-module Hydra reference" $
  Sets.fromList $ list $ fmap string reservedWords
  where
    reservedWords = [
      -- Gallina and vernacular keywords
      "as", "at", "cofix", "do", "else", "end", "exists", "exists2",
      "fix", "for", "forall", "fun", "if", "IF", "in", "let", "match",
      "mod", "Prop", "return", "Set", "then", "Type", "using",
      "where", "with",
      "Axiom", "Class", "Coercion", "Context", "Definition", "Fixpoint",
      "Hypothesis", "Inductive", "Instance", "Lemma", "Module", "Notation",
      "Proof", "Qed", "Record", "Require", "Import", "Section", "End",
      "Theorem", "Example", "Variable", "Variables",
      -- Rocq keywords (Print Keywords; reference manual, Lexical conventions)
      -- and vernacular command words not listed above
      "by", "is", "of", "CoFixpoint", "SProp",
      "Parameter", "Parameters", "Conjecture", "Hypotheses", "Variant",
      -- Rocq stdlib type names
      "bool", "nat", "list", "option", "prod", "sum", "unit",
      "string", "String", "Empty_set",
      -- Rocq stdlib value constructors
      "true", "false", "None", "Some", "nil", "cons", "pair",
      "inl", "inr", "tt",
      -- Hydra module name whose stripped form collides with generated
      -- definition names.
      "graph"]
