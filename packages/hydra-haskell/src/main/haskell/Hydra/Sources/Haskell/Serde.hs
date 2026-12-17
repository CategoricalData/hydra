{-# LANGUAGE ScopedTypeVariables #-}

module Hydra.Sources.Haskell.Serde where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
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
import qualified Hydra.Sources.Kernel.Terms.Rewriting      as Rewriting
import qualified Hydra.Sources.Kernel.Terms.Serialization  as Serialization
import qualified Hydra.Sources.Kernel.Terms.Print.Paths as PrintPaths
import qualified Hydra.Sources.Kernel.Terms.Print.Core      as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Print.Docs      as PrintDocs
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
import Hydra.Core.Ast
import qualified Hydra.Haskell.Syntax as H
import qualified Hydra.Sources.Haskell.Syntax as HaskellSyntax
import qualified Hydra.Sources.Haskell.Operators as HaskellOperators


ns :: ModuleName
ns = ModuleName "hydra.haskell.serde"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.ast", ModuleName "hydra.core.constants", ModuleName "hydra.core.formatting", ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists", ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.logic", ModuleName "hydra.core.lib.optionals", ModuleName "hydra.core.lib.ordering", ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.names", ModuleName "hydra.core.packaging", ModuleName "hydra.core.print.docs", ModuleName "hydra.core.serialization", ModuleName "hydra.haskell.operators", ModuleName "hydra.haskell.syntax"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just ("Haskell operator precendence and associativity are drawn from:\n"
      <> "https://self-learning-java-tutorial.blogspot.com/2016/04/haskell-operator-precedence.html\n"
      <> "Other operators were investigated using GHCi, e.g. \":info (->)\"\n"
      <> "Operator names are drawn (loosely) from:\n"
      <> "https://stackoverflow.com/questions/7746894/are-there-pronounceable-names-for-common-haskell-operators"))}
  where
    definitions = [
      toDefinition alternativeToExpr,
      toDefinition applicationExpressionToExpr,
      toDefinition applicationPatternToExpr,
      toDefinition caseExpressionToExpr,
      toDefinition caseRhsToExpr,
      toDefinition classConstraintToExpr,
      toDefinition constraintToExpr,
      toDefinition constructorToExpr,
      toDefinition dataKeywordToExpr,
      toDefinition declarationHeadToExpr,
      toDefinition declarationToExpr,
      toDefinition expressionToExpr,
      toDefinition fieldToExpr,
      toDefinition haddockEntityRef,
      toDefinition ifExpressionToExpr,
      toDefinition importToExpr,
      toDefinition lambdaExpressionToExpr,
      toDefinition literalToExpr,
      toDefinition localBindingToExpr,
      toDefinition moduleHeadToExpr,
      toDefinition moduleToExpr,
      toDefinition nameToExpr,
      toDefinition namedImportExportToExpr,
      toDefinition patternToExpr,
      toDefinition recordExpressionToExpr,
      toDefinition rightHandSideToExpr,
      toDefinition statementToExpr,
      toDefinition toHaskellComments,
      toDefinition toSimpleComments,
      toDefinition typeSignatureToExpr,
      toDefinition typeToExpr,
      toDefinition valueBindingToExpr,
      toDefinition variableToExpr,
      toDefinition writeQualifiedName]

alternativeToExpr :: TypedTermDefinition (H.Alternative -> Expr)
alternativeToExpr = haskellSerdeDefinition "alternativeToExpr" $
  doc "Convert a pattern-matching alternative to an AST expression" $
  lambda "alt" $
    -- Use structuralSpaceSep to avoid triggering parenthesize on the RHS
    Serialization.structuralSpaceSep @@ list [
      patternToExpr @@ (project H._Alternative H._Alternative_pattern @@ var "alt"),
      Serialization.cst @@ string "->",
      caseRhsToExpr @@ (project H._Alternative H._Alternative_rhs @@ var "alt")]

applicationExpressionToExpr :: TypedTermDefinition (H.ApplicationExpression -> Expr)
applicationExpressionToExpr = haskellSerdeDefinition "applicationExpressionToExpr" $
  doc "Convert a function application expression to an AST expression" $
  lambda "app" $
    Serialization.ifx @@ HaskellOperators.appOp @@
      (expressionToExpr @@ (project H._ApplicationExpression H._ApplicationExpression_function @@ var "app")) @@
      (expressionToExpr @@ (project H._ApplicationExpression H._ApplicationExpression_argument @@ var "app"))

applicationPatternToExpr :: TypedTermDefinition (H.ApplicationPattern -> Expr)
applicationPatternToExpr = haskellSerdeDefinition "applicationPatternToExpr" $
  doc "Convert an application pattern to an AST expression" $
  lambda "appPat" $ lets [
            "name">: project H._ApplicationPattern H._ApplicationPattern_name @@ var "appPat",
    "pats">: project H._ApplicationPattern H._ApplicationPattern_args @@ var "appPat"] $
    Serialization.spaceSep @@ (Lists.cons (nameToExpr @@ var "name") (Lists.map (asTerm patternToExpr) (var "pats")))

caseExpressionToExpr :: TypedTermDefinition (H.CaseExpression -> Expr)
caseExpressionToExpr = haskellSerdeDefinition "caseExpressionToExpr" $
  doc "Convert a case expression to an AST expression" $
  lambda "caseExpr" $ lets [
    "cs">: project H._CaseExpression H._CaseExpression_case @@ var "caseExpr",
    "alts">: project H._CaseExpression H._CaseExpression_alternatives @@ var "caseExpr",
    "ofOp">: Ast.op
      (Ast.symbol $ string "of")
      (Ast.padding Ast.wsSpace (Ast.wsBreakAndIndent $ string "  "))
      (Ast.precedence $ int32 0)
      Ast.associativityNone,
    "lhs">: Serialization.spaceSep @@ list [Serialization.cst @@ (string "case"), expressionToExpr @@ var "cs"],
    "rhs">: Serialization.newlineSep @@ (Lists.map (asTerm alternativeToExpr) (var "alts"))] $
    Serialization.ifx @@ var "ofOp" @@ var "lhs" @@ var "rhs"

caseRhsToExpr :: TypedTermDefinition (H.CaseRhs -> Expr)
caseRhsToExpr = haskellSerdeDefinition "caseRhsToExpr" $
  doc "Convert a case right-hand side to an AST expression" $
  lambda "rhs" $ expressionToExpr @@ (unwrap H._CaseRhs @@ var "rhs")

classConstraintToExpr :: TypedTermDefinition (H.ClassConstraint -> Expr)
classConstraintToExpr = haskellSerdeDefinition "classConstraintToExpr" $
  doc "Convert a class constraint to an AST expression" $
  lambda "clsAsrt" $ lets [
    "name">: project H._ClassConstraint H._ClassConstraint_name @@ var "clsAsrt",
    "types">: project H._ClassConstraint H._ClassConstraint_types @@ var "clsAsrt"] $
    Serialization.spaceSep @@ (Lists.cons (nameToExpr @@ var "name") (list [
      Serialization.commaSep @@ Serialization.halfBlockStyle @@ (Lists.map (asTerm typeToExpr) (var "types"))]))

constraintToExpr :: TypedTermDefinition (H.Constraint -> Expr)
constraintToExpr = haskellSerdeDefinition "constraintToExpr" $
  doc "Convert a type class constraint to an AST expression" $
  lambda "sert" $
    match H._Constraint (var "sert") Nothing [
      H._Constraint_class>>: lambda "cls" $ classConstraintToExpr @@ var "cls",
      H._Constraint_tuple>>: lambda "serts" $
        Serialization.parenList @@ false @@ (Lists.map (asTerm constraintToExpr) (var "serts"))]

constructorToExpr :: TypedTermDefinition (H.Constructor -> Expr)
constructorToExpr = haskellSerdeDefinition "constructorToExpr" $
  doc "Convert a data constructor to an AST expression" $
  lambda "cons" $ lets [
    "mc">: match H._Constructor (var "cons") Nothing [
      H._Constructor_ordinary>>: lambda "ord" $ project H._PositionalConstructor H._PositionalConstructor_comments @@ var "ord",
      H._Constructor_record>>: lambda "rec" $ project H._RecordConstructor H._RecordConstructor_comments @@ var "rec"],
    "body">: match H._Constructor (var "cons") Nothing [
      H._Constructor_ordinary>>: lambda "ord" $ lets [
        "name">: project H._PositionalConstructor H._PositionalConstructor_name @@ var "ord",
        "types">: project H._PositionalConstructor H._PositionalConstructor_fields @@ var "ord"] $
        Serialization.spaceSep @@ (Lists.cons (nameToExpr @@ var "name") (list [Serialization.spaceSep @@ (Lists.map (asTerm typeToExpr) (var "types"))])),
      H._Constructor_record>>: lambda "rec" $ lets [
        "name">: project H._RecordConstructor H._RecordConstructor_name @@ var "rec",
        "fields">: project H._RecordConstructor H._RecordConstructor_fields @@ var "rec"] $
        Serialization.spaceSep @@ (Lists.cons (nameToExpr @@ var "name") (list [
          Serialization.curlyBracesList @@ nothing @@ Serialization.halfBlockStyle @@ (Lists.map (asTerm fieldToExpr) (var "fields"))]))]] $
    Optionals.match (var "mc") (var "body") (lambda "c" $ Serialization.newlineSep @@ (Lists.cons (Serialization.cst @@ (toHaskellComments @@ var "c")) (list [var "body"])))

dataKeywordToExpr :: TypedTermDefinition (H.DataKeyword -> Expr)
dataKeywordToExpr = haskellSerdeDefinition "dataKeywordToExpr" $
  doc "Convert a data/newtype keyword to an AST expression" $
  lambda "kw" $
    match H._DataKeyword (var "kw") Nothing [
      H._DataKeyword_data>>: constant $ Serialization.cst @@ string "data",
      H._DataKeyword_newtype>>: constant $ Serialization.cst @@ string "newtype"]

declarationHeadToExpr :: TypedTermDefinition (H.DeclarationHead -> Expr)
declarationHeadToExpr = haskellSerdeDefinition "declarationHeadToExpr" $
  doc "Convert a declaration head to an AST expression" $
  lambda "hd" $
    match H._DeclarationHead (var "hd") Nothing [
      H._DeclarationHead_application>>: lambda "appHead" $ lets [
        "fun">: project H._ApplicationDeclarationHead H._ApplicationDeclarationHead_function @@ var "appHead",
        "op">: project H._ApplicationDeclarationHead H._ApplicationDeclarationHead_operand @@ var "appHead"] $
        Serialization.spaceSep @@ (Lists.cons (declarationHeadToExpr @@ var "fun") (list [variableToExpr @@ var "op"])),
      H._DeclarationHead_simple>>: lambda "name" $ nameToExpr @@ var "name"]

declarationToExpr :: TypedTermDefinition (H.Declaration -> Expr)
declarationToExpr = haskellSerdeDefinition "declarationToExpr" $
  doc "Convert a declaration to an AST expression" $
  lambda "decl" $ lets [
    "mc">: match H._Declaration (var "decl") Nothing [
      H._Declaration_data>>: lambda "d" $ project H._DataDeclaration H._DataDeclaration_comments @@ var "d",
      H._Declaration_type>>: lambda "t" $ project H._TypeSynonymDeclaration H._TypeSynonymDeclaration_comments @@ var "t",
      H._Declaration_valueBinding>>: lambda "vb" $ match H._ValueBinding (var "vb") Nothing [
        H._ValueBinding_simple>>: lambda "s" $ project H._SimpleValueBinding H._SimpleValueBinding_comments @@ var "s"],
      H._Declaration_typedBinding>>: lambda "tb" $ project H._TypedBinding H._TypedBinding_comments @@ var "tb"],
    "body">: match H._Declaration (var "decl") Nothing [
      H._Declaration_data>>: lambda "dataDecl" $ lets [
        "kw">: project H._DataDeclaration H._DataDeclaration_keyword @@ var "dataDecl",
        "hd">: project H._DataDeclaration H._DataDeclaration_head @@ var "dataDecl",
        "cons">: project H._DataDeclaration H._DataDeclaration_constructors @@ var "dataDecl",
        "deriv">: project H._DataDeclaration H._DataDeclaration_deriving @@ var "dataDecl",
        "derivCat">: Lists.concat $ Lists.map (unwrap H._DerivingClause) (var "deriv"),
        "constructors">: Serialization.orSep @@ Serialization.halfBlockStyle @@ (Lists.map (asTerm constructorToExpr) (var "cons")),
        "derivingClause">: Logic.ifElse (Lists.isEmpty $ var "derivCat")
          (list ([] :: [TypedTerm Expr]))
          (list [Serialization.spaceSep @@ (Lists.cons (Serialization.cst @@ (string "deriving")) (list [
            Serialization.parenList @@ false @@ (Lists.map (asTerm nameToExpr) (var "derivCat"))]))]),
        "mainParts">: list [
          Serialization.spaceSep @@ (Lists.cons (dataKeywordToExpr @@ var "kw") (Lists.cons (declarationHeadToExpr @@ var "hd") (list [Serialization.cst @@ (string "=")]))),
          var "constructors"]] $
        Serialization.indentBlock @@ Lists.concat2 (var "mainParts") (var "derivingClause"),
      H._Declaration_type>>: lambda "typeDecl" $ lets [
        "hd">: project H._TypeSynonymDeclaration H._TypeSynonymDeclaration_name @@ var "typeDecl",
        "typ">: project H._TypeSynonymDeclaration H._TypeSynonymDeclaration_type @@ var "typeDecl"] $
        Serialization.spaceSep @@ (Lists.cons (Serialization.cst @@ (string "type")) (Lists.cons (declarationHeadToExpr @@ var "hd") (Lists.cons (Serialization.cst @@ (string "=")) (list [
          typeToExpr @@ var "typ"])))),
      H._Declaration_valueBinding>>: lambda "vb" $ valueBindingToExpr @@ var "vb",
      H._Declaration_typedBinding>>: lambda "typedBinding" $ lets [
        "typeSig">: project H._TypedBinding H._TypedBinding_typeSignature @@ var "typedBinding",
        "vb">: project H._TypedBinding H._TypedBinding_valueBinding @@ var "typedBinding",
        "name">: project H._TypeSignature H._TypeSignature_name @@ var "typeSig",
        "htype">: project H._TypeSignature H._TypeSignature_type @@ var "typeSig"] $
        Serialization.newlineSep @@ (Lists.cons (Serialization.structuralSpaceSep @@ list [nameToExpr @@ var "name", Serialization.cst @@ string "::", typeToExpr @@ var "htype"]) (list [
          valueBindingToExpr @@ var "vb"]))]] $
    Optionals.match (var "mc") (var "body") (lambda "c" $ Serialization.newlineSep @@ (Lists.cons (Serialization.cst @@ (toHaskellComments @@ var "c")) (list [var "body"])))

expressionToExpr :: TypedTermDefinition (H.Expression -> Expr)
expressionToExpr = haskellSerdeDefinition "expressionToExpr" $
  doc "Convert a Haskell expression to an AST expression" $
  lambda "expr" $
    match H._Expression (var "expr") Nothing [
      H._Expression_application>>: lambda "app" $ applicationExpressionToExpr @@ var "app",
      H._Expression_case>>: lambda "match" $ caseExpressionToExpr @@ var "match",
      H._Expression_constructRecord>>: lambda "r" $ recordExpressionToExpr @@ var "r",
      H._Expression_do>>: lambda "statements" $
        Serialization.indentBlock @@ Lists.cons (Serialization.cst @@ (string "do")) (Lists.map (asTerm statementToExpr) (var "statements")),
      H._Expression_if>>: lambda "ifte" $ ifExpressionToExpr @@ var "ifte",
      H._Expression_literal>>: lambda "lit" $ literalToExpr @@ var "lit",
      H._Expression_lambda>>: lambda "lam" $ Serialization.parenthesize @@ (lambdaExpressionToExpr @@ var "lam"),
      H._Expression_let>>: lambda "letExpr" $ lets [
        "bindings">: project H._LetExpression H._LetExpression_bindings @@ var "letExpr",
        "inner">: project H._LetExpression H._LetExpression_inner @@ var "letExpr",
        "encodeBinding">: lambda "binding" $
          Serialization.indentSubsequentLines @@ (string "    ") @@ (localBindingToExpr @@ var "binding")] $
        Serialization.indentBlock @@ (Lists.cons (Serialization.cst @@ (string "")) (Lists.cons
          (Serialization.spaceSep @@ (Lists.cons (Serialization.cst @@ (string "let")) (list [Serialization.customIndentBlock @@ (string "    ") @@ (Lists.map (var "encodeBinding") (var "bindings"))])))
          (list [Serialization.spaceSep @@ (Lists.cons (Serialization.cst @@ (string "in")) (list [expressionToExpr @@ var "inner"]))]))),
      H._Expression_list>>: lambda "exprs" $
        Serialization.bracketList @@ Serialization.halfBlockStyle @@ (Lists.map (asTerm expressionToExpr) (var "exprs")),
      H._Expression_tuple>>: lambda "exprs" $
        Serialization.parenListAdaptive @@ (Lists.map (asTerm expressionToExpr) (var "exprs")),
      H._Expression_variable>>: lambda "name" $ nameToExpr @@ var "name"]

fieldToExpr :: TypedTermDefinition (H.Field -> Expr)
fieldToExpr = haskellSerdeDefinition "fieldToExpr" $
  doc "Convert a field declaration to an AST expression" $
  lambda "field" $ lets [
    "name">: project H._Field H._Field_name @@ var "field",
    "typ">: project H._Field H._Field_type @@ var "field",
    "mc">: project H._Field H._Field_comments @@ var "field",
    "body">: Serialization.spaceSep @@ (Lists.cons (nameToExpr @@ var "name") (Lists.cons (Serialization.cst @@ (string "::")) (list [typeToExpr @@ var "typ"])))] $
    Optionals.match (var "mc") (var "body") (lambda "c" $ Serialization.newlineSep @@ (Lists.cons (Serialization.cst @@ (toHaskellComments @@ var "c")) (list [var "body"])))

haskellSerdeDefinition :: String -> TypedTerm a -> TypedTermDefinition a
haskellSerdeDefinition = definitionInModule module_

ifExpressionToExpr :: TypedTermDefinition (H.IfExpression -> Expr)
ifExpressionToExpr = haskellSerdeDefinition "ifExpressionToExpr" $
  doc "Convert an if-then-else expression to an AST expression" $
  lambda "ifExpr" $ lets [
    "eif">: project H._IfExpression H._IfExpression_condition @@ var "ifExpr",
    "ethen">: project H._IfExpression H._IfExpression_then @@ var "ifExpr",
    "eelse">: project H._IfExpression H._IfExpression_else @@ var "ifExpr",
    "ifOp">: Ast.op
      (Ast.symbol $ string "")
      (Ast.padding Ast.wsNone (Ast.wsBreakAndIndent $ string "  "))
      (Ast.precedence $ int32 0)
      Ast.associativityNone,
    "body">: Serialization.newlineSep @@ (Lists.cons
      (Serialization.spaceSep @@ (Lists.cons (Serialization.cst @@ (string "then")) (list [expressionToExpr @@ var "ethen"])))
      (list [Serialization.spaceSep @@ (Lists.cons (Serialization.cst @@ (string "else")) (list [expressionToExpr @@ var "eelse"]))]))] $
    Serialization.ifx @@ var "ifOp" @@
      (Serialization.spaceSep @@ (Lists.cons (Serialization.cst @@ (string "if")) (list [expressionToExpr @@ var "eif"]))) @@
      var "body"

importToExpr :: TypedTermDefinition (H.Import -> Expr)
importToExpr = haskellSerdeDefinition "importToExpr" $
  doc "Convert an import statement to an AST expression" $
  lambda "import" $ lets [
    "qual">: project H._Import H._Import_qualified @@ var "import",
    "modName">: project H._Import H._Import_module @@ var "import",
    "mod">: project H._Import H._Import_as @@ var "import",
    "mspec">: project H._Import H._Import_spec @@ var "import",
    "name">: unwrap H._ModuleName @@ var "modName",
    "hidingSec">: lambda "spec" $
      match H._ImportSpec (var "spec") Nothing [
        H._ImportSpec_hiding>>: lambda "names" $
          Serialization.spaceSep @@ (Lists.cons
            (Serialization.cst @@ (string "hiding "))
            (list [Serialization.parens @@
              (Serialization.commaSep @@ Serialization.inlineStyle @@ (Lists.map (asTerm namedImportExportToExpr) (var "names")))]))],
    "parts">: Optionals.givens $ list [
      just $ Serialization.cst @@ (string "import"),
      Logic.ifElse (var "qual") (just $ Serialization.cst @@ (string "qualified")) nothing,
      just $ Serialization.cst @@ var "name",
      Optionals.map (lambda "m" $ Serialization.cst @@ (Strings.concat2 (string "as ") (unwrap H._ModuleName @@ var "m"))) (var "mod"),
      Optionals.map (var "hidingSec") (var "mspec")]] $
    Serialization.spaceSep @@ var "parts"

lambdaExpressionToExpr :: TypedTermDefinition (H.LambdaExpression -> Expr)
lambdaExpressionToExpr = haskellSerdeDefinition "lambdaExpressionToExpr" $
  doc "Convert a lambda expression to an AST expression" $
  lambda "lambdaExpr" $ lets [
    "bindings">: project H._LambdaExpression H._LambdaExpression_bindings @@ var "lambdaExpr",
            "inner">: project H._LambdaExpression H._LambdaExpression_inner @@ var "lambdaExpr",
    "head">: Serialization.spaceSep @@ (Lists.map (asTerm patternToExpr) (var "bindings")),
    "body">: expressionToExpr @@ var "inner"] $
    Serialization.ifx @@ HaskellOperators.lambdaOp @@
      (Serialization.prefix @@ (string "\\") @@ var "head") @@
      var "body"

--literalToExpr :: TypedTermDefinition (H.Literal -> Expr)
--literalToExpr = haskellSerdeDefinition "literalToExpr" $
--  "lit" ~>
--  "parensIfNeg" <~ ("b" ~> "e" ~> Logic.ifElse (var "b")
--    (Strings.concat $ list ["(", var "e", ")"])
--    (var "e")) $
--  Serialization.cst @@
--    cases H._Literal (var "lit") Nothing [
--      H._Literal_char>>: lambda "c" $ Literals.printString $ Literals.printUint16 $ var "c", -- Simplified char handling
--      H._Literal_double>>: "d" ~> var "parensIfNeg"
--        @@ (Ordering.lt (var "d") (float64 0.0))
--        @@ (Literals.printFloat64 $ var "d"),
--      H._Literal_float>>: "f" ~> var "parensIfNeg"
--        @@ (Ordering.lt (var "f") (float32 0.0))
--        @@ (Literals.printFloat32 $ var "f"),
--      H._Literal_int>>: "i" ~> var "parensIfNeg"
--        @@ (Ordering.lt (var "i") (int32 0))
--        @@ (Literals.printInt32 $ var "i"),
--
--      H._Literal_integer>>: lambda "i" $ Literals.printBigint $ var "i",
--      H._Literal_string>>: lambda "s" $ Literals.printString $ var "s"]

-- KNOWN LIMITATION: when generating Haskell source from Double/Float values,
-- NaN and Infinity come through as "NaN"/"Infinity"/"-Infinity" (from Haskell's Show),
-- which are not valid Haskell literals. The gen-main/haskell/Hydra/Ext/Haskell/Serde.hs
-- includes a bootstrap patch that emits (0/0), (1/0), and (-1/0) in those cases.
-- If this DSL source is regenerated, the patch in the generated Serde.hs MUST be
-- restored via bin/patch-haskell-serde.sh — otherwise test-suite generation will
-- emit uncompilable Haskell for primitives that produce NaN/Inf outputs.
-- See feature_312_float_tests.
literalToExpr :: TypedTermDefinition (H.Literal -> Expr)
literalToExpr = haskellSerdeDefinition "literalToExpr" $
  doc "Convert a literal value to an AST expression" $
  "lit" ~>
  "parensIfNeg" <~ ("b" ~> "e" ~> Logic.ifElse (var "b")
    (Strings.concat $ list [string "(", var "e", string ")"])
    (var "e")) $
  "showFloat" <~ ("showFn" ~> "v" ~>
    "raw" <~ (var "showFn" @@ var "v") $
    Logic.ifElse (Equality.equal (var "raw") (string "NaN"))
      (string "(0/0)") $
    Logic.ifElse (Equality.equal (var "raw") (string "Infinity"))
      (string "(1/0)") $
    Logic.ifElse (Equality.equal (var "raw") (string "-Infinity"))
      (string "(-(1/0))") $
    var "parensIfNeg"
      @@ Equality.equal (Optionals.withDefault (int32 0) (Strings.charAt (int32 0) (var "raw"))) (int32 45)
      @@ var "raw") $
  Serialization.cst @@
    match H._Literal (var "lit") Nothing [
      H._Literal_char>>: "c" ~> Literals.printString $ Literals.printUint16 $ var "c",
      H._Literal_double>>: "d" ~> var "showFloat"
        @@ (lambda "v" $ Literals.printFloat64 $ var "v")
        @@ var "d",
      H._Literal_float>>: "f" ~> var "showFloat"
        @@ (lambda "v" $ Literals.printFloat32 $ var "v")
        @@ var "f",
      H._Literal_int>>: "i" ~> var "parensIfNeg"
        @@ (Ordering.lt (var "i") (int32 0))
        @@ (Literals.printInt32 $ var "i"),
      H._Literal_integer>>: "i" ~> var "parensIfNeg"
        @@ (Ordering.lt (var "i") (bigint 0))
        @@ (Literals.printBigint $ var "i"),
      H._Literal_string>>: lambda "s" $ Literals.printString $ var "s"]

localBindingToExpr :: TypedTermDefinition (H.LocalBinding -> Expr)
localBindingToExpr = haskellSerdeDefinition "localBindingToExpr" $
  doc "Convert a local binding to an AST expression" $
  lambda "binding" $
    match H._LocalBinding (var "binding") Nothing [
      H._LocalBinding_signature>>: lambda "ts" $ typeSignatureToExpr @@ var "ts",
      H._LocalBinding_value>>: lambda "vb" $ valueBindingToExpr @@ var "vb"]

moduleHeadToExpr :: TypedTermDefinition (H.ModuleHead -> Expr)
moduleHeadToExpr = haskellSerdeDefinition "moduleHeadToExpr" $
  doc "Convert a module head to an AST expression" $
  lambda "moduleHead" $ lets [
    "mc">: project H._ModuleHead H._ModuleHead_comments @@ var "moduleHead",
    "modName">: project H._ModuleHead H._ModuleHead_name @@ var "moduleHead",
    "mname">: unwrap H._ModuleName @@ var "modName",
    "head">: Serialization.spaceSep @@ (Lists.cons
      (Serialization.cst @@ (string "module")) (Lists.cons
      (Serialization.cst @@ var "mname")
      (list [Serialization.cst @@ (string "where")])))] $
    Optionals.match (var "mc") (var "head") (lambda "c" $ Serialization.newlineSep @@ (Lists.cons
        (Serialization.cst @@ (toHaskellComments @@ var "c")) (Lists.cons
        (Serialization.cst @@ (string ""))
        (list [var "head"]))))

moduleToExpr :: TypedTermDefinition (H.Module -> Expr)
moduleToExpr = haskellSerdeDefinition "moduleToExpr" $
  doc "Convert a Haskell module to an AST expression" $
  lambda "module" $ lets [
    "mh">: project H._Module H._Module_head @@ var "module",
    "imports">: project H._Module H._Module_imports @@ var "module",
    "decls">: project H._Module H._Module_declarations @@ var "module",
    "warning">: list [Serialization.cst @@ (toSimpleComments @@ Constants.warningAutoGeneratedFile)],
    "headerLine">: Optionals.match (var "mh") (list ([] :: [TypedTerm Expr])) (lambda "h" $ list [moduleHeadToExpr @@ var "h"]),
    "declLines">: Lists.map (asTerm declarationToExpr) (var "decls"),
    "importLines">: Logic.ifElse (Lists.isEmpty $ var "imports")
      (list ([] :: [TypedTerm Expr]))
      (list [Serialization.newlineSep @@ (Lists.map (asTerm importToExpr) (var "imports"))])] $
    Serialization.doubleNewlineSep @@ (Lists.concat $ list [var "warning", var "headerLine", var "importLines", var "declLines"])

nameToExpr :: TypedTermDefinition (H.Name -> Expr)
nameToExpr = haskellSerdeDefinition "nameToExpr" $
  doc "Convert a Haskell name to an AST expression" $
  lambda "name" $
    Serialization.cst @@
      match H._Name (var "name") Nothing [
        H._Name_implicit>>: lambda "qn" $ Strings.concat2 (string "?") (writeQualifiedName @@ var "qn"),
        H._Name_normal>>: lambda "qn" $ writeQualifiedName @@ var "qn"]

namedImportExportToExpr :: TypedTermDefinition (H.NamedImportExport -> Expr)
namedImportExportToExpr = haskellSerdeDefinition "namedImportExportToExpr" $
  doc "Convert an import/export specification to an AST expression" $
  lambda "spec" $ nameToExpr @@ (project H._NamedImportExport H._NamedImportExport_name @@ var "spec")

patternToExpr :: TypedTermDefinition (H.Pattern -> Expr)
patternToExpr = haskellSerdeDefinition "patternToExpr" $
  doc "Convert a pattern to an AST expression" $
  lambda "pat" $
    match H._Pattern (var "pat") Nothing [
      H._Pattern_application>>: lambda "app" $ applicationPatternToExpr @@ var "app",
      H._Pattern_list>>: lambda "pats" $
        Serialization.bracketList @@ Serialization.halfBlockStyle @@ (Lists.map (asTerm patternToExpr) (var "pats")),
      H._Pattern_literal>>: lambda "lit" $ literalToExpr @@ var "lit",
      H._Pattern_name>>: lambda "name" $ nameToExpr @@ var "name",
      H._Pattern_tuple>>: lambda "pats" $
        Serialization.parenListAdaptive @@ (Lists.map (asTerm patternToExpr) (var "pats")),
      H._Pattern_wildcard>>: constant $ Serialization.cst @@ (string "_")]

recordExpressionToExpr :: TypedTermDefinition (H.RecordExpression -> Expr)
recordExpressionToExpr = haskellSerdeDefinition "recordExpressionToExpr" $
  doc "Convert a record construction expression to an AST expression" $
  lambda "constructRecord" $ lets [
    "name">: project H._RecordExpression H._RecordExpression_name @@ var "constructRecord",
    "updates">: project H._RecordExpression H._RecordExpression_fields @@ var "constructRecord",
    "fromUpdate">: lambda "update" $ lets [
      "fn">: project H._FieldUpdate H._FieldUpdate_name @@ var "update",
      "val">: project H._FieldUpdate H._FieldUpdate_value @@ var "update"] $
      Serialization.ifx @@ HaskellOperators.defineOp @@ (nameToExpr @@ var "fn") @@ (expressionToExpr @@ var "val"),
    "body">: Serialization.commaSep @@ Serialization.halfBlockStyle @@ (Lists.map (var "fromUpdate") (var "updates"))] $
    Serialization.spaceSep @@ (Lists.cons (nameToExpr @@ var "name") (list [
      Serialization.brackets @@ Serialization.curlyBraces @@ Serialization.halfBlockStyle @@ var "body"]))

rightHandSideToExpr :: TypedTermDefinition (H.RightHandSide -> Expr)
rightHandSideToExpr = haskellSerdeDefinition "rightHandSideToExpr" $
  doc "Convert a right-hand side to an AST expression" $
  lambda "rhs" $ expressionToExpr @@ (unwrap H._RightHandSide @@ var "rhs")

statementToExpr :: TypedTermDefinition (H.Statement -> Expr)
statementToExpr = haskellSerdeDefinition "statementToExpr" $
  doc "Convert a statement to an AST expression" $
  lambda "stmt" $ expressionToExpr @@ (unwrap H._Statement @@ var "stmt")

-- Name constants for hydra.core.packaging types used in Haskell-specific rendering
_EntityReference_haskell :: Name
_EntityReference_haskell = Name "hydra.core.packaging.EntityReference"
_EntityReference_definition_haskell :: Name
_EntityReference_definition_haskell = Name "definition"
_EntityReference_module_haskell :: Name
_EntityReference_module_haskell = Name "module"
_EntityReference_package_haskell :: Name
_EntityReference_package_haskell = Name "package"
_EntityReference_term_expr_haskell :: Name
_EntityReference_term_expr_haskell = Name "termExpr"
_EntityReference_type_expr_haskell :: Name
_EntityReference_type_expr_haskell = Name "typeExpr"
_DefinitionReference_haskell :: Name
_DefinitionReference_haskell = Name "hydra.core.packaging.DefinitionReference"
_DefinitionReference_primitive_haskell :: Name
_DefinitionReference_primitive_haskell = Name "primitive"
_DefinitionReference_term_haskell :: Name
_DefinitionReference_term_haskell = Name "term"
_DefinitionReference_type_haskell :: Name
_DefinitionReference_type_haskell = Name "type"

haddockEntityRef :: TypedTermDefinition (Term -> String)
haddockEntityRef = haskellSerdeDefinition "haddockEntityRef" $
  doc "Render a {@type hydra.core.packaging.EntityReference} as Haddock link syntax" $
  cases _EntityReference_haskell Nothing [
    _EntityReference_definition_haskell>>: lambda "d" $
      Strings.concat2 (string "'")
        (Strings.concat2
          (cases _DefinitionReference_haskell Nothing [
            _DefinitionReference_primitive_haskell>>: lambda "n" $ Names.localNameOf @@ var "n",
            _DefinitionReference_term_haskell>>:      lambda "n" $ Names.localNameOf @@ var "n",
            _DefinitionReference_type_haskell>>:      lambda "n" $ Names.localNameOf @@ var "n"]
            @@ var "d")
          (string "'")),
    _EntityReference_module_haskell>>:    lambda "m" $ unwrap _ModuleName @@ var "m",
    _EntityReference_package_haskell>>:   lambda "p" $ unwrap _PackageName @@ var "p",
    _EntityReference_term_expr_haskell>>: lambda "s" $ Strings.concat2 (string "@") (Strings.concat2 (var "s") (string "@")),
    _EntityReference_type_expr_haskell>>: lambda "s" $ Strings.concat2 (string "@") (Strings.concat2 (var "s") (string "@"))]

toHaskellComments :: TypedTermDefinition (String -> String)
toHaskellComments = haskellSerdeDefinition "toHaskellComments" $
  doc ("Convert a string to Haddock documentation comments. Empty source lines"
    <> " emit `-- |` (no trailing space) so blank doc lines don't carry trailing"
    <> " whitespace into the generated file."
    <> " Doc-escape tags are rendered as Haddock links via haddockEntityRef.") $
  lambda "c" $ Strings.join (string "\n") $ Lists.map
    (lambda "s" $ Logic.ifElse (Equality.equal (var "s") (string ""))
      (string "-- |")
      (Strings.concat2 (string "-- | ") (var "s")))
    (Formatting.lines @@ (PrintDocs.renderDocStringWith @@ (asTerm haddockEntityRef) @@ var "c"))

toSimpleComments :: TypedTermDefinition (String -> String)
toSimpleComments = haskellSerdeDefinition "toSimpleComments" $
  doc ("Convert a string to simple line comments. Empty source lines emit"
    <> " `--` (no trailing space) for the same reason as toHaskellComments.") $
  lambda "c" $ Strings.join (string "\n") $ Lists.map
    (lambda "s" $ Logic.ifElse (Equality.equal (var "s") (string ""))
      (string "--")
      (Strings.concat2 (string "-- ") (var "s")))
    (Formatting.lines @@ var "c")

typeSignatureToExpr :: TypedTermDefinition (H.TypeSignature -> Expr)
typeSignatureToExpr = haskellSerdeDefinition "typeSignatureToExpr" $
  doc "Convert a type signature to an AST expression" $
  lambda "typeSig" $ lets [
    "name">: project H._TypeSignature H._TypeSignature_name @@ var "typeSig",
    "typ">: project H._TypeSignature H._TypeSignature_type @@ var "typeSig",
    "nameExpr">: nameToExpr @@ var "name",
    "typeExpr">: typeToExpr @@ var "typ",
    "inlineSig">: Serialization.structuralSpaceSep @@ list [var "nameExpr", Serialization.cst @@ string "::", var "typeExpr"]] $
    Serialization.chooseLayout @@ Serialization.maxLineWidth @@ var "inlineSig" @@
      (Serialization.newlineSep @@ list [
        Serialization.spaceSep @@ list [var "nameExpr", Serialization.cst @@ string "::"],
        Serialization.tabIndent @@ var "typeExpr"])

typeToExpr :: TypedTermDefinition (H.Type -> Expr)
typeToExpr = haskellSerdeDefinition "typeToExpr" $
  doc "Convert a Haskell type to an AST expression" $
  lambda "htype" $
    match H._Type (var "htype") Nothing [
      H._Type_application>>: lambda "appType" $ lets [
        "lhs">: project H._ApplicationType H._ApplicationType_context @@ var "appType",
        "rhs">: project H._ApplicationType H._ApplicationType_argument @@ var "appType"] $
        Serialization.ifx @@ HaskellOperators.appOp @@ (typeToExpr @@ var "lhs") @@ (typeToExpr @@ var "rhs"),
      H._Type_ctx>>: lambda "ctxType" $ lets [
        "ctx">: project H._ConstrainedType H._ConstrainedType_ctx @@ var "ctxType",
        "typ">: project H._ConstrainedType H._ConstrainedType_type @@ var "ctxType"] $
        Serialization.ifx @@ HaskellOperators.assertOp @@ (constraintToExpr @@ var "ctx") @@ (typeToExpr @@ var "typ"),
      H._Type_function>>: lambda "funType" $ lets [
        "dom">: project H._FunctionType H._FunctionType_domain @@ var "funType",
        "cod">: project H._FunctionType H._FunctionType_codomain @@ var "funType"] $
        Serialization.ifx @@ HaskellOperators.arrowOp @@ (typeToExpr @@ var "dom") @@ (typeToExpr @@ var "cod"),
      H._Type_list>>: lambda "htype'" $
        Serialization.bracketList @@ Serialization.inlineStyle @@ list [typeToExpr @@ var "htype'"],
      H._Type_tuple>>: lambda "types" $
        Serialization.parenListAdaptive @@ (Lists.map (asTerm typeToExpr) (var "types")),
      H._Type_variable>>: lambda "name" $ nameToExpr @@ var "name"]

valueBindingToExpr :: TypedTermDefinition (H.ValueBinding -> Expr)
valueBindingToExpr = haskellSerdeDefinition "valueBindingToExpr" $
  doc "Convert a value binding to an AST expression" $
  lambda "vb" $
    match H._ValueBinding (var "vb") Nothing [
      H._ValueBinding_simple>>: lambda "simpleVB" $ lets [
        "pat">: project H._SimpleValueBinding H._SimpleValueBinding_pattern @@ var "simpleVB",
        "rhs">: project H._SimpleValueBinding H._SimpleValueBinding_rhs @@ var "simpleVB",
        "local">: project H._SimpleValueBinding H._SimpleValueBinding_localBindings @@ var "simpleVB",
        "lhsExpr">: patternToExpr @@ var "pat",
        "rhsExpr">: rightHandSideToExpr @@ var "rhs",
        -- Use structuralSpaceSep to avoid triggering parenthesize on the RHS
        "inlineBody">: Serialization.structuralSpaceSep @@ list [var "lhsExpr", Serialization.cst @@ string "=", var "rhsExpr"],
        "body">: Serialization.chooseLayout @@ Serialization.maxLineWidth @@ var "inlineBody" @@
          (Serialization.newlineSep @@ list [
            Serialization.spaceSep @@ list [var "lhsExpr", Serialization.cst @@ string "="],
            Serialization.tabIndent @@ var "rhsExpr"])] $
        Optionals.match (var "local") (var "body") (lambda "localBindings" $ lets [
            "bindings">: unwrap H._LocalBindings @@ var "localBindings"] $
            Serialization.indentBlock @@ (Lists.cons
              (var "body")
              (list [Serialization.indentBlock @@ Lists.cons (Serialization.cst @@ (string "where")) (Lists.map (asTerm localBindingToExpr) (var "bindings"))])))]

variableToExpr :: TypedTermDefinition (H.Variable -> Expr)
variableToExpr = haskellSerdeDefinition "variableToExpr" $
  doc "Convert a type variable to an AST expression" $
  lambda "variable" $ nameToExpr @@ (unwrap H._Variable @@ var "variable")

writeQualifiedName :: TypedTermDefinition (H.QualifiedName -> String)
writeQualifiedName = haskellSerdeDefinition "writeQualifiedName" $
  doc "Write a qualified name as a string" $
  lambda "qname" $ lets [
    "qualifiers">: project H._QualifiedName H._QualifiedName_qualifiers @@ var "qname",
    "unqual">: project H._QualifiedName H._QualifiedName_unqualified @@ var "qname",
    "h">: lambda "namePart" $ unwrap H._NamePart @@ var "namePart",
    "allParts">: Lists.concat2 (Lists.map (var "h") (var "qualifiers")) (list [var "h" @@ var "unqual"])] $
    Strings.join (string ".") $ var "allParts"
