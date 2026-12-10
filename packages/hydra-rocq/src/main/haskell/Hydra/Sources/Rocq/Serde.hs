{-# LANGUAGE FlexibleContexts #-}

-- | Rocq serializer: converts the Rocq syntax AST to concrete Rocq source code (.v files).

module Hydra.Sources.Rocq.Serde where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Overlay.Haskell.Libraries
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                   as Phantoms
import qualified Hydra.Core.Dsl.Lib.Eithers                as Eithers
import qualified Hydra.Core.Dsl.Lib.Equality               as Equality
import qualified Hydra.Core.Dsl.Lib.Lists                  as Lists
import qualified Hydra.Core.Dsl.Lib.Logic                  as Logic
import qualified Hydra.Core.Dsl.Lib.Maps                   as Maps
import qualified Hydra.Core.Dsl.Lib.Optionals                 as Optionals
import qualified Hydra.Core.Dsl.Lib.Pairs                  as Pairs
import qualified Hydra.Core.Dsl.Lib.Literals               as Literals
import qualified Hydra.Core.Dsl.Lib.Sets                   as Sets
import qualified Hydra.Sources.Kernel.Terms.Serialization  as Serialization
import qualified Hydra.Sources.Kernel.Terms.Constants       as Constants
import qualified Hydra.Sources.Kernel.Terms.Formatting     as Formatting
import qualified Hydra.Sources.Kernel.Types.All            as KernelTypes
import qualified Hydra.Sources.Rocq.Syntax              as RocqSyntax
import           Prelude hiding ((++))
import qualified Data.Int                                  as I
import qualified Data.List                                 as DL
import qualified Data.Map                                  as M
import qualified Data.Set                                  as S
import qualified Data.Maybe                                as Y

-- Additional imports for Rocq AST
import Hydra.Core.Ast
import qualified Hydra.Rocq.Syntax as C


define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

ns :: ModuleName
ns = ModuleName "hydra.rocq.serde"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> ([Constants.ns, Formatting.ns, Serialization.ns] DL.++ (RocqSyntax.ns:KernelTypes.kernelTypesModuleNames)),
            moduleMetadata = descriptionMetadata (Just "Rocq serializer: converts Rocq AST to concrete Rocq source code")}
  where
    definitions = [
      toDefinition applicationToExpr,
      toDefinition axiomDeclarationToExpr,
      toDefinition binderToExpr,
      toDefinition commentToExpr,
      toDefinition constructorToExpr,
      toDefinition definitionToExpr,
      toDefinition documentToExpr,
      toDefinition fixpointDefinitionToExpr,
      toDefinition identToExpr,
      toDefinition inductiveBodyToExpr,
      toDefinition inductiveDefinitionToExpr,
      toDefinition localityToExpr,
      toDefinition matchToExpr,
      toDefinition moduleDefinitionToExpr,
      toDefinition pattern0ToExpr,
      toDefinition pattern10ToExpr,
      toDefinition pattern1ToExpr,
      toDefinition patternToExpr,
      toDefinition qualidToExpr,
      toDefinition recordDefinitionToExpr,
      toDefinition recordFieldToExpr,
      toDefinition requireImportToExpr,
      toDefinition sectionDefinitionToExpr,
      toDefinition sentenceContentToExpr,
      toDefinition sentenceToExpr,
      toDefinition sortToExpr,
      toDefinition term0ToExpr,
      toDefinition term100ToExpr,
      toDefinition term10ToExpr,
      toDefinition term1ToExpr,
      toDefinition termToExpr,
      toDefinition theoremBodyToExpr,
      toDefinition typeToExpr]

-- ===========================================================================
-- Helpers
-- ===========================================================================

-- | Serialize an Application
applicationToExpr :: TypedTermDefinition (C.Application -> Expr)
applicationToExpr = define "applicationToExpr" $
  doc "Serialize a Rocq application" $
  lambda "app" $ match C._Application (var "app") Nothing [
    C._Application_normal>>: lambda "na" $ sp [
      term1ToExpr @@ (project C._NormalApplication C._NormalApplication_lhs @@ var "na"),
      Serialization.spaceSep @@ Lists.map
        (lambda "a" $ match C._Arg (var "a") Nothing [
          C._Arg_ident>>: lambda "ia" $ sp [
            Serialization.parens @@ (sp [
              identToExpr @@ (project C._IdentArg C._IdentArg_ident @@ var "ia"),
              kw ":=",
              termToExpr @@ (project C._IdentArg C._IdentArg_term @@ var "ia")])],
          C._Arg_natural>>: lambda "na2" $ lets [
            "v">: unwrap C._Natural @@ (project C._NaturalArg C._NaturalArg_natural @@ var "na2")] $
            Serialization.cst @@ (Literals.printBigint (var "v")),
          C._Arg_term>>: lambda "t1" $ term1ToExpr @@ var "t1"])
        (project C._NormalApplication C._NormalApplication_rhs @@ var "na")],
    C._Application_annotated>>: lambda "aa" $ sp [
      kw "@",
      qualidAnnotatedToExpr (project C._AnnotatedApplication C._AnnotatedApplication_annot @@ var "aa")]]

-- | Serialize an AxiomDeclaration: `Axiom name : type.`
axiomDeclarationToExpr :: TypedTermDefinition (C.AxiomDeclaration -> Expr)
axiomDeclarationToExpr = define "axiomDeclarationToExpr" $
  doc "Serialize an Axiom declaration: Axiom name : type" $
  lambda "a" $
    withDot $ sp [
      kw "Axiom",
      identToExpr @@ (project C._AxiomDeclaration C._AxiomDeclaration_name @@ var "a"),
      kw ":",
      typeToExpr @@ (project C._AxiomDeclaration C._AxiomDeclaration_type @@ var "a")]

-- | Serialize a Binder
binderToExpr :: TypedTermDefinition (C.Binder -> Expr)
binderToExpr = define "binderToExpr" $
  doc "Serialize a Rocq binder" $
  lambda "b" $ match C._Binder (var "b") Nothing [
    C._Binder_name>>: lambda "n" $
      Optionals.match (unwrap C._Name @@ var "n") (kw "_") (lambda "i" $ identToExpr @@ var "i"),
    C._Binder_type>>: lambda "tb" $ lets [
      "names">: Lists.map
        (lambda "n" $ Optionals.match (unwrap C._Name @@ var "n") (kw "_") (lambda "i" $ identToExpr @@ var "i"))
        (project C._TypeBinders C._TypeBinders_names @@ var "tb"),
      "ty">: typeToExpr @@ (project C._TypeBinders C._TypeBinders_type @@ var "tb")] $
      Serialization.parens @@ (sp [
        Serialization.spaceSep @@ var "names",
        kw ":",
        var "ty"]),
    C._Binder_term>>: lambda "lb" $ lets [
      "name">: Optionals.match (unwrap C._Name @@ (project C._LetBinder C._LetBinder_name @@ var "lb")) (kw "_") (lambda "i" $ identToExpr @@ var "i"),
      "ty">: Optionals.match (project C._LetBinder C._LetBinder_type @@ var "lb") (list ([] :: [TypedTerm Expr])) (lambda "t" $ list [kw ":", typeToExpr @@ var "t"]),
      "body">: termToExpr @@ (project C._LetBinder C._LetBinder_term @@ var "lb")] $
      Serialization.parens @@ (Serialization.spaceSep @@ Lists.concat (list [
        list [var "name"],
        var "ty",
        list [kw ":=", var "body"]])),
    C._Binder_implicit>>: lambda "ib" $
      match C._ImplicitBinders (var "ib") Nothing [
        C._ImplicitBinders_maximallyInserted>>: lambda "tb" $ lets [
          "names">: Lists.map
            (lambda "n" $ Optionals.match (unwrap C._Name @@ var "n") (kw "_") (lambda "i" $ identToExpr @@ var "i"))
            (project C._TypeBinders C._TypeBinders_names @@ var "tb"),
          "ty">: typeToExpr @@ (project C._TypeBinders C._TypeBinders_type @@ var "tb")] $
          Serialization.brackets @@ (asTerm Serialization.curlyBraces) @@ (asTerm Serialization.inlineStyle) @@
            (sp [Serialization.spaceSep @@ var "names", kw ":", var "ty"]),
        C._ImplicitBinders_nonMaximallyInserted>>: lambda "tb" $ lets [
          "names">: Lists.map
            (lambda "n" $ Optionals.match (unwrap C._Name @@ var "n") (kw "_") (lambda "i" $ identToExpr @@ var "i"))
            (project C._TypeBinders C._TypeBinders_names @@ var "tb"),
          "ty">: typeToExpr @@ (project C._TypeBinders C._TypeBinders_type @@ var "tb")] $
          Serialization.brackets @@ (asTerm Serialization.squareBrackets) @@ (asTerm Serialization.inlineStyle) @@
            (sp [Serialization.spaceSep @@ var "names", kw ":", var "ty"])],
    C._Binder_generalizing>>: lambda "gb" $
      match C._GeneralizingBinder (var "gb") Nothing [
        C._GeneralizingBinder_explicit>>: lambda "tc" $
          Serialization.parens @@ (termToExpr @@ (project C._TypeclassConstraint C._TypeclassConstraint_term @@ var "tc")),
        C._GeneralizingBinder_implicitMaximallyInserted>>: lambda "tc" $
          Serialization.brackets @@ (asTerm Serialization.curlyBraces) @@ (asTerm Serialization.inlineStyle) @@
            (termToExpr @@ (project C._TypeclassConstraint C._TypeclassConstraint_term @@ var "tc")),
        C._GeneralizingBinder_implicitNonMaximallyInserted>>: lambda "tc" $
          Serialization.brackets @@ (asTerm Serialization.squareBrackets) @@ (asTerm Serialization.inlineStyle) @@
            (termToExpr @@ (project C._TypeclassConstraint C._TypeclassConstraint_term @@ var "tc"))],
    C._Binder_pattern>>: lambda "p" $ kw "_"]

-- | Serialize a Comment
commentToExpr :: TypedTermDefinition (C.Comment -> Expr)
commentToExpr = define "commentToExpr" $
  doc "Serialize a Rocq comment" $
  lambda "c" $
    Serialization.cst @@ Strings.concat (list [
      string "(* ", unwrap C._Comment @@ var "c", string " *)"])

-- | Serialize a Constructor
constructorToExpr :: TypedTermDefinition (C.Constructor -> Expr)
constructorToExpr = define "constructorToExpr" $
  doc "Serialize a constructor of an Inductive definition" $
  lambda "c" $ lets [
    "name">: identToExpr @@ (project C._Constructor C._Constructor_name @@ var "c"),
    "binders">: Lists.map (lambda "b" $ binderToExpr @@ var "b")
      (project C._Constructor C._Constructor_binders @@ var "c"),
    "ty">: Optionals.match (project C._Constructor C._Constructor_type @@ var "c") (list ([] :: [TypedTerm Expr])) (lambda "t" $ list [kw ":", typeToExpr @@ var "t"])] $
    Serialization.spaceSep @@ Lists.concat (list [
      list [kw "|", var "name"],
      var "binders",
      var "ty"])

-- | Serialize a Definition
definitionToExpr :: TypedTermDefinition (C.Definition -> Expr)
definitionToExpr = define "definitionToExpr" $
  doc "Serialize a Rocq Definition command" $
  lambda "d" $ lets [
    "locPart">: Optionals.match (project C._Definition C._Definition_locality @@ var "d") (list ([] :: [TypedTerm Expr])) (lambda "l" $ list [localityToExpr @@ var "l"]),
    "name">: identToExpr @@ (project C._Definition C._Definition_name @@ var "d"),
    "binders">: Lists.map (lambda "b" $ binderToExpr @@ var "b")
      (project C._Definition C._Definition_binders @@ var "d"),
    "ty">: Optionals.match (project C._Definition C._Definition_type @@ var "d") (list ([] :: [TypedTerm Expr])) (lambda "t" $ list [kw ":", typeToExpr @@ var "t"]),
    "body">: termToExpr @@ (project C._Definition C._Definition_body @@ var "d")] $
    withDot $ Serialization.spaceSep @@ Lists.concat (list [
      var "locPart",
      list [kw "Definition", var "name"],
      var "binders",
      var "ty",
      list [kw ":=", var "body"]])

-- | Serialize a Document (complete .v file)
documentToExpr :: TypedTermDefinition (C.Document -> Expr)
documentToExpr = define "documentToExpr" $
  doc "Serialize a complete Rocq .v file" $
  lambda "doc" $
    Serialization.doubleNewlineSep @@ Lists.map
      (lambda "s" $ sentenceToExpr @@ var "s")
      (project C._Document C._Document_sentences @@ var "doc")

-- | Serialize a Fix_Decl
fixDeclToExpr :: TypedTerm C.Fix_Decl -> TypedTerm Expr
fixDeclToExpr d = lets [
  "name">: identToExpr @@ (project C._Fix_Decl C._Fix_Decl_ident @@ d),
  "binders">: Lists.map (lambda "b" $ binderToExpr @@ var "b")
    (project C._Fix_Decl C._Fix_Decl_binders @@ d),
  "ty">: Optionals.match (project C._Fix_Decl C._Fix_Decl_type @@ d) (list ([] :: [TypedTerm Expr])) (lambda "t" $ list [kw ":", typeToExpr @@ var "t"]),
  "body">: termToExpr @@ (project C._Fix_Decl C._Fix_Decl_term @@ d)] $
  Serialization.spaceSep @@ Lists.concat (list [
    list [var "name"],
    var "binders",
    var "ty",
    list [kw ":=", var "body"]])

-- | Serialize a FixpointDefinition
fixpointDefinitionToExpr :: TypedTermDefinition (C.FixpointDefinition -> Expr)
fixpointDefinitionToExpr = define "fixpointDefinitionToExpr" $
  doc "Serialize a Rocq Fixpoint command" $
  lambda "fd" $ lets [
    "locPart">: Optionals.match (project C._FixpointDefinition C._FixpointDefinition_locality @@ var "fd") (list ([] :: [TypedTerm Expr])) (lambda "l" $ list [localityToExpr @@ var "l"]),
    "name">: identToExpr @@ (project C._FixpointDefinition C._FixpointDefinition_name @@ var "fd"),
    "binders">: Lists.map (lambda "b" $ binderToExpr @@ var "b")
      (project C._FixpointDefinition C._FixpointDefinition_binders @@ var "fd"),
    "ty">: Optionals.match (project C._FixpointDefinition C._FixpointDefinition_type @@ var "fd") (list ([] :: [TypedTerm Expr])) (lambda "t" $ list [kw ":", typeToExpr @@ var "t"]),
    "body">: termToExpr @@ (project C._FixpointDefinition C._FixpointDefinition_body @@ var "fd")] $
    withDot $ Serialization.spaceSep @@ Lists.concat (list [
      var "locPart",
      list [kw "Fixpoint", var "name"],
      var "binders",
      var "ty",
      list [kw ":=", var "body"]])

-- | Serialize an Ident
identToExpr :: TypedTermDefinition (C.Ident -> Expr)
identToExpr = define "identToExpr" $
  doc "Serialize a Rocq identifier" $
  lambda "ident" $
    Serialization.cst @@ (unwrap C._String @@ (unwrap C._Ident @@ var "ident"))

-- | Serialize an InductiveBody
inductiveBodyToExpr :: TypedTermDefinition (C.InductiveBody -> Expr)
inductiveBodyToExpr = define "inductiveBodyToExpr" $
  doc "Serialize one body of an Inductive definition" $
  lambda "ib" $ lets [
    "name">: identToExpr @@ (project C._InductiveBody C._InductiveBody_name @@ var "ib"),
    "binders">: Lists.map (lambda "b" $ binderToExpr @@ var "b")
      (project C._InductiveBody C._InductiveBody_binders @@ var "ib"),
    "ty">: Optionals.match (project C._InductiveBody C._InductiveBody_type @@ var "ib") (list ([] :: [TypedTerm Expr])) (lambda "t" $ list [kw ":", typeToExpr @@ var "t"]),
    "constrs">: Lists.map (lambda "c" $ constructorToExpr @@ var "c")
      (project C._InductiveBody C._InductiveBody_constructors @@ var "ib")] $
    Serialization.newlineSep @@ Lists.concat (list [
      list [Serialization.spaceSep @@ Lists.concat (list [
        list [var "name"],
        var "binders",
        var "ty",
        list [kw ":="]])],
      var "constrs"])

-- | Serialize an InductiveDefinition.
-- Produces "[Locality] Inductive body1 with body2 with body3." for mutual inductives.
inductiveDefinitionToExpr :: TypedTermDefinition (C.InductiveDefinition -> Expr)
inductiveDefinitionToExpr = define "inductiveDefinitionToExpr" $
  doc "Serialize an Inductive or CoInductive definition, joining mutually inductive bodies with 'with'" $
  lambda "id" $ lets [
    "locPart">: Optionals.match (project C._InductiveDefinition C._InductiveDefinition_locality @@ var "id") (list ([] :: [TypedTerm Expr])) (lambda "l" $ list [localityToExpr @@ var "l"]),
    "kwPart">: Logic.ifElse (project C._InductiveDefinition C._InductiveDefinition_coinductive @@ var "id")
      (kw "CoInductive")
      (kw "Inductive"),
    "bodyExprs">: Lists.map (lambda "b" $ inductiveBodyToExpr @@ var "b")
      (project C._InductiveDefinition C._InductiveDefinition_bodies @@ var "id"),
    "firstBody">: Optionals.withDefault (Serialization.cst @@ string "") (Lists.head $ var "bodyExprs"),
    "restBodies">: Lists.map
      (lambda "b" $ Serialization.spaceSep @@ list [kw "with", var "b"])
      (Lists.drop (int32 1) $ var "bodyExprs"),
    "firstLine">: Serialization.spaceSep @@ Lists.concat (list [
      var "locPart",
      list [var "kwPart", var "firstBody"]])] $
    withDot $ Serialization.newlineSep @@ Lists.cons (var "firstLine") (var "restBodies")

-- | Render a Rocq keyword
kw :: String -> TypedTerm Expr
kw s = Serialization.cst @@ string s

-- | Serialize a Locality qualifier
localityToExpr :: TypedTermDefinition (C.Locality -> Expr)
localityToExpr = define "localityToExpr" $
  doc "Serialize a Local/Global locality qualifier" $
  lambda "loc" $ match C._Locality (var "loc") Nothing [
    C._Locality_local>>: constant $ kw "Local",
    C._Locality_global>>: constant $ kw "Global"]

-- | Serialize a Match expression
matchToExpr :: TypedTermDefinition (C.Match -> Expr)
matchToExpr = define "matchToExpr" $
  doc "Serialize a Rocq match expression" $
  lambda "m" $ lets [
    "items">: Lists.map
      (lambda "ci" $ lets [
        "t">: term100ToExpr @@ (project C._CaseItem C._CaseItem_term @@ var "ci"),
        "asP">: Optionals.match (project C._CaseItem C._CaseItem_as @@ var "ci") (list ([] :: [TypedTerm Expr])) (lambda "n" $ list [kw "as", Optionals.match (unwrap C._Name @@ var "n") (kw "_") (lambda "i" $ identToExpr @@ var "i")])] $
        Serialization.spaceSep @@ Lists.concat (list [list [var "t"], var "asP"]))
      (project C._Match C._Match_caseItems @@ var "m"),
    "ret">: Optionals.match (project C._Match C._Match_return @@ var "m") (list ([] :: [TypedTerm Expr])) (lambda "r" $ list [kw "return", term100ToExpr @@ var "r"]),
    "eqs">: Lists.map
      (lambda "eq" $ lets [
        "patGroups">: Lists.map
          (lambda "grp" $ Serialization.spaceSep @@
            Lists.map (lambda "p" $ patternToExpr @@ var "p") (var "grp"))
          (project C._Equation C._Equation_pattern @@ var "eq"),
        "pats">: Serialization.infixWsList @@ string " | " @@ (var "patGroups"),
        "body">: termToExpr @@ (project C._Equation C._Equation_term @@ var "eq")] $
        sp [kw "|", var "pats", kw "=>", var "body"])
      (project C._Match C._Match_equations @@ var "m")] $
    Serialization.newlineSep @@ Lists.concat (list [
      list [Serialization.spaceSep @@ Lists.concat (list [
        list [kw "match"],
        var "items",
        var "ret",
        list [kw "with"]])],
      var "eqs",
      list [kw "end"]])

-- ===========================================================================
-- Vernacular serialization
-- ===========================================================================

-- | Serialize a ModuleDefinition
moduleDefinitionToExpr :: TypedTermDefinition (C.ModuleDefinition -> Expr)
moduleDefinitionToExpr = define "moduleDefinitionToExpr" $
  doc "Serialize a Module ... End block" $
  lambda "md" $ lets [
    "name">: identToExpr @@ (project C._ModuleDefinition C._ModuleDefinition_name @@ var "md"),
    "sentences">: Lists.map (lambda "s" $ sentenceToExpr @@ var "s")
      (project C._ModuleDefinition C._ModuleDefinition_sentences @@ var "md")] $
    Serialization.doubleNewlineSep @@ Lists.concat (list [
      list [withDot $ sp [kw "Module", var "name"]],
      var "sentences",
      list [withDot $ sp [kw "End", var "name"]]])

-- | Serialize OpenBinders
openBindersToExpr :: TypedTerm C.OpenBinders -> TypedTerm Expr
openBindersToExpr ob =
  match C._OpenBinders ob Nothing [
    C._OpenBinders_type>>: lambda "tb" $ lets [
      "names">: Lists.map
        (lambda "n" $ Optionals.match (unwrap C._Name @@ var "n") (kw "_") (lambda "i" $ identToExpr @@ var "i"))
        (project C._TypeBinders C._TypeBinders_names @@ var "tb"),
      "ty">: typeToExpr @@ (project C._TypeBinders C._TypeBinders_type @@ var "tb")] $
      sp [Serialization.parens @@ (sp [Serialization.spaceSep @@ var "names", kw ":", var "ty"])],
    C._OpenBinders_binders>>: lambda "bs" $
      Serialization.spaceSep @@ Lists.map (lambda "b" $ binderToExpr @@ var "b") (var "bs")]

-- | Render an optional part, yielding empty list or singleton
optPart :: TypedTerm (Maybe a) -> (TypedTerm a -> TypedTerm Expr) -> TypedTerm [Expr]
optPart opt f = Optionals.match opt (list ([] :: [TypedTerm Expr])) (lambda "x" $ list [f (var "x")])

-- ===========================================================================
-- Term language serialization
-- ===========================================================================

-- | Serialize a Pattern0 (primitive / grouped pattern)
pattern0ToExpr :: TypedTermDefinition (C.Pattern0 -> Expr)
pattern0ToExpr = define "pattern0ToExpr" $
  doc "Serialize a primitive or grouped Rocq pattern" $
  lambda "p" $ match C._Pattern0 (var "p") Nothing [
    C._Pattern0_qualid>>: lambda "q" $ qualidToExpr @@ var "q",
    C._Pattern0_qualIdAndPattern>>: constant $ kw "...",
    C._Pattern0_placeholder>>: constant $ kw "_",
    C._Pattern0_parens>>: lambda "ps" $ Serialization.parens @@
      (Serialization.infixWsList @@ string ", " @@
        Lists.map (lambda "p2" $ patternToExpr @@ var "p2") (var "ps")),
    C._Pattern0_number>>: lambda "n" $ lets [
      "v">: unwrap C._Number @@ var "n"] $
      Serialization.cst @@ (Literals.printFloat64 (var "v")),
    C._Pattern0_string>>: lambda "s" $ sp [
      kw "\"", Serialization.cst @@ (unwrap C._String @@ var "s"), kw "\""]]

-- | Serialize a Pattern10 (as-binding, juxtaposition, or qualid-with-args)
pattern10ToExpr :: TypedTermDefinition (C.Pattern10 -> Expr)
pattern10ToExpr = define "pattern10ToExpr" $
  doc "Serialize the highest-precedence Rocq pattern form: an as-binding, juxtaposition, or qualid with arguments" $
  lambda "p" $ match C._Pattern10 (var "p") Nothing [
    C._Pattern10_as>>: lambda "pa" $ sp [
      pattern1ToExpr @@ (project C._Pattern10_As C._Pattern10_As_pattern @@ var "pa"),
      kw "as",
      Optionals.match (unwrap C._Name @@ (project C._Pattern10_As C._Pattern10_As_as @@ var "pa")) (kw "_") (lambda "i" $ identToExpr @@ var "i")],
    C._Pattern10_patterns>>: lambda "pps" $ lets [
      "first">: pattern1ToExpr @@ (project C._Pattern10_Patterns C._Pattern10_Patterns_pattern @@ var "pps"),
      "rest">: Lists.map (lambda "p2" $ pattern1ToExpr @@ var "p2")
        (project C._Pattern10_Patterns C._Pattern10_Patterns_patterns @@ var "pps")] $
      Serialization.spaceSep @@ Lists.cons (var "first") (var "rest"),
    C._Pattern10_qualiid>>: lambda "pq" $ lets [
      "q">: qualidToExpr @@ (project C._Pattern10_Qualid C._Pattern10_Qualid_qualid @@ var "pq"),
      "args">: Lists.map (lambda "p2" $ pattern1ToExpr @@ var "p2")
        (project C._Pattern10_Qualid C._Pattern10_Qualid_patterns @@ var "pq")] $
      Logic.ifElse (Lists.isEmpty (var "args"))
        (var "q")
        (Serialization.spaceSep @@ Lists.cons (var "q") (var "args"))]

-- | Serialize a Pattern1 (scoped pattern; we ignore the scope for now)
pattern1ToExpr :: TypedTermDefinition (C.Pattern1 -> Expr)
pattern1ToExpr = define "pattern1ToExpr" $
  doc "Serialize a scoped Rocq pattern" $
  lambda "p" $ pattern0ToExpr @@ (project C._Pattern1 C._Pattern1_pattern @@ var "p")

-- | Serialize a Pattern (top-level; we delegate to Pattern10 and ignore the annotation term)
patternToExpr :: TypedTermDefinition (C.Pattern -> Expr)
patternToExpr = define "patternToExpr" $
  doc "Serialize a top-level Rocq pattern" $
  lambda "p" $ match C._Pattern (var "p") Nothing [
    C._Pattern_pattern>>: lambda "p10" $ pattern10ToExpr @@ var "p10",
    C._Pattern_term>>: constant $ kw "_"]

-- | Serialize a QualidAnnotated
qualidAnnotatedToExpr :: TypedTerm C.QualidAnnotated -> TypedTerm Expr
qualidAnnotatedToExpr qa = qualidToExpr @@ (project C._QualidAnnotated C._QualidAnnotated_qualid @@ qa)

-- | Serialize a Qualid: ident.field1.field2
qualidToExpr :: TypedTermDefinition (C.Qualid -> Expr)
qualidToExpr = define "qualidToExpr" $
  doc "Serialize a qualified identifier: ident.field1.field2" $
  lambda "q" $ lets [
    "idExpr">: identToExpr @@ (project C._Qualid C._Qualid_id @@ var "q"),
    "fieldIds">: project C._Qualid C._Qualid_fieldIds @@ var "q",
    "fieldExprs">: Lists.map
      (lambda "f" $ identToExpr @@ (unwrap C._FieldIdent @@ var "f"))
      (var "fieldIds")] $
    Logic.ifElse (Lists.isEmpty $ var "fieldExprs")
      (var "idExpr")
      (Serialization.dotSep @@ Lists.concat2 (list [var "idExpr"]) (var "fieldExprs"))

-- | Serialize a RecordDefinition
recordDefinitionToExpr :: TypedTermDefinition (C.RecordDefinition -> Expr)
recordDefinitionToExpr = define "recordDefinitionToExpr" $
  doc "Serialize a Record or Structure definition" $
  lambda "rd" $ lets [
    "locPart">: Optionals.match (project C._RecordDefinition C._RecordDefinition_locality @@ var "rd") (list ([] :: [TypedTerm Expr])) (lambda "l" $ list [localityToExpr @@ var "l"]),
    "name">: identToExpr @@ (project C._RecordDefinition C._RecordDefinition_name @@ var "rd"),
    "binders">: Lists.map (lambda "b" $ binderToExpr @@ var "b")
      (project C._RecordDefinition C._RecordDefinition_binders @@ var "rd"),
    "sortPart">: Optionals.match (project C._RecordDefinition C._RecordDefinition_sort @@ var "rd") (list ([] :: [TypedTerm Expr])) (lambda "s" $ list [kw ":", sortToExpr @@ var "s"]),
    "body">: project C._RecordDefinition C._RecordDefinition_body @@ var "rd",
    "constrPart">: Optionals.match (project C._RecordBody C._RecordBody_constructor @@ var "body") (list ([] :: [TypedTerm Expr])) (lambda "c" $ list [identToExpr @@ var "c"]),
    "fields">: Lists.map (lambda "f" $ Serialization.suffix @@ string " ;" @@ (recordFieldToExpr @@ var "f"))
      (project C._RecordBody C._RecordBody_fields @@ var "body")] $
    withDot $ Serialization.newlineSep @@ Lists.concat (list [
      list [Serialization.spaceSep @@ Lists.concat (list [
        var "locPart",
        list [kw "Record"],
        list [var "name"],
        var "binders",
        var "sortPart",
        list [kw ":="],
        var "constrPart",
        list [kw "{"]])],
      var "fields",
      list [kw "}"]])

-- | Serialize a RecordField
recordFieldToExpr :: TypedTermDefinition (C.RecordField -> Expr)
recordFieldToExpr = define "recordFieldToExpr" $
  doc "Serialize a field of a Record definition" $
  lambda "rf" $ sp [
    identToExpr @@ (project C._RecordField C._RecordField_name @@ var "rf"),
    kw ":",
    typeToExpr @@ (project C._RecordField C._RecordField_type @@ var "rf")]

-- | Serialize a RequireImport
requireImportToExpr :: TypedTermDefinition (C.RequireImport -> Expr)
requireImportToExpr = define "requireImportToExpr" $
  doc "Serialize a Require Import/Export command" $
  lambda "ri" $ lets [
    "fromPart">: Optionals.match (project C._RequireImport C._RequireImport_from @@ var "ri") (list ([] :: [TypedTerm Expr])) (lambda "q" $ list [kw "From", qualidToExpr @@ var "q"]),
    "requirePart">: Logic.ifElse (project C._RequireImport C._RequireImport_require @@ var "ri")
      (list [kw "Require"])
      (list ([] :: [TypedTerm Expr])),
    "qualPart">: Optionals.match (project C._RequireImport C._RequireImport_qualification @@ var "ri") (list ([] :: [TypedTerm Expr])) (lambda "q" $ match C._ImportQualification (var "q") Nothing [
        C._ImportQualification_import>>: constant $ list [kw "Import"],
        C._ImportQualification_export>>: constant $ list [kw "Export"]]),
    "mods">: Lists.map (lambda "m" $ qualidToExpr @@ var "m")
      (project C._RequireImport C._RequireImport_modules @@ var "ri")] $
    withDot $ Serialization.spaceSep @@ Lists.concat (list [
      var "fromPart",
      var "requirePart",
      var "qualPart",
      var "mods"])

-- | Serialize a SectionDefinition
sectionDefinitionToExpr :: TypedTermDefinition (C.SectionDefinition -> Expr)
sectionDefinitionToExpr = define "sectionDefinitionToExpr" $
  doc "Serialize a Section ... End block" $
  lambda "sd" $ lets [
    "name">: identToExpr @@ (project C._SectionDefinition C._SectionDefinition_name @@ var "sd"),
    "sentences">: Lists.map (lambda "s" $ sentenceToExpr @@ var "s")
      (project C._SectionDefinition C._SectionDefinition_sentences @@ var "sd")] $
    Serialization.doubleNewlineSep @@ Lists.concat (list [
      list [withDot $ sp [kw "Section", var "name"]],
      var "sentences",
      list [withDot $ sp [kw "End", var "name"]]])

-- | Serialize a SentenceContent
sentenceContentToExpr :: TypedTermDefinition (C.SentenceContent -> Expr)
sentenceContentToExpr = define "sentenceContentToExpr" $
  doc "Serialize the content of a top-level Rocq sentence" $
  lambda "sc" $ match C._SentenceContent (var "sc") Nothing [
    C._SentenceContent_axiom>>: lambda "a" $ axiomDeclarationToExpr @@ var "a",
    C._SentenceContent_definition>>: lambda "d" $ definitionToExpr @@ var "d",
    C._SentenceContent_fixpoint>>: lambda "f" $ fixpointDefinitionToExpr @@ var "f",
    C._SentenceContent_inductive>>: lambda "i" $ inductiveDefinitionToExpr @@ var "i",
    C._SentenceContent_module>>: lambda "m" $ moduleDefinitionToExpr @@ var "m",
    C._SentenceContent_notation>>: lambda "n" $ kw "(* notation *)",
    C._SentenceContent_record>>: lambda "r" $ recordDefinitionToExpr @@ var "r",
    C._SentenceContent_requireImport>>: lambda "ri" $ requireImportToExpr @@ var "ri",
    C._SentenceContent_section>>: lambda "s" $ sectionDefinitionToExpr @@ var "s",
    C._SentenceContent_theorem>>: lambda "t" $ theoremBodyToExpr @@ var "t"]

-- | Serialize a Sentence (optional comment + content)
sentenceToExpr :: TypedTermDefinition (C.Sentence -> Expr)
sentenceToExpr = define "sentenceToExpr" $
  doc "Serialize a top-level Rocq sentence, together with its optional comment" $
  lambda "s" $ lets [
    "cmtPart">: Optionals.match (project C._Sentence C._Sentence_comment @@ var "s") (list ([] :: [TypedTerm Expr])) (lambda "c" $ list [commentToExpr @@ var "c"]),
    "content">: sentenceContentToExpr @@ (project C._Sentence C._Sentence_content @@ var "s")] $
    Serialization.newlineSep @@ Lists.concat (list [var "cmtPart", list [var "content"]])

-- | Serialize a Sort
sortToExpr :: TypedTermDefinition (C.Sort -> Expr)
sortToExpr = define "sortToExpr" $
  doc "Serialize a Rocq sort" $
  lambda "s" $ match C._Sort (var "s") Nothing [
    C._Sort_set>>: constant $ kw "Set",
    C._Sort_prop>>: constant $ kw "Prop",
    C._Sort_sProp>>: constant $ kw "SProp",
    C._Sort_type>>: constant $ kw "Type",
    C._Sort_typeWithAnyUniverse>>: constant $ kw "Type",
    C._Sort_typeWithUniverse>>: lambda "u" $
      Serialization.noSep @@ list [kw "Type", kw "@{", kw "}" ]]

-- | Render space-separated expressions
sp :: [TypedTerm Expr] -> TypedTerm Expr
sp xs = Serialization.spaceSep @@ list xs

-- | Serialize a Term0
term0ToExpr :: TypedTermDefinition (C.Term0 -> Expr)
term0ToExpr = define "term0ToExpr" $
  doc "Serialize a Rocq term at the lowest precedence level" $
  lambda "t" $ match C._Term0 (var "t") Nothing [
    C._Term0_qualidAnnotated>>: lambda "qa" $ qualidAnnotatedToExpr (var "qa"),
    C._Term0_sort>>: lambda "s" $ sortToExpr @@ var "s",
    C._Term0_primitiveNotations>>: lambda "pn" $
      match C._PrimitiveNotations (var "pn") Nothing [
        C._PrimitiveNotations_number>>: lambda "n" $ lets [
          "v">: unwrap C._Number @@ var "n"] $
          Serialization.cst @@ (Literals.printFloat64 (var "v")),
        C._PrimitiveNotations_string>>: lambda "s2" $
          sp [kw "\"", Serialization.cst @@ (unwrap C._String @@ var "s2"), kw "\""]],
    C._Term0_evar>>: lambda "ev" $ kw "?evar",
    C._Term0_match>>: lambda "m" $ matchToExpr @@ var "m",
    C._Term0_record>>: constant $ kw "{| |}",
    C._Term0_generalizing>>: constant $ kw "`( )",
    C._Term0_ltac>>: constant $ kw "ltac:( )",
    C._Term0_parens>>: lambda "inner" $
      Serialization.parens @@ (termToExpr @@ var "inner")]

-- | Serialize a Term100
term100ToExpr :: TypedTermDefinition (C.Term100 -> Expr)
term100ToExpr = define "term100ToExpr" $
  doc "Serialize a Rocq term with an optional trailing type cast" $
  lambda "t" $ match C._Term100 (var "t") Nothing [
    C._Term100_cast>>: lambda "tc" $ sp [
      term10ToExpr @@ (project C._TypeCast C._TypeCast_term @@ var "tc"),
      kw ":",
      typeToExpr @@ (project C._TypeCast C._TypeCast_type @@ var "tc")],
    C._Term100_term10>>: lambda "t10" $ term10ToExpr @@ var "t10"]

-- | Serialize a Term10
term10ToExpr :: TypedTermDefinition (C.Term10 -> Expr)
term10ToExpr = define "term10ToExpr" $
  doc "Serialize a Rocq term at application precedence" $
  lambda "t" $ match C._Term10 (var "t") Nothing [
    C._Term10_application>>: lambda "app" $ applicationToExpr @@ var "app",
    C._Term10_oneTerm>>: lambda "ot" $
      match C._OneTerm (var "ot") Nothing [
        C._OneTerm_explicit>>: lambda "qa" $ qualidAnnotatedToExpr (var "qa"),
        C._OneTerm_term1>>: lambda "t1" $ term1ToExpr @@ var "t1"]]

-- | Serialize a Term1
term1ToExpr :: TypedTermDefinition (C.Term1 -> Expr)
term1ToExpr = define "term1ToExpr" $
  doc "Serialize a Rocq term with optional trailing projection or scope annotations" $
  lambda "t" $ match C._Term1 (var "t") Nothing [
    C._Term1_projection>>: constant $ kw "?projection",
    C._Term1_scope>>: constant $ kw "?scope",
    C._Term1_term0>>: lambda "t0" $ term0ToExpr @@ var "t0"]

-- | Serialize a Term
termToExpr :: TypedTermDefinition (C.Term -> Expr)
termToExpr = define "termToExpr" $
  doc "Serialize a Rocq term" $
  lambda "t" $ match C._Term (var "t") Nothing [
    C._Term_forallOrFun>>: lambda "fof" $
      match C._ForallOrFun (var "fof") Nothing [
        C._ForallOrFun_forall>>: lambda "fa" $ sp [
          kw "forall",
          openBindersToExpr (project C._Forall C._Forall_binders @@ var "fa"),
          kw ",",
          typeToExpr @@ (project C._Forall C._Forall_type @@ var "fa")],
        C._ForallOrFun_fun>>: lambda "fn" $ sp [
          kw "fun",
          openBindersToExpr (project C._Fun C._Fun_binders @@ var "fn"),
          kw "=>",
          termToExpr @@ (project C._Fun C._Fun_body @@ var "fn")]],
    C._Term_let>>: lambda "lt" $ lets [
      "bindings">: project C._Let C._Let_bindings @@ var "lt",
      "body">: termToExpr @@ (project C._Let C._Let_in @@ var "lt")] $
      match C._LetBindings (var "bindings") Nothing [
        C._LetBindings_named>>: lambda "ln" $ lets [
          "binder">: project C._LetNamed C._LetNamed_binder @@ var "ln",
          "name">: Optionals.match (unwrap C._Name @@ (project C._LetBinder C._LetBinder_name @@ var "binder")) (kw "_") (lambda "i" $ identToExpr @@ var "i"),
          "binders">: Lists.map (lambda "b" $ binderToExpr @@ var "b")
            (project C._LetNamed C._LetNamed_binders @@ var "ln"),
          "ty">: Optionals.match (project C._LetBinder C._LetBinder_type @@ var "binder") (list ([] :: [TypedTerm Expr])) (lambda "t2" $ list [kw ":", typeToExpr @@ var "t2"]),
          "val">: termToExpr @@ (project C._LetBinder C._LetBinder_term @@ var "binder")] $
          sp [kw "let", Serialization.spaceSep @@ Lists.concat (list [
            list [var "name"],
            var "binders",
            var "ty",
            list [kw ":=", var "val"],
            list [kw "in"]]),
            var "body"],
        C._LetBindings_destructuring>>: lambda "ld" $ sp [kw "let", kw "...", kw "in", var "body"]],
    C._Term_if>>: lambda "ifE" $ lets [
      "cond">: termToExpr @@ (project C._If C._If_condition @@ var "ifE"),
      "thn">: termToExpr @@ (project C._If C._If_then @@ var "ifE"),
      "els">: termToExpr @@ (project C._If C._If_else @@ var "ifE")] $
      sp [kw "if", var "cond", kw "then", var "thn", kw "else", var "els"],
    C._Term_fix>>: lambda "fx" $
      match C._Fix (var "fx") Nothing [
        C._Fix_decl>>: lambda "d" $ sp [kw "fix", fixDeclToExpr (var "d")],
        C._Fix_qual>>: lambda "q" $ kw "fix"],
    C._Term_cofix>>: lambda "cf" $ sp [kw "cofix", kw "..."],
    C._Term_term100>>: lambda "t100" $ term100ToExpr @@ var "t100"]

-- | Serialize a TheoremBody
theoremBodyToExpr :: TypedTermDefinition (C.TheoremBody -> Expr)
theoremBodyToExpr = define "theoremBodyToExpr" $
  doc "Serialize a Theorem/Lemma/Proposition with its proof term" $
  lambda "tb" $ lets [
    "kindKw">: match C._TheoremKind (project C._TheoremBody C._TheoremBody_kind @@ var "tb") Nothing [
      C._TheoremKind_theorem>>: constant $ kw "Theorem",
      C._TheoremKind_lemma>>: constant $ kw "Lemma",
      C._TheoremKind_proposition>>: constant $ kw "Proposition",
      C._TheoremKind_corollary>>: constant $ kw "Corollary",
      C._TheoremKind_example>>: constant $ kw "Example"],
    "name">: identToExpr @@ (project C._TheoremBody C._TheoremBody_name @@ var "tb"),
    "binders">: Lists.map (lambda "b" $ binderToExpr @@ var "b")
      (project C._TheoremBody C._TheoremBody_binders @@ var "tb"),
    "ty">: typeToExpr @@ (project C._TheoremBody C._TheoremBody_type @@ var "tb"),
    "proof">: termToExpr @@ (project C._TheoremBody C._TheoremBody_proof @@ var "tb")] $
    Serialization.newlineSep @@ list [
      withDot $ Serialization.spaceSep @@ Lists.concat (list [
        list [var "kindKw", var "name"],
        var "binders",
        list [kw ":", var "ty"]]),
      kw "Proof.",
      sp [kw "exact", Serialization.parens @@ var "proof"],
      kw "Qed."]

-- | Serialize a Type (which is just a wrapper around Term)
typeToExpr :: TypedTermDefinition (C.Type -> Expr)
typeToExpr = define "typeToExpr" $
  doc "Serialize a Rocq type, which wraps a term" $
  lambda "t" $ termToExpr @@ (unwrap C._Type @@ var "t")

-- | Render with a period terminator
withDot :: TypedTerm Expr -> TypedTerm Expr
withDot e = Serialization.suffix @@ string "." @@ e
