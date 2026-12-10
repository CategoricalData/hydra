module Hydra.Sources.Rocq.Syntax where

-- Standard imports for type-level sources outside of the kernel
import           Hydra.Kernel                    hiding (letBindings)
import           Hydra.Core.Overlay.Haskell.Dsl.Annotations
import           Hydra.Core.Overlay.Haskell.Bootstrap
import           Hydra.Core.Overlay.Haskell.Dsl.Types                 ((>:))
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types                 as T
import qualified Hydra.Sources.Kernel.Types.Core as Core
import qualified Data.List                       as L
import qualified Data.Map                        as M
import qualified Data.Set                        as S
import qualified Data.Maybe                      as Y


ns :: ModuleName
ns = ModuleName "hydra.rocq.syntax"

define :: String -> Type -> TypeDefinition
define = defineType ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = (DefinitionType <$> definitions),
            moduleDependencies = unqualifiedDep <$> [],
            moduleMetadata = descriptionMetadata (Just ("A model for Rocq core and extensions. Based on the Rocq 8.15 grammar:\n" ++
      "  https://rocq.github.io/doc/v8.15/refman/language/core/basic.html#essential-vocabulary\n" ++
      "  Extended with Vernacular commands for complete .v file generation."))}
  where
    -- Alphabetical order by local type name, per the definition-ordering style guide
    -- (Validate.Packaging.checkDefinitionOrdering has no section-boundary awareness,
    -- so the semantic grouping formerly used here -- term language vs. vernacular
    -- commands -- cannot be preserved in this list; the section comments remain in
    -- place below, next to the definitions themselves, as documentation).
    definitions = [
      annotatedApplication,
      application,
      arg,
      axiomDeclaration,
      binder,
      caseItem,
      cofix,
      cofixBody,
      cofixQual,
      cofixWith,
      comment,
      constructor,
      definition,
      document,
      equation,
      existentialVariable,
      existentialVariableVariant,
      fieldIdent,
      fix_,
      fixAnnot,
      fixAnnot_Measure,
      fixAnnot_Wf,
      fixWith,
      fix_Decl,
      fix_Qual,
      fixpointDefinition,
      forall_,
      forallOrFun,
      fun,
      generalizingBinder,
      ident,
      identArg,
      if_,
      implicitBinders,
      importQualification,
      inductiveBody,
      inductiveDefinition,
      let_,
      letBinder,
      letBindings,
      letDestructuring,
      letDestructuring_Variant1,
      letDestructuring_Variant2,
      letDestructuring_Variant3,
      letNamed,
      locality,
      match,
      moduleDefinition,
      name_,
      natural,
      naturalArg,
      normalApplication,
      notationDeclaration,
      number,
      oneTerm,
      openBinders,
      pattern_,
      pattern0,
      pattern1,
      pattern10,
      pattern10_As,
      pattern10_Patterns,
      pattern10_Qualid,
      primitiveNotations,
      qualid,
      qualidAndPattern,
      qualidAnnotated,
      recordBody,
      recordDefinition,
      recordField,
      requireImport,
      returnAs,
      scopeKey,
      sectionDefinition,
      sentence,
      sentenceContent,
      sort,
      string_,
      term,
      term0,
      term1,
      term10,
      term100,
      theoremBody,
      theoremKind,
      type_,
      typeBinders,
      typeCast,
      typeCastOperator,
      typeclassConstraint,
      univAnnot,
      universe,
      universeLevel,
      universeName,
      universe_Expr]

annotatedApplication :: TypeDefinition
annotatedApplication = define "AnnotatedApplication" $
  doc "A Rocq application with an explicit universe/type annotation on the function" $
  T.record [
  "annot">: rocq "QualidAnnotated",
  "terms">: nonemptyList $ rocq "Term1"]

application :: TypeDefinition
application = define "Application" $
  doc "A Rocq application: a normal application or an annotated application" $
  T.union [
  "normal">: rocq "NormalApplication",
  "annotated">: rocq "AnnotatedApplication"]

arg :: TypeDefinition
arg = define "Arg" $
  doc "A single argument of a Rocq application: an identifier, a natural number, or a term" $
  T.union [
  "ident">: rocq "IdentArg",
  "natural">: rocq "NaturalArg",
  "term">: rocq "Term1"]

axiomDeclaration :: TypeDefinition
axiomDeclaration = define "AxiomDeclaration" $
  doc "An Axiom declaration: `Axiom <name> : <type>.`" $
  T.record [
    "name">: rocq "Ident",
    "type">: rocq "Type"]

binder :: TypeDefinition
binder = define "Binder" $
  doc "A Rocq binder: a name, typed binder, let-binder, implicit binder, generalizing binder, or pattern" $
  T.union [
  "name">: rocq "Name",
  "type">: rocq "TypeBinders",
  "term">: rocq "LetBinder",
  "implicit">: rocq "ImplicitBinders",
  "generalizing">: rocq "GeneralizingBinder",
  -- 	( name : type | term )  -- TODO
  "pattern">: rocq "Pattern0"]

caseItem :: TypeDefinition
caseItem = define "CaseItem" $
  doc "One scrutinee of a Rocq match, with optional as-name and in-pattern clauses" $
  T.record [
  "term">: rocq "Term100",
  "as">: T.optional $ rocq "Name",
  "in">: T.optional $ rocq "Pattern"]

cofix :: TypeDefinition
cofix = define "Cofix" $
  doc "A Rocq cofix expression: a cofixpoint body with an optional qualifier" $
  T.record [
  "body">: rocq "CofixBody",
  "qual">: T.optional $ rocq "CofixQual"]

cofixBody :: TypeDefinition
cofixBody = define "CofixBody" $
  doc "The body of one cofixpoint definition: an identifier, binders, an optional type, and a term" $
  T.record [
  "ident">: rocq "Ident",
  "binders">: T.list $ rocq "Binder",
  "type">: T.optional $ rocq "Type",
  "term">: rocq "Term"]

cofixQual :: TypeDefinition
cofixQual = define "CofixQual" $
  doc "The qualifier following a Rocq cofix expression: an in-term or a with clause" $
  T.union [
  "in">: rocq "Term",
  "with">: rocq "CofixWith"]

cofixWith :: TypeDefinition
cofixWith = define "CofixWith" $
  doc "A with clause listing mutually corecursive cofixpoint bodies" $
  T.record [
  "with">: nonemptyList $ rocq "CofixBody",
  "for">: T.optional $ rocq "Ident"]

comment :: TypeDefinition
comment = define "Comment" $
  doc "A Rocq comment (* ... *)" $
  T.wrap T.string

constructor :: TypeDefinition
constructor = define "Constructor" $
  doc "A constructor in an Inductive definition" $
  T.record [
    "name">: rocq "Ident",
    "binders">: T.list $ rocq "Binder",
    "type">: T.optional $ rocq "Type"]

rocq :: String -> Type
rocq = typeref ns

definition :: TypeDefinition
definition = define "Definition" $
  doc "A Definition or Let command: Definition name binders : type := term." $
  T.record [
    "locality">: T.optional $ rocq "Locality",
    "name">: rocq "Ident",
    "binders">: T.list $ rocq "Binder",
    "type">: T.optional $ rocq "Type",
    "body">: rocq "Term"]

document :: TypeDefinition
document = define "Document" $
  doc "A complete Rocq .v file" $
  T.record [
    "sentences">: T.list $ rocq "Sentence"]

equation :: TypeDefinition
equation = define "Equation" $
  doc "One equation of a Rocq match expression: a list of pattern lists together with the result term" $
  T.record [
  "pattern">: nonemptyList $ nonemptyList $ rocq "Pattern",
  "term">: rocq "Term"]

existentialVariable :: TypeDefinition
existentialVariable = define "ExistentialVariable" $
  doc "A Rocq existential variable reference" $
  T.record [
  "ident">: rocq "Ident",
  "variant">: rocq "ExistentialVariableVariant"]

existentialVariableVariant :: TypeDefinition
existentialVariableVariant = define "ExistentialVariableVariant" $
  doc "The form of a Rocq existential variable reference" $
  T.union [
  "placeholder">: T.unit,
  "inside1">: T.unit,
  "inside2">: T.unit,
  "outside">: T.optional $ rocq "IdentArg"]

fieldIdent :: TypeDefinition
fieldIdent = define "FieldIdent" $
  doc "A field identifier used in a qualified identifier" $
  T.wrap $ rocq "Ident"

fixAnnot :: TypeDefinition
fixAnnot = define "FixAnnot" $
  doc "An annotation on a Rocq fix expression: a structural, well-founded, or measure annotation" $
  T.union [
  "struct">: rocq "Ident",
  "wf">: rocq "FixAnnot_Wf",
  "measure">: rocq "FixAnnot_Measure"]

fixAnnot_Measure :: TypeDefinition
fixAnnot_Measure = define "FixAnnot_Measure" $
  doc "A measure annotation on a Rocq fix expression, used for well-founded recursion by measure" $
  T.record [
  "term">: rocq "OneTerm",
  "ident">: T.optional $ rocq "Ident",
  "term2">: T.optional $ rocq "OneTerm"]

fixAnnot_Wf :: TypeDefinition
fixAnnot_Wf = define "FixAnnot_Wf" $
  doc "A well-founded-relation annotation on a Rocq fix expression" $
  T.record [
  "term">: rocq "OneTerm",
  "ident">: rocq "Ident"]

fixWith :: TypeDefinition
fixWith = define "FixWith" $
  doc "A with clause listing mutually recursive fixpoint declarations" $
  T.record [
  "decls">: nonemptyList $ rocq "Fix_Decl",
  "for">: T.optional $ rocq "Ident"]

fix_ :: TypeDefinition
fix_ = define "Fix" $
  doc "A Rocq fix expression: a fixpoint declaration with an optional qualifier" $
  T.union [
  "decl">: rocq "Fix_Decl",
  "qual">: T.optional $ rocq "Fix_Qual"]

fix_Decl :: TypeDefinition
fix_Decl = define "Fix_Decl" $
  doc "A single fixpoint declaration: an identifier, binders, an optional annotation and type, and a term" $
  T.record [
  "ident">: rocq "Ident",
  "binders">: T.list $ rocq "Binder",
  "annot">: T.optional $ rocq "FixAnnot",
  "type">: T.optional $ rocq "Type",
  "term">: rocq "Term"]

fix_Qual :: TypeDefinition
fix_Qual = define "Fix_Qual" $
  doc "The qualifier following a Rocq fix expression: an in-term or a with clause" $
  T.union [
  "in">: rocq "Term",
  "with">: rocq "FixWith"]

fixpointDefinition :: TypeDefinition
fixpointDefinition = define "FixpointDefinition" $
  doc "A Fixpoint command for recursive definitions" $
  T.record [
    "locality">: T.optional $ rocq "Locality",
    "name">: rocq "Ident",
    "binders">: T.list $ rocq "Binder",
    "annot">: T.optional $ rocq "FixAnnot",
    "type">: T.optional $ rocq "Type",
    "body">: rocq "Term",
    "with">: T.list $ rocq "Fix_Decl"]

forallOrFun :: TypeDefinition
forallOrFun = define "ForallOrFun" $
  doc "A Rocq forall or fun term" $
  T.union [
  "forall">: rocq "Forall",
  "fun">: rocq "Fun"]

forall_ :: TypeDefinition
forall_ = define "Forall" $
  doc "A Rocq forall (dependent product) term: binders together with a body type" $
  T.record [
  "binders">: rocq "OpenBinders",
  "type">: rocq "Type"]

fun :: TypeDefinition
fun = define "Fun" $
  doc "A Rocq fun (lambda abstraction) term: binders together with a body term" $
  T.record [
  "binders">: rocq "OpenBinders",
  "body">: rocq "Term"]

generalizingBinder :: TypeDefinition
generalizingBinder = define "GeneralizingBinder" $
  doc "A Rocq generalizing binder, whose free variables are introduced as explicit or implicit arguments" $
  T.union [
  "explicit">:
    doc "Terms surrounded by `( ) introduce their free variables as explicit arguments" $
    rocq "TypeclassConstraint",

  "implicitMaximallyInserted">:
    doc "Terms surrounded by `{ } introduce their free variables as maximally inserted implicit arguments" $
    rocq "TypeclassConstraint",

  "implicitNonMaximallyInserted">:
    doc "Terms surrounded by `[ ] introduce them as non-maximally inserted implicit arguments" $
    rocq "TypeclassConstraint"]

ident :: TypeDefinition
ident = define "Ident" $
  doc "A Rocq identifier" $
  T.wrap $ rocq "String"

identArg :: TypeDefinition
identArg = define "IdentArg" $
  doc "An identifier argument bound to a term, as used in existential-variable instantiation" $
  T.record [
  "ident">: rocq "Ident",
  "term">: rocq "Term"]

if_ :: TypeDefinition
if_ = define "If" $
  doc "Pattern match on boolean values" $
  T.record [
    "condition">: rocq "Term",
    "returnAs">: T.optional $ rocq "ReturnAs",
    "then">: rocq "Term",
    "else">: rocq "Term"]

implicitBinders :: TypeDefinition
implicitBinders = define "ImplicitBinders" $
  doc "In the context of a function definition, these forms specify that name is an implicit argument." $
  T.union [
    "maximallyInserted">:
      doc "The first form, with curly braces, makes name a maximally inserted implicit argument" $
      rocq "TypeBinders",

    "nonMaximallyInserted">:
      doc "The second form, with square brackets, makes name a non-maximally inserted implicit argument." $
      rocq "TypeBinders"]

importQualification :: TypeDefinition
importQualification = define "ImportQualification" $
  doc "Qualification for Require/Import commands" $
  T.union [
    "import">: T.unit,
    "export">: T.unit]

inductiveBody :: TypeDefinition
inductiveBody = define "InductiveBody" $
  doc "A single body in an Inductive definition (supports mutual induction via 'with')" $
  T.record [
    "name">: rocq "Ident",
    "binders">: T.list $ rocq "Binder",
    "type">: T.optional $ rocq "Type",
    "constructors">: T.list $ rocq "Constructor"]

inductiveDefinition :: TypeDefinition
inductiveDefinition = define "InductiveDefinition" $
  doc "An Inductive or CoInductive definition with one or more mutually inductive bodies" $
  T.record [
    "locality">: T.optional $ rocq "Locality",
    "coinductive">: T.boolean,
    "bodies">: nonemptyList $ rocq "InductiveBody"]

letBinder :: TypeDefinition
letBinder = define "LetBinder" $
  doc "Some constructions allow the binding of a variable to value. This is called a 'let-binder'." $
  T.record [
    "name">: rocq "Name",
    "type">: T.optional $ rocq "Type",
    "term">: rocq "Term"]

letBindings :: TypeDefinition
letBindings = define "LetBindings" $
  doc "The bindings of a Rocq let expression: a named binder or a destructuring pattern" $
  T.union [
  "named">: rocq "LetNamed",
  "destructuring">: rocq "LetDestructuring"]

letDestructuring :: TypeDefinition
letDestructuring = define "LetDestructuring" $
  doc "A destructuring pattern in a Rocq let expression, in one of three grammar variants" $
  T.union [
  "variant1">: rocq "LetDestructuring_Variant1",
  "variant2">: rocq "LetDestructuring_Variant2",
  "variant3">: rocq "LetDestructuring_Variant3"]

letDestructuring_Variant1 :: TypeDefinition
letDestructuring_Variant1 = define "LetDestructuring_Variant1" $
  doc "A let-destructuring binding a list of names, with an optional return-as clause" $
  T.record [
  "names">: T.list $ rocq "Name",
  "returnAs">: T.optional $ rocq "ReturnAs",
  "term">: rocq "Term"]

letDestructuring_Variant2 :: TypeDefinition
letDestructuring_Variant2 = define "LetDestructuring_Variant2" $
  doc "A let-destructuring binding a single pattern, with an optional return type" $
  T.record [
  "pattern">: rocq "Pattern",
  "term">: rocq "Term",
  "return">: T.optional $ rocq "Term100"]

letDestructuring_Variant3 :: TypeDefinition
letDestructuring_Variant3 = define "LetDestructuring_Variant3" $
  doc "A let-destructuring binding a pair of patterns, with a return type" $
  T.record [
  "pattern1">: rocq "Pattern",
  "pattern2">: rocq "Pattern",
  "term">: rocq "Term",
  "return">: rocq "Term100"]

letNamed :: TypeDefinition
letNamed = define "LetNamed" $
  doc "A named let-binder together with any additional binders" $
  T.record [
  "binder">: rocq "LetBinder",
  "binders">: T.list $ rocq "Binder"]

let_ :: TypeDefinition
let_ = define "Let" $
  doc "A let-in definition" $
  T.record [
    "bindings">: rocq "LetBindings",
    "in">: rocq "Term"]

locality :: TypeDefinition
locality = define "Locality" $
  doc "Local or Global qualifier for commands" $
  T.union [
    "local">: T.unit,
    "global">: T.unit]

match :: TypeDefinition
match = define "Match" $
  doc "A Rocq match expression: case items, an optional return clause, and its equations" $
  T.record [
  "caseItems">: nonemptyList $ rocq "CaseItem",
  "return">: T.optional $ rocq "Term100",
  "pipe">: T.boolean,
  "equations">: T.list $ rocq "Equation"]

moduleDefinition :: TypeDefinition
moduleDefinition = define "ModuleDefinition" $
  doc "A Module ... End block" $
  doc "A Module ... End block" $
  T.record [
    "name">: rocq "Ident",
    "sentences">: T.list $ rocq "Sentence"]

name_ :: TypeDefinition
name_ = define "Name" $
  doc "A Rocq name: an optional identifier (absent for the wildcard name)" $
  T.wrap $ T.optional $ rocq "Ident"

natural :: TypeDefinition
natural = define "Natural" $
  doc "A non-negative arbitrary-precision integer" $
  T.wrap T.bigint

naturalArg :: TypeDefinition
naturalArg = define "NaturalArg" $
  doc "A natural-number argument bound to a term, as used in existential-variable instantiation" $
  T.record [
  "natural">: rocq "Natural",
  "term">: rocq "Term"]

normalApplication :: TypeDefinition
normalApplication = define "NormalApplication" $
  doc "A Rocq function application: a head term applied to one or more arguments" $
  T.record [
  "lhs">: rocq "Term1",
  "rhs">: nonemptyList $ rocq "Arg"]

notationDeclaration :: TypeDefinition
notationDeclaration = define "NotationDeclaration" $
  doc "A Notation declaration" $
  T.record [
    "notation">: rocq "String",
    "definition">: rocq "Term",
    "level">: T.optional $ rocq "Natural",
    "associativity">: T.optional T.string]

number :: TypeDefinition
number = define "Number" $
  doc "A Rocq floating-point number literal" $
  T.wrap T.float64

oneTerm :: TypeDefinition
oneTerm = define "OneTerm" $
  doc "A single Rocq term, either an explicit qualified identifier or a lower-precedence term" $
  T.union [
  "explicit">: rocq "QualidAnnotated",
  "term1">: rocq "Term1"]

openBinders :: TypeDefinition
openBinders = define "OpenBinders" $
  doc "The binders of a Rocq forall or fun term: a single typed group or a list of binders" $
  T.union [
  "type">: rocq "TypeBinders",
  "binders">: T.list $ rocq "Binder"]

pattern0 :: TypeDefinition
pattern0 = define "Pattern0" $
  doc "The lowest-precedence Rocq pattern: a qualified identifier, applied pattern, wildcard, parenthesized patterns, or a literal" $
  T.union [
  "qualid">: rocq "Qualid",
  "qualIdAndPattern">: rocq "QualidAndPattern",
  "placeholder">: T.unit,
  "parens">: nonemptyList $ rocq "Pattern",
  "number">: rocq "Number",
  "string">: rocq "String"]

pattern1 :: TypeDefinition
pattern1 = define "Pattern1" $
  doc "A Rocq pattern together with an optional notation scope" $
  T.record [
  "pattern">: rocq "Pattern0",
  "scope">: T.optional $ rocq "ScopeKey"]

pattern10 :: TypeDefinition
pattern10 = define "Pattern10" $
  doc "The highest-precedence Rocq pattern: an as-pattern, applied patterns, or a qualified identifier pattern" $
  T.union [
  "as">: rocq "Pattern10_As",
  "patterns">: rocq "Pattern10_Patterns",
  "qualiid">: rocq "Pattern10_Qualid"]

pattern10_As :: TypeDefinition
pattern10_As = define "Pattern10_As" $
  doc "A Rocq pattern bound to a name via an as-clause" $
  T.record [
  "pattern">: rocq "Pattern1",
  "as">: rocq "Name"]

pattern10_Patterns :: TypeDefinition
pattern10_Patterns = define "Pattern10_Patterns" $
  doc "A Rocq pattern applied to one or more sub-patterns" $
  T.record [
  "pattern">: rocq "Pattern1",
  "patterns">: T.list $ rocq "Pattern1"]

pattern10_Qualid :: TypeDefinition
pattern10_Qualid = define "Pattern10_Qualid" $
  doc "A Rocq pattern matching a qualified identifier applied to sub-patterns" $
  T.record [
  "qualid">: rocq "Qualid",
  "patterns">: T.list $ rocq "Pattern1"]

pattern_ :: TypeDefinition
pattern_ = define "Pattern" $
  doc "A Rocq pattern: an inner pattern with an optional type ascription" $
  T.union [
  "pattern">: rocq "Pattern10",
  "term">: T.optional $ rocq "Term"]

primitiveNotations :: TypeDefinition
primitiveNotations = define "PrimitiveNotations" $
  doc "A Rocq primitive notation literal: a number or a string" $
  T.union [
  "number">: rocq "Number",
  "string">: rocq "String"]

qualid :: TypeDefinition
qualid = define "Qualid" $
  doc "A qualified identifier" $
  T.record [
    "id">: rocq "Ident",
    "fieldIds">: T.list $ rocq "FieldIdent"]

qualidAndPattern :: TypeDefinition
qualidAndPattern = define "QualidAndPattern" $
  doc "A qualified identifier together with a pattern, used in existential-variable and match forms" $
  T.record [
  "qualid">: rocq "Qualid",
  "pattern">: rocq "Pattern"]

qualidAnnotated :: TypeDefinition
qualidAnnotated = define "QualidAnnotated" $
  doc "A qualified identifier with an optional universe annotation" $
  T.record [
  "qualid">: rocq "Qualid",
  "univAnnot">: T.optional $ rocq "UnivAnnot"]

recordBody :: TypeDefinition
recordBody = define "RecordBody" $
  doc "The body of a Record definition" $
  T.record [
    "constructor">: T.optional $ rocq "Ident",
    "fields">: T.list $ rocq "RecordField"]

recordDefinition :: TypeDefinition
recordDefinition = define "RecordDefinition" $
  doc "A Record or Structure definition" $
  T.record [
    "locality">: T.optional $ rocq "Locality",
    "name">: rocq "Ident",
    "binders">: T.list $ rocq "Binder",
    "sort">: T.optional $ rocq "Sort",
    "body">: rocq "RecordBody"]

recordField :: TypeDefinition
recordField = define "RecordField" $
  doc "A field in a Record definition" $
  T.record [
    "name">: rocq "Ident",
    "type">: rocq "Type"]

requireImport :: TypeDefinition
requireImport = define "RequireImport" $
  doc "A Require Import/Export command" $
  T.record [
    "from">: T.optional $ rocq "Qualid",
    "require">: T.boolean,
    "qualification">: T.optional $ rocq "ImportQualification",
    "modules">: nonemptyList $ rocq "Qualid"]

returnAs :: TypeDefinition
returnAs = define "ReturnAs" $
  doc "The return clause of a Rocq match or let, with an optional as-name" $
  T.record [
  "as">: T.optional $ rocq "Name",
  "return">: rocq "Term100"]

scopeKey :: TypeDefinition
scopeKey = define "ScopeKey" $
  doc "The name of a Rocq notation scope" $
  T.wrap $ rocq "Ident"

sectionDefinition :: TypeDefinition
sectionDefinition = define "SectionDefinition" $
  doc "A Section ... End block" $
  T.record [
    "name">: rocq "Ident",
    "sentences">: T.list $ rocq "Sentence"]

sentence :: TypeDefinition
sentence = define "Sentence" $
  doc "A top-level sentence in a Rocq document, optionally preceded by a comment" $
  T.record [
    "comment">: T.optional $ rocq "Comment",
    "content">: rocq "SentenceContent"]

sentenceContent :: TypeDefinition
sentenceContent = define "SentenceContent" $
  doc "The content of a top-level sentence" $
  T.union [
    "axiom">: rocq "AxiomDeclaration",
    "definition">: rocq "Definition",
    "fixpoint">: rocq "FixpointDefinition",
    "inductive">: rocq "InductiveDefinition",
    "module">: rocq "ModuleDefinition",
    "notation">: rocq "NotationDeclaration",
    "record">: rocq "RecordDefinition",
    "requireImport">: rocq "RequireImport",
    "section">: rocq "SectionDefinition",
    "theorem">: rocq "TheoremBody"]

sort :: TypeDefinition
sort = define "Sort" $
  doc "The types of types are called sorts." $
  T.union [
    "set">:
      doc "The sort 𝖲𝖾𝗍 intends to be the type of small sets." T.unit,
    "prop">:
      doc "The sort 𝖯𝗋𝗈𝗉 intends to be the type of logical propositions." T.unit,
    "sProp">:
      doc "The sort 𝖲𝖯𝗋𝗈𝗉 is like 𝖯𝗋𝗈𝗉 but the propositions in 𝖲𝖯𝗋𝗈𝗉 are known to have irrelevant proofs (all proofs are equal)." T.unit,
    "type">: T.unit,
    "typeWithAnyUniverse">: T.unit,
    "typeWithUniverse">: rocq "Universe"]

string_ :: TypeDefinition
string_ = define "String" $
  doc "A Rocq string literal" $
  T.wrap T.string

term :: TypeDefinition
term = define "Term" $
  doc "A Rocq term: the top-level term grammar production, covering all term forms" $
  T.union [
  "forallOrFun">: rocq "ForallOrFun",
  "let">: rocq "Let",
  "if">: rocq "If",
  "fix">: rocq "Fix",
  "cofix">: rocq "Cofix",
  "term100">: rocq "Term100"]

term0 :: TypeDefinition
term0 = define "Term0" $
  doc "A Rocq term at the lowest precedence level, covering atomic and bracketed forms" $
  T.union [
  "qualidAnnotated">: rocq "QualidAnnotated",
  "sort">: rocq "Sort",
  "primitiveNotations">: rocq "PrimitiveNotations",
  "evar">: rocq "ExistentialVariable",
  "match">: rocq "Match",
  "record">: T.unit,
  "generalizing">: T.unit,
  -- 	[| term*; | term : type? |] univ_annot? -- TODO
  "ltac">: T.unit,
  "parens">: rocq "Term"]

term1 :: TypeDefinition
term1 = define "Term1" $
  doc "A Rocq term with optional trailing projection or scope annotations" $
  T.union [
  "projection">: T.unit,
  "scope">: T.unit,
  "term0">: rocq "Term0"]

term10 :: TypeDefinition
term10 = define "Term10" $
  doc "A Rocq term at application precedence: an application or a single term" $
  T.union [
  "application">: rocq "Application",
  "oneTerm">: rocq "OneTerm"]

term100 :: TypeDefinition
term100 = define "Term100" $
  doc "A Rocq term with an optional trailing type cast" $
  T.union [
  "cast">: rocq "TypeCast",
  "term10">: rocq "Term10"]

theoremBody :: TypeDefinition
theoremBody = define "TheoremBody" $
  doc "A Theorem/Lemma/Proposition with a proof term" $
  T.record [
    "kind">: rocq "TheoremKind",
    "name">: rocq "Ident",
    "binders">: T.list $ rocq "Binder",
    "type">: rocq "Type",
    "proof">: rocq "Term"]

theoremKind :: TypeDefinition
theoremKind = define "TheoremKind" $
  doc "The kind of theorem command" $
  T.union [
    "theorem">: T.unit,
    "lemma">: T.unit,
    "proposition">: T.unit,
    "corollary">: T.unit,
    "example">: T.unit]

typeBinders :: TypeDefinition
typeBinders = define "TypeBinders" $
  doc "A group of Rocq binder names sharing a single type annotation" $
  T.record [
  "names">: nonemptyList $ rocq "Name",
  "type">: rocq "Type"]

typeCast :: TypeDefinition
typeCast = define "TypeCast" $
  doc "A Rocq type-cast expression: a term, its ascribed type, and the cast operator used" $
  T.record [
  "term">: rocq "Term10",
  "type">: rocq "Type",
  "operator">: rocq "TypeCastOperator"]

typeCastOperator :: TypeDefinition
typeCastOperator = define "TypeCastOperator" $
  doc "The operator of a Rocq type-cast expression: normal, vm_compute, or native_compute checking" $
  T.union [
  "normal">:
    doc "The expression term10 : type is a type cast expression. It enforces the type of term10 to be type." T.unit,
  "vmCompute">:
    doc "term10 <: type specifies that the virtual machine will be used to type check that term10 has type type (see vm_compute)." T.unit,
  "nativeCompute">:
    doc "term10 <<: type specifies that compilation to OCaml will be used to type check that term10 has type type (see native_compute)." T.unit]

type_ :: TypeDefinition
type_ = define "Type" $
  doc "A Rocq type, represented as a term" $
  T.wrap $ rocq "Term"

typeclassConstraint :: TypeDefinition
typeclassConstraint = define "TypeclassConstraint" $
  doc "A Rocq typeclass constraint binder, with an optional name and a generalizing flag" $
  T.record [
    "name">: T.optional $ rocq "Name",
    "generalizing">: T.boolean,
    "term">: rocq "Term"]

univAnnot :: TypeDefinition
univAnnot = define "UnivAnnot" $
  doc "A universe annotation: a list of universe levels" $
  T.wrap $ T.list $ rocq "UniverseLevel"

universe :: TypeDefinition
universe = define "Universe" $
  doc "A Rocq universe expression: a maximum of universe expressions, or a single universe expression" $
  T.union [
  "max">: nonemptyList $ rocq "Universe_Expr",
  "expr">: rocq "Universe_Expr"]

universeLevel :: TypeDefinition
universeLevel = define "UniverseLevel" $
  doc "A Rocq universe level: Set, Prop, Type, an ignored level, or a qualified identifier" $
  T.union [
  "set">: T.unit,
  "prop">: T.unit,
  "type">: T.unit,
  "ignored">: T.unit,
  "qualid">: rocq "Qualid"]

universeName :: TypeDefinition
universeName = define "UniverseName" $
  doc "The name component of a universe expression: a qualified identifier, Set, or Prop" $
  T.union [
  "qualid">: rocq "Qualid",
  "set">: T.unit,
  "prop">: T.unit]

-- ===========================================================================
-- Vernacular commands (for generating complete .v files)
-- ===========================================================================

universe_Expr :: TypeDefinition
universe_Expr = define "Universe_Expr" $
  doc "A single universe expression: a universe name with an optional offset" $
  T.record [
  "name">: rocq "UniverseName",
  "number">: T.optional $ rocq "Natural"]
