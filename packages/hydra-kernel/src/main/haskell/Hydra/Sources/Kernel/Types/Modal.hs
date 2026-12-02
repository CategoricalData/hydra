module Hydra.Sources.Kernel.Types.Modal where

-- Standard type-level kernel imports
import           Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Dsl.Annotations (doc)
import           Hydra.Core.Overlay.Haskell.Bootstrap
import           Hydra.Core.Overlay.Haskell.Dsl.Types ((>:), (@@), (~>))
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types as T
import qualified Hydra.Sources.Kernel.Types.Core as Core
import qualified Hydra.Sources.Kernel.Types.Graph as Graph


ns :: ModuleName
ns = ModuleName "hydra.core.modal"

define :: String -> Type -> TypeDefinition
define = defineType ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = (DefinitionType <$> definitions),
            moduleDependencies = unqualifiedDep <$> [Core.ns, Graph.ns],
            moduleMetadata = descriptionMetadata (Just "A model for modally qualified assertions over typed graphs")}
  where
    definitions = [
      assertion,
      envelope,
      equation,
      fiber,
      fragment,
      frameCondition,
      modality,
      modeTheory,
      rule,
      ruleParameter,
      statement,
      store,
      world]

assertion :: TypeDefinition
assertion = define "Assertion" $
  doc "A statement together with a stable identifier and annotations" $
  T.record [
    "name">:
      doc "A stable identifier; other assertions may refer to it (hearsay, warrant, retraction)"
      Core.name,
    "statement">:
      doc "The asserted statement"
      statement,
    "annotation">:
      doc "A map term, as in AnnotatedTerm: evidence, mode, basis, capture time, confidence"
      Core.term]

envelope :: TypeDefinition
envelope = define "Envelope" $
  doc "A modal operator applied to a statement. Variables in the body are scoped to the world which the envelope denotes." $
  T.record [
    "modality">:
      doc "The name of a Modality declared in the mode theory"
      Core.name,
    "index">:
      doc "The index of the modality; required if and only if the modality is indexed" $
      T.optional Core.term,
    "body">:
      doc "The qualified statement"
      statement]

equation :: TypeDefinition
equation = define "Equation" $
  doc "An equation between two terms of the data fragment, solved by unification rather than tested" $
  T.record [
    "left">:
      doc "The left-hand side of the equation"
      Core.term,
    "right">:
      doc "The right-hand side of the equation"
      Core.term]

fiber :: TypeDefinition
fiber = define "Fiber" $
  doc "The projection of a store to a single world: the bound terms at that world, and its unresolved nulls" $
  T.record [
    "world">:
      doc "The world of the fiber"
      world,
    "graph">:
      doc "The bound terms at that world"
      Graph.graph,
    "nulls">:
      doc "The unresolved variables of this fiber; each is an obligation" $
      T.set Core.name]

fragment :: TypeDefinition
fragment = define "Fragment" $
  doc "A set of bindings, some of whose free variables are nulls (typed unknowns) rather than references" $
  T.record [
    "bindings">:
      doc "The bindings of the fragment, e.g. ford := record(Person){name = \"Ford Prefect\", birthPlace = v0}" $
      T.list Core.binding,
    "nulls">:
      doc "The free variables of the bindings which are unknowns. Globally unique; scoped to the world of the enclosing envelope." $
      T.set Core.name]

frameCondition :: TypeDefinition
frameCondition = define "FrameCondition" $
  doc "A frame condition on the accessibility relation of a modality (the Sahlqvist menu: T, D, 4, B, 5)" $
  T.union [
    "reflexive">:
      doc "Reflexive (T)" $
      T.unit,
    "serial">:
      doc "Serial (D)" $
      T.unit,
    "transitive">:
      doc "Transitive (4)" $
      T.unit,
    "symmetric">:
      doc "Symmetric (B)" $
      T.unit,
    "euclidean">:
      doc "Euclidean (5)" $
      T.unit]

modality :: TypeDefinition
modality = define "Modality" $
  doc "A modality, declared by an application as data. No frame conditions means K; S4 is {reflexive, transitive}; KD45 is {serial, transitive, euclidean}." $
  T.record [
    "name">:
      doc "The name by which envelopes and rules refer to the modality, e.g. knows, obligatory, during, at"
      Core.name,
    "frameConditions">:
      doc "The frame conditions of the modality" $
      T.set frameCondition,
    "index">:
      doc "The index type, if any: an agent for knows, a time type for during, a place type for at" $
      T.optional Core.type_,
    "accessibility">:
      doc "A schema record type realizing the accessibility relation (e.g. PartOf), if it is explicit rather than implicit" $
      T.optional Core.name]

modeTheory :: TypeDefinition
modeTheory = define "ModeTheory" $
  doc "The logic of an application: its modalities, and the rules relating them" $
  T.record [
    "modalities">:
      doc "The declared modalities" $
      T.list modality,
    "rules">:
      doc "The rules, including bridge rules between modalities" $
      T.list rule]

rule :: TypeDefinition
rule = define "Rule" $
  doc "A tuple-generating dependency; with only equations in the consequent, an equality-generating dependency" $
  T.record [
    "name">:
      doc "The name of the rule"
      Core.name,
    "parameters">:
      doc "The pattern variables; consequent-only variables are existential and become fresh nulls on firing" $
      T.list ruleParameter,
    "antecedent">:
      doc "The condition under which the rule fires"
      statement,
    "consequent">:
      doc "The statement produced; equations only for an EGD, a different envelope for a bridge rule"
      statement,
    "defeasible">:
      doc "Whether the rule is defeasible, i.e. its consequence is stored as a claim rather than applied unconditionally"
      T.boolean]

ruleParameter :: TypeDefinition
ruleParameter = define "RuleParameter" $
  doc "A typed pattern variable of a rule" $
  T.record [
    "name">:
      doc "The name of the variable"
      Core.name,
    "type">:
      doc "The type of the variable; a parameter of type Statement is schematic"
      Core.type_]

statement :: TypeDefinition
statement = define "Statement" $
  doc "A statement in the object-level logic. Terms are restricted to the data fragment of Term." $
  T.union [
    "fragment">:
      doc "A partial or complete set of bindings"
      fragment,
    "conjunction">:
      doc "All of the statements hold" $
      T.list statement,
    "disjunction">:
      doc "Store policy: opaque unless a rule case-splits on it" $
      T.list statement,
    "negation">:
      doc "Store policy: admitted only under a modality"
      statement,
    "equation">:
      doc "An equation, solved by unification"
      equation,
    "modal">:
      doc "A modally qualified statement"
      envelope]

store :: TypeDefinition
store = define "Store" $
  doc "A set of assertions over one shared schema, with the application's mode theory" $
  T.record [
    "schema">:
      doc "The schema, shared by every world" $
      T.map Core.name Core.typeScheme,
    "modeTheory">:
      doc "The modalities and rules of the application"
      modeTheory,
    "assertions">:
      doc "The assertions" $
      T.list assertion]

world :: TypeDefinition
world = define "World" $
  doc "A world: an assignment of terms to modality names, e.g. {knows = alice, during = 1946}. The ground world is the empty map." $
  T.wrap $ T.map Core.name Core.term
