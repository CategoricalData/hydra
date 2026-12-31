<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / unqualified names

Part of [hydra.core.test.syntax](../syntax.md).

Generated from the kernel test module `hydra.core.test.syntax` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/syntax.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.eithers as eithers
import hydra.core.lib.lists as lists
import hydra.core.lib.literals as literals
import hydra.core.lib.maps as maps
import hydra.core.lib.optionals as optionals
import hydra.core.lib.sets as sets
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.packaging as packaging
import hydra.core.parse.core as core
import hydra.core.parse.packaging as parse.packaging
import hydra.core.parsing as parsing
import hydra.core.paths as paths
import hydra.core.positions as positions
import hydra.core.print.model as print.model
import hydra.core.print.packaging as print.packaging
import hydra.core.test.testTerms as testTerms
import hydra.core.test.testTypes as testTypes
import hydra.core.testing as testing
import hydra.core.typing as typing
```

### unqualified names

#### an UNREFERENCED import's declared name never forces qualification (collision scope = referenced modules only, 2026-11-12)

```
actual: print.packaging.moduleDefinitionWith
  (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
    [
      (
        packaging.ModuleName{"hydra.logic"},
        sets.fromList⟨model.Name⟩
          [model.Name{"hydra.logic.ifElse"}, model.Name{"hydra.logic.and"}, model.Name{"hydra.logic.or"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
      (
        packaging.ModuleName{"hydra.foo"},
        sets.fromList⟨model.Name⟩ [model.Name{"hydra.foo.ifElse"}, model.Name{"hydra.foo.bar"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
  packaging.Module{
    name = packaging.ModuleName{"hydra.example.ambiguous"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.logic"}, package = none⟨packaging.PackageName⟩},
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.foo"}, package = none⟨packaging.PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.example.ambiguous.UsesIfElse"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.logic.ifElse"}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 3\nmodule hydra.example.ambiguous\n\nimport hydra.logic\n\ntype UsesIfElse = ifElse"
```

#### the unreferenced-import case round-trips (module->print->parse with the same universe)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λmod2:packaging.Module. strings.concat
      [
        packaging.ModuleName/ (packaging.Module/name mod2),
        "\n",
        strings.join
          "\n"
          (lists.map⟨packaging.Definition⟩⟨string⟩
            (λd:packaging.Definition. case packaging.Definition d {
                type = λtd:packaging.TypeDefinition. strings.concat
                      [model.Name/ (packaging.TypeDefinition/name td), " = ", print.model.typeScheme (packaging.TypeDefinition/body td)],
                term = λtd:packaging.TermDefinition. strings.concat
                      [model.Name/ (packaging.TermDefinition/name td), " = ", print.model.term (packaging.TermDefinition/body td)],
                primitive = λpd:packaging.PrimitiveDefinition. model.Name/
                      (packaging.PrimitiveDefinition/name pd)})
            (packaging.Module/definitions mod2))])
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (
          packaging.ModuleName{"hydra.logic"},
          sets.fromList⟨model.Name⟩
            [model.Name{"hydra.logic.ifElse"}, model.Name{"hydra.logic.and"}, model.Name{"hydra.logic.or"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (
          packaging.ModuleName{"hydra.foo"},
          sets.fromList⟨model.Name⟩ [model.Name{"hydra.foo.ifElse"}, model.Name{"hydra.foo.bar"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    (print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (
            packaging.ModuleName{"hydra.logic"},
            sets.fromList⟨model.Name⟩
              [model.Name{"hydra.logic.ifElse"}, model.Name{"hydra.logic.and"}, model.Name{"hydra.logic.or"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
          (
            packaging.ModuleName{"hydra.foo"},
            sets.fromList⟨model.Name⟩ [model.Name{"hydra.foo.ifElse"}, model.Name{"hydra.foo.bar"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      packaging.Module{
        name = packaging.ModuleName{"hydra.example.ambiguous"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.logic"}, package = none⟨packaging.PackageName⟩},
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.foo"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.example.ambiguous.UsesIfElse"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  variable = model.Name{"hydra.logic.ifElse"}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"hydra.example.ambiguous"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = [
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.logic"}, package = none⟨packaging.PackageName⟩},
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.foo"}, package = none⟨packaging.PackageName⟩}],
          definitions = [
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.example.ambiguous.UsesIfElse"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    variable = model.Name{"hydra.logic.ifElse"}},
                  constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}),
    "\n",
    strings.join
      "\n"
      (lists.map⟨packaging.Definition⟩⟨string⟩
        (λd:packaging.Definition. case packaging.Definition d {
            type = λtd:packaging.TypeDefinition. strings.concat
                  [model.Name/ (packaging.TypeDefinition/name td), " = ", print.model.typeScheme (packaging.TypeDefinition/body td)],
            term = λtd:packaging.TermDefinition. strings.concat
                  [model.Name/ (packaging.TermDefinition/name td), " = ", print.model.term (packaging.TermDefinition/body td)],
            primitive = λpd:packaging.PrimitiveDefinition. model.Name/
                  (packaging.PrimitiveDefinition/name pd)})
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"hydra.example.ambiguous"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = [
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.logic"}, package = none⟨packaging.PackageName⟩},
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.foo"}, package = none⟨packaging.PackageName⟩}],
            definitions = [
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.example.ambiguous.UsesIfElse"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      variable = model.Name{"hydra.logic.ifElse"}},
                    constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))]
```

#### a cross-module one-field construct over a KNOWN union type name parses as an injection, not a record (#5/#837)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λmod2:packaging.Module. optionals.match⟨packaging.Definition⟩⟨string⟩
      (lists.head⟨packaging.Definition⟩ (packaging.Module/definitions mod2))
      "no-definitions"
      (λd:packaging.Definition. case packaging.Definition d {
          term = λtd:packaging.TermDefinition. case model.Term (packaging.TermDefinition/body td) {
                record = λ_:model.Record. "record",
                inject = λ_:model.Injection. "inject",
                _ = "not-record-or-inject"},
          _ = "not-a-term"}))
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (packaging.ModuleName{"hydra.shapes"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.shapes.Shape"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    (sets.fromList⟨model.Name⟩ [model.Name{"hydra.shapes.Shape"}])
    (print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (packaging.ModuleName{"hydra.shapes"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.shapes.Shape"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      packaging.Module{
        name = packaging.ModuleName{"hydra.example.crossmoduleinject"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.shapes"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.example.crossmoduleinject.makeCircle"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨typing.TermSignature⟩,
              body = model.Term{
                record = model.Record{
                  typeName = model.Name{"hydra.shapes.Shape"},
                  fields = [model.Field{name = model.Name{"circle"}, term = model.Term{`unit`}}]}}}}]}))
expected: "inject"
```

#### a declared-but-unreferenced dependency colliding with a referenced one does not break print->parse->print idempotence (2026-11-12)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λmod2:packaging.Module. print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (
            packaging.ModuleName{"hydra.used"},
            sets.fromList⟨model.Name⟩ [model.Name{"hydra.used.shared"}, model.Name{"hydra.used.other"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
          (
            packaging.ModuleName{"hydra.unreferencedclash"},
            sets.fromList⟨model.Name⟩
              [model.Name{"hydra.unreferencedclash.shared"}, model.Name{"hydra.unreferencedclash.unrelated"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      mod2)
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (
          packaging.ModuleName{"hydra.used"},
          sets.fromList⟨model.Name⟩ [model.Name{"hydra.used.shared"}, model.Name{"hydra.used.other"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (
          packaging.ModuleName{"hydra.unreferencedclash"},
          sets.fromList⟨model.Name⟩
            [model.Name{"hydra.unreferencedclash.shared"}, model.Name{"hydra.unreferencedclash.unrelated"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    (print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (
            packaging.ModuleName{"hydra.used"},
            sets.fromList⟨model.Name⟩ [model.Name{"hydra.used.shared"}, model.Name{"hydra.used.other"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
          (
            packaging.ModuleName{"hydra.unreferencedclash"},
            sets.fromList⟨model.Name⟩
              [model.Name{"hydra.unreferencedclash.shared"}, model.Name{"hydra.unreferencedclash.unrelated"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      packaging.Module{
        name = packaging.ModuleName{"hydra.example.idempotenceclash"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.used"}, package = none⟨packaging.PackageName⟩},
          packaging.ModuleDependency{
            module = packaging.ModuleName{"hydra.unreferencedclash"},
            package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.example.idempotenceclash.UsesShared"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  variable = model.Name{"hydra.used.shared"}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))
expected: print.packaging.moduleDefinitionWith
  (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
    [
      (
        packaging.ModuleName{"hydra.used"},
        sets.fromList⟨model.Name⟩ [model.Name{"hydra.used.shared"}, model.Name{"hydra.used.other"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
      (
        packaging.ModuleName{"hydra.unreferencedclash"},
        sets.fromList⟨model.Name⟩
          [model.Name{"hydra.unreferencedclash.shared"}, model.Name{"hydra.unreferencedclash.unrelated"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
  packaging.Module{
    name = packaging.ModuleName{"hydra.example.idempotenceclash"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.used"}, package = none⟨packaging.PackageName⟩},
      packaging.ModuleDependency{
        module = packaging.ModuleName{"hydra.unreferencedclash"},
        package = none⟨packaging.PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.example.idempotenceclash.UsesShared"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.used.shared"}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}
```

#### an import's local name colliding with the module's OWN definition forces qualification

```
actual: print.packaging.moduleDefinitionWith
  (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
    [
      (
        packaging.ModuleName{"hydra.lib"},
        sets.fromList⟨model.Name⟩ [model.Name{"hydra.lib.Widget"}, model.Name{"hydra.lib.Thing"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
  packaging.Module{
    name = packaging.ModuleName{"hydra.example.ownclash"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.lib"}, package = none⟨packaging.PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.example.ownclash.Widget"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              literal = model.LiteralType{
                `string`}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.example.ownclash.UsesLibWidget"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.lib.Widget"}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 3\nmodule hydra.example.ownclash\n\nimport hydra.lib as lib\n\ntype Widget = string\n\ntype UsesLibWidget = lib.Widget"
```

#### own-definition/import local-name collision round-trips, resolving the bare name to the module's own definition

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λmod2:packaging.Module. strings.concat
      [
        packaging.ModuleName/ (packaging.Module/name mod2),
        "\n",
        strings.join
          "\n"
          (lists.map⟨packaging.Definition⟩⟨string⟩
            (λd:packaging.Definition. case packaging.Definition d {
                type = λtd:packaging.TypeDefinition. strings.concat
                      [model.Name/ (packaging.TypeDefinition/name td), " = ", print.model.typeScheme (packaging.TypeDefinition/body td)],
                term = λtd:packaging.TermDefinition. strings.concat
                      [model.Name/ (packaging.TermDefinition/name td), " = ", print.model.term (packaging.TermDefinition/body td)],
                primitive = λpd:packaging.PrimitiveDefinition. model.Name/
                      (packaging.PrimitiveDefinition/name pd)})
            (packaging.Module/definitions mod2))])
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (
          packaging.ModuleName{"hydra.lib"},
          sets.fromList⟨model.Name⟩ [model.Name{"hydra.lib.Widget"}, model.Name{"hydra.lib.Thing"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    (print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (
            packaging.ModuleName{"hydra.lib"},
            sets.fromList⟨model.Name⟩ [model.Name{"hydra.lib.Widget"}, model.Name{"hydra.lib.Thing"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      packaging.Module{
        name = packaging.ModuleName{"hydra.example.ownclash"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.lib"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.example.ownclash.Widget"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  literal = model.LiteralType{
                    `string`}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.example.ownclash.UsesLibWidget"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  variable = model.Name{"hydra.lib.Widget"}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"hydra.example.ownclash"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.lib"}, package = none⟨packaging.PackageName⟩}],
          definitions = [
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.example.ownclash.Widget"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    literal = model.LiteralType{
                      `string`}},
                  constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.example.ownclash.UsesLibWidget"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    variable = model.Name{"hydra.lib.Widget"}},
                  constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}),
    "\n",
    strings.join
      "\n"
      (lists.map⟨packaging.Definition⟩⟨string⟩
        (λd:packaging.Definition. case packaging.Definition d {
            type = λtd:packaging.TypeDefinition. strings.concat
                  [model.Name/ (packaging.TypeDefinition/name td), " = ", print.model.typeScheme (packaging.TypeDefinition/body td)],
            term = λtd:packaging.TermDefinition. strings.concat
                  [model.Name/ (packaging.TermDefinition/name td), " = ", print.model.term (packaging.TermDefinition/body td)],
            primitive = λpd:packaging.PrimitiveDefinition. model.Name/
                  (packaging.PrimitiveDefinition/name pd)})
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"hydra.example.ownclash"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.lib"}, package = none⟨packaging.PackageName⟩}],
            definitions = [
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.example.ownclash.Widget"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.example.ownclash.UsesLibWidget"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      variable = model.Name{"hydra.lib.Widget"}},
                    constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))]
```

#### a same-local-name module that is NOT imported does not block bareness (scoped collision check)

```
actual: print.packaging.moduleDefinitionWith
  (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
    [
      (
        packaging.ModuleName{"hydra.logic"},
        sets.fromList⟨model.Name⟩
          [model.Name{"hydra.logic.ifElse"}, model.Name{"hydra.logic.and"}, model.Name{"hydra.logic.or"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
      (
        packaging.ModuleName{"hydra.unrelated"},
        sets.fromList⟨model.Name⟩ [model.Name{"hydra.unrelated.ifElse"}, model.Name{"hydra.unrelated.somethingElse"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
  packaging.Module{
    name = packaging.ModuleName{"hydra.example.unimported"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.logic"}, package = none⟨packaging.PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.example.unimported.UsesIfElse"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.logic.ifElse"}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 3\nmodule hydra.example.unimported\n\nimport hydra.logic\n\ntype UsesIfElse = ifElse"
```

#### scoped-collision bare module round-trips (module->print->parse with the same universe)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λmod2:packaging.Module. strings.concat
      [
        packaging.ModuleName/ (packaging.Module/name mod2),
        "\n",
        strings.join
          "\n"
          (lists.map⟨packaging.Definition⟩⟨string⟩
            (λd:packaging.Definition. case packaging.Definition d {
                type = λtd:packaging.TypeDefinition. strings.concat
                      [model.Name/ (packaging.TypeDefinition/name td), " = ", print.model.typeScheme (packaging.TypeDefinition/body td)],
                term = λtd:packaging.TermDefinition. strings.concat
                      [model.Name/ (packaging.TermDefinition/name td), " = ", print.model.term (packaging.TermDefinition/body td)],
                primitive = λpd:packaging.PrimitiveDefinition. model.Name/
                      (packaging.PrimitiveDefinition/name pd)})
            (packaging.Module/definitions mod2))])
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (
          packaging.ModuleName{"hydra.logic"},
          sets.fromList⟨model.Name⟩
            [model.Name{"hydra.logic.ifElse"}, model.Name{"hydra.logic.and"}, model.Name{"hydra.logic.or"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (
          packaging.ModuleName{"hydra.unrelated"},
          sets.fromList⟨model.Name⟩ [model.Name{"hydra.unrelated.ifElse"}, model.Name{"hydra.unrelated.somethingElse"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    (print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (
            packaging.ModuleName{"hydra.logic"},
            sets.fromList⟨model.Name⟩
              [model.Name{"hydra.logic.ifElse"}, model.Name{"hydra.logic.and"}, model.Name{"hydra.logic.or"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
          (
            packaging.ModuleName{"hydra.unrelated"},
            sets.fromList⟨model.Name⟩ [model.Name{"hydra.unrelated.ifElse"}, model.Name{"hydra.unrelated.somethingElse"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      packaging.Module{
        name = packaging.ModuleName{"hydra.example.unimported"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.logic"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.example.unimported.UsesIfElse"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  variable = model.Name{"hydra.logic.ifElse"}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"hydra.example.unimported"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.logic"}, package = none⟨packaging.PackageName⟩}],
          definitions = [
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.example.unimported.UsesIfElse"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    variable = model.Name{"hydra.logic.ifElse"}},
                  constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}),
    "\n",
    strings.join
      "\n"
      (lists.map⟨packaging.Definition⟩⟨string⟩
        (λd:packaging.Definition. case packaging.Definition d {
            type = λtd:packaging.TypeDefinition. strings.concat
                  [model.Name/ (packaging.TypeDefinition/name td), " = ", print.model.typeScheme (packaging.TypeDefinition/body td)],
            term = λtd:packaging.TermDefinition. strings.concat
                  [model.Name/ (packaging.TermDefinition/name td), " = ", print.model.term (packaging.TermDefinition/body td)],
            primitive = λpd:packaging.PrimitiveDefinition. model.Name/
                  (packaging.PrimitiveDefinition/name pd)})
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"hydra.example.unimported"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.logic"}, package = none⟨packaging.PackageName⟩}],
            definitions = [
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.example.unimported.UsesIfElse"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      variable = model.Name{"hydra.logic.ifElse"}},
                    constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))]
```
