<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / import aliases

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

### import aliases

#### no local-name collision: imports are still aliased (round-trip identity)

```
actual: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"hydra.example.app"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{
        module = packaging.ModuleName{"hydra.core.error.file"},
        package = none⟨packaging.PackageName⟩},
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.core.file"}, package = none⟨packaging.PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.example.app.Thing"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              pair = model.PairType{
                first = model.Type{
                  variable = model.Name{"hydra.core.file.FilePath"}},
                second = model.Type{
                  variable = model.Name{"hydra.core.error.file.FileError"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 3\nmodule hydra.example.app\n\nimport hydra.core.error.file as error.file\nimport hydra.core.file as file\n\ntype Thing = (file.FilePath, error.file.FileError)"
```

#### local-name collision: both sides are aliased, never bare

```
actual: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"hydra.app"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨packaging.PackageName⟩},
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.b"}, package = none⟨packaging.PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.T1"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.a.Foo"}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.T2"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              pair = model.PairType{
                first = model.Type{
                  variable = model.Name{"hydra.a.Foo"}},
                second = model.Type{
                  variable = model.Name{"hydra.b.Foo"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 3\nmodule hydra.app\n\nimport hydra.a as a\nimport hydra.b as b\n\ntype T1 = a.Foo\n\ntype T2 = (a.Foo, b.Foo)"
```

#### three non-colliding dependencies: all three are still aliased

```
actual: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"hydra.app"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.aa"}, package = none⟨packaging.PackageName⟩},
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.bb"}, package = none⟨packaging.PackageName⟩},
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.cc"}, package = none⟨packaging.PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.D1"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              pair = model.PairType{
                first = model.Type{
                  variable = model.Name{"hydra.aa.X"}},
                second = model.Type{
                  variable = model.Name{"hydra.bb.X"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.D2"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              pair = model.PairType{
                first = model.Type{
                  variable = model.Name{"hydra.bb.Y"}},
                second = model.Type{
                  variable = model.Name{"hydra.cc.Y"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.D3"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.aa.X"}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 3\nmodule hydra.app\n\nimport hydra.aa as aa\nimport hydra.bb as bb\nimport hydra.cc as cc\n\ntype D1 = (aa.X, bb.X)\n\ntype D2 = (bb.Y, cc.Y)\n\ntype D3 = aa.X"
```

#### no-collision module round-trips to an identical module (module->print->parse)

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
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"hydra.example.app"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{
            module = packaging.ModuleName{"hydra.core.error.file"},
            package = none⟨packaging.PackageName⟩},
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.core.file"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.example.app.Thing"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  pair = model.PairType{
                    first = model.Type{
                      variable = model.Name{"hydra.core.file.FilePath"}},
                    second = model.Type{
                      variable = model.Name{"hydra.core.error.file.FileError"}}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"hydra.example.app"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = [
            packaging.ModuleDependency{
              module = packaging.ModuleName{"hydra.core.error.file"},
              package = none⟨packaging.PackageName⟩},
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.core.file"}, package = none⟨packaging.PackageName⟩}],
          definitions = [
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.example.app.Thing"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        variable = model.Name{"hydra.core.file.FilePath"}},
                      second = model.Type{
                        variable = model.Name{"hydra.core.error.file.FileError"}}}},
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
            name = packaging.ModuleName{"hydra.example.app"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = [
              packaging.ModuleDependency{
                module = packaging.ModuleName{"hydra.core.error.file"},
                package = none⟨packaging.PackageName⟩},
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.core.file"}, package = none⟨packaging.PackageName⟩}],
            definitions = [
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.example.app.Thing"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      pair = model.PairType{
                        first = model.Type{
                          variable = model.Name{"hydra.core.file.FilePath"}},
                        second = model.Type{
                          variable = model.Name{"hydra.core.error.file.FileError"}}}},
                    constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))]
```

#### collision module round-trips to an identical module (module->print->parse, #805)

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
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"hydra.app"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨packaging.PackageName⟩},
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.b"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.app.T1"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  variable = model.Name{"hydra.a.Foo"}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.app.T2"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  pair = model.PairType{
                    first = model.Type{
                      variable = model.Name{"hydra.a.Foo"}},
                    second = model.Type{
                      variable = model.Name{"hydra.b.Foo"}}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"hydra.app"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = [
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨packaging.PackageName⟩},
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.b"}, package = none⟨packaging.PackageName⟩}],
          definitions = [
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.app.T1"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    variable = model.Name{"hydra.a.Foo"}},
                  constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.app.T2"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        variable = model.Name{"hydra.a.Foo"}},
                      second = model.Type{
                        variable = model.Name{"hydra.b.Foo"}}}},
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
            name = packaging.ModuleName{"hydra.app"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = [
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨packaging.PackageName⟩},
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.b"}, package = none⟨packaging.PackageName⟩}],
            definitions = [
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.app.T1"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      variable = model.Name{"hydra.a.Foo"}},
                    constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.app.T2"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      pair = model.PairType{
                        first = model.Type{
                          variable = model.Name{"hydra.a.Foo"}},
                        second = model.Type{
                          variable = model.Name{"hydra.b.Foo"}}}},
                    constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))]
```

#### a bare variable inside an annotation map payload resolves through the universe (#711/#837)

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
        (packaging.ModuleName{"test.annPayloadDep"}, sets.fromList⟨model.Name⟩ [model.Name{"test.annPayloadDep.Thing"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (packaging.ModuleName{"test.annPayloadUser"}, sets.fromList⟨model.Name⟩ [model.Name{"test.annPayloadUser.impl"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    (print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (packaging.ModuleName{"test.annPayloadDep"}, sets.fromList⟨model.Name⟩ [model.Name{"test.annPayloadDep.Thing"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
          (packaging.ModuleName{"test.annPayloadUser"}, sets.fromList⟨model.Name⟩ [model.Name{"test.annPayloadUser.impl"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      packaging.Module{
        name = packaging.ModuleName{"test.annPayloadUser"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"test.annPayloadDep"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"test.annPayloadUser.impl"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨typing.TermSignature⟩,
              body = model.Term{
                annotated = model.AnnotatedTerm{
                  body = model.Term{
                    variable = model.Name{"test.annPayloadDep.Thing"}},
                  annotation = model.Term{
                    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                        [
                          (model.Term{variable = model.Name{"variable"}}, model.Term{variable = model.Name{"test.annPayloadDep.Thing"}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}))
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"test.annPayloadUser"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = [
            packaging.ModuleDependency{module = packaging.ModuleName{"test.annPayloadDep"}, package = none⟨packaging.PackageName⟩}],
          definitions = [
            packaging.Definition{
              term = packaging.TermDefinition{
                name = model.Name{"test.annPayloadUser.impl"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{
                  annotated = model.AnnotatedTerm{
                    body = model.Term{
                      variable = model.Name{"test.annPayloadDep.Thing"}},
                    annotation = model.Term{
                      map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                          [
                            (model.Term{variable = model.Name{"variable"}}, model.Term{variable = model.Name{"test.annPayloadDep.Thing"}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}),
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
            name = packaging.ModuleName{"test.annPayloadUser"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = [
              packaging.ModuleDependency{module = packaging.ModuleName{"test.annPayloadDep"}, package = none⟨packaging.PackageName⟩}],
            definitions = [
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"test.annPayloadUser.impl"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{
                    annotated = model.AnnotatedTerm{
                      body = model.Term{
                        variable = model.Name{"test.annPayloadDep.Thing"}},
                      annotation = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (model.Term{variable = model.Name{"variable"}}, model.Term{variable = model.Name{"test.annPayloadDep.Thing"}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}))]
```

#### without a collision every import and reference prints bare (#906)

```
actual: print.packaging.moduleDefinitionWith
  (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
    [
      (packaging.ModuleName{"hydra.a"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.a.Foo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
      (packaging.ModuleName{"hydra.c"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.c.Bar"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
  packaging.Module{
    name = packaging.ModuleName{"hydra.app"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨packaging.PackageName⟩},
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.c"}, package = none⟨packaging.PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.T1"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              pair = model.PairType{
                first = model.Type{
                  variable = model.Name{"hydra.a.Foo"}},
                second = model.Type{
                  variable = model.Name{"hydra.c.Bar"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 3\nmodule hydra.app\n\nimport hydra.a\nimport hydra.c\n\ntype T1 = (Foo, Bar)"
```

#### a module with no collisions round-trips through per-reference printing (#906)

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
        (packaging.ModuleName{"hydra.a"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.a.Foo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (packaging.ModuleName{"hydra.c"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.c.Bar"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    (print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (packaging.ModuleName{"hydra.a"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.a.Foo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
          (packaging.ModuleName{"hydra.c"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.c.Bar"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      packaging.Module{
        name = packaging.ModuleName{"hydra.app"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨packaging.PackageName⟩},
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.c"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.app.T1"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  pair = model.PairType{
                    first = model.Type{
                      variable = model.Name{"hydra.a.Foo"}},
                    second = model.Type{
                      variable = model.Name{"hydra.c.Bar"}}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"hydra.app"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = [
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨packaging.PackageName⟩},
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.c"}, package = none⟨packaging.PackageName⟩}],
          definitions = [
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.app.T1"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        variable = model.Name{"hydra.a.Foo"}},
                      second = model.Type{
                        variable = model.Name{"hydra.c.Bar"}}}},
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
            name = packaging.ModuleName{"hydra.app"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = [
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨packaging.PackageName⟩},
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.c"}, package = none⟨packaging.PackageName⟩}],
            definitions = [
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.app.T1"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      pair = model.PairType{
                        first = model.Type{
                          variable = model.Name{"hydra.a.Foo"}},
                        second = model.Type{
                          variable = model.Name{"hydra.c.Bar"}}}},
                    constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))]
```

#### only the ambiguous references carry the alias prefix (#906)

```
actual: print.packaging.moduleDefinitionWith
  (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
    [
      (packaging.ModuleName{"hydra.a"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.a.Foo"}, model.Name{"hydra.a.Solo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
      (packaging.ModuleName{"hydra.b"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.b.Foo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
  packaging.Module{
    name = packaging.ModuleName{"hydra.app"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨packaging.PackageName⟩},
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.b"}, package = none⟨packaging.PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.T1"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.a.Foo"}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.T2"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              pair = model.PairType{
                first = model.Type{
                  variable = model.Name{"hydra.a.Foo"}},
                second = model.Type{
                  variable = model.Name{"hydra.b.Foo"}}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.T3"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.a.Solo"}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 3\nmodule hydra.app\n\nimport hydra.a as a\nimport hydra.b as b\n\ntype T1 = a.Foo\n\ntype T2 = (a.Foo, b.Foo)\n\ntype T3 = Solo"
```

#### a module with colliding and unique imports round-trips through per-reference printing (#906)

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
        (packaging.ModuleName{"hydra.a"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.a.Foo"}, model.Name{"hydra.a.Solo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (packaging.ModuleName{"hydra.b"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.b.Foo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    (print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (packaging.ModuleName{"hydra.a"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.a.Foo"}, model.Name{"hydra.a.Solo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
          (packaging.ModuleName{"hydra.b"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.b.Foo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      packaging.Module{
        name = packaging.ModuleName{"hydra.app"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨packaging.PackageName⟩},
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.b"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.app.T1"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  variable = model.Name{"hydra.a.Foo"}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.app.T2"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  pair = model.PairType{
                    first = model.Type{
                      variable = model.Name{"hydra.a.Foo"}},
                    second = model.Type{
                      variable = model.Name{"hydra.b.Foo"}}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.app.T3"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  variable = model.Name{"hydra.a.Solo"}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"hydra.app"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = [
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨packaging.PackageName⟩},
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.b"}, package = none⟨packaging.PackageName⟩}],
          definitions = [
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.app.T1"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    variable = model.Name{"hydra.a.Foo"}},
                  constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.app.T2"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        variable = model.Name{"hydra.a.Foo"}},
                      second = model.Type{
                        variable = model.Name{"hydra.b.Foo"}}}},
                  constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.app.T3"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    variable = model.Name{"hydra.a.Solo"}},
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
            name = packaging.ModuleName{"hydra.app"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = [
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨packaging.PackageName⟩},
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.b"}, package = none⟨packaging.PackageName⟩}],
            definitions = [
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.app.T1"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      variable = model.Name{"hydra.a.Foo"}},
                    constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.app.T2"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      pair = model.PairType{
                        first = model.Type{
                          variable = model.Name{"hydra.a.Foo"}},
                        second = model.Type{
                          variable = model.Name{"hydra.b.Foo"}}}},
                    constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}},
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.app.T3"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      variable = model.Name{"hydra.a.Solo"}},
                    constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))]
```

#### a hyphenated package name is backtick-escaped in 'from' (#980)

```
actual: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"hydra.app"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{
        module = packaging.ModuleName{"hydra.dep"},
        package = given packaging.PackageName{"hydra-kernel"}}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.T"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.dep.X"}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 3\nmodule hydra.app\n\nimport hydra.dep as dep from `hydra-kernel`\n\ntype T = dep.X"
```

#### a bare package name is not escaped in 'from' (#980)

```
actual: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"hydra.app"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{
        module = packaging.ModuleName{"hydra.dep"},
        package = given packaging.PackageName{"kernel"}}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.T"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.dep.X"}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 3\nmodule hydra.app\n\nimport hydra.dep as dep from kernel\n\ntype T = dep.X"
```

#### a dotted package name is backtick-escaped in 'from' (#980)

```
actual: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"hydra.app"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{
        module = packaging.ModuleName{"hydra.dep"},
        package = given packaging.PackageName{"hydra.kernel"}}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.T"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.dep.X"}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 3\nmodule hydra.app\n\nimport hydra.dep as dep from `hydra.kernel`\n\ntype T = dep.X"
```

#### a hyphenated package name round-trips through 'from' (#980)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"hydra.app"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{
            module = packaging.ModuleName{"hydra.dep"},
            package = given packaging.PackageName{"hydra-kernel"}}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.app.T"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  variable = model.Name{"hydra.dep.X"}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"hydra.app"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{
        module = packaging.ModuleName{"hydra.dep"},
        package = given packaging.PackageName{"hydra-kernel"}}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.T"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.dep.X"}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}
```

#### a dotted package name round-trips through 'from' (#980)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"hydra.app"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{
            module = packaging.ModuleName{"hydra.dep"},
            package = given packaging.PackageName{"hydra.kernel"}}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.app.T"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  variable = model.Name{"hydra.dep.X"}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"hydra.app"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{
        module = packaging.ModuleName{"hydra.dep"},
        package = given packaging.PackageName{"hydra.kernel"}}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.T"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.dep.X"}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}
```
