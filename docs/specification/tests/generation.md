<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.generation

Generated from the kernel test module `hydra.core.test.generation` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/generation.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.codegen as codegen
import hydra.core.lib.eithers as eithers
import hydra.core.lib.lists as lists
import hydra.core.lib.maps as maps
import hydra.core.lib.optionals as optionals
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.packaging as packaging
import hydra.core.print.markdown as markdown
import hydra.core.print.model as print.model
import hydra.core.scoping as scoping
import hydra.core.test.testGraph as testGraph
import hydra.core.testing as testing
```

## generation

### generateModuleDoc

#### generateModuleDoc renders a documented term definition's doc string and signature

```
actual: markdown.document
  (codegen.generateModuleDoc
    packaging.Module{
      name = packaging.ModuleName{"hydra.testInput.doc"},
      metadata = none⟨packaging.EntityMetadata⟩,
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.testInput.doc.identity"},
            metadata = given packaging.EntityMetadata{
                description = given "The identity function",
                comments = []⟨string⟩,
                seeAlso = []⟨packaging.EntityReference⟩,
                lifecycle = none⟨packaging.LifecycleInfo⟩,
                provisions = []⟨packaging.Provision⟩},
            signature = given (scoping.typeSchemeToTermSignature
                model.TypeScheme{
                  variables = [model.Name{"a"}],
                  body = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        variable = model.Name{"a"}},
                      codomain = model.Type{
                        variable = model.Name{"a"}}}},
                  constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}),
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}}]})
expected: "# hydra.testInput.doc\n\n## identity\n\nThe identity function\n\n`term identity : ∀a. a → a`\n\n**Parameters**\n\n- `arg0` (`a`)\n\n**Returns** `a`"
```

#### generateModuleDoc renders multiple definitions as separate sections in declaration order

```
actual: markdown.document
  (codegen.generateModuleDoc
    packaging.Module{
      name = packaging.ModuleName{"hydra.testInput.doc"},
      metadata = none⟨packaging.EntityMetadata⟩,
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.testInput.doc.identity"},
            metadata = given packaging.EntityMetadata{
                description = given "The identity function",
                comments = []⟨string⟩,
                seeAlso = []⟨packaging.EntityReference⟩,
                lifecycle = none⟨packaging.LifecycleInfo⟩,
                provisions = []⟨packaging.Provision⟩},
            signature = given (scoping.typeSchemeToTermSignature
                model.TypeScheme{
                  variables = [model.Name{"a"}],
                  body = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        variable = model.Name{"a"}},
                      codomain = model.Type{
                        variable = model.Name{"a"}}}},
                  constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}),
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}},
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.testInput.doc.identity2"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = given (scoping.typeSchemeToTermSignature
                model.TypeScheme{
                  variables = [model.Name{"a"}],
                  body = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        variable = model.Name{"a"}},
                      codomain = model.Type{
                        variable = model.Name{"a"}}}},
                  constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}),
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}}]})
expected: "# hydra.testInput.doc\n\n## identity\n\nThe identity function\n\n`term identity : ∀a. a → a`\n\n**Parameters**\n\n- `arg0` (`a`)\n\n**Returns** `a`\n\n## identity2\n\n*(undocumented)*\n\n`term identity2 : ∀a. a → a`\n\n**Parameters**\n\n- `arg0` (`a`)\n\n**Returns** `a`"
```

#### generateModuleDoc renders a primitive's monomorphic signature (no forall clause) and its provision

```
actual: markdown.document
  (codegen.generateModuleDoc
    packaging.Module{
      name = packaging.ModuleName{"hydra.testInput.prim"},
      metadata = none⟨packaging.EntityMetadata⟩,
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          primitive = packaging.PrimitiveDefinition{
            name = model.Name{"hydra.testInput.prim.example"},
            metadata = given packaging.EntityMetadata{
                description = given "A trivial constant primitive",
                comments = []⟨string⟩,
                seeAlso = []⟨packaging.EntityReference⟩,
                lifecycle = none⟨packaging.LifecycleInfo⟩,
                provisions = [
                  packaging.Provision{
                    name = model.Name{"hydra.testInput.prim.example.constantValue"},
                    kind = packaging.ProvisionKind{requirement},
                    statement = "This primitive always returns the same string value."}]},
            signature = scoping.typeSchemeToTermSignature
                model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    literal = model.LiteralType{
                      `string`}},
                  constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩},
            isPure = true,
            isTotal = true,
            defaultImplementation = none⟨model.Term⟩}}]})
expected: "# hydra.testInput.prim\n\n## example\n\nA trivial constant primitive\n\n`primitive example : string`\n\n**[HYDRA-TEST-INPUT-PRIM-EXAMPLE-CONSTANT-VALUE] (requirement)** This primitive always returns the same string value."
```

#### generateModuleDoc renders a type definition's body directly, with no Optional unwrap

```
actual: markdown.document
  (codegen.generateModuleDoc
    packaging.Module{
      name = packaging.ModuleName{"hydra.testInput.typ"},
      metadata = none⟨packaging.EntityMetadata⟩,
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          type = packaging.TypeDefinition{
            name = model.Name{"hydra.testInput.typ.Example"},
            metadata = given packaging.EntityMetadata{
                description = given "A type alias for string",
                comments = []⟨string⟩,
                seeAlso = []⟨packaging.EntityReference⟩,
                lifecycle = none⟨packaging.LifecycleInfo⟩,
                provisions = []⟨packaging.Provision⟩},
            body = model.TypeScheme{
              variables = []⟨model.Name⟩,
              body = model.Type{
                literal = model.LiteralType{
                  `string`}},
              constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]})
expected: "# hydra.testInput.typ\n\n## Example\n\nA type alias for string\n\n`string`"
```

#### generateModuleDoc renders the undocumented-marker placeholder when metadata is absent

```
actual: markdown.document
  (codegen.generateModuleDoc
    packaging.Module{
      name = packaging.ModuleName{"hydra.testInput.undoc"},
      metadata = none⟨packaging.EntityMetadata⟩,
      dependencies = []⟨packaging.ModuleDependency⟩,
      definitions = [
        packaging.Definition{
          term = packaging.TermDefinition{
            name = model.Name{"hydra.testInput.undoc.identity"},
            metadata = none⟨packaging.EntityMetadata⟩,
            signature = given (scoping.typeSchemeToTermSignature
                model.TypeScheme{
                  variables = [model.Name{"a"}],
                  body = model.Type{
                    function = model.FunctionType{
                      domain = model.Type{
                        variable = model.Name{"a"}},
                      codomain = model.Type{
                        variable = model.Name{"a"}}}},
                  constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}),
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}}]})
expected: "# hydra.testInput.undoc\n\n## identity\n\n*(undocumented)*\n\n`term identity : ∀a. a → a`\n\n**Parameters**\n\n- `arg0` (`a`)\n\n**Returns** `a`"
```

### inferModulesGiven

#### incremental inference of subset matches full inference

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨list packaging.Module⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λms:list packaging.Module. strings.concat
      (lists.map⟨packaging.Module⟩⟨string⟩
        (λm:packaging.Module. strings.concat
            (lists.map⟨packaging.Definition⟩⟨string⟩
              (λd:packaging.Definition. case packaging.Definition d {
                  type = λtd:packaging.TypeDefinition. "",
                  term = λtd:packaging.TermDefinition. strings.concat
                        [
                          model.Name/ (packaging.TermDefinition/name td),
                          " :: ",
                          optionals.match⟨model.TypeScheme⟩⟨string⟩
                            (optionals.map⟨hydra.core.typing.TermSignature⟩⟨model.TypeScheme⟩
                              scoping.termSignatureToTypeScheme
                              (packaging.TermDefinition/signature td))
                            "<no scheme>"
                            (λts:model.TypeScheme. print.model.typeScheme ts),
                          " = ",
                          print.model.term (packaging.TermDefinition/body td),
                          "\n"],
                  primitive = λpd:packaging.PrimitiveDefinition. strings.concat
                        [model.Name/ (packaging.PrimitiveDefinition/name pd), " :: <primitive>\n"]})
              (packaging.Module/definitions m)))
        ms))
  (codegen.inferModulesGiven
    testGraph.testContext
    testGraph.testGraph
    [
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.a"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.a.idA"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = given (scoping.typeSchemeToTermSignature
                  model.TypeScheme{
                    variables = [model.Name{"a"}],
                    body = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"a"}},
                        codomain = model.Type{
                          variable = model.Name{"a"}}}},
                    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}),
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}}]},
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.b"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.testInput.a"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.b.useId"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨hydra.core.typing.TermSignature⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.testInput.a.idA"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}}}}]}]
    [
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.b"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.testInput.a"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.b.useId"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨hydra.core.typing.TermSignature⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.testInput.a.idA"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}}}}]}])
expected: eithers.either⟨hydra.core.errors.Error⟩⟨list packaging.Module⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λms:list packaging.Module. strings.concat
      (lists.map⟨packaging.Module⟩⟨string⟩
        (λm:packaging.Module. strings.concat
            (lists.map⟨packaging.Definition⟩⟨string⟩
              (λd:packaging.Definition. case packaging.Definition d {
                  type = λtd:packaging.TypeDefinition. "",
                  term = λtd:packaging.TermDefinition. strings.concat
                        [
                          model.Name/ (packaging.TermDefinition/name td),
                          " :: ",
                          optionals.match⟨model.TypeScheme⟩⟨string⟩
                            (optionals.map⟨hydra.core.typing.TermSignature⟩⟨model.TypeScheme⟩
                              scoping.termSignatureToTypeScheme
                              (packaging.TermDefinition/signature td))
                            "<no scheme>"
                            (λts:model.TypeScheme. print.model.typeScheme ts),
                          " = ",
                          print.model.term (packaging.TermDefinition/body td),
                          "\n"],
                  primitive = λpd:packaging.PrimitiveDefinition. strings.concat
                        [model.Name/ (packaging.PrimitiveDefinition/name pd), " :: <primitive>\n"]})
              (packaging.Module/definitions m)))
        ms))
  (codegen.inferModules
    testGraph.testContext
    testGraph.testGraph
    [
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.a"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.a.idA"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = given (scoping.typeSchemeToTermSignature
                  model.TypeScheme{
                    variables = [model.Name{"a"}],
                    body = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"a"}},
                        codomain = model.Type{
                          variable = model.Name{"a"}}}},
                    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}),
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}}]},
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.b"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.testInput.a"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.b.useId"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨hydra.core.typing.TermSignature⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.testInput.a.idA"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}}}}]}]
    [
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.b"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.testInput.a"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.b.useId"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨hydra.core.typing.TermSignature⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.testInput.a.idA"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}}}}]}])
```

#### incremental inference of full universe matches full inference

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨list packaging.Module⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λms:list packaging.Module. strings.concat
      (lists.map⟨packaging.Module⟩⟨string⟩
        (λm:packaging.Module. strings.concat
            (lists.map⟨packaging.Definition⟩⟨string⟩
              (λd:packaging.Definition. case packaging.Definition d {
                  type = λtd:packaging.TypeDefinition. "",
                  term = λtd:packaging.TermDefinition. strings.concat
                        [
                          model.Name/ (packaging.TermDefinition/name td),
                          " :: ",
                          optionals.match⟨model.TypeScheme⟩⟨string⟩
                            (optionals.map⟨hydra.core.typing.TermSignature⟩⟨model.TypeScheme⟩
                              scoping.termSignatureToTypeScheme
                              (packaging.TermDefinition/signature td))
                            "<no scheme>"
                            (λts:model.TypeScheme. print.model.typeScheme ts),
                          " = ",
                          print.model.term (packaging.TermDefinition/body td),
                          "\n"],
                  primitive = λpd:packaging.PrimitiveDefinition. strings.concat
                        [model.Name/ (packaging.PrimitiveDefinition/name pd), " :: <primitive>\n"]})
              (packaging.Module/definitions m)))
        ms))
  (codegen.inferModulesGiven
    testGraph.testContext
    testGraph.testGraph
    [
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.a"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.a.idA"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = given (scoping.typeSchemeToTermSignature
                  model.TypeScheme{
                    variables = [model.Name{"a"}],
                    body = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"a"}},
                        codomain = model.Type{
                          variable = model.Name{"a"}}}},
                    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}),
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}}]},
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.b"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.testInput.a"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.b.useId"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨hydra.core.typing.TermSignature⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.testInput.a.idA"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}}}}]}]
    [
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.a"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.a.idA"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = given (scoping.typeSchemeToTermSignature
                  model.TypeScheme{
                    variables = [model.Name{"a"}],
                    body = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"a"}},
                        codomain = model.Type{
                          variable = model.Name{"a"}}}},
                    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}),
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}}]},
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.b"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.testInput.a"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.b.useId"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨hydra.core.typing.TermSignature⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.testInput.a.idA"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}}}}]}])
expected: eithers.either⟨hydra.core.errors.Error⟩⟨list packaging.Module⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λms:list packaging.Module. strings.concat
      (lists.map⟨packaging.Module⟩⟨string⟩
        (λm:packaging.Module. strings.concat
            (lists.map⟨packaging.Definition⟩⟨string⟩
              (λd:packaging.Definition. case packaging.Definition d {
                  type = λtd:packaging.TypeDefinition. "",
                  term = λtd:packaging.TermDefinition. strings.concat
                        [
                          model.Name/ (packaging.TermDefinition/name td),
                          " :: ",
                          optionals.match⟨model.TypeScheme⟩⟨string⟩
                            (optionals.map⟨hydra.core.typing.TermSignature⟩⟨model.TypeScheme⟩
                              scoping.termSignatureToTypeScheme
                              (packaging.TermDefinition/signature td))
                            "<no scheme>"
                            (λts:model.TypeScheme. print.model.typeScheme ts),
                          " = ",
                          print.model.term (packaging.TermDefinition/body td),
                          "\n"],
                  primitive = λpd:packaging.PrimitiveDefinition. strings.concat
                        [model.Name/ (packaging.PrimitiveDefinition/name pd), " :: <primitive>\n"]})
              (packaging.Module/definitions m)))
        ms))
  (codegen.inferModules
    testGraph.testContext
    testGraph.testGraph
    [
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.a"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.a.idA"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = given (scoping.typeSchemeToTermSignature
                  model.TypeScheme{
                    variables = [model.Name{"a"}],
                    body = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"a"}},
                        codomain = model.Type{
                          variable = model.Name{"a"}}}},
                    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}),
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}}]},
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.b"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.testInput.a"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.b.useId"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨hydra.core.typing.TermSignature⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.testInput.a.idA"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}}}}]}]
    [
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.a"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.a.idA"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = given (scoping.typeSchemeToTermSignature
                  model.TypeScheme{
                    variables = [model.Name{"a"}],
                    body = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"a"}},
                        codomain = model.Type{
                          variable = model.Name{"a"}}}},
                    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}),
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}}]},
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.b"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.testInput.a"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.b.useId"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨hydra.core.typing.TermSignature⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.testInput.a.idA"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}}}}]}])
```

#### incremental inference uses cached scheme verbatim on vacuous-quantifier universe

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨list packaging.Module⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λms:list packaging.Module. strings.concat
      (lists.map⟨packaging.Module⟩⟨string⟩
        (λm:packaging.Module. strings.concat
            (lists.map⟨packaging.Definition⟩⟨string⟩
              (λd:packaging.Definition. case packaging.Definition d {
                  type = λtd:packaging.TypeDefinition. "",
                  term = λtd:packaging.TermDefinition. strings.concat
                        [
                          model.Name/ (packaging.TermDefinition/name td),
                          " :: ",
                          optionals.match⟨model.TypeScheme⟩⟨string⟩
                            (optionals.map⟨hydra.core.typing.TermSignature⟩⟨model.TypeScheme⟩
                              scoping.termSignatureToTypeScheme
                              (packaging.TermDefinition/signature td))
                            "<no scheme>"
                            (λts:model.TypeScheme. print.model.typeScheme ts),
                          " = ",
                          print.model.term (packaging.TermDefinition/body td),
                          "\n"],
                  primitive = λpd:packaging.PrimitiveDefinition. strings.concat
                        [model.Name/ (packaging.PrimitiveDefinition/name pd), " :: <primitive>\n"]})
              (packaging.Module/definitions m)))
        ms))
  (codegen.inferModulesGiven
    testGraph.testContext
    testGraph.testGraph
    [
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.v"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.v.funky"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = given (scoping.typeSchemeToTermSignature
                  model.TypeScheme{
                    variables = [model.Name{"t0"}, model.Name{"t1"}, model.Name{"t2"}],
                    body = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"t0"}},
                        codomain = model.Type{
                          function = model.FunctionType{
                            domain = model.Type{
                              variable = model.Name{"t1"}},
                            codomain = model.Type{
                              function = model.FunctionType{
                                domain = model.Type{
                                  variable = model.Name{"t2"}},
                                codomain = model.Type{
                                  variable = model.Name{"t2"}}}}}}}},
                    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}),
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"y"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"z"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{
                            variable = model.Name{"z"}}}}}}}}}}]},
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.w"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.testInput.v"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.w.useFunky"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨hydra.core.typing.TermSignature⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    application = model.Application{
                      function = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"hydra.testInput.v.funky"}},
                          argument = model.Term{
                            literal = model.Literal{
                              string = "foo"}}}},
                      argument = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 7:int32}}}}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 100:int32}}}}}}}]}]
    [
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.w"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.testInput.v"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.w.useFunky"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨hydra.core.typing.TermSignature⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    application = model.Application{
                      function = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"hydra.testInput.v.funky"}},
                          argument = model.Term{
                            literal = model.Literal{
                              string = "foo"}}}},
                      argument = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 7:int32}}}}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 100:int32}}}}}}}]}])
expected: "hydra.testInput.w.useFunky :: int32 = hydra.testInput.v.funky⟨string⟩⟨int32⟩⟨int32⟩ \"foo\" 7:int32 100:int32\n"
```

#### inferModulesGiven infers a target module that is absent from universeMods, instead of dropping its term definitions

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨list packaging.Module⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λms:list packaging.Module. strings.concat
      (lists.map⟨packaging.Module⟩⟨string⟩
        (λm:packaging.Module. strings.concat
            (lists.map⟨packaging.Definition⟩⟨string⟩
              (λd:packaging.Definition. case packaging.Definition d {
                  type = λtd:packaging.TypeDefinition. "",
                  term = λtd:packaging.TermDefinition. strings.concat
                        [
                          model.Name/ (packaging.TermDefinition/name td),
                          " :: ",
                          optionals.match⟨model.TypeScheme⟩⟨string⟩
                            (optionals.map⟨hydra.core.typing.TermSignature⟩⟨model.TypeScheme⟩
                              scoping.termSignatureToTypeScheme
                              (packaging.TermDefinition/signature td))
                            "<no scheme>"
                            (λts:model.TypeScheme. print.model.typeScheme ts),
                          " = ",
                          print.model.term (packaging.TermDefinition/body td),
                          "\n"],
                  primitive = λpd:packaging.PrimitiveDefinition. strings.concat
                        [model.Name/ (packaging.PrimitiveDefinition/name pd), " :: <primitive>\n"]})
              (packaging.Module/definitions m)))
        ms))
  (codegen.inferModulesGiven
    testGraph.testContext
    testGraph.testGraph
    []⟨packaging.Module⟩
    [
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.a"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.a.idA"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = given (scoping.typeSchemeToTermSignature
                  model.TypeScheme{
                    variables = [model.Name{"a"}],
                    body = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"a"}},
                        codomain = model.Type{
                          variable = model.Name{"a"}}}},
                    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}),
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}}]},
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.b"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.testInput.a"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.b.useId"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨hydra.core.typing.TermSignature⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.testInput.a.idA"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}}}}]}])
expected: eithers.either⟨hydra.core.errors.Error⟩⟨list packaging.Module⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λms:list packaging.Module. strings.concat
      (lists.map⟨packaging.Module⟩⟨string⟩
        (λm:packaging.Module. strings.concat
            (lists.map⟨packaging.Definition⟩⟨string⟩
              (λd:packaging.Definition. case packaging.Definition d {
                  type = λtd:packaging.TypeDefinition. "",
                  term = λtd:packaging.TermDefinition. strings.concat
                        [
                          model.Name/ (packaging.TermDefinition/name td),
                          " :: ",
                          optionals.match⟨model.TypeScheme⟩⟨string⟩
                            (optionals.map⟨hydra.core.typing.TermSignature⟩⟨model.TypeScheme⟩
                              scoping.termSignatureToTypeScheme
                              (packaging.TermDefinition/signature td))
                            "<no scheme>"
                            (λts:model.TypeScheme. print.model.typeScheme ts),
                          " = ",
                          print.model.term (packaging.TermDefinition/body td),
                          "\n"],
                  primitive = λpd:packaging.PrimitiveDefinition. strings.concat
                        [model.Name/ (packaging.PrimitiveDefinition/name pd), " :: <primitive>\n"]})
              (packaging.Module/definitions m)))
        ms))
  (codegen.inferModulesGiven
    testGraph.testContext
    testGraph.testGraph
    [
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.a"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.a.idA"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = given (scoping.typeSchemeToTermSignature
                  model.TypeScheme{
                    variables = [model.Name{"a"}],
                    body = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"a"}},
                        codomain = model.Type{
                          variable = model.Name{"a"}}}},
                    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}),
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}}]},
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.b"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.testInput.a"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.b.useId"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨hydra.core.typing.TermSignature⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.testInput.a.idA"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}}}}]}]
    [
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.a"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.a.idA"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = given (scoping.typeSchemeToTermSignature
                  model.TypeScheme{
                    variables = [model.Name{"a"}],
                    body = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"a"}},
                        codomain = model.Type{
                          variable = model.Name{"a"}}}},
                    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}),
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}}]},
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.b"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.testInput.a"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.b.useId"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨hydra.core.typing.TermSignature⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.testInput.a.idA"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}}}}]}])
```

#### inferModules infers a target module that is absent from universeMods, instead of dropping its term definitions

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨list packaging.Module⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λms:list packaging.Module. strings.concat
      (lists.map⟨packaging.Module⟩⟨string⟩
        (λm:packaging.Module. strings.concat
            (lists.map⟨packaging.Definition⟩⟨string⟩
              (λd:packaging.Definition. case packaging.Definition d {
                  type = λtd:packaging.TypeDefinition. "",
                  term = λtd:packaging.TermDefinition. strings.concat
                        [
                          model.Name/ (packaging.TermDefinition/name td),
                          " :: ",
                          optionals.match⟨model.TypeScheme⟩⟨string⟩
                            (optionals.map⟨hydra.core.typing.TermSignature⟩⟨model.TypeScheme⟩
                              scoping.termSignatureToTypeScheme
                              (packaging.TermDefinition/signature td))
                            "<no scheme>"
                            (λts:model.TypeScheme. print.model.typeScheme ts),
                          " = ",
                          print.model.term (packaging.TermDefinition/body td),
                          "\n"],
                  primitive = λpd:packaging.PrimitiveDefinition. strings.concat
                        [model.Name/ (packaging.PrimitiveDefinition/name pd), " :: <primitive>\n"]})
              (packaging.Module/definitions m)))
        ms))
  (codegen.inferModules
    testGraph.testContext
    testGraph.testGraph
    []⟨packaging.Module⟩
    [
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.a"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.a.idA"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = given (scoping.typeSchemeToTermSignature
                  model.TypeScheme{
                    variables = [model.Name{"a"}],
                    body = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"a"}},
                        codomain = model.Type{
                          variable = model.Name{"a"}}}},
                    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}),
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}}]},
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.b"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.testInput.a"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.b.useId"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨hydra.core.typing.TermSignature⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.testInput.a.idA"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}}}}]}])
expected: eithers.either⟨hydra.core.errors.Error⟩⟨list packaging.Module⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<inference error>>")
  (λms:list packaging.Module. strings.concat
      (lists.map⟨packaging.Module⟩⟨string⟩
        (λm:packaging.Module. strings.concat
            (lists.map⟨packaging.Definition⟩⟨string⟩
              (λd:packaging.Definition. case packaging.Definition d {
                  type = λtd:packaging.TypeDefinition. "",
                  term = λtd:packaging.TermDefinition. strings.concat
                        [
                          model.Name/ (packaging.TermDefinition/name td),
                          " :: ",
                          optionals.match⟨model.TypeScheme⟩⟨string⟩
                            (optionals.map⟨hydra.core.typing.TermSignature⟩⟨model.TypeScheme⟩
                              scoping.termSignatureToTypeScheme
                              (packaging.TermDefinition/signature td))
                            "<no scheme>"
                            (λts:model.TypeScheme. print.model.typeScheme ts),
                          " = ",
                          print.model.term (packaging.TermDefinition/body td),
                          "\n"],
                  primitive = λpd:packaging.PrimitiveDefinition. strings.concat
                        [model.Name/ (packaging.PrimitiveDefinition/name pd), " :: <primitive>\n"]})
              (packaging.Module/definitions m)))
        ms))
  (codegen.inferModules
    testGraph.testContext
    testGraph.testGraph
    [
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.a"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.a.idA"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = given (scoping.typeSchemeToTermSignature
                  model.TypeScheme{
                    variables = [model.Name{"a"}],
                    body = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"a"}},
                        codomain = model.Type{
                          variable = model.Name{"a"}}}},
                    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}),
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}}]},
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.b"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.testInput.a"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.b.useId"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨hydra.core.typing.TermSignature⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.testInput.a.idA"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}}}}]}]
    [
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.a"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.a.idA"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = given (scoping.typeSchemeToTermSignature
                  model.TypeScheme{
                    variables = [model.Name{"a"}],
                    body = model.Type{
                      function = model.FunctionType{
                        domain = model.Type{
                          variable = model.Name{"a"}},
                        codomain = model.Type{
                          variable = model.Name{"a"}}}},
                    constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}),
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"x"}}}}}}]},
      packaging.Module{
        name = packaging.ModuleName{"hydra.testInput.b"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.testInput.a"}, package = none⟨packaging.PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.testInput.b.useId"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨hydra.core.typing.TermSignature⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.testInput.a.idA"}},
                  argument = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}}}}]}])
```
