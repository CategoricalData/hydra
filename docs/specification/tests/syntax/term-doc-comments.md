<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / term doc comments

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

### term doc comments

#### single-line description hoists to a leading '##'

```
actual: print.packaging.termDefinition
  (maps.empty⟨packaging.ModuleName⟩⟨string⟩, sets.empty⟨string⟩)⟨map packaging.ModuleName string⟩⟨set string⟩
  packaging.TermDefinition{
    name = model.Name{"capitalize"},
    metadata = none⟨packaging.EntityMetadata⟩,
    signature = none⟨typing.TermSignature⟩,
    body = model.Term{
      annotated = model.AnnotatedTerm{
        body = model.Term{
          variable = model.Name{"mapFirstLetter"}},
        annotation = model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{variable = model.Name{"description"}},
                  model.Term{literal = model.Literal{string = "Capitalize the first letter of a string"}})⟨model.Term⟩⟨model.Term⟩]}}}}
expected: "## Capitalize the first letter of a string\nterm capitalize = mapFirstLetter"
```

#### no description: no leading '##', body prints unchanged

```
actual: print.packaging.termDefinition
  (maps.empty⟨packaging.ModuleName⟩⟨string⟩, sets.empty⟨string⟩)⟨map packaging.ModuleName string⟩⟨set string⟩
  packaging.TermDefinition{
    name = model.Name{"identity"},
    metadata = none⟨packaging.EntityMetadata⟩,
    signature = none⟨typing.TermSignature⟩,
    body = model.Term{variable = model.Name{"x"}}}
expected: "term identity = x"
```

#### description plus another key: description hoists, other key stays trailing

```
actual: print.packaging.termDefinition
  (maps.empty⟨packaging.ModuleName⟩⟨string⟩, sets.empty⟨string⟩)⟨map packaging.ModuleName string⟩⟨set string⟩
  packaging.TermDefinition{
    name = model.Name{"charAt"},
    metadata = none⟨packaging.EntityMetadata⟩,
    signature = none⟨typing.TermSignature⟩,
    body = model.Term{
      annotated = model.AnnotatedTerm{
        body = model.Term{
          variable = model.Name{"impl"}},
        annotation = model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{variable = model.Name{"description"}},
                  model.Term{literal = model.Literal{string = "Get a character by index"}})⟨model.Term⟩⟨model.Term⟩,
                (model.Term{variable = model.Name{"availableSince"}}, model.Term{literal = model.Literal{string = "0.17.6"}})⟨model.Term⟩⟨model.Term⟩]}}}}
expected: "## Get a character by index\nterm charAt = impl@{availableSince = \"0.17.6\"}"
```

#### inner (non-outermost) description is NOT hoisted

```
actual: print.packaging.termDefinition
  (maps.empty⟨packaging.ModuleName⟩⟨string⟩, sets.empty⟨string⟩)⟨map packaging.ModuleName string⟩⟨set string⟩
  packaging.TermDefinition{
    name = model.Name{"wrapped"},
    metadata = none⟨packaging.EntityMetadata⟩,
    signature = none⟨typing.TermSignature⟩,
    body = model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"f"}},
        argument = model.Term{
          annotated = model.AnnotatedTerm{
            body = model.Term{
              variable = model.Name{"x"}},
            annotation = model.Term{
              map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                  [
                    (model.Term{variable = model.Name{"description"}}, model.Term{literal = model.Literal{string = "inner desc"}})⟨model.Term⟩⟨model.Term⟩]}}}}}}
expected: "term wrapped = f x@{description = \"inner desc\"}"
```

#### self-recursive term description round-trips (whole module, #837)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.selfrec.term"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"loop"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨typing.TermSignature⟩,
              body = model.Term{
                annotated = model.AnnotatedTerm{
                  body = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"x"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"test.selfrec.term.loop"}},
                          argument = model.Term{
                            variable = model.Name{"x"}}}}}},
                  annotation = model.Term{
                    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                        [
                          (model.Term{variable = model.Name{"description"}}, model.Term{literal = model.Literal{string = "Loop until done."}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.selfrec.term"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        term = packaging.TermDefinition{
          name = model.Name{"loop"},
          metadata = none⟨packaging.EntityMetadata⟩,
          signature = none⟨typing.TermSignature⟩,
          body = model.Term{
            annotated = model.AnnotatedTerm{
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"test.selfrec.term.loop"}},
                      argument = model.Term{
                        variable = model.Name{"x"}}}}}},
              annotation = model.Term{
                map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                    [
                      (model.Term{variable = model.Name{"description"}}, model.Term{literal = model.Literal{string = "Loop until done."}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}
```

#### term description plus another annotation key round-trips (whole module)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.descplusann.term"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"impl"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨typing.TermSignature⟩,
              body = model.Term{
                annotated = model.AnnotatedTerm{
                  body = model.Term{
                    variable = model.Name{"y"}},
                  annotation = model.Term{
                    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                        [
                          (
                            model.Term{variable = model.Name{"description"}},
                            model.Term{literal = model.Literal{string = "Get a character by index"}})⟨model.Term⟩⟨model.Term⟩,
                          (model.Term{variable = model.Name{"availableSince"}}, model.Term{literal = model.Literal{string = "0.17.6"}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.descplusann.term"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        term = packaging.TermDefinition{
          name = model.Name{"impl"},
          metadata = none⟨packaging.EntityMetadata⟩,
          signature = none⟨typing.TermSignature⟩,
          body = model.Term{
            annotated = model.AnnotatedTerm{
              body = model.Term{
                variable = model.Name{"y"}},
              annotation = model.Term{
                map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                    [
                      (
                        model.Term{variable = model.Name{"description"}},
                        model.Term{literal = model.Literal{string = "Get a character by index"}})⟨model.Term⟩⟨model.Term⟩,
                      (model.Term{variable = model.Name{"availableSince"}}, model.Term{literal = model.Literal{string = "0.17.6"}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}
```
