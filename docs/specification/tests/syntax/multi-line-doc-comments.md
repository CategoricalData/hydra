<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / multi-line doc comments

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

### multi-line doc comments

#### multi-line term description hoists to one '##' line per source line

```
actual: print.packaging.termDefinition
  (maps.empty⟨packaging.ModuleName⟩⟨string⟩, sets.empty⟨string⟩)⟨map packaging.ModuleName string⟩⟨set string⟩
  packaging.TermDefinition{
    name = model.Name{"unifyTypeConstraints"},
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
                  model.Term{literal = model.Literal{string = "Robinson's algorithm.\nSee the reference."}})⟨model.Term⟩⟨model.Term⟩]}}}}
expected: "## Robinson's algorithm.\n## See the reference.\nterm unifyTypeConstraints = impl"
```

#### multi-line term description round-trips (whole module)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.multiline.term"},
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
                            model.Term{literal = model.Literal{string = "Robinson's algorithm.\nSee the reference."}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.multiline.term"},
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
                        model.Term{literal = model.Literal{string = "Robinson's algorithm.\nSee the reference."}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}
```

#### multi-line type description hoists to one '##' line per source line

```
actual: print.packaging.typeDefinition
  (maps.empty⟨packaging.ModuleName⟩⟨string⟩, sets.empty⟨string⟩)⟨map packaging.ModuleName string⟩⟨set string⟩
  packaging.TypeDefinition{
    name = model.Name{"Config"},
    metadata = none⟨packaging.EntityMetadata⟩,
    body = model.TypeScheme{
      variables = []⟨model.Name⟩,
      body = model.Type{
        annotated = model.AnnotatedType{
          body = model.Type{
            literal = model.LiteralType{
              `string`}},
          annotation = model.Term{
            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                [
                  (
                    model.Term{variable = model.Name{"description"}},
                    model.Term{literal = model.Literal{string = "Configuration options.\nSee the manual."}})⟨model.Term⟩⟨model.Term⟩]}}},
      constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}
expected: "## Configuration options.\n## See the manual.\ntype Config = string"
```

#### multi-line type description round-trips (whole module)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.multiline.type"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"Config"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  annotated = model.AnnotatedType{
                    body = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    annotation = model.Term{
                      map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                          [
                            (
                              model.Term{variable = model.Name{"description"}},
                              model.Term{literal = model.Literal{string = "Configuration options.\nSee the manual."}})⟨model.Term⟩⟨model.Term⟩]}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.multiline.type"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"Config"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              annotated = model.AnnotatedType{
                body = model.Type{
                  literal = model.LiteralType{
                    `string`}},
                annotation = model.Term{
                  map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                      [
                        (
                          model.Term{variable = model.Name{"description"}},
                          model.Term{literal = model.Literal{string = "Configuration options.\nSee the manual."}})⟨model.Term⟩⟨model.Term⟩]}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}
```

#### multi-line module description hoists to one '##' line per source line

```
actual: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.multiline"},
    metadata = given packaging.EntityMetadata{
        description = given "Utilities for X.\nSee the reference.",
        comments = []⟨string⟩,
        seeAlso = []⟨packaging.EntityReference⟩,
        lifecycle = none⟨packaging.LifecycleInfo⟩,
        provisions = []⟨packaging.Provision⟩},
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        term = packaging.TermDefinition{
          name = model.Name{"x"},
          metadata = none⟨packaging.EntityMetadata⟩,
          signature = none⟨typing.TermSignature⟩,
          body = model.Term{variable = model.Name{"y"}}}}]}
expected: "# hydra-syntax: 3\n## Utilities for X.\n## See the reference.\nmodule test.multiline\n\nterm x = y"
```

#### multi-line module description round-trips (whole module)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.multiline.module"},
        metadata = given packaging.EntityMetadata{
            description = given "Utilities for X.\nSee the reference.",
            comments = []⟨string⟩,
            seeAlso = []⟨packaging.EntityReference⟩,
            lifecycle = none⟨packaging.LifecycleInfo⟩,
            provisions = []⟨packaging.Provision⟩},
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"x"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨typing.TermSignature⟩,
              body = model.Term{variable = model.Name{"y"}}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.multiline.module"},
    metadata = given packaging.EntityMetadata{
        description = given "Utilities for X.\nSee the reference.",
        comments = []⟨string⟩,
        seeAlso = []⟨packaging.EntityReference⟩,
        lifecycle = none⟨packaging.LifecycleInfo⟩,
        provisions = []⟨packaging.Provision⟩},
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        term = packaging.TermDefinition{
          name = model.Name{"x"},
          metadata = none⟨packaging.EntityMetadata⟩,
          signature = none⟨typing.TermSignature⟩,
          body = model.Term{variable = model.Name{"y"}}}}]}
```

#### multi-paragraph type description prints a bare '##' between paragraphs (#878)

```
actual: print.packaging.typeDefinition
  (maps.empty⟨packaging.ModuleName⟩⟨string⟩, sets.empty⟨string⟩)⟨map packaging.ModuleName string⟩⟨set string⟩
  packaging.TypeDefinition{
    name = model.Name{"Config"},
    metadata = none⟨packaging.EntityMetadata⟩,
    body = model.TypeScheme{
      variables = []⟨model.Name⟩,
      body = model.Type{
        annotated = model.AnnotatedType{
          body = model.Type{
            literal = model.LiteralType{
              `string`}},
          annotation = model.Term{
            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                [
                  (
                    model.Term{variable = model.Name{"description"}},
                    model.Term{literal = model.Literal{string = "First paragraph.\n\nSecond paragraph."}})⟨model.Term⟩⟨model.Term⟩]}}},
      constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}
expected: "## First paragraph.\n##\n## Second paragraph.\ntype Config = string"
```

#### multi-paragraph type description round-trips (#878)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.paragraphs.type"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"Config"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  annotated = model.AnnotatedType{
                    body = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    annotation = model.Term{
                      map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                          [
                            (
                              model.Term{variable = model.Name{"description"}},
                              model.Term{literal = model.Literal{string = "First paragraph.\n\nSecond paragraph.\nStill second."}})⟨model.Term⟩⟨model.Term⟩]}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.paragraphs.type"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"Config"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              annotated = model.AnnotatedType{
                body = model.Type{
                  literal = model.LiteralType{
                    `string`}},
                annotation = model.Term{
                  map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                      [
                        (
                          model.Term{variable = model.Name{"description"}},
                          model.Term{literal = model.Literal{string = "First paragraph.\n\nSecond paragraph.\nStill second."}})⟨model.Term⟩⟨model.Term⟩]}}},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}
```

#### multi-paragraph term description round-trips (#878)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.paragraphs.term"},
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
                            model.Term{literal = model.Literal{string = "First paragraph.\n\nSecond paragraph."}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.paragraphs.term"},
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
                        model.Term{literal = model.Literal{string = "First paragraph.\n\nSecond paragraph."}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}
```

#### module description and multi-line comments round-trip (#878)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.paragraphs.module"},
        metadata = given packaging.EntityMetadata{
            description = given "First paragraph.\n\nSecond paragraph.",
            comments = ["A one-line comment.", "A comment,\nover two lines."],
            seeAlso = []⟨packaging.EntityReference⟩,
            lifecycle = none⟨packaging.LifecycleInfo⟩,
            provisions = []⟨packaging.Provision⟩},
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"x"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨typing.TermSignature⟩,
              body = model.Term{variable = model.Name{"y"}}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.paragraphs.module"},
    metadata = given packaging.EntityMetadata{
        description = given "First paragraph.\n\nSecond paragraph.",
        comments = ["A one-line comment.", "A comment,\nover two lines."],
        seeAlso = []⟨packaging.EntityReference⟩,
        lifecycle = none⟨packaging.LifecycleInfo⟩,
        provisions = []⟨packaging.Provision⟩},
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        term = packaging.TermDefinition{
          name = model.Name{"x"},
          metadata = none⟨packaging.EntityMetadata⟩,
          signature = none⟨typing.TermSignature⟩,
          body = model.Term{variable = model.Name{"y"}}}}]}
```

#### multi-paragraph field description round-trips (#878)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.paragraphs.field"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"Pet"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"name"},
                      type = model.Type{
                        annotated = model.AnnotatedType{
                          body = model.Type{
                            literal = model.LiteralType{
                              `string`}},
                          annotation = model.Term{
                            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                                [
                                  (
                                    model.Term{variable = model.Name{"description"}},
                                    model.Term{literal = model.Literal{string = "Name, line one\n\nName, line two"}})⟨model.Term⟩⟨model.Term⟩]}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.paragraphs.field"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"Pet"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"name"},
                  type = model.Type{
                    annotated = model.AnnotatedType{
                      body = model.Type{
                        literal = model.LiteralType{
                          `string`}},
                      annotation = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (
                                model.Term{variable = model.Name{"description"}},
                                model.Term{literal = model.Literal{string = "Name, line one\n\nName, line two"}})⟨model.Term⟩⟨model.Term⟩]}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}}]}
```

#### a hand-written multi-line field doc parses (#878)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule
    "module test.fielddoc\n\ntype Pet = record{\n\n  ## Name, line one\n  ## Name, line two\n  name: string}")
expected: "# hydra-syntax: 3\nmodule test.fielddoc\n\ntype Pet = record{\n\n  ## Name, line one\n  ## Name, line two\n  name: string}"
```

#### a hand-written multi-paragraph type doc keeps its paragraph order (#878)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule
    "module test.typedoc\n\n## A pet, first paragraph.\n##\n## A pet, second paragraph.\ntype Pet = record{\n\n  ## Name\n  name: string}")
expected: "# hydra-syntax: 3\nmodule test.typedoc\n\n## A pet, first paragraph.\n##\n## A pet, second paragraph.\ntype Pet = record{\n\n  ## Name\n  name: string}"
```
